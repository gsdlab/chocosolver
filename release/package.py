"""Assemble Java-only release archives from the Maven packages and pinned tools."""
import argparse
from datetime import timezone
from email.utils import parsedate_to_datetime
import gzip
import hashlib
import json
from pathlib import Path
import re
import shutil
import sys
import tarfile
import tempfile
import time
import urllib.error
import urllib.request
import xml.etree.ElementTree as ET
import zipfile

ROOT = Path(__file__).resolve().parents[1]
TOOLS = {'claferc': ('frontend', 'clafer-frontend'), 'clafersg': ('solver', 'clafersg'),
         'clafer-ls': ('lsp', 'clafer-language-server')}
DOWNLOAD_ATTEMPTS = 5
MAX_RETRY_DELAY = 60


def digest(path):
    with path.open('rb') as source:
        return hashlib.file_digest(source, 'sha256').hexdigest()


def retry_delay(header, attempt):
    """Use Retry-After seconds/date or exponential backoff, capped for CI."""
    delay = 5 * 2 ** attempt
    if header:
        try:
            value = header.strip()
            if re.fullmatch(r'[0-9]+', value):
                delay = int(value)
            else:
                when = parsedate_to_datetime(value)
                if when.tzinfo is None:
                    when = when.replace(tzinfo=timezone.utc)
                delay = when.timestamp() - time.time()
        except (ValueError, TypeError, OverflowError):
            pass
    return max(0, min(delay, MAX_RETRY_DELAY))


def download_dependency(name, url):
    for attempt in range(DOWNLOAD_ATTEMPTS):
        try:
            with urllib.request.urlopen(url, timeout=90) as response:
                return response.read()
        except urllib.error.HTTPError as error:
            error.close()
            if error.code != 429 or attempt == DOWNLOAD_ATTEMPTS - 1:
                raise
            delay = retry_delay(error.headers.get('Retry-After') if error.headers else None, attempt)
            print(f'Rate limited downloading {name}; retrying in {delay:g}s '
                  f'(attempt {attempt + 2}/{DOWNLOAD_ATTEMPTS}).', file=sys.stderr)
            time.sleep(delay)


def dependency(name, pin, cache):
    target = cache / name
    if not target.exists():
        # A partial download never becomes a cached dependency.
        data = download_dependency(name, pin['url'])
        if hashlib.sha256(data).hexdigest() != pin['sha256']:
            raise ValueError('Downloaded dependency checksum mismatch: ' + name)
        cache.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)
    if digest(target) != pin['sha256']:
        raise ValueError('Cached dependency checksum mismatch: ' + name)
    return target


def archives(bundle, output, name):
    # Normalize archive metadata. This does not promise reproducible Maven/JAR builds.
    paths = sorted(bundle.iterdir())
    tar_path = output / (name + '.tar.gz')
    with tar_path.open('wb') as raw, gzip.GzipFile(filename='', mode='wb', fileobj=raw, mtime=0) as compressed:
        with tarfile.open(fileobj=compressed, mode='w') as archive:
            for path in paths:
                info = archive.gettarinfo(str(path), name + '/' + path.name)
                info.uid = info.gid = info.mtime = 0
                info.uname = info.gname = ''
                info.mode = 0o755 if path.name in TOOLS else 0o644
                with path.open('rb') as source:
                    archive.addfile(info, source)
    zip_path = output / (name + '.zip')
    with zipfile.ZipFile(zip_path, 'w', compression=zipfile.ZIP_DEFLATED) as archive:
        for path in paths:
            info = zipfile.ZipInfo(name + '/' + path.name, date_time=(1980, 1, 1, 0, 0, 0))
            info.create_system = 3
            info.external_attr = (0o100000 | (0o755 if path.name in TOOLS else 0o644)) << 16
            info.compress_type = zipfile.ZIP_DEFLATED
            archive.writestr(info, path.read_bytes())
    (output / 'SHA256SUMS').write_text(''.join(digest(p) + '  ' + p.name + '\n' for p in (tar_path, zip_path)),
                                       encoding='utf-8', newline='\n')


def assemble(root, cache):
    version = ET.parse(root / 'pom.xml').getroot().findtext('{http://maven.apache.org/POM/4.0.0}version')
    if not version or not re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9.\-]*', version):
        raise ValueError('Missing or unsafe Maven project version')
    output = root / 'target/release'
    output.mkdir(parents=True, exist_ok=True)
    pins = json.loads((root / 'release/dependencies.json').read_text(encoding='utf-8'))
    with tempfile.TemporaryDirectory(prefix='assemble-', dir=output) as temporary:
        staging = Path(temporary) / 'bundle'
        staging.mkdir()
        for tool, (module, artifact) in TOOLS.items():
            expected = root / module / 'target' / (artifact + '-' + version + '-jar-with-dependencies.jar')
            candidates = list(expected.parent.glob('*-jar-with-dependencies.jar'))
            if candidates != [expected]:
                raise ValueError('Build exactly one current Maven package for ' + tool + '; clean stale packages first')
            shutil.copyfile(expected, staging / (tool + '.jar'))
            unix_script = (root / module / tool).read_text(encoding='utf-8').replace('\r\n', '\n')
            (staging / tool).write_bytes(unix_script.encode('utf-8'))
            (staging / tool).chmod(0o755)
            # Windows batch files work with spaces in the installation/model paths.
            script = (root / 'release' / (tool + '.cmd')).read_text(encoding='utf-8')
            (staging / (tool + '.cmd')).write_bytes(script.replace('\r\n', '\n').replace('\n', '\r\n').encode('utf-8'))
        for name, pin in pins.items():
            shutil.copyfile(dependency(name, pin, cache), staging / name)
        for source, destination in (
            ('LICENSE', 'LICENSE'), ('CHANGES.md', 'CHANGES.md'), ('README.md', 'clafersg-README.md'),
            ('release/README.md', 'README.md'), ('release/THIRD_PARTY.md', 'THIRD_PARTY.md'),
            ('release/ECORE-LICENSE', 'ECORE-LICENSE')):
            shutil.copyfile(root / source, staging / destination)
        files = {p.name: digest(p) for p in sorted(staging.iterdir())}
        manifest = {'version': version, 'java': 21, 'files': files, 'external_tools': pins}
        (staging / 'manifest.json').write_text(json.dumps(manifest, indent=2) + '\n', encoding='utf-8', newline='\n')
        archives(staging, output, 'clafer-java-' + version)
        bundle = output / 'bundle'
        if bundle.exists():
            shutil.rmtree(bundle)
        shutil.move(str(staging), bundle)
    print('Java release archives assembled and checksummed')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--dependencies-dir', type=Path, default=ROOT / 'target/release/dependencies',
                        help='Cache of checksum-verified external JARs; missing files are downloaded')
    args = parser.parse_args()
    assemble(ROOT, args.dependencies_dir.resolve())


if __name__ == '__main__':
    main()
