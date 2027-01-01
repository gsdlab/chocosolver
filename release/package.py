"""Assemble the Java release archives from the Maven packages and pinned tools.

The archives are clafer-tools-java-<version>.tar.gz and .zip, one for every OS and CPU, each with
its <archive>.sha256; they unpack into clafer-tools-<version>/, as the Haskell bundle does.
--add DEST=SOURCE adds other files, such as native libraries, without this script knowing them.
"""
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

from doc_links import rewrite_markdown_links, validate_doc_ref, verify_bundle_docs

ROOT = Path(__file__).resolve().parents[1]
REPO_URL = 'https://github.com/gsdlab/clafer-java'
TOOLS = {'claferc': ('frontend', 'clafer-frontend'), 'clafersg': ('solver', 'clafersg'),
         'clafer-ls': ('lsp', 'clafer-language-server')}
STATIC_DOCS = (
    ('LICENSE', 'LICENSE'),
    ('CHANGES.md', 'CHANGES.md'),
    ('README.md', 'clafersg-README.md'),
    ('release/README.md', 'README.md'),
    ('release/THIRD_PARTY.md', 'THIRD_PARTY.md'),
    ('release/ECORE-LICENSE', 'ECORE-LICENSE'),
    ('solver/src/main/resources/META-INF/licenses/dk.brics.automaton-LICENSE.txt', 'AUTOMATON-LICENSE'),
    ('MIGRATING_TO_JAVA.md', 'MIGRATING_TO_JAVA.md'),
    ('z3/README.md', 'z3/README.md'),
    ('lsp/README.md', 'lsp/README.md'),
    ('frontend/CLI_COMPATIBILITY.md', 'frontend/CLI_COMPATIBILITY.md'),
    ('frontend/INDEXED_SEQUENCES.md', 'frontend/INDEXED_SEQUENCES.md'),
    ('frontend/TEMPORAL_SEMANTICS.md', 'frontend/TEMPORAL_SEMANTICS.md'),
)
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
            if error.code not in (429, 502, 503, 504) or attempt == DOWNLOAD_ATTEMPTS - 1:
                raise
            delay = retry_delay(error.headers.get('Retry-After') if error.headers else None, attempt)
            print(f'HTTP {error.code} downloading {name}; retrying in {delay:g}s '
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


def bundle_files(bundle):
    """The bundle's files, by their relative POSIX paths, in archive order."""
    return sorted((p.relative_to(bundle).as_posix(), p) for p in bundle.rglob('*') if p.is_file())


def archives(bundle, output, name, top):
    # Normalize archive metadata. This does not promise reproducible Maven/JAR builds.
    # The archives hold only files (their folders are implied), under the single folder `top`.
    files = bundle_files(bundle)
    # Only the current archives: earlier ones (also of the old names) would be taken for releases.
    for stale in [*output.glob('*.tar.gz'), *output.glob('*.zip'), *output.glob('*.sha256'), output / 'SHA256SUMS']:
        if stale.is_file():
            stale.unlink()
    tar_path = output / (name + '.tar.gz')
    with tar_path.open('wb') as raw, gzip.GzipFile(filename='', mode='wb', fileobj=raw, mtime=0) as compressed:
        with tarfile.open(fileobj=compressed, mode='w') as archive:
            for relative, path in files:
                info = archive.gettarinfo(str(path), top + '/' + relative)
                info.uid = info.gid = info.mtime = 0
                info.uname = info.gname = ''
                info.mode = 0o755 if relative in TOOLS else 0o644
                with path.open('rb') as source:
                    archive.addfile(info, source)
    zip_path = output / (name + '.zip')
    with zipfile.ZipFile(zip_path, 'w', compression=zipfile.ZIP_DEFLATED) as archive:
        for relative, path in files:
            info = zipfile.ZipInfo(top + '/' + relative, date_time=(1980, 1, 1, 0, 0, 0))
            info.create_system = 3
            info.external_attr = (0o100000 | (0o755 if relative in TOOLS else 0o644)) << 16
            info.compress_type = zipfile.ZIP_DEFLATED
            archive.writestr(info, path.read_bytes())
    for path in (tar_path, zip_path):
        (output / (path.name + '.sha256')).write_text(digest(path) + '  ' + path.name + '\n',
                                                      encoding='utf-8', newline='\n')


def addition(value):
    """DEST=SOURCE of --add: a file or folder to copy to DEST, a relative path in the bundle."""
    destination, separator, source = value.partition('=')
    parts = destination.replace('\\', '/').split('/')
    if not separator or not source or any(p in ('', '.', '..') or ':' in p for p in parts):
        raise argparse.ArgumentTypeError('expected DEST=SOURCE with DEST a relative path in the bundle: ' + value)
    source = Path(source).resolve()
    if not (source.is_file() or source.is_dir()):
        raise argparse.ArgumentTypeError('no such file or folder: ' + str(source))
    return '/'.join(parts), source


def add(staging, destination, source):
    target = staging.joinpath(*destination.split('/'))
    sources = [(target, source)] if source.is_file() else \
        [(target.joinpath(*p.relative_to(source).parts), p) for p in sorted(source.rglob('*')) if p.is_file()]
    if not sources:
        raise ValueError('Nothing to add from ' + str(source))
    for path, origin in sources:
        if path.exists() or path == staging / 'manifest.json' or any(parent.is_file() for parent in path.parents):
            raise ValueError('Added file would replace a bundled file: ' + path.relative_to(staging).as_posix())
        path.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(origin, path)


def packaged_docs(root):
    """Return ordered (source_rel, dest_rel) pairs for documentation packaged into the bundle."""
    docs = sorted((root / 'docs').glob('*.md'))
    if not docs:
        raise ValueError('Missing documentation guides under docs/')
    return [*STATIC_DOCS, *(('docs/' + doc.name, 'docs/' + doc.name) for doc in docs)]


def stage_docs(root, staging, version, doc_ref=None, repo_url=REPO_URL):
    """Copy documentation into staging, rewriting Markdown links and verifying the result."""
    effective_ref = validate_doc_ref(doc_ref if doc_ref is not None else version)
    entries = packaged_docs(root)
    packaged_sources = dict(entries)
    for source, destination in entries:
        src_path = root.joinpath(*source.split('/'))
        target = staging.joinpath(*destination.split('/'))
        target.parent.mkdir(parents=True, exist_ok=True)
        if source.endswith('.md'):
            rewritten = rewrite_markdown_links(
                src_path.read_text(encoding='utf-8'),
                source,
                destination,
                packaged_sources,
                root,
                repo_url,
                effective_ref,
            )
            target.write_text(rewritten, encoding='utf-8', newline='\n')
        else:
            shutil.copyfile(src_path, target)
    verify_bundle_docs(staging, version=version)


def assemble(root, cache, additions=(), doc_ref=None):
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
        stage_docs(root, staging, version, doc_ref=doc_ref)
        for destination, source in additions:
            add(staging, destination, source)
        verify_bundle_docs(staging, version=version)
        files = {relative: digest(path) for relative, path in bundle_files(staging)}
        manifest = {'version': version, 'java': 21, 'files': files, 'external_tools': pins}
        (staging / 'manifest.json').write_text(json.dumps(manifest, indent=2) + '\n', encoding='utf-8', newline='\n')
        archives(staging, output, 'clafer-tools-java-' + version, 'clafer-tools-' + version)
        bundle = output / 'bundle'
        if bundle.exists():
            shutil.rmtree(bundle)
        shutil.move(str(staging), bundle)
    print('Java release archives assembled and checksummed')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--dependencies-dir', type=Path, default=ROOT / 'target/release/dependencies',
                        help='Cache of checksum-verified external JARs; missing files are downloaded')
    parser.add_argument('--add', type=addition, action='append', default=[], metavar='DEST=SOURCE',
                        help='Also bundle the file or folder SOURCE as DEST, a relative path in the bundle '
                             '(e.g., lib=libraries/ for native libraries); it may not replace a bundled file')
    parser.add_argument('--doc-ref', default=None,
                        help='Git revision (tag, branch, or commit) for rewritten online documentation links '
                             '(defaults to the Maven version in pom.xml)')
    args = parser.parse_args()
    assemble(ROOT, args.dependencies_dir.resolve(), args.add, doc_ref=args.doc_ref)


if __name__ == '__main__':
    main()
