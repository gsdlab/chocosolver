"""Build an isolated, pinned Alloy performance candidate without changing dependencies."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import urllib.request
import zipfile

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]


def digest(data):
    return hashlib.sha256(data).hexdigest()


def replace_classes(original, destination, classes, prefixes):
    """Replace complete class families, including nested classes, exactly once."""
    def replaced(name):
        return any(name == p + '.class' or name.startswith(p + '$') for p in prefixes)

    with zipfile.ZipFile(original) as source, zipfile.ZipFile(destination, 'w', zipfile.ZIP_DEFLATED) as target:
        seen = set()
        for entry in source.infolist():
            if replaced(entry.filename):
                continue
            if entry.filename in seen:
                raise ValueError('Duplicate input JAR entry: ' + entry.filename)
            seen.add(entry.filename)
            target.writestr(entry, source.read(entry))
        for path in sorted(classes.rglob('*.class')):
            name = path.relative_to(classes).as_posix()
            if replaced(name):
                target.write(path, name)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--jar', type=Path, default=REPO / 'solver/target/clafersg-0.6.0-jar-with-dependencies.jar')
    parser.add_argument('--sources', type=Path, required=True, help='Cache of the pinned Maven source JARs')
    parser.add_argument('--fetch', action='store_true', help='Fetch missing source JARs from Maven Central')
    parser.add_argument('--output', type=Path, required=True, help='Fresh output directory')
    parser.add_argument('--javac', default=str(Path(os.environ['JAVA_HOME']) / 'bin/javac') if 'JAVA_HOME' in os.environ else 'javac')
    parser.add_argument('--artifact-repository', type=Path, help='Also patch the original dependency JARs from this Maven repository for isolated reactor testing')
    args = parser.parse_args()
    output = args.output.resolve()
    if output.exists():
        parser.error('Output already exists; choose a fresh directory')
    source_cache = args.sources.resolve()
    source_cache.mkdir(parents=True, exist_ok=True)
    manifest = json.loads((HERE / 'upstream.json').read_text())
    artifacts = manifest['artifacts']
    sources = []
    originals = {}
    # Check all inputs before creating the candidate.
    with zipfile.ZipFile(args.jar) as application:
        for item in artifacts:
            artifact, version = item['artifact'], item['version']
            prefix = item['source'].removesuffix('.java')
            if digest(application.read(prefix + '.class')) != item['class_sha256']:
                raise ValueError('Application contains an unexpected upstream class: ' + prefix)
            source_jar = source_cache / f'{artifact}-{version}-sources.jar'
            if not source_jar.exists() and args.fetch:
                url = f'https://repo.maven.apache.org/maven2/org/alloytools/{artifact}/{version}/{source_jar.name}'
                with urllib.request.urlopen(url, timeout=60) as response:
                    data = response.read()
                if digest(data) != item['source_jar_sha256']:
                    raise ValueError('Unexpected source artifact: ' + artifact)
                source_jar.write_bytes(data)
            if digest(source_jar.read_bytes()) != item['source_jar_sha256']:
                raise ValueError('Unexpected source artifact: ' + artifact)
            with zipfile.ZipFile(source_jar) as archive:
                data = archive.read(item['source'])
                if digest(data) != item['source_sha256']:
                    raise ValueError('Unexpected source file: ' + item['source'])
                sources.append((item, data))
            if args.artifact_repository:
                original = args.artifact_repository / 'org/alloytools' / artifact / version / f'{artifact}-{version}.jar'
                with zipfile.ZipFile(original) as jar:
                    if digest(jar.read(prefix + '.class')) != item['class_sha256']:
                        raise ValueError('Unexpected dependency class: ' + artifact)
                originals[artifact] = original
    output.mkdir(parents=True)
    source_root, classes = output / 'sources', output / 'classes'
    classes.mkdir()
    for item, data in sources:
        path = source_root / item['source']
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)
        # Absolute output is confined to this fresh source tree; patches are pinned local files.
        subprocess.run(['git', 'apply', '--no-index', '--unsafe-paths', '--directory=' + str(source_root),
                        str(HERE / item['patch'])], cwd=REPO, check=True)
        normalized = path.read_bytes().replace(b'\r\n', b'\n').rstrip(b'\n') + b'\n'
        if digest(normalized) != item['patched_source_sha256']:
            raise ValueError('Patch was not applied exactly: ' + item['source'])
    subprocess.run([args.javac, '--release', '21', '-sourcepath', '', '-cp', str(args.jar.resolve()),
                    '-d', str(classes), *[str(source_root / item['source']) for item in artifacts]], check=True)
    prefixes = [item['source'].removesuffix('.java') for item in artifacts]
    candidate = output / 'clafersg-alloy-performance.jar'
    replace_classes(args.jar, candidate, classes, prefixes)
    if originals:
        directory = output / 'artifacts'
        directory.mkdir()
        for item in artifacts:
            original = originals[item['artifact']]
            replace_classes(original, directory / original.name, classes, [item['source'].removesuffix('.java')])
    (output / 'build.json').write_text(json.dumps(dict(
        upstream_revision=manifest['revision'], input_sha256=digest(args.jar.read_bytes()),
        output_sha256=digest(candidate.read_bytes()),
        patches={item['patch']: digest((HERE / item['patch']).read_bytes()) for item in artifacts}), indent=2) + '\n')
    print('Built the isolated Alloy performance candidate.')


if __name__ == '__main__':
    main()
