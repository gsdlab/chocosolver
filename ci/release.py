"""Verify the actual release archives outside the checkout, without a Haskell compiler."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tarfile
import tempfile
import zipfile

from retirement import Suite, require
from installation.verify import isolated_environment, language_server

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT / 'release') not in sys.path:
    sys.path.insert(0, str(ROOT / 'release'))
from doc_links import verify_bundle_docs
ECORE = '''<?xml version="1.0" encoding="UTF-8"?>
<ecore:EPackage xmi:version="2.0" xmlns:xmi="http://www.omg.org/XMI"
 xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:ecore="http://www.eclipse.org/emf/2002/Ecore"
 name="example" nsURI="http://example.org/test" nsPrefix="example">
 <eClassifiers xsi:type="ecore:EClass" name="Person"/>
</ecore:EPackage>
'''


def verify_bundle_unchanged(bundle, bundle_manifest):
    """Fail if anything added, removed or rewrote a file of an extracted bundle."""
    expected_files = set(bundle_manifest['files']) | {'manifest.json'}
    actual = {p.relative_to(bundle).as_posix() for p in bundle.rglob('*') if p.is_file()}
    require(actual == expected_files,
            f'Release bundle contents were altered (extra={sorted(actual - expected_files)}, '
            f'missing={sorted(expected_files - actual)})')
    require(json.loads((bundle / 'manifest.json').read_text(encoding='utf-8')) == bundle_manifest,
            'Release manifest was modified')
    for name, expected_file in bundle_manifest['files'].items():
        require(digest(bundle / name) == expected_file, 'Release file was modified: ' + name)


def digest(path):
    with path.open('rb') as source:
        return hashlib.file_digest(source, 'sha256').hexdigest()


def extract(archive, destination):
    # Release bundles are files inside one named root (also in folders, such as lib/<os>-<arch>/).
    # Reject other shapes.
    roots = set()
    def target(name):
        parts = name.split('/')
        require(len(parts) >= 2 and all(p not in ('', '.', '..') and '\\' not in p and ':' not in p for p in parts),
                'Unexpected archive member: ' + name)
        roots.add(parts[0])
        path = destination.joinpath(*parts)
        require(not path.exists(), 'Duplicate archive member: ' + name)
        path.parent.mkdir(parents=True, exist_ok=True)
        return path
    if archive.suffix == '.zip':
        with zipfile.ZipFile(archive) as package:
            for info in package.infolist():
                require(not info.is_dir() and (info.external_attr >> 16) & 0o170000 == 0o100000,
                        'Unexpected ZIP member type')
                path = target(info.filename)
                path.write_bytes(package.read(info))
                path.chmod((info.external_attr >> 16) & 0o777)
    else:
        with tarfile.open(archive, 'r:gz') as package:
            for info in package:
                require(info.isfile(), 'Unexpected TAR member type')
                path = target(info.name)
                with package.extractfile(info) as source:
                    path.write_bytes(source.read())
                path.chmod(info.mode)
    require(len(roots) == 1, 'Archive must have a single root')
    bundle = destination / roots.pop()
    manifest = json.loads((bundle / 'manifest.json').read_text(encoding='utf-8'))
    require({p.relative_to(bundle).as_posix() for p in bundle.rglob('*') if p.is_file()}
            == set(manifest['files']) | {'manifest.json'}, 'Unexpected bundle contents')
    for name, expected in manifest['files'].items():
        require(digest(bundle / name) == expected, 'Bundle checksum mismatch: ' + name)
    for name in ('claferc', 'clafersg', 'clafer-ls'):
        require(all((bundle / (name + suffix)).is_file() for suffix in ('', '.cmd', '.jar')), 'Missing tool: ' + name)
        if os.name != 'nt':
            require(os.access(bundle / name, os.X_OK), 'Launcher lost executable mode')
    # Second guard alongside the manifest check above: block Haskell executables and
    # toolchain names case-insensitively even if an archive lists them in manifest.json.
    forbidden = {name + suffix for name in ('clafer', 'claferig', 'ghc', 'stack', 'cabal')
                 for suffix in ('', '.exe', '.cmd', '.bat')}
    require(not ({p.name.lower() for p in bundle.rglob('*')} & forbidden),
            'Bundle contains a Haskell executable or toolchain that must not appear in the Java archive')
    try:
        verify_bundle_docs(bundle, version=manifest.get('version'))
    except ValueError as error:
        require(False, str(error))
    return bundle, manifest


def run_launcher(command, args, suite):
    # On Windows, CreateProcessW strips outer quotes when both a .cmd path and an argument
    # contain spaces; invoking through cmd /d /c call avoids that quoting quirk.
    invocation = ['cmd.exe', '/d', '/c', 'call', str(command), *args] if os.name == 'nt' else [str(command), *args]
    return subprocess.run(invocation, cwd=suite.directory, env=suite.env,
                          capture_output=True, text=True, timeout=30)


def launchers(suite, version):
    for tool in ('claferc', 'clafersg', 'clafer-ls'):
        command = suite.bundle / (tool + ('.cmd' if os.name == 'nt' else ''))
        run = run_launcher(command, ['--version'], suite)
        require(run.returncode == 0 and tool + ' v' + version + '.' in run.stdout,
                'Release launcher/version mismatch: ' + tool + '\n' + run.stdout + run.stderr)
    # Exercise argument boundaries and nonzero status through the OS launcher.
    model = suite.directory / 'invalid model with spaces.cfr'
    model.write_text('A : Missing\n', encoding='utf-8')
    command = suite.bundle / ('claferc.cmd' if os.name == 'nt' else 'claferc')
    run = run_launcher(command, ['-m', 'clafer', str(model)], suite)
    require(run.returncode == 1 and 'Missing' in run.stdout + run.stderr and not suite.attempts.exists(),
            'Launcher lost model path, native diagnostics or failure status')


def bundled_tools(suite):
    tools = '--tooldir=' + str(suite.bundle)
    converted, _ = suite.run('bundled-ecore', 'claferc', ['-e', tools, 'person model.ecore'],
                            files={'person model.ecore': ECORE}, contains=('abstract Person',))
    suite.run('bundled-ecore-rejects-invalid', 'claferc', ['-e', tools, 'invalid model.ecore'],
              files={'invalid model.ecore': '<not-valid-xml'}, code=1,
              contains=('ECore converter reported an exception',))
    # The converter prints a banner before the Clafer model.
    model = '\n'.join(line for line in converted.stdout.splitlines()[1:]
                      if not line.startswith('Picked up JAVA_TOOL_OPTIONS:')) + '\n'
    suite.run('compile-converted-ecore', 'claferc', ['-m', 'clafer', '-so'], source=model, contains=('Person',))
    _, work = suite.run('bundled-alloy-validator', 'claferc', ['-m', 'alloy', '--validate', tools, 'model.cfr'],
                        files={'model.cfr': 'A\n'})
    require((work / 'model.als').is_file(), 'Validated Alloy output missing')
    # Prove the validator actually reads the generated model, rather than merely starting.
    _, work = suite.run('bundled-alloy-rejects-invalid', 'claferc', ['-m', 'alloy', '--validate', tools, 'model.cfr'],
                        files={'model.cfr': 'A\n[alloy|this is not valid Alloy syntax|]\n'}, code=1)
    require(not (work / 'model.als').exists(), 'Invalid Alloy was published despite validation failure')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--report', type=Path)
    args = parser.parse_args()
    release = ROOT / 'target/release'
    checksums = [line for path in sorted(release.glob('*.sha256'))
                 for line in path.read_text(encoding='utf-8').splitlines()]
    require(len(checksums) == 2, 'Expected ZIP and TAR release archives, each with its .sha256')
    results = []
    with tempfile.TemporaryDirectory(prefix='clafer release with spaces ') as temporary:
        directory = Path(temporary).resolve()
        primary = None
        manifests = []
        for line in checksums:
            expected, name = line.split('  ')
            require(re.fullmatch(r'clafer-tools-java-[A-Za-z0-9.\-]+\.(zip|tar\.gz)', name), 'Unexpected release name')
            archive = release / name
            require(digest(archive) == expected, 'Release archive checksum mismatch')
            bundle, manifest = extract(archive, directory / name)
            manifests.append(manifest)
            if (os.name == 'nt') == (archive.suffix == '.zip'):
                primary = (bundle, manifest)
        require(manifests[0] == manifests[1] and primary is not None, 'Archive contents differ')
        bundle, manifest = primary
        checks = directory / 'checks'; checks.mkdir()
        suite = Suite(ROOT, checks, installed=bundle)
        isolated_environment(suite)
        suite.detector_control(); suite.attempts.unlink()
        launchers(suite, manifest['version'])
        suite.native()
        bundled_tools(suite)
        language_server(suite)
        require(not suite.attempts.exists(), 'Release checks invoked a blocked Haskell executable')
        results = suite.results
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        args.report.write_text(json.dumps({'archives_checked': True, 'cases': results}, indent=2) + '\n', encoding='utf-8')
    print('Extracted release archives and bundled tools passed')


if __name__ == '__main__':
    main()
