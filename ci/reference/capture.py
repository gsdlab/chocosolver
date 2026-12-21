"""Capture a reference from the pinned Haskell sources; never invoke the Java compiler."""
import argparse
import hashlib
import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import tarfile
import tempfile

REVISION = '160d8512936e6fa20afc4f85b53a4f17b891f344'
RUNS = {
    'rich': ['-m', 'clafer', '--meta-data'],
    'core': ['-m', 'clafer', '--core', '--meta-data'],
    'provenance': ['-m', 'clafer', '--core', '--record-provenance'],
    'alloy': ['-m', 'alloy', '-m', 'alloyltl'],
    'nl': ['--nl', '-m', 'clafer', '-so'],
}
OUTPUTS = ('.des.cfr', '.core.cfr', '.cfr-map', '.des.cfr-scope', '.core.cfr-scope', '.als')


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def properties(values):
    def escape(value):
        return str(value).replace('\\', '\\\\').replace('\n', '\\n').replace('\r', '\\r').replace('\t', '\\t').replace('\f', '\\f').replace('=', '\\=').replace(':', '\\:').replace(' ', '\\ ')
    return ''.join(escape(k) + '=' + escape(v) + '\n' for k, v in values.items())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--source', type=Path, required=True)
    parser.add_argument('--compiler', type=Path, required=True)
    parser.add_argument('--parser-oracle', type=Path, required=True,
                        help='Executable built from the pinned test/print-parse-trees.hs')
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    source, compiler, oracle, output = (p.resolve() for p in (args.source, args.compiler, args.parser_oracle, args.output))
    def git(*command):
        return subprocess.check_output(['git', '-C', str(source), *command])
    if git('rev-parse', 'HEAD').decode().strip() != REVISION or git('status', '--porcelain', '--untracked-files=no'):
        raise RuntimeError('Capture requires an unchanged checkout of the pinned compiler')
    if output.exists():
        raise RuntimeError('Capture into a new directory; review changes before replacing the reference')
    version = subprocess.check_output([str(compiler), '--numeric-version'], text=True).strip()
    if not version.startswith('0.6.1.'):
        raise RuntimeError('Expected the pinned 0.6.1 compiler')
    output.mkdir(parents=True)
    # Copy committed inputs, including their original license; ignored local outputs never enter the corpus.
    archive = git('archive', REVISION, 'LICENSE', 'test/positive', 'test/negative', 'test/regression')
    with tarfile.open(fileobj=io.BytesIO(archive)) as files:
        for entry in files:
            if entry.isfile():
                path = output / entry.name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(files.extractfile(entry).read())
    positive = output / 'test/positive'
    models = sorted(p for p in positive.glob('*.cfr') if not p.name.endswith(('.des.cfr', '.core.cfr')))
    for group in ('positive', 'negative', 'regression'):
        inputs = sorted(p for p in (output / 'test' / group).iterdir()
                        if (p.name.endswith(('.des.cfr.reg', '.core.cfr.reg')) if group == 'regression'
                            else p.suffix == '.cfr' and not p.name.endswith(('.des.cfr', '.core.cfr'))))
        directory = output / 'test/parse-trees' / group
        directory.mkdir(parents=True)
        subprocess.run([str(oracle), str(directory), *(str(p) for p in inputs)], check=True, timeout=180)
    inputs = [p for p in positive.iterdir() if p.suffix == '.cfr' or p.name.endswith('.cfr-scope')]
    for mode, flags in RUNS.items():
        directory = output / 'test/cli' / mode
        directory.mkdir(parents=True)
        for model in models:
            with tempfile.TemporaryDirectory(prefix='clafer-reference-') as temporary:
                work = Path(temporary)
                for item in inputs:
                    shutil.copyfile(item, work / item.name)
                run = subprocess.run([str(compiler), *flags, model.name], cwd=work,
                                     stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=60)
                def text(data):
                    return (data.decode('utf-8').replace('\r\n', '\n')
                            .replace(str(work) + os.sep, '')
                            .replace(work.as_posix() + '/', ''))
                values = {'exit': run.returncode, 'stdout': text(run.stdout)}
                for suffix in OUTPUTS:
                    artifact = work / (model.stem + suffix)
                    if artifact.exists():
                        values['artifact' + suffix] = text(artifact.read_bytes())
                (directory / (model.name + '.properties')).write_text(properties(values), encoding='utf-8', newline='\n')
        print('Captured ' + mode, flush=True)
    manifest = {
        'version': 1,
        'source': {'repository': 'https://github.com/gsdlab/clafer', 'revision': REVISION},
        'compiler_version': version,
        'compiler_sha256': digest(compiler),
        'parser_source': 'test/print-parse-trees.hs',
        'parser_source_sha256': digest(source / 'test/print-parse-trees.hs'),
        'runs': RUNS,
        'normalization': ['CRLF to LF in captured CLI outputs', 'remove temporary working-directory prefix'],
        'files': {p.relative_to(output).as_posix(): digest(p) for p in sorted(output.rglob('*')) if p.is_file()},
    }
    (output / 'manifest.json').write_text(json.dumps(manifest, indent=2) + '\n', encoding='utf-8')


if __name__ == '__main__':
    main()
