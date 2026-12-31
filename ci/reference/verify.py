"""Require the complete, unchanged frozen reference before conformance tests run."""
import hashlib
import json
from pathlib import Path
import sys

REVISION = '160d8512936e6fa20afc4f85b53a4f17b891f344'
RUNS = {
    'rich': ['-m', 'clafer', '--meta-data'],
    'core': ['-m', 'clafer', '--core', '--meta-data'],
    'provenance': ['-m', 'clafer', '--core', '--record-provenance'],
    'alloy': ['-m', 'alloy', '-m', 'alloyltl'],
    'nl': ['--nl', '-m', 'clafer', '-so'],
}


def verify(root):
    manifest = json.loads((root / 'manifest.json').read_text(encoding='utf-8'))
    if manifest['version'] != 1 or manifest['source'] != {
            'repository': 'https://github.com/gsdlab/clafer', 'revision': REVISION}:
        raise RuntimeError('Unexpected reference source')
    actual = {p.relative_to(root).as_posix() for p in root.rglob('*') if p.is_file() or p.is_symlink()} - {'manifest.json'}
    if actual != set(manifest['files']):
        raise RuntimeError('Frozen reference file inventory changed')
    if 'LICENSE' not in manifest['files'] or not (root / 'LICENSE').is_file():
        raise RuntimeError('Missing reference license')
    for name, expected in manifest['files'].items():
        path = root / name
        if path.is_symlink() or hashlib.sha256(path.read_bytes()).hexdigest() != expected:
            raise RuntimeError('Frozen reference changed: ' + name)
    positive = sorted(p for p in (root / 'test/positive').glob('*.cfr')
                      if not p.name.endswith(('.des.cfr', '.core.cfr')))
    if not positive:
        raise RuntimeError('Missing reference models')
    for group in ('positive', 'negative', 'regression'):
        inputs = [p for p in (root / 'test' / group).iterdir()
                  if (p.name.endswith(('.des.cfr.reg', '.core.cfr.reg')) if group == 'regression'
                      else p.suffix == '.cfr' and not p.name.endswith(('.des.cfr', '.core.cfr')))]
        expected = {p.name + '.tree' for p in inputs}
        actual = {p.name for p in (root / 'test/parse-trees' / group).iterdir()}
        if not expected or actual != expected:
            raise RuntimeError('Incomplete parser reference: ' + group)
    if set(manifest['runs']) != set(RUNS):
        raise RuntimeError('Incomplete CLI capture modes')
    if manifest['runs'] != RUNS:
        raise RuntimeError('Unexpected CLI capture flags')
    for mode in manifest['runs']:
        if {p.name for p in (root / 'test/cli' / mode).iterdir()} != {p.name + '.properties' for p in positive}:
            raise RuntimeError('Incomplete CLI reference: ' + mode)
    print('Frozen reference integrity and coverage verified')


if __name__ == '__main__':
    verify(Path(sys.argv[1]))
