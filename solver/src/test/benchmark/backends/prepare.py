"""Prepare pinned published examples and deterministic solver boundary workloads."""
import argparse
import hashlib
import json
import math
from pathlib import Path
import random
import re
import urllib.request
import zipfile

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[4]


def main():
    p = argparse.ArgumentParser()
    p.add_argument('--output', type=Path, default=REPO / 'target/backend-benchmarks')
    p.add_argument('--clafer', type=Path, default=REPO.parent / 'clafer')
    p.add_argument('--archive', type=Path)
    p.add_argument('--fetch', action='store_true', help='Download the pinned public sources')
    args = p.parse_args()
    root = args.output.resolve()
    (root / 'models').mkdir(parents=True, exist_ok=True)
    (root / 'sources').mkdir(exist_ok=True)
    jobs = []
    provenance = []

    def add(name, source, backends=('z3', 'choco'), *, bits=8, length=0, mode='first',
            expected='SAT', policy='reject', scale=0, family='', origin='generated',
            suffix='.cfr', required_signature=''):
        path = root / 'models' / (name + suffix)
        path.write_text(source, encoding='utf-8')
        jobs.append(dict(id=name, model=str(path.relative_to(root)), backends=list(backends), bits=bits,
                         length=length, mode=mode, limit=100000 if mode == 'pareto' else 10 if mode == 'enumerate' else 1,
                         expected=expected, policy=policy, scale=scale, family=family or name, origin=origin,
                         sha256=hashlib.sha256(path.read_bytes()).hexdigest()))
        if required_signature:
            jobs[-1]['required_signature'] = required_signature

    def migrate(text):
        # Old Clafer primitive references used ':'. Never rewrite object inheritance.
        return re.sub(r':\s*(integer|string|real|double)\b', r'-> \1', text)

    for item in json.loads((HERE / 'sources.json').read_text()):
        path = root / 'sources' / (item['id'] + '.cfr')
        license_path = root / 'sources' / (item['repository'].split('/')[-1] + '-LICENSE')
        if args.fetch:
            with urllib.request.urlopen(item['url'], timeout=30) as response:
                path.write_bytes(response.read())
            if not license_path.exists():
                url = f"https://raw.githubusercontent.com/{item['repository']}/{item['revision']}/LICENSE"
                with urllib.request.urlopen(url, timeout=30) as response:
                    license_path.write_bytes(response.read())
        if not license_path.is_file(): raise ValueError(f'Missing upstream license: {license_path.name}')
        source = path.read_text(encoding='utf-8')
        adapted = migrate(source) if item['primitive_colon'] else source
        provenance.append(dict(**item, sha256=hashlib.sha256(path.read_bytes()).hexdigest(),
                               adaptation='primitive reference colon to arrow' if adapted != source else 'none'))
        name = item['id']
        peers = ('z3', 'choco') if name == 'bike' else ('z3', 'choco', 'alloy')
        bits = 10 if name == 'bike' else 9 if name == 'pt' else 4 if name in ('acc', 'bumblebee') else 8
        add('published-' + name, adapted, peers, bits=bits, family='published', origin=item['url'])
        if name == 'acc':
            add('enumerate-acc', adapted, mode='enumerate', bits=bits, family='enumeration', origin=item['url'])
        if '<<' in adapted:
            add('pareto-' + name, adapted, mode='pareto', bits=bits, scale=2 if name == 'bike' else 0,
                family='published-pareto', origin=item['url'])
        if name == 'phone5':
            goals = re.findall(r'<<.*?>>', adapted, re.S)
            body = re.sub(r'<<.*?>>', '', adapted, flags=re.S)
            for dimensions in (1, 2, 3, 4):
                add(f'objective-count-{dimensions}', body + '\n'.join(goals[:dimensions]) + '\n',
                    mode='pareto', bits=bits, family='objective-count',
                    origin=item['url'] + f' (scenario: first {dimensions} objectives only)')
    for name, length, expected in [('tmp_TrafficLight1_cycle', 3, 'UNSAT'), ('tmp_TrafficLight1_cycle', 8, 'SAT'),
                                   ('tmp_TrafficLightH_resume', 8, 'SAT'), ('tmp_TLSHandshakeProtocol_distributed', 3, None)]:
        original = args.clafer / 'test/positive' / (name + '.cfr')
        # ModelFiles resolves imports relative to this wrapper, so retain an absolute local import.
        add(f'corpus-{name}-{length}', f'//# OPTIONS --import="{original.resolve().as_posix()}"\n', ('z3', 'alloy'),
            length=length, bits=4, expected=expected, family='published-temporal',
            origin='https://github.com/gsdlab/clafer/blob/6ca00eae77186514f344f2317b45441d37b5b069/test/positive/' + name + '.cfr')
    if args.archive:
        selected = ['variability/splot/realistic/cfr/car_fm.cfr', 'variability/splot/realistic/cfr/REAL-FM-4.cfr',
                    'fbmt/eShopTaxRulesDead.cfr', 'meta/ocl/b1.cfr', 'variability/linux-2.6.32/linux.cfr']
        with zipfile.ZipFile(args.archive) as archive:
            for relative in selected:
                matches = [n for n in archive.namelist() if n.endswith(relative)]
                if len(matches) != 1: raise ValueError(f'Ambiguous archive entry: {relative}')
                raw = archive.read(matches[0]); source = raw.decode('utf-8-sig')
                adapted = migrate(source)
                if relative == 'meta/ocl/b1.cfr':
                    adapted = re.sub(r'\.ref\b', '.dref', adapted)
                provenance.append(dict(archive_entry=matches[0], sha256=hashlib.sha256(raw).hexdigest(),
                                       adaptation=('primitive reference colon to arrow; b1 legacy .ref to .dref'
                                                   if relative == 'meta/ocl/b1.cfr' else 'primitive reference colon to arrow')
                                       if adapted != source else 'none'))
                add('dissertation-' + Path(relative).stem, adapted, ('z3', 'choco', 'alloy'),
                    expected=None, bits=4 if relative.endswith('/linux.cfr') else 8,
                    family='dissertation', origin='user dissertation archive: ' + relative)
            relative = 'variability/linux-2.6.32/linux.als'
            matches = [n for n in archive.namelist() if n.endswith(relative)]
            if len(matches) != 1: raise ValueError(f'Ambiguous archive entry: {relative}')
            raw = archive.read(matches[0])
            provenance.append(dict(archive_entry=matches[0], sha256=hashlib.sha256(raw).hexdigest(),
                                   adaptation='unchanged input; nonempty-root fact added by benchmark driver'))
            add('linux-archived-nonempty', raw.decode('utf-8-sig'), ('alloy-file',), bits=4,
                family='linux-version', origin='user dissertation archive: ' + relative,
                suffix='.als', required_signature='Linux_Kernel_Configuration')

    for n in (16, 64, 256):
        rng = random.Random(1701 + n)
        truth = [rng.choice((True, False)) for _ in range(n)]
        lines = [f'f{i} ?' for i in range(n)]
        for _ in range(4 * n):
            indices = rng.sample(range(n), 3); signs = [rng.choice((True, False)) for _ in indices]
            if not any(truth[i] == sign for i, sign in zip(indices, signs)): signs[0] = truth[indices[0]]
            lines.append('[ ' + ' || '.join(('some ' if sign else 'no ') + f'f{i}' for i, sign in zip(indices, signs)) + ' ]')
        add(f'boolean-{n}', '\n'.join(lines), ('z3', 'choco', 'alloy'), bits=4, family='boolean')
    for n in (8, 24, 64):
        # n distinct values chosen from exactly n available integers: propagation stress.
        source = f'x -> integer {n}\n[ all v : x | v >= 1 && v <= {n} ]\n'
        add(f'permutation-{n}', source, ('z3', 'choco', 'alloy'), bits=8, family='permutation')
        if n == 8:
            add('enumerate-permutation-8', source, mode='enumerate', bits=8, family='enumeration')
    for n in (4, 8, 12):
        values = ', '.join(f'"value-{i:02d}"' for i in range(n))
        source = f'A {n}\n  s -> string\n[ A.s = {values} ]\n'
        add(f'enumerate-strings-{n}', source, mode='enumerate', family='string-enumeration')
        jobs[-1]['expected_count'] = 1
    original = args.clafer / 'test/positive/oclBench_b1.cfr'
    add('corpus-string-relations', f'//# OPTIONS --import="{original.resolve().as_posix()}"\n',
        family='string-relations', origin='https://github.com/gsdlab/clafer/blob/6ca00eae77186514f344f2317b45441d37b5b069/test/positive/oclBench_b1.cfr')
    for n in (4, 8, 12, 24, 48):
        for extra in (0, 1):
            source = f'Hole {n}\nPigeon -> Hole {n + extra}\n'
            add(f'pigeonhole-{n}-{extra}', source, ('z3', 'choco', 'alloy'),
                bits=max(4, math.ceil(math.log2(n + extra + 1)) + 1), family='pigeonhole',
                expected='UNSAT' if extra else 'SAT')
    for n in (8, 12, 16):
        lines = [f'q{i} -> integer\n[ q{i} >= 1 && q{i} <= {n} ]' for i in range(n)]
        for i in range(n):
            for j in range(i):
                lines.append(f'[ q{i} != q{j} && q{i} - q{j} != {i-j} && q{i} - q{j} != {j-i} ]')
        add(f'queens-{n}', '\n'.join(lines), ('z3', 'choco', 'alloy'),
            bits=math.ceil(math.log2(n + 1)) + 1, family='queens')
    for n in (8, 24, 64):
        rng = random.Random(2026 + n)
        # Each positive diagonal-dominant system has the planted solution xi=i+1.
        lines = [f'x{i} -> integer\n[ x{i} >= 1 && x{i} <= {n} ]' for i in range(n)]
        for i in range(n):
            others = rng.sample([j for j in range(n) if j != i], min(5, n - 1))
            lines.append('[ ' + ' + '.join([f'7 * x{i}'] + [f'x{j}' for j in others])
                         + f' = {7 * (i + 1) + sum(j + 1 for j in others)} ]')
        add(f'linear-{n}', '\n'.join(lines), ('z3', 'choco', 'alloy'), bits=math.ceil(math.log2(12 * n + 1)) + 1, family='linear')
        if n == 8:
            for bits in (8, 10, 12, 14):
                add(f'bitwidth-{bits}', '\n'.join(lines), ('z3', 'choco', 'alloy'), bits=bits, family='bitwidth')
    for n in (10, 50, 200):
        source = f'x -> integer\ny -> integer\n[ x >= 0 && x <= {n} && y = {n} - x ]\n<< minimize x >>\n<< minimize y >>\n'
        add(f'front-{n}', source, mode='pareto', bits=10, family='pareto-front')
    for n in (4, 8, 16, 32):
        source = 'xor State\n' + ''.join(f'  s{i}\n' for i in range(n))
        source += '[ initially State.s0 ]\n'
        source += ''.join(f'[ G (State.s{i} => X State.s{(i + 1) % n}) ]\n' for i in range(n))
        for length in (n - 1, n):
            add(f'cycle-{n}-bound-{length}', source, ('z3', 'alloy'), length=length, bits=4,
                expected='SAT' if length == n else 'UNSAT', family='temporal-cycle')
    for depth in (1, 3, 6, 12, 24):
        source = 'A ?\n[ G F (' + 'previous ' * depth + 'A) ]\n'
        add(f'past-{depth}', source, ('z3', 'alloy'), length=4, bits=4, family='temporal-past')
    for n in (8, 32, 128):
        source = f'x -> integer\ny -> integer\n[ x >= 1 && x <= {n} && y >= 1 && y <= {n} && x * y = {n * n - 1} ]\n'
        add(f'nonlinear-unsat-{n}', source, ('z3', 'choco', 'alloy'),
            bits=math.ceil(math.log2(n * n + 1)) + 1, expected='UNSAT', family='nonlinear')
    add('capability-real', 'x -> real\n[ x * x = 2 && x > 0 ]\n', ('z3', 'choco', 'alloy'), family='capability')
    add('capability-binary64', 'a -> double = -1.0e16\nb -> double = 1.0e16\nc -> double = 1.0e0\n[ sum (a ++ b ++ c) = 0.0e0 ]\n',
        ('z3', 'choco', 'alloy'), family='capability')
    for policy in ('initial', 'worst'):
        add('temporal-objective-' + policy, 'x -> integer\n[ G (x >= 0 && x <= 10) ]\n'
            '[ initially (let old = x.dref in X (x + old = 10)) ]\n<< minimize x >>\n',
            ('z3',), length=2, mode='pareto', policy=policy, family='capability')
    (root / 'manifest.json').write_text(json.dumps(jobs, indent=2) + '\n')
    (root / 'provenance.json').write_text(json.dumps(provenance, indent=2) + '\n')
    print(f'Prepared {len(jobs)} workloads')


if __name__ == '__main__': main()
