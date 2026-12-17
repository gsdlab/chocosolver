"""Exercise the actual benchmark runner with Haskell blocked and native inputs."""
import csv
import os
from pathlib import Path
import subprocess
import tempfile


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def main():
    root = Path(__file__).resolve().parents[1]
    script = root / 'solver/src/test/benchmark/run.sh'
    with tempfile.TemporaryDirectory(prefix='native-benchmark-') as temporary:
        work = Path(temporary)
        sources = work / 'models with spaces'
        sources.mkdir()
        fixtures = {
            'optional.cfr': 'A ?\n',
            'twelve.cfr': 'x -> integer\n[ x >= 0 && x <= 11 ]\n',
            'unsat.cfr': 'A\n[ no A ]\n',
            'imported.cfr': '//# OPTIONS --import=lib/objectives.cfr\nA\n',
            'lib/objectives.cfr': 'value -> integer\n[ value >= 0 && value <= 2 ]\n<< maximize value >>\n',
            'invalid, model.cfr': 'A : Missing\n',
            'temporal.cfr': 'A ?\n[ F A ]\n',
            'optional.js': 'throw "Must not load adjacent JavaScript";\n',
        }
        for name, source in fixtures.items():
            path = sources / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(source, encoding='utf-8')
        marker = work / 'haskell-called'
        trap = work / 'clafer'
        trap.write_text('#!/bin/sh\nprintf called > "$BENCHMARK_HASKELL_MARKER"\nexit 86\n', encoding='utf-8')
        trap.chmod(0o755)
        env = dict(os.environ, BENCHMARK_HASKELL_MARKER=str(marker))
        env['PATH'] = str(work) + os.pathsep + env['PATH']
        env['JAVA_TOOL_OPTIONS'] = f'-Dclafer.executable="{trap}"'
        env.pop('JDK_JAVA_OPTIONS', None)
        env.pop('_JAVA_OPTIONS', None)
        # Relative input path, invoked outside both repository and solver directory.
        subprocess.run(['bash', str(script), sources.name, 'minDomLB'], cwd=work,
                       env=env, check=True, timeout=600)
        require(not marker.exists(), 'Benchmark attempted to invoke the Haskell compiler')
        require({str(p.relative_to(sources)): p.read_text(encoding='utf-8')
                 for p in sources.rglob('*') if p.is_file()} == fixtures,
                'Benchmark modified its source corpus or generated JavaScript')
        results = root / 'solver/target/benchmark/results'
        for workload in ('A', 'B', 'C'):
            with (results / f'{workload}.minDomLB.csv').open(encoding='utf-8', newline='') as stream:
                rows = list(csv.reader(stream))
            require(all(len(row) == 8 for row in rows), 'Malformed CSV output')
            data = {row[0]: row for row in rows}
            expected = {'imported'} if workload == 'C' else {
                'optional', 'twelve', 'unsat', 'imported', 'invalid, model', 'temporal'}
            require(len(rows) == len(expected) and set(data) == expected,
                    f'Workload {workload} dropped or misclassified models')
            require(data['imported'][2:4] == ['done', '1'] and data['imported'][7] == '[2]',
                    'Imported objective was not optimized')
            if workload != 'C':
                require(data['optional'][2:4] == ['done', '2'], 'Wrong native instance count')
                require(data['twelve'][2:4] == ['done', '10' if workload == 'A' else '12'],
                        f'Wrong workload {workload} completion status or count for twelve')
                require(data['unsat'][2:4] == ['done', '0'], 'Unsatisfiability was reported as failure')
                for name in ('invalid, model', 'temporal'):
                    require(data[name][2] == 'error', 'Rejected model was silently skipped or accepted')
        summary = subprocess.run(
            ['python3', str(root / 'solver/src/test/benchmark/analyze.py'), str(results)],
            capture_output=True, text=True, check=True, timeout=30)
        require('=== Workload A: 6 models, 4 finished by every strategy' in summary.stdout,
                'analyze.py did not count completed Workload A models:\n' + summary.stdout)
        log = root / 'solver/target/benchmark/logs/A.minDomLB.invalid, model.log'
        require('Missing' in log.read_text(encoding='utf-8'), 'Source diagnostic was lost')
    print('Java-only benchmark integration passed')


if __name__ == '__main__':
    main()
