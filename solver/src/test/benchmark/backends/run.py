"""Sequential fresh-JVM trials, with hard process deadlines and explicit censored results."""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import platform
import random
import re
import signal
import statistics
import subprocess
import time

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[4]


def stop_process_tree(proc):
    if os.name == 'posix':
        try: os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError: pass
    else:
        subprocess.run(['taskkill', '/PID', str(proc.pid), '/T', '/F'], capture_output=True)
        if proc.poll() is None: proc.kill()
    proc.wait()


def main():
    p = argparse.ArgumentParser()
    p.add_argument('--input', type=Path, default=REPO / 'target/backend-benchmarks')
    p.add_argument('--output', type=Path)
    p.add_argument('--java', default=str(Path(os.environ.get('JAVA_HOME', '/usr')) / 'bin/java'))
    p.add_argument('--filter', default='.*')
    p.add_argument('--backends', default='z3,choco,alloy')
    p.add_argument('--repeats', type=int, default=3)
    p.add_argument('--stop-inconclusive-repeats', action='store_true',
                   help='Stop repeating a case/backend after a timeout, error, or unsupported result; keep every completed trial')
    p.add_argument('--timeout', type=float, default=30)
    p.add_argument('--seed', type=int, default=1701)
    p.add_argument('--jar', type=Path, help='Use a preserved build for before/after comparisons')
    p.add_argument('--heap', default='1g')
    p.add_argument('--stack', help='JVM thread stack, for example 8m; omitted keeps the JVM default')
    p.add_argument('--clafer', default='clafer', help='Compiler executable for the alloy-static backend')
    p.add_argument('--alloy-solver', default='minisat.prover')
    p.add_argument('--alloy-symmetry', type=int, default=20)
    p.add_argument('--alloy-skolem-depth', type=int, default=0)
    p.add_argument('--alloy-decompose', type=int, choices=(0, 1, 2), default=0)
    p.add_argument('--alloy-threads', type=int, default=2)
    p.add_argument('--alloy-infer-partial-instance', action=argparse.BooleanOptionalAction, default=True)
    p.add_argument('--alloy-exact-steps', action='store_true', help='Use one exact-length Alloy run for temporal trials')
    args = p.parse_args()
    if not re.fullmatch(r'[1-9][0-9]*[kKmMgG]?', args.heap): p.error('Invalid heap size')
    if args.stack and not re.fullmatch(r'[1-9][0-9]*[kKmMgG]?', args.stack): p.error('Invalid stack size')
    if args.repeats < 1 or args.timeout <= 0: p.error('Repeats and timeout must be positive')
    root = args.input.resolve(); output = (args.output or root / 'results').resolve(); output.mkdir(parents=True, exist_ok=True)
    if (output / 'raw.jsonl').exists(): p.error('Output already contains results; choose a fresh directory')
    if args.jar: jar = args.jar.resolve()
    else: jar, = (REPO / 'solver/target').glob('clafersg-*-jar-with-dependencies.jar')
    classpath = os.pathsep.join([str(REPO / 'solver/target/test-classes'), str(jar)])
    jobs = [j for j in json.loads((root / 'manifest.json').read_text()) if re.search(args.filter, j['id'])]
    for job in jobs:
        if 'alloy' in job['backends'] and job['length'] == 0 and job['mode'] == 'first':
            job['backends'].append('alloy-static')
    trials = [(j, b, r) for j in jobs for b in j['backends'] if b in args.backends.split(',') for r in range(args.repeats)]
    if not trials: p.error('No trials match the filter and backends')
    random.Random(args.seed).shuffle(trials)
    cpu = platform.processor()
    if Path('/proc/cpuinfo').exists():
        cpu = next((line.split(':', 1)[1].strip() for line in Path('/proc/cpuinfo').read_text().splitlines()
                    if line.startswith('model name')), cpu)
    metadata = dict(platform=platform.platform(), cpu=cpu, logical_cpus=os.cpu_count(),
                    java=subprocess.run([args.java, '-version'], capture_output=True, text=True).stderr,
                    jar_sha256=hashlib.sha256(jar.read_bytes()).hexdigest(), seed=args.seed, repeats=args.repeats, stop_inconclusive_repeats=args.stop_inconclusive_repeats,
                    driver_sha256=hashlib.sha256((REPO / 'solver/target/test-classes/org/clafer/frontend/BackendBenchmark.class').read_bytes()).hexdigest(),
                    timeout_seconds=args.timeout, heap=args.heap, stack=args.stack or 'JVM default', timing='fresh JVM per trial; sequential randomized order; no JIT warmup',
                    alloy=dict(solver=args.alloy_solver, symmetry=args.alloy_symmetry, skolem_depth=args.alloy_skolem_depth,
                               decompose=args.alloy_decompose, threads=args.alloy_threads,
                               infer_partial_instance=args.alloy_infer_partial_instance, exact_steps=args.alloy_exact_steps, no_overflow=True),
                    corpus_revision=subprocess.run(['git', '-C', str(REPO.parent / 'clafer'), 'rev-parse', 'HEAD'], capture_output=True, text=True).stdout.strip())
    if any(b == 'alloy-static' for _, b, _ in trials):
        metadata['static_compiler'] = subprocess.run([args.clafer, '--version'], capture_output=True, text=True, check=True).stdout.strip()
    (output / 'environment.json').write_text(json.dumps(metadata, indent=2))
    rows = []
    inconclusive = set()
    with (output / 'raw.jsonl').open('w') as raw:
        for index, (job, backend, repeat) in enumerate(trials):
            if args.stop_inconclusive_repeats and (job['id'], backend) in inconclusive:
                continue
            stem = f"{job['id']}-{backend}-{repeat}"; progress = output / (stem + '.json')
            command = [args.java, '-Xmx' + args.heap, '--enable-native-access=ALL-UNNAMED',
                       *(['-Xss' + args.stack] if args.stack else []),
                       '-Dbenchmark.clafer=' + args.clafer, '-Dbenchmark.alloy.solver=' + args.alloy_solver,
                       '-Dbenchmark.alloy.symmetry=' + str(args.alloy_symmetry),
                       '-Dbenchmark.alloy.skolemDepth=' + str(args.alloy_skolem_depth),
                       '-Dbenchmark.alloy.decompose=' + str(args.alloy_decompose),
                       '-Dbenchmark.alloy.threads=' + str(args.alloy_threads),
                       '-Dbenchmark.alloy.inferPartialInstance=' + str(args.alloy_infer_partial_instance).lower(),
                       '-Dbenchmark.alloy.exactSteps=' + str(args.alloy_exact_steps).lower(),
                       '-Dbenchmark.alloy.require=' + job.get('required_signature', ''), '-cp', classpath,
                       'org.clafer.frontend.BackendBenchmark', backend, str(root / job['model']),
                       str(job['length']), str(job['bits']), str(job['limit']), job['mode'], job['policy'], str(job['scale']), str(progress)]
            start = time.monotonic(); peak = 0; timed_out = False
            with (output / (stem + '.stdout')).open('w') as stdout, (output / (stem + '.stderr')).open('w') as stderr:
                proc = subprocess.Popen(command, stdout=stdout, stderr=stderr, start_new_session=os.name == 'posix')
                try:
                    while proc.poll() is None:
                        try:
                            status = Path(f'/proc/{proc.pid}/status').read_text()
                            m = re.search(r'^VmHWM:\s*(\d+)', status, re.M)
                            if m: peak = max(peak, int(m[1]))
                        except (FileNotFoundError, ProcessLookupError): pass
                        if time.monotonic() - start > args.timeout:
                            timed_out = True
                            stop_process_tree(proc); break
                        time.sleep(.025)
                finally:
                    # Interrupts and unexpected runner failures must stop compiler descendants too.
                    if proc.poll() is None: stop_process_tree(proc)
            wall = (time.monotonic() - start) * 1000
            try: result = json.loads(progress.read_text())
            except (FileNotFoundError, json.JSONDecodeError): result = dict(phase='startup')
            if timed_out: result['status'] = 'TIMEOUT'
            elif proc.returncode: result['status'] = 'PROCESS_ERROR'
            result.setdefault('status', 'ERROR')
            result.update(id=job['id'], family=job['family'], backend=backend, repeat=repeat, wall_ms=wall,
                          peak_observed_kib=peak or None, expected=job['expected'], model_sha256=job['sha256'])
            rows.append(result); raw.write(json.dumps(result) + '\n'); raw.flush()
            if result['status'] not in {'SAT', 'UNSAT'}:
                inconclusive.add((job['id'], backend))
            print(f"{index + 1}/{len(trials)} {job['id']} {backend}: {result['status']} {wall / 1000:.2f}s", flush=True)
    summary = []
    def median_phase(group, name):
        values = [r[name] for r in group if name in r]
        return round(statistics.median(values), 2) if len(values) == len(group) else None
    for job in jobs:
        for backend in job['backends']:
            group = [r for r in rows if r['id'] == job['id'] and r['backend'] == backend]
            if not group: continue
            statuses = sorted(set(r['status'] for r in group))
            memory = [r['peak_observed_kib'] for r in group if r.get('peak_observed_kib') is not None]
            summary.append(dict(id=job['id'], family=job['family'], backend=backend, statuses='/'.join(statuses),
                                wall_median_ms=round(statistics.median(r['wall_ms'] for r in group), 2),
                                wall_min_ms=round(min(r['wall_ms'] for r in group), 2), wall_max_ms=round(max(r['wall_ms'] for r in group), 2),
                                encoding_median_ms=median_phase(group, 'encoding_ms'),
                                search_median_ms=median_phase(group, 'search_ms'),
                                frontend_median_ms=median_phase(group, 'frontend_ms'),
                                cnf_variables=median_phase(group, 'cnf_variables'), cnf_clauses=median_phase(group, 'cnf_clauses'),
                                peak_observed_mib=round(max(memory) / 1024, 1) if memory else None))
    with (output / 'summary.csv').open('w', newline='') as file:
        writer = csv.DictWriter(file, fieldnames=list(summary[0]) if summary else [], lineterminator='\n'); writer.writeheader(); writer.writerows(summary)
    issues = []; unresolved = []
    for job in jobs:
        group = [r for r in rows if r['id'] == job['id']]
        if not group: continue
        statuses = {r['status'] for r in group} & {'SAT', 'UNSAT'}
        if not statuses: unresolved.append(job['id'])
        if len(statuses) > 1: issues.append(job['id'] + ': SAT/UNSAT disagreement')
        if job['expected'] and statuses - {job['expected']}: issues.append(job['id'] + ': known result violated')
        if 'expected_count' in job and any(r['status'] in {'SAT', 'UNSAT'}
                and (not r.get('exhausted') or r.get('solutions') != job['expected_count']) for r in group):
            issues.append(job['id'] + ': known exhaustive instance count violated')
        complete = [r for r in group if r.get('exhausted') and r.get('vectors')]
        if job['mode'] == 'pareto' and len({json.dumps(sorted(r['vectors'])) for r in complete}) > 1:
            issues.append(job['id'] + ': complete Pareto fronts disagree')
        if job['id'].startswith('front-'):
            n = int(job['id'].split('-')[1])
            expected = sorted([[str(x), str(n - x)] for x in range(n + 1)])
            if any(sorted(r['vectors']) != expected for r in complete):
                issues.append(job['id'] + ': known Pareto front violated')
        if job['id'].startswith('temporal-objective-'):
            expected = [['0' if job['policy'] == 'initial' else '5']]
            if any(r['vectors'] != expected for r in complete):
                issues.append(job['id'] + ': known temporal optimum violated')
    (output / 'validation.json').write_text(json.dumps(dict(issues=issues, unresolved_jobs=unresolved), indent=2))
    print('Agreement checks: ' + ('; '.join(issues) if issues else 'no disagreements among conclusive results'))
    if unresolved: print('No conclusive result: ' + ', '.join(unresolved))
    if issues: raise SystemExit(1)


if __name__ == '__main__': main()
