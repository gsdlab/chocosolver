"""Compare bounded Z3 enumeration across preserved builds in sequential fresh JVMs."""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import platform
import random
import re
import statistics
import subprocess
import time
from run import stop_process_tree


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--model', type=Path, required=True)
    parser.add_argument('--build', action='append', required=True, metavar='LABEL=JAR')
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--repeats', type=int, default=11)
    parser.add_argument('--limit', type=int, default=200)
    parser.add_argument('--timeout', type=float, default=60, help='Whole-process deadline in seconds')
    parser.add_argument('--seed', type=int, default=1701)
    parser.add_argument('--java', default=str(Path(os.environ.get('JAVA_HOME', '/usr')) / 'bin/java'))
    args = parser.parse_args()
    if min(args.repeats, args.limit, args.timeout) <= 0:
        parser.error('Repeats, instance limit and deadline must be positive')
    builds = {}
    for build in args.build:
        label, separator, jar = build.partition('=')
        if not separator or not re.fullmatch(r'[A-Za-z0-9_-]+', label) or label in builds:
            parser.error('Use unique LABEL=JAR builds with simple alphanumeric labels')
        builds[label] = Path(jar).resolve()
    if args.output.exists():
        parser.error('Use a fresh output directory')
    args.output.mkdir(parents=True)
    model = args.model.resolve()
    scope = Path(str(model) + '-scope')
    inputs = {str(path): hashlib.sha256(path.read_bytes()).hexdigest()
              for path in (model, scope) if path.exists()}
    environment = dict(platform=platform.platform(),
                       java=subprocess.run([args.java, '-version'], capture_output=True, text=True, check=True).stderr,
                       builds={name: hashlib.sha256(jar.read_bytes()).hexdigest() for name, jar in builds.items()},
                       inputs=inputs, limit=args.limit, repeats=args.repeats, seed=args.seed,
                       heap='4g', stack='32m', timeout_seconds=args.timeout,
                       timing='Sequential fresh JVMs; randomized build order within each round; no printing or JIT warmup')
    (args.output / 'environment.json').write_text(json.dumps(environment, indent=2))
    rows = []
    for repeat in range(args.repeats):
        order = list(builds)
        random.Random(args.seed + repeat).shuffle(order)
        for build in order:
            stem = args.output / f'{build}-{repeat}'
            progress = Path(str(stem) + '.instances.csv')
            command = [args.java, '-Xmx4g', '-Xss32m', '--enable-native-access=ALL-UNNAMED',
                       '-jar', str(builds[build]), '--backend', 'z3', '--file', str(model),
                       '-n', str(args.limit), '--noprint', '--dataFile', str(progress)]
            start = time.monotonic()
            proc = subprocess.Popen(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                    text=True, start_new_session=os.name == 'posix')
            timed_out = False
            try:
                output, _ = proc.communicate(timeout=args.timeout)
            except subprocess.TimeoutExpired:
                timed_out = True
                stop_process_tree(proc)
                output, _ = proc.communicate()
            finally:
                if proc.poll() is None:
                    stop_process_tree(proc)
            wall = time.monotonic() - start
            Path(str(stem) + '.log').write_text(output)
            match = re.search(r'Generated (\d+) instance', output)
            count = int(match[1]) if match else None
            observations = list(csv.reader(progress.read_text().splitlines())) if progress.exists() else []
            first = float(observations[0][0]) if observations else None
            last = float(observations[-1][0]) if observations else None
            status = 'TIMEOUT' if timed_out else 'SAT' if proc.returncode == 0 and count == args.limit else 'INCOMPLETE'
            row = dict(build=build, repeat=repeat, status=status, wall_seconds=round(wall, 6),
                       search_first_seconds=first, search_last_seconds=last, solutions=count)
            rows.append(row)
            with (args.output / 'raw.jsonl').open('a') as raw:
                raw.write(json.dumps(row) + '\n')
            print(json.dumps(row), flush=True)
    with (args.output / 'results.csv').open('w', newline='') as output:
        writer = csv.DictWriter(output, fieldnames=rows[0].keys(), lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)
    for build in builds:
        group = [row for row in rows if row['build'] == build]
        if all(row['status'] == 'SAT' for row in group):
            times = [row['wall_seconds'] for row in group]
            print(build, 'median/min/max:', statistics.median(times), min(times), max(times))
    for path, expected in inputs.items():
        if hashlib.sha256(Path(path).read_bytes()).hexdigest() != expected:
            raise SystemExit('Benchmark input changed during the comparison')
    if any(row['status'] != 'SAT' for row in rows):
        raise SystemExit('An inconclusive or incomplete trial is retained in the results')


if __name__ == '__main__':
    main()
