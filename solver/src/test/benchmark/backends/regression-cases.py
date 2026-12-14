"""Pinned case-study controls for setup and bounded enumeration regressions.

Uses the real CLI, retaining source integer bounds and companion scope files.
"""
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

REVISION = "034a07892a29803a94289f1b51491fd467a340c0"
CASES = {
    "doorLocks": "PlainClafer/Automotive/BodyDomain/DoorLocks/doorLocks.cfr",
    "powerWindow": "PlainClafer/Automotive/BodyDomain/PowerWindow/powerWindow.cfr",
    "driverPowerWindow": "PlainClafer/Automotive/BodyDomain/PowerWindow/driverPowerWindow.cfr",
    "driver": "PlainClafer/PreviousWork/MurashkinThesis/final_paper_version_driver_opt.cfr",
    "aadl": "PlainClafer/PreviousWork/Other/AADLToClafer/AADL_Complete.cfr",
}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--source", type=Path, required=True)
    p.add_argument("--jar", type=Path, required=True)
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--models", default=",".join(CASES))
    p.add_argument("--backend", choices=("choco", "z3"), default="choco")
    p.add_argument("--limit", type=int, default=1)
    p.add_argument("--repeats", type=int, default=3)
    p.add_argument("--timeout", type=float, default=90, help="Whole-process deadline in seconds")
    p.add_argument("--seed", type=int, default=1701)
    p.add_argument("--java", default=str(Path(os.environ.get("JAVA_HOME", "/usr")) / "bin/java"))
    args = p.parse_args()
    names = args.models.split(",")
    if set(names) - CASES.keys() or len(set(names)) != len(names): p.error("Select unique known model names")
    if min(args.limit, args.repeats, args.timeout) <= 0: p.error("Limits, repetitions and timeout must be positive")
    revision = subprocess.check_output(["git", "-C", str(args.source), "rev-parse", "HEAD"], text=True).strip()
    if revision != REVISION: p.error("Use the pinned ClaferCaseStudies revision " + REVISION)
    root = args.output.resolve()
    if root.exists(): p.error("Use a fresh output directory")
    root.mkdir(parents=True)
    sources = {}
    for name in names:
        original = args.source / CASES[name]
        source = re.sub(r"(?<!:)[ \t]*:[ \t]*(integer|int|real|double|decimal|string)\b", r" -> \1",
                        original.read_text(encoding="utf-8-sig"))
        (root / (name + ".cfr")).write_text(source, encoding="utf-8")
        scope = Path(str(original) + "-scope")
        if scope.exists(): (root / (name + ".cfr-scope")).write_bytes(scope.read_bytes())
        sources[name] = dict(url=f"https://github.com/gsdlab/ClaferCaseStudies/blob/{REVISION}/{CASES[name]}",
                             source_sha256=hashlib.sha256(original.read_bytes()).hexdigest(),
                             scope_sha256=hashlib.sha256(scope.read_bytes()).hexdigest() if scope.exists() else None,
                             adaptation="legacy primitive references use arrows; source bounds and scope files retained")
    environment = dict(platform=platform.platform(), java=subprocess.run([args.java, "-version"], capture_output=True, text=True).stderr,
                       jar_sha256=hashlib.sha256(args.jar.read_bytes()).hexdigest(), sources=sources,
                       backend=args.backend, limit=args.limit, repeats=args.repeats, seed=args.seed,
                       timeout_seconds=args.timeout, heap="4g", stack="32m",
                       timing="sequential randomized fresh JVMs; whole process and CLI search progress; printing disabled")
    (root / "environment.json").write_text(json.dumps(environment, indent=2))
    trials = [(name, repeat) for name in names for repeat in range(args.repeats)]
    random.Random(args.seed).shuffle(trials)
    rows = []
    for name, repeat in trials:
        progress = root / f"{name}-{repeat}.instances.csv"
        log = root / f"{name}-{repeat}.log"
        command = [args.java, "-Xmx4g", "-Xss32m", "--enable-native-access=ALL-UNNAMED", "-jar", str(args.jar.resolve()),
                   "--backend", args.backend, "--file", str(root / (name + ".cfr")), "--moo", "-n", str(args.limit),
                   "--noprint", "--dataFile", str(progress)]
        start = time.monotonic(); timed_out = False
        with log.open("w") as output:
            proc = subprocess.Popen(command, stdout=output, stderr=subprocess.STDOUT, start_new_session=os.name == "posix")
            try:
                proc.wait(timeout=args.timeout)
            except subprocess.TimeoutExpired:
                timed_out = True
                stop_process_tree(proc)
            finally:
                if proc.poll() is None: stop_process_tree(proc)
        seconds = time.monotonic() - start
        match = re.search(r"Generated (?:all )?(\d+) (?:(?:Pareto-optimal|optimal) )?instance", log.read_text())
        count = int(match[1]) if match else None
        observations = [line.split(",") for line in progress.read_text().splitlines()] if progress.exists() else []
        observed = int(observations[-1][1]) if observations else count
        first = float(observations[0][0]) if observations else None
        last = float(observations[-1][0]) if observations else None
        status = "TIMEOUT" if timed_out else "ERROR" if proc.returncode or count is None or count == 0 else "COMPLETE"
        expected = min(args.limit, {"driver": 6, "aadl": 7}[name]) if name in {"driver", "aadl"} else None
        if status == "COMPLETE" and (count > args.limit or expected is not None and count != expected): status = "WRONG_COUNT"
        row = dict(model=name, backend=args.backend, repeat=repeat, limit=args.limit, status=status,
                   wall_seconds=round(seconds, 6), instances=count, observed_instances=observed,
                   search_first_seconds=first, search_last_seconds=last,
                   after_first_seconds=last-first if first is not None else None,
                   after_first_instances_per_second=(observed-1)/(last-first) if first is not None and observed and observed > 1 and last > first else None)
        rows.append(row)
        with (root / "raw.jsonl").open("a") as output: output.write(json.dumps(row) + "\n")
        print(json.dumps(row), flush=True)
    with (root / "summary.csv").open("w", newline="") as output:
        w = csv.DictWriter(output, fieldnames=["model", "backend", "limit", "statuses", "wall_median_seconds", "after_first_median_seconds"], lineterminator="\n")
        w.writeheader()
        for name in names:
            group = [r for r in rows if r["model"] == name]
            complete = all(r["status"] == "COMPLETE" for r in group)
            w.writerow(dict(model=name, backend=args.backend, limit=args.limit, statuses="/".join(sorted({r["status"] for r in group})),
                            wall_median_seconds=statistics.median(r["wall_seconds"] for r in group) if complete else "",
                            after_first_median_seconds=statistics.median(r["after_first_seconds"] for r in group) if complete and all(r["after_first_seconds"] is not None for r in group) else ""))
    if any(r["status"] != "COMPLETE" for r in rows): raise SystemExit("A trial was inconclusive or violated its expected count; retain it in the comparison")


if __name__ == "__main__": main()
