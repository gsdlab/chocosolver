"""Reproduce the complete optimal-instance counts reported in Z3 issues #59 and #66.

Reads a local ClaferCaseStudies checkout; published model sources are not vendored.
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

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[4]
REVISION = "034a07892a29803a94289f1b51491fd467a340c0"
CASES = {
    "driver": ("PlainClafer/PreviousWork/MurashkinThesis/final_paper_version_driver_opt.cfr", 6),
    "presentation": ("PlainClafer/PreviousWork/MurashkinThesis/final_presentation_version.cfr", 3),
    "tsap": ("PlainClafer/PreviousWork/Other/CaseStudy2.DataCenterResourceAllocation/optimization_tsap.cfr", 1),
    "ssap": ("PlainClafer/PreviousWork/Other/CaseStudy2.DataCenterResourceAllocation/optimization_ssap.cfr", 2),
    "isap": ("PlainClafer/PreviousWork/Other/CaseStudy2.DataCenterResourceAllocation/optimization_isap.cfr", 192),
    "wsap": ("PlainClafer/PreviousWork/Other/CaseStudy2.DataCenterResourceAllocation/optimization_wsap.cfr",
             {"z3": 86, "choco": 226}),
    "aadl": ("PlainClafer/PreviousWork/Other/AADLToClafer/AADL_Complete.cfr", 7),
    "two-window": ("PlainClafer/PreviousWork/MurashkinThesis/final_paper_version_two_window_opt.cfr", 5),
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source", type=Path, required=True, help="ClaferCaseStudies checkout")
    parser.add_argument("--jar", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--repeats", type=int, default=3)
    parser.add_argument("--timeout", type=float, default=120)
    parser.add_argument("--java", default=str(Path(os.environ.get("JAVA_HOME", "/usr")) / "bin/java"))
    parser.add_argument("--filter", default=".*", help="Regular expression selecting case names")
    parser.add_argument("--backends", default="z3,choco")
    parser.add_argument("--solver-timeout", type=int, default=0, help="Z3 timeout per check in milliseconds; zero keeps the default")
    parser.add_argument("--z3-max-slots", type=int, help="Override the Z3 candidate allocation limit")
    args = parser.parse_args()
    cases = {name: case for name, case in CASES.items() if re.search(args.filter, name)}
    backends = args.backends.split(",")
    if not cases or not backends or set(backends) - {"z3", "choco"}: parser.error("Select cases and z3/choco backends")
    if args.solver_timeout < 0 or args.z3_max_slots is not None and args.z3_max_slots < 1: parser.error("Invalid Z3 limit")
    if args.repeats < 1 or args.timeout <= 0: parser.error("Repeats and timeout must be positive")
    jar = args.jar or next((REPO / "solver/target").glob("clafersg-*-jar-with-dependencies.jar"))
    root = args.output.resolve()
    if root.exists(): parser.error("Use a fresh output directory")
    root.mkdir(parents=True)
    revision = subprocess.check_output(["git", "-C", str(args.source), "rev-parse", "HEAD"], text=True).strip()
    if revision != REVISION: parser.error("Use the documented ClaferCaseStudies revision " + REVISION)
    sources = {}
    for name, (relative, expected) in cases.items():
        original = args.source / relative
        source = original.read_text(encoding="utf-8-sig")
        # Only migrate legacy primitive-reference syntax. Keep object inheritance.
        source = re.sub(r"(?<!:)[ \t]*:[ \t]*(integer|int|real|double|decimal|string)\b", r" -> \1", source)
        (root / (name + ".cfr")).write_text(source, encoding="utf-8")
        scope = Path(str(original) + "-scope")
        if scope.exists(): (root / (name + ".cfr-scope")).write_bytes(scope.read_bytes())
        sources[name] = dict(url=f"https://github.com/gsdlab/ClaferCaseStudies/blob/{REVISION}/{relative}",
                             sha256=hashlib.sha256(original.read_bytes()).hexdigest(), expected=expected,
                             adaptation="legacy primitive references use arrows; scope files retained")
    environment = dict(platform=platform.platform(), java=subprocess.run([args.java, "-version"], capture_output=True, text=True).stderr,
                       jar_sha256=hashlib.sha256(jar.read_bytes()).hexdigest(), sources=sources,
                       repeats=args.repeats, timeout_seconds=args.timeout, solver_timeout_ms=args.solver_timeout,
                       z3_max_slots=args.z3_max_slots, heap="4g", stack="32m",
                       timing="sequential randomized fresh JVMs; startup, frontend, encoding and complete enumeration")
    (root / "environment.json").write_text(json.dumps(environment, indent=2))
    trials = [(name, backend, repeat) for name in cases for backend in backends for repeat in range(args.repeats)]
    random.Random(1701).shuffle(trials)
    rows = []
    for name, backend, repeat in trials:
        command = [args.java, "-Xmx4g", "-Xss32m", "--enable-native-access=ALL-UNNAMED", "-jar", str(jar.resolve()),
                   "--backend", backend, "--file", str(root / (name + ".cfr")), "--moo", "--noprint"]
        progress = root / f"{name}-{backend}-{repeat}.instances.csv"
        if backend == "z3":
            command.extend(["--z3-enumerate-all", "--dataFile", str(progress)])
            if args.solver_timeout: command.extend(["--timeout", str(args.solver_timeout)])
            if args.z3_max_slots: command.extend(["--z3-max-slots", str(args.z3_max_slots)])
        log = root / f"{name}-{backend}-{repeat}.log"
        start = time.monotonic()
        with log.open("w") as output:
            try:
                status = subprocess.run(command, stdout=output, stderr=subprocess.STDOUT, timeout=args.timeout).returncode
            except subprocess.TimeoutExpired: status = "TIMEOUT"
        seconds = time.monotonic() - start
        match = re.search(r"Generated (?:all )?(\d+) (?:Pareto-optimal|optimal) instance", log.read_text())
        count = int(match[1]) if match else None
        observations = [line.split(",") for line in progress.read_text().splitlines()] if progress.exists() else []
        observed = int(observations[-1][1]) if observations else 0 if progress.exists() else count
        counts = CASES[name][1]
        expected = counts[backend] if isinstance(counts, dict) else counts
        valid = status == 0 and count == expected
        row = dict(model=name, backend=backend, repeat=repeat, seconds=round(seconds, 3),
                   count=count, observed_count=observed, expected=expected, valid=valid, status=status,
                   search_first_seconds=float(observations[0][0]) if observations else None,
                   search_last_seconds=float(observations[-1][0]) if observations else None)
        rows.append(row)
        with (root / "raw.jsonl").open("a") as output: output.write(json.dumps(row) + "\n")
        print(json.dumps(row), flush=True)
    with (root / "summary.csv").open("w", newline="") as output:
        writer = csv.DictWriter(output, fieldnames=["model", "backend", "trials", "valid", "count", "median_seconds"])
        writer.writeheader()
        for name in cases:
            for backend in backends:
                group = [r for r in rows if r["model"] == name and r["backend"] == backend]
                valid = all(r["valid"] for r in group)
                writer.writerow(dict(model=name, backend=backend, trials=len(group), valid=valid,
                                     count=group[0]["expected"] if valid else "", median_seconds=round(statistics.median(r["seconds"] for r in group), 3)))
    if not all(row["valid"] for row in rows): raise SystemExit("An optimal-instance count was not reproduced; inspect the retained results")


if __name__ == "__main__": main()
