"""Reproduce the complete optimal-instance counts reported in Z3 issue #59.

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
    args = parser.parse_args()
    if args.repeats < 1 or args.timeout <= 0: parser.error("Repeats and timeout must be positive")
    jar = args.jar or next((REPO / "solver/target").glob("clafersg-*-jar-with-dependencies.jar"))
    root = args.output.resolve()
    if root.exists(): parser.error("Use a fresh output directory")
    root.mkdir(parents=True)
    revision = subprocess.check_output(["git", "-C", str(args.source), "rev-parse", "HEAD"], text=True).strip()
    if revision != REVISION: parser.error("Use the documented ClaferCaseStudies revision " + REVISION)
    sources = {}
    for name, (relative, expected) in CASES.items():
        original = args.source / relative
        source = original.read_text(encoding="utf-8-sig")
        # Only migrate legacy primitive-reference syntax. Keep object inheritance.
        source = re.sub(r"(?<!:)\s:\s*(integer|int|real|double|decimal|string)\b", r" -> \1", source)
        (root / (name + ".cfr")).write_text(source, encoding="utf-8")
        scope = Path(str(original) + "-scope")
        if scope.exists(): (root / (name + ".cfr-scope")).write_bytes(scope.read_bytes())
        sources[name] = dict(url=f"https://github.com/gsdlab/ClaferCaseStudies/blob/{REVISION}/{relative}",
                             sha256=hashlib.sha256(original.read_bytes()).hexdigest(), expected=expected,
                             adaptation="legacy primitive references use arrows; scope files retained")
    environment = dict(platform=platform.platform(), java=subprocess.run([args.java, "-version"], capture_output=True, text=True).stderr,
                       jar_sha256=hashlib.sha256(jar.read_bytes()).hexdigest(), sources=sources,
                       repeats=args.repeats, timeout_seconds=args.timeout, heap="4g", stack="32m",
                       timing="sequential randomized fresh JVMs; startup, frontend, encoding and complete enumeration")
    (root / "environment.json").write_text(json.dumps(environment, indent=2))
    trials = [(name, backend, repeat) for name in CASES for backend in ("z3", "choco") for repeat in range(args.repeats)]
    random.Random(1701).shuffle(trials)
    rows = []
    for name, backend, repeat in trials:
        command = [args.java, "-Xmx4g", "-Xss32m", "--enable-native-access=ALL-UNNAMED", "-jar", str(jar.resolve()),
                   "--backend", backend, "--file", str(root / (name + ".cfr")), "--moo", "--noprint"]
        if backend == "z3": command.append("--z3-enumerate-all")
        log = root / f"{name}-{backend}-{repeat}.log"
        start = time.monotonic()
        with log.open("w") as output:
            try:
                status = subprocess.run(command, stdout=output, stderr=subprocess.STDOUT, timeout=args.timeout).returncode
            except subprocess.TimeoutExpired: status = "TIMEOUT"
        seconds = time.monotonic() - start
        match = re.search(r"Generated (?:all )?(\d+) (?:Pareto-optimal|optimal) instance", log.read_text())
        count = int(match[1]) if match else None
        valid = status == 0 and count == CASES[name][1]
        row = dict(model=name, backend=backend, repeat=repeat, seconds=round(seconds, 3),
                   count=count, expected=CASES[name][1], valid=valid, status=status)
        rows.append(row)
        with (root / "raw.jsonl").open("a") as output: output.write(json.dumps(row) + "\n")
        print(json.dumps(row), flush=True)
    with (root / "summary.csv").open("w", newline="") as output:
        writer = csv.DictWriter(output, fieldnames=["model", "backend", "trials", "valid", "count", "median_seconds"])
        writer.writeheader()
        for name in CASES:
            for backend in ("z3", "choco"):
                group = [r for r in rows if r["model"] == name and r["backend"] == backend]
                valid = all(r["valid"] for r in group)
                writer.writerow(dict(model=name, backend=backend, trials=len(group), valid=valid,
                                     count=CASES[name][1] if valid else "", median_seconds=round(statistics.median(r["seconds"] for r in group), 3)))
    if not all(row["valid"] for row in rows): raise SystemExit("An optimal-instance count was not reproduced; inspect the retained results")


if __name__ == "__main__": main()
