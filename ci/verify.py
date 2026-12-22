"""CI gates: require frozen fixtures, executed comparisons, and packaged native loading."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET


def corpus(root):
    for name in ("decimals.cfr", "reals.cfr", "string_equality.cfr", "let_binding.cfr",
                 "tmp_past01.cfr", "tmp_past02.cfr"):
        path = root / "test" / "positive" / name
        if not path.is_file() or not path.stat().st_size:
            raise RuntimeError(f"Required conformance model missing: {name}")
    if not list((root / "test" / "regression").glob("*.des.cfr.reg")):
        raise RuntimeError("Required explicit frontend regressions are missing")


def results(root):
    suites = {"solver": ("Z3StaticConformanceTest", "Z3TemporalConformanceTest"),
              "frontend": ("FrozenCommandConformanceTest", "ClaferParserConformanceTest", "ScopeConformanceTest",
                           "ExperimentalLayoutConformanceTest")}
    for module, suite in ((module, suite) for module, names in suites.items() for suite in names):
        path = root / module / "target" / "surefire-reports" / f"TEST-org.clafer.frontend.{suite}.xml"
        report = ET.parse(path).getroot()
        executed = [case for case in report.findall("testcase") if case.find("skipped") is None]
        if module == "frontend" and len(executed) != len(report.findall("testcase")):
            raise RuntimeError(f"{suite} skipped frozen reference comparisons")
        if not executed:
            raise RuntimeError(f"{suite} executed no comparisons")
        if any(case.find("failure") is not None or case.find("error") is not None for case in executed):
            raise RuntimeError(f"{suite} failed")


def smoke(root):
    jars = list((root / "solver" / "target").glob("clafersg-*-jar-with-dependencies.jar"))
    if len(jars) != 1:
        raise RuntimeError("Expected one packaged clafersg JAR")
    java = str(Path(os.environ["JAVA_HOME"]) / "bin" / "java") if "JAVA_HOME" in os.environ else "java"
    with tempfile.TemporaryDirectory() as tmp:
        model = Path(tmp) / "smoke.cfr"
        for backend, source, expected in (
            ("z3", 'i -> integer = 4294967296\nr -> real\n[ r * r = 2 && r > 0 ]\n', "instance"),
            ("z3", 'v -> integer\n[ initially (v = 1 && X (v = 2)) ]\n'
             '[ initially (let old = v.dref in X (old = 1)) ]\n', "trace"),
            ("choco", "A\n", "instance"),
            ("alloy", "A ?\n[ G F A ]\n", "trace"),
        ):
            model.write_text(source, encoding="utf-8")
            command = [java, "--enable-native-access=ALL-UNNAMED", "-jar", str(jars[0].resolve()),
                       "--backend", backend, "--file", str(model), "--json", "-n", "1"]
            if expected == "trace" and backend == "z3":
                command += ["--tl", "2"]
            run = subprocess.run(command, capture_output=True, text=True, timeout=90)
            if run.returncode or f"Generated 1 {expected}(s)" not in run.stdout:
                raise RuntimeError(f"Packaged {backend} {expected} failed:\n{run.stdout}\n{run.stderr}")
            values = [json.loads(line) for line in run.stdout.splitlines() if line.startswith("{")]
            if len(values) != 1 or (expected == "trace") != ("states" in values[0]):
                raise RuntimeError(f"Invalid packaged {backend} JSON")
    print("Packaged backend smoke checks passed")


if __name__ == "__main__":
    {"corpus": corpus, "results": results, "smoke": smoke}[sys.argv[1]](Path(sys.argv[2]).resolve())
