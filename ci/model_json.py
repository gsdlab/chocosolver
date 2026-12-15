"""Compare native model JSON with the pinned compiler's semantic fixtures."""
import json
import os
from pathlib import Path
import re
import subprocess
import sys


def semantic(value):
    if isinstance(value, dict):
        return {key: semantic(item) for key, item in value.items()
                if key not in ("_pid", "_inPos", "_cinPos", "_originPos")}
    if isinstance(value, list):
        return [semantic(item) for item in value]
    return value


def locations(value, fixture_root):
    if isinstance(value, dict):
        if "_pid" in value:
            assert re.fullmatch(r"e\d+_", value["_pid"]), "Invalid expression identity"
        if {"file", "start", "end"} <= value.keys():
            path = Path(value["file"]).resolve()
            assert path.parent == fixture_root, "Unexpected source file"
            lines = path.read_text(encoding="utf-8").splitlines()
            for position in (value["start"], value["end"]):
                line, column = position["line"], position["column"]
                assert 1 <= line <= len(lines), (path.name, position)
                assert 1 <= column <= len(lines[line - 1].expandtabs(8)) + 1, (path.name, position)
            assert (value["start"]["line"], value["start"]["column"]) <= (
                value["end"]["line"], value["end"]["column"]), "Reversed source span"
        for item in value.values():
            locations(item, fixture_root)
    elif isinstance(value, list):
        for item in value:
            locations(item, fixture_root)


def verify(root):
    fixture_root = (root / "frontend/src/test/resources/model-json").resolve()
    jars = list((root / "frontend/target").glob("clafer-frontend-*-jar-with-dependencies.jar"))
    assert len(jars) == 1, "Expected one packaged compiler"
    java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") if "JAVA_HOME" in os.environ else "java"
    fixtures = sorted(fixture_root.glob("*.json"))
    assert fixtures, "Missing model JSON fixtures"
    for fixture in fixtures:
        command = [java, "-Dclafer.executable=unavailable-compiler", "-jar", str(jars[0].resolve()),
                   "-m", "json", "-so"]
        if fixture.stem.startswith("core_"):
            command += ["--core", "--record-provenance"]
        command += [str(fixture.with_suffix(".cfr"))]
        run = subprocess.run(command, capture_output=True, text=True, encoding="utf-8", timeout=60)
        assert run.returncode == 0, fixture.name + "\n" + run.stdout + run.stderr
        actual = json.loads(run.stdout)
        expected = json.loads(fixture.read_text(encoding="utf-8"))
        assert semantic(actual) == expected, fixture.name + ": model JSON differs from the compiler fixture"
        locations(actual, fixture_root)
    print("Model JSON schema comparisons passed")


if __name__ == "__main__":
    verify(Path(sys.argv[1]))
