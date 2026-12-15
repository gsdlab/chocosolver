"""Check packaged Alloy source maps against actual artifacts and imported source."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def excerpt(text, region):
    lines = text.splitlines(keepends=True)
    start, end = region["start"], region["end"]
    first = sum(map(len, lines[:start["line"] - 1])) + start["column"] - 1
    last = sum(map(len, lines[:end["line"] - 1])) + end["column"] - 1
    return text[first:last]


def balanced(text):
    stack = []
    pairs = {")": "(", "]": "[", "}": "{"}
    for char in text:
        if char in "([{":
            stack.append(char)
        elif char in pairs:
            assert stack and stack.pop() == pairs[char], text
    assert not stack, text


def verify(root):
    jar, = (root / "frontend/target").glob("*jar-with-dependencies.jar")
    java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") if "JAVA_HOME" in os.environ else "java"
    with tempfile.TemporaryDirectory() as directory:
        directory = Path(directory)
        library = directory / "lib.cfr"
        library.write_text("abstract Base\n  child ?\n", encoding="utf-8")
        model = directory / "model.cfr"
        model.write_text("//# OPTIONS --import=lib.cfr --alloy-mapping\nA : Base 1..2\n[ some A.child ]\n", encoding="utf-8")
        for quiet in (False, True):
            command = [java, "-Dclafer.executable=unavailable-compiler", "-jar", str(jar.resolve()),
                       "-m", "alloy", "-m", "html", "--meta-data", str(model)] + (["-s"] if quiet else [])
            run = subprocess.run(command, capture_output=True, text=True, timeout=60)
            assert run.returncode == 0, run.stdout + run.stderr
            alloy = model.with_suffix(".als").read_text(encoding="utf-8")
            code = alloy.splitlines()
            mapping = json.loads(model.with_suffix(".map.json").read_text(encoding="utf-8"))
            assert mapping["version"] == 1 and mapping["mappings"]
            sources = set()
            for entry in mapping["mappings"]:
                start, end = entry["alloy"]["start"], entry["alloy"]["end"]
                for position in (start, end):
                    line, column = position["line"], position["column"]
                    assert 1 <= line <= len(code), position
                    assert 1 <= column <= len(code[line - 1]) + 1, (position, code[line - 1])
                assert (start["line"], start["column"]) <= (end["line"], end["column"])
                balanced(excerpt(alloy, entry["alloy"]))
                source = entry["source"]
                if source is None:
                    continue
                path = Path(source["file"])
                assert path in (library, model)
                sources.add(path)
                lines = path.read_text(encoding="utf-8").splitlines()
                for position in (source["start"], source["end"]):
                    assert 1 <= position["line"] <= len(lines)
                    assert 1 <= position["column"] <= len(lines[position["line"] - 1].expandtabs(8)) + 1
                if entry["kind"] == "IrPExp" and path == model and source["start"]["line"] == 3:
                    assert "A" in code[start["line"] - 1], "Constraint mapped into statistics or unrelated code"
            assert sources == {library, model}, "Imported source locations missing"
        # #114: dereferences must include their complete generated parentheses.
        model.write_text("A\n  x -> integer\n  y -> integer\n  [ this.y = x ]\n", encoding="utf-8")
        legacy = None
        for quiet in (False, True):
            command = [java, "-Dclafer.executable=unavailable-compiler", "-jar", str(jar.resolve()),
                       "-m", "alloy", "-m", "html", "-a", str(model)] + (["-s"] if quiet else [])
            run = subprocess.run(command, capture_output=True, text=True, timeout=60)
            assert run.returncode == 0, run.stdout + run.stderr
            alloy = model.with_suffix(".als").read_text(encoding="utf-8")
            mapping = json.loads(model.with_suffix(".map.json").read_text(encoding="utf-8"))
            assert mapping["version"] == 1
            expressions = {}
            for entry in mapping["mappings"]:
                generated = excerpt(alloy, entry["alloy"])
                balanced(generated)
                if entry["kind"] == "IrPExp" and entry["source"]:
                    source = excerpt(model.read_text(encoding="utf-8"), entry["source"])
                    expressions.setdefault(source, set()).add(generated)
            for source, expected in {
                "this.y": "((self_.@r_y).@y_ref)",
                "x": "((self_.@r_x).@x_ref)",
                "this.y = x": "(((self_.@r_y).@y_ref) = ((self_.@r_x).@x_ref))",
            }.items():
                assert expected in expressions.get(source, set()), (source, expressions)
            current_legacy = model.with_suffix(".map").read_text(encoding="utf-8")
            if legacy is not None:
                assert legacy == current_legacy, "Statistics changed legacy trace positions"
            legacy = current_legacy
    print("Alloy metadata and original-source mappings passed")


if __name__ == "__main__":
    verify(Path(sys.argv[1]))
