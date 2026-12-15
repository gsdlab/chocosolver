"""Check packaged Alloy source maps against actual artifacts and imported source."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def verify(root):
    jar, = (root / "frontend/target").glob("*jar-with-dependencies.jar")
    java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") if "JAVA_HOME" in os.environ else "java"
    with tempfile.TemporaryDirectory() as directory:
        directory = Path(directory)
        library = directory / "lib.cfr"
        library.write_text("abstract Base\n  child ?\n[alloy|\npred helper { some A }\n|]\n", encoding="utf-8")
        model = directory / "model.cfr"
        model.write_text("//# OPTIONS --import=lib.cfr --alloy-mapping\nA : Base 1..2\n[ some A.child ]\n[alloy|fact Raw { helper }|]\n", encoding="utf-8")
        for quiet in (False, True):
            command = [java, "-Dclafer.executable=unavailable-compiler", "-jar", str(jar.resolve()),
                       "-m", "alloy", "-m", "html", "--meta-data", str(model)] + (["-s"] if quiet else [])
            run = subprocess.run(command, capture_output=True, text=True, timeout=60)
            assert run.returncode == 0, run.stdout + run.stderr
            code = model.with_suffix(".als").read_text(encoding="utf-8").splitlines()
            mapping = json.loads(model.with_suffix(".map.json").read_text(encoding="utf-8"))
            assert mapping["version"] == 1 and mapping["mappings"]
            require_escapes = {"lib.cfr", "model.cfr"}
            sources = set()
            for entry in mapping["mappings"]:
                start, end = entry["alloy"]["start"], entry["alloy"]["end"]
                for position in (start, end):
                    line, column = position["line"], position["column"]
                    assert 1 <= line <= len(code), position
                    assert 1 <= column <= len(code[line - 1]) + 1, (position, code[line - 1])
                assert (start["line"], start["column"]) <= (end["line"], end["column"])
                source = entry["source"]
                if source is None:
                    continue
                path = Path(source["file"])
                assert path in (library, model)
                sources.add(path)
                if entry["kind"] == "AlloyEscape":
                    require_escapes.remove(path.name)
                    # The mapped output is the raw body, with the source delimiters removed.
                    source_text = path.read_text(encoding="utf-8")
                    body = source_text.split("[alloy|", 1)[1].split("|]", 1)[0]
                    artifact = "\n".join(code)
                    lines = artifact.split("\n")
                    first = sum(len(x) + 1 for x in lines[:start["line"] - 1]) + start["column"] - 1
                    last = sum(len(x) + 1 for x in lines[:end["line"] - 1]) + end["column"] - 1
                    assert artifact[first:last] == body, "Escape mapped into unrelated generated text"
                lines = path.read_text(encoding="utf-8").splitlines()
                for position in (source["start"], source["end"]):
                    assert 1 <= position["line"] <= len(lines)
                    assert 1 <= position["column"] <= len(lines[position["line"] - 1].expandtabs(8)) + 1
                if entry["kind"] == "IrPExp" and path == model and source["start"]["line"] == 3:
                    assert "A" in code[start["line"] - 1], "Constraint mapped into statistics or unrelated code"
            assert not require_escapes, "Imported/root raw Alloy mapping missing"
            assert sources == {library, model}, "Imported source locations missing"
    print("Alloy metadata and original-source mappings passed")


if __name__ == "__main__":
    verify(Path(sys.argv[1]))
