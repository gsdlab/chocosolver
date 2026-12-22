"""Exercise the instance comparator with an exhausted, finite current-CLI run."""
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
from compare import instances


def packaged_solver(root):
    jars = list((root / "solver/target").glob("clafersg-*-jar-with-dependencies.jar"))
    if len(jars) != 1:
        raise ValueError("Expected exactly one packaged solver")
    return jars[0]


def verify(root):
    jar = packaged_solver(root)
    java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") if "JAVA_HOME" in os.environ else "java"
    with tempfile.TemporaryDirectory() as directory:
        work = Path(directory)
        source, output = work / "model.cfr", work / "instances.txt"
        source.write_text("choice -> 1 ++ 2\n", encoding="utf-8")
        run = subprocess.run([java, "-jar", str(jar.resolve()), "--file", str(source),
                              "--backend", "choco", "--output", str(output)],
                             capture_output=True, text=True, encoding="utf-8", timeout=60, check=True)
        counts = re.findall(r"^Generated (\d+) instance\(s\) within the scope$", run.stdout, re.MULTILINE)
        if counts != ["2"]:
            raise AssertionError("Solver did not report the expected exhaustive enumeration: " + run.stdout + run.stderr)
        actual = instances(output.read_text(encoding="utf-8"), int(counts[0]))
        if actual != frozenset({"choice -> int = 1", "choice -> int = 2"}):
            raise AssertionError("Unexpected complete solution set: " + repr(actual))
    print("Packaged solver instance-set comparison passed")


if __name__ == "__main__":
    verify(Path(sys.argv[1]))
