"""Packaged retirement contract: native requests must never start the legacy compiler."""
import argparse
import json
import os
import re
from pathlib import Path
import shutil
import subprocess
import tempfile


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


class Suite:
    def __init__(self, root, directory, installed=None):
        self.root, self.directory = root, directory
        self.results = []
        self.bundle = installed if installed is not None else directory / "installed tools"
        if installed is None:
            self.bundle.mkdir()
        self.attempts = directory / "compiler-attempts"
        trap_body = ('@echo off\n@echo attempted>>"%CLAFER_RETIREMENT_ATTEMPTS%"\n@exit /b 86\n'
                     if os.name == "nt" else
                     '#!/bin/sh\nprintf "attempted\\n" >> "$CLAFER_RETIREMENT_ATTEMPTS"\nexit 86\n')
        trap_dir = directory / "blocked compiler"
        trap_dir.mkdir()
        self.trap = trap_dir / ("blocked-compiler.cmd" if os.name == "nt" else "blocked-compiler")
        self.trap.write_text(trap_body, encoding="utf-8")
        self.trap.chmod(0o755)
        self.shim = directory / "blocked-path"
        self.shim.mkdir()
        for name in ("clafer", "claferIG"):
            path_trap = self.shim / (name + (".cmd" if os.name == "nt" else ""))
            path_trap.write_text(trap_body, encoding="utf-8")
            path_trap.chmod(0o755)
        self.java = str(Path(os.environ["JAVA_HOME"]) / "bin/java") if "JAVA_HOME" in os.environ else shutil.which("java")
        require(self.java, "Java is required")
        self.env = dict(os.environ, CLAFER_RETIREMENT_ATTEMPTS=str(self.attempts))
        self.env["PATH"] = str(self.shim) + (os.pathsep + self.env["PATH"] if self.env.get("PATH") else "")
        # Also covers the actual installed launchers and the wiki adapter's subprocess.
        self.env["JAVA_TOOL_OPTIONS"] = f'-Dclafer.executable="{self.trap}"'
        self.env.pop("JDK_JAVA_OPTIONS", None)
        self.env.pop("_JAVA_OPTIONS", None)
        if installed is not None:
            return
        for module, tool in (("frontend", "claferc"), ("solver", "clafersg")):
            jars = list((root / module / "target").glob("*-jar-with-dependencies.jar"))
            require(len(jars) == 1, f"Build exactly one packaged {tool} JAR first")
            shutil.copyfile(jars[0], self.bundle / (tool + ".jar"))
            shutil.copyfile(root / module / tool, self.bundle / tool)
            (self.bundle / tool).chmod(0o755)

    def run(self, name, tool, args, source=None, files=None, fallback=False, code=0, contains=(), launcher=False):
        work = self.directory / name
        work.mkdir()
        for path, text in (files or {}).items():
            target = work / path
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text(text, encoding="utf-8")
        self.attempts.unlink(missing_ok=True)
        command = ([str(self.bundle / tool)] if launcher else
                   [self.java, "--enable-native-access=ALL-UNNAMED", "-jar", str(self.bundle / (tool + ".jar"))])
        run = subprocess.run(command + args, input=source, cwd=work, env=self.env,
                             capture_output=True, text=True, encoding="utf-8", timeout=120)
        attempted = self.attempts.exists()
        output = run.stdout + run.stderr
        self.results.append({"case": name, "status": "fallback" if attempted else "native", "exit": run.returncode})
        require(attempted == fallback, f"{name}: unexpected compiler dependency state\n{output}")
        require(run.returncode != 0 if fallback else run.returncode == code,
                f"{name}: unexpected process result\n{output}")
        for value in contains:
            require(value in output, f"{name}: missing {value!r}\n{output}")
        if fallback:
            require(set(p.name for p in work.iterdir()) <= set((files or {}).keys()),
                    f"{name}: fallback left generated artifacts")
        return run, work

    def detector_control(self):
        probe = self.directory / "CompilerProbe.java"
        probe.write_text('class CompilerProbe { public static void main(String[] args) throws Exception {'
                         'System.exit(new ProcessBuilder(System.getProperty("clafer.executable")).start().waitFor()); }}',
                         encoding="utf-8")
        run = subprocess.run([self.java, str(probe)], env=self.env, capture_output=True, text=True, timeout=60)
        require(run.returncode == 86 and self.attempts.exists(), "The compiler fallback detector is not working")
        self.results.append({"case": "detector-control", "status": "blocked", "exit": run.returncode})
        for name in ("clafer", "claferIG"):
            self.attempts.unlink(missing_ok=True)
            executable = shutil.which(name, path=self.env["PATH"])
            require(executable and Path(executable).parent == self.shim,
                    "Haskell executable escaped the tripwire: " + name)
            command = (["cmd.exe", "/d", "/c", "call", executable] if os.name == "nt" else [executable])
            probe = subprocess.run(command, env=self.env, capture_output=True, timeout=15)
            require(probe.returncode == 86 and self.attempts.exists(),
                    "Haskell-executable tripwire failed: " + name)
            self.results.append({"case": "detector-" + name, "status": "blocked", "exit": probe.returncode})

    def native(self):
        from alloy_parity import verify
        verify(self)
        self.retired_commands()
        version, _ = self.run("compiler-numeric-version", "claferc", ["--numeric-version"])
        require(re.fullmatch(r"\d+\.\d+\.\d+\.\d{4}-\d{2}-\d{2}\n", version.stdout),
                "Numeric version must retain the build date and omit the tool name")
        self.run("compiler-uppercase-html", "claferc", ["-m", "HTML", "-so"],
                 source="A\n", contains=('id="A"',))
        _, flattened = self.run("compiler-flatten-inheritance", "claferc",
                                ["-i", "-m", "clafer", "-m", "json", "-m", "alloy", "-as", "model.cfr"],
                                files={"model.cfr": "abstract A\n  child ?\n  [some child]\nB : A\nC : A\n"})
        explicit = (flattened / "model.des.cfr").read_text(encoding="utf-8")
        require("B : A" not in explicit and "some this.child__2" in explicit and "some this.child__3" in explicit,
                "Flattening lost inherited constraints or did not expand the hierarchy")
        require("child__2" in (flattened / "model.json").read_text(encoding="utf-8"), "JSON lost inherited members")
        mappings = json.loads((flattened / "model.map.json").read_text(encoding="utf-8"))["mappings"]
        require(any(m["source"] for m in mappings), "Flattened Alloy lost source positions")
        for bound, expected in (("1", "0"), ("?", "1")):
            self.run("solver-flatten-" + expected, "clafersg", ["--backend", "choco", "--file", "model.cfr", "-n", "1"],
                     files={"model.cfr": "//# OPTIONS -i\nabstract A\n  child " + bound + "\n  [no child]\nB : A\n"},
                     contains=("Generated " + expected + " instance(s)",))
        self.run("solver-flatten-parent", "clafersg", ["--backend", "choco", "--file", "model.cfr"],
                 files={"model.cfr": "//# OPTIONS -i\nextra ?\nabstract Top\n  [some parent]\ntop1 : Top\ntop2 : Top\n"},
                 contains=("Generated 2 instance(s)",))
        self.run("compiler-abbreviated-options", "claferc", ["--cons", "--no-s", "--mo=HTML"],
                 source="A\n", contains=('id="A"',))
        for name, args, source, message in (
            ("unknown-option", ["--retirement-unknown", "model.cfr"], "A\n", "Unknown option"),
            ("ambiguous-option", ["--add", "model.cfr"], "A\n", "Ambiguous option"),
            ("missing-option-value", ["--mode"], "A\n", "requires a value"),
            ("invalid-option-value", ["--tl=bad", "model.cfr"], "A\n", "Invalid numeric value"),
            ("unknown-mode", ["-m", "missing", "model.cfr"], "A\n", "Unknown output mode"),
            ("file-options", ["model.cfr"], "//# OPTIONS --unknown\nA\n", "model.cfr:1"),
            ("alloy-numeric-limit", ["-m", "alloy", "-m", "html", "model.cfr"], "x -> decimal = 0.1\n",
             "Alloy generation does not support"),
        ):
            _, work = self.run("compiler-" + name, "claferc", args, files={"model.cfr": source}, code=1, contains=(message,))
            require({p.name for p in work.iterdir()} == {"model.cfr"}, name + ": diagnostic left generated artifacts")
        source = "//# OPTIONS --import=lib.cfr\nA : Base\n[ some A.child ]\n"
        files = {"lib.cfr": "abstract Base\n  child ?\n", "model.cfr": source}
        run, work = self.run("combined-imports", "claferc",
                            ["-m", "clafer", "-m", "json", "-m", "alloy", "-m", "html", "-m", "graph",
                             "-m", "cvlgraph", "--meta-data", "-a", "-s", "model.cfr"], files=files)
        for suffix, fragment in (("des.cfr", "A"), ("als", "pred show"), ("html", 'href="#Base"'),
                                 ("dot", "digraph"), ("cvl.dot", "digraph"), ("map", "Span (Pos")):
            require(fragment in (work / ("model." + suffix)).read_text(encoding="utf-8"),
                    f"combined-imports: invalid {suffix} artifact")
        require("iModule" in json.loads((work / "model.json").read_text(encoding="utf-8")), "Missing typed model JSON")
        require(json.loads((work / "model.cfr-map").read_text(encoding="utf-8")), "Missing name metadata")
        json.loads((work / "model.cfr-scope").read_text(encoding="utf-8"))
        mappings = json.loads((work / "model.map.json").read_text(encoding="utf-8"))["mappings"]
        require({Path(m["source"]["file"]).name for m in mappings if m["source"]} == {"lib.cfr", "model.cfr"},
                "Source map lost imported source locations")
        for core in (False, True):
            args = ["-m", "clafer", "-m", "json", "--validate", "--record-provenance", "-so"]
            if core:
                args += ["--core"]
            self.run("core-stdin" if core else "rich-stdin", "claferc", args,
                     source="enum T = a | b\nfinalref value -> integer := 1\n",
                     contains=("iModule", "//# OPTIONS --explicit"))
        self.run("experimental-layout", "claferc", ["--nl", "-m", "clafer", "-so"],
                 source="A\n  B\nC\n", contains=("A", "B", "C"))
        self.run("formatted-help", "claferc", ["--help=html"], contains=("<pre", "claferc", "--ecore2clafer"))
        self.run("ecore-diagnostic", "claferc", ["-e", "--tooldir=missing-tools", "model.ecore"],
                 files={"model.ecore": "<model/>"}, code=1, contains=("ECore converter not found",))
        self.run("no-layout", "claferc", ["-m", "clafer", "-lvso"], source="A { B ? }\n", contains=("B 0..1",))
        self.run("import-diagnostic", "claferc", ["-m", "clafer", "model.cfr"],
                 files={"model.cfr": "//# OPTIONS --import=lib.cfr\nA\n", "lib.cfr": "[ missing ]\n"},
                 code=1, contains=("lib.cfr:1:", "missing"))
        self.run("parse-diagnostic", "claferc", ["-m", "clafer", "-so"], source="A {\n", code=1,
                 contains=("Parse failed",))
        self.run("duplicate-diagnostic", "claferc", ["-m", "clafer", "-cso"],
                 source="P\n  child\nQ\n  child\n", code=1, contains=("Duplicate clafer names",))
        _, work = self.run("invalid-mixed", "claferc", ["-m", "html", "-m", "alloy", "model.cfr"],
                           files={"model.cfr": "A : Missing\n"}, code=1)
        require('class="error"' in (work / "model.html").read_text(encoding="utf-8"), "Missing error HTML")
        require(not (work / "model.als").exists(), "Invalid model left solver output")
        for bad in (False, True):
            source = "A\n//# FRAGMENT\n[ missing ]\n//# FRAGMENT\n" if bad else "a : A\n//# FRAGMENT\nabstract A\n//# FRAGMENT\n"
            run, _ = self.run("wiki-error" if bad else "wiki-fragments", "claferc", ["--wiki"], source=source, code=int(bad))
            data = json.loads(run.stdout)
            require(data["version"] == 1 and data["ok"] == (not bad) and len(data["fragments"]) == 3,
                    "Wiki protocol or fragment mismatch")
            if bad:
                require('class="error"' in data["fragments"][1] and not data["graph"], "Wiki lost diagnostic block")
            else:
                require('href="#A"' in data["fragments"][0] and 'id="A"' in data["fragments"][1], "Wiki lost links")
                require(data["css"] and "<!DOCTYPE html>" in data["document"] and "digraph" in data["graph"], "Wiki download/diagram missing")
        for name, backend, source, expected in (
            ("choco-static", "choco", "A\n", "instance"),
            ("z3-static", "z3", "i -> integer = 4294967296\nr -> real\n[ r * r = 2 && r > 0 ]\n", "instance"),
            ("alloy-temporal", "alloy", "A ?\n[ G F A ]\n", "trace"),
            ("z3-temporal", "z3", "v -> integer\n[ initially (v = 1 && X (v = 2)) ]\n", "trace"),
        ):
            args = ["--backend", backend, "--file", "model.cfr", "--json", "-n", "1"]
            if expected == "trace" and backend == "z3":
                args += ["--tl", "2"]
            run, _ = self.run(name, "clafersg", args, files={"model.cfr": source}, contains=(f"Generated 1 {expected}(s)",))
            values = [json.loads(line) for line in run.stdout.splitlines() if line.startswith("{")]
            require(len(values) == 1 and (("states" in values[0]) == (expected == "trace")), f"{name}: invalid solution JSON")
        _, work = self.run("compiler-alloy-escapes", "claferc", ["-m", "alloy", "-m", "html", "-as", "model.cfr"],
                           files={"model.cfr": "A\n[alloy|fact Raw { no A }|]\n"})
        require("fact Raw { no A }" in (work / "model.als").read_text(encoding="utf-8"), "Raw Alloy was dropped")
        require(any(m["kind"] == "AlloyEscape" for m in json.loads((work / "model.map.json").read_text(encoding="utf-8"))["mappings"]),
                "Raw Alloy lost source mapping")
        self.run("solver-alloy-escapes", "clafersg", ["--backend", "alloy", "--file", "model.cfr", "-n", "1"],
                 files={"model.cfr": "A\n[ G some A ]\n[alloy|fact Raw { no A }|]\n"}, contains=("Generated 0 trace(s)",))
        for unsat in (False, True):
            self.run("choco-escapes-unsat" if unsat else "choco-escapes-sat", "clafersg",
                     ["--backend", "choco", "--file", "model.cfr", "-n", "1"],
                     files={"lib.cfr": "[choco|var target = |]\n",
                            "model.cfr": "//# OPTIONS --import=lib.cfr\nA\n[choco|$A;\n"
                                         + ("Constraint(none(global(target)));" if unsat else "Constraint(some(global(target)));")
                                         + "|]\n"},
                     contains=(f"Generated {0 if unsat else 1} instance(s)",))
        self.run("choco-escape-error", "clafersg", ["--file", "model.cfr"],
                 files={"model.cfr": "A\n[choco|\nmissingEscapeFunction();\n|]\n"},
                 code=1, contains=("model.cfr:3:", "Choco escape", "missingEscapeFunction"))
        self.run("z3-unsat", "clafersg", ["--backend", "z3", "--file", "model.cfr", "-n", "1"],
                 files={"model.cfr": "A\n[ no A ]\n"}, contains=("Generated 0 instance(s)",))
        for backend in ("auto", "choco"):
            for name, files, diagnostic in (
                ("invalid-super", {"model.cfr": "A : Missing\n"}, "Missing"),
                ("invalid-syntax", {"model.cfr": "A {\n"}, "Expected '}'"),
                ("invalid-capture", {"model.cfr": "[ let unused = missing in 1 = 1 ]\n"}, "missing"),
                ("invalid-import", {"model.cfr": "//# OPTIONS --import=lib.cfr\nA\n",
                                    "lib.cfr": "[ missing ]\n"}, "lib.cfr:1:"),
            ):
                _, work = self.run("solver-" + backend + "-" + name, "clafersg",
                                   ["--backend", backend, "--file", "model.cfr"],
                                   files=files, code=1, contains=(diagnostic,))
                require(not (work / "model.js").exists(), "Native rejection wrote legacy JavaScript")
        if os.name != "nt":
            self.run("compiler-launcher", "claferc", ["-m", "json", "-so"], source="A\n", contains=("iModule",), launcher=True)
            self.run("solver-launcher", "clafersg", ["--backend", "choco", "--file", "model.cfr", "-n", "1"],
                     files={"model.cfr": "A\n"}, contains=("Generated 1 instance(s)",), launcher=True)

    def retired_commands(self):
        sentinel = "previous output must survive\n"
        for name, tool, arguments, model in (
            ("export", "claferc", ["-m", "choco", "model.cfr"], "A\n"),
            ("mixed-export", "claferc", ["-m", "html", "-m", "CHOCO", "model.cfr"], "A\n"),
            ("model-export", "claferc", ["model.cfr"], "//# OPTIONS -m choco\nA\n"),
            ("alloyltl", "claferc", ["-m", "AlloyLtl", "model.cfr"], "A\n"),
            *(("haskell-" + backend, "clafersg", ["--haskell-frontend", "--backend", backend,
               "--file", "model.cfr", "--output", "result.txt"], "A\n") for backend in ("auto", "choco", "alloy", "z3")),
        ):
            _, work = self.run("retired-" + name, tool, arguments,
                files={"model.cfr": model, "model.js": sentinel, "model.html": sentinel},
                code=1, contains=("retired",))
            require((work / "model.js").read_text() == sentinel and (work / "model.html").read_text() == sentinel,
                    "Retired request modified existing artifacts")
            require({p.name for p in work.iterdir()} == {"model.cfr", "model.js", "model.html"},
                    "Retired request created output")
        self.run("retired-stdin", "claferc", ["-m", "choco", "-o"], source="A\n", code=1, contains=("clafersg --file",))
        self.run("existing-javascript", "clafersg", ["--file", "model.js", "-n", "1"],
                 files={"model.js": "A=Clafer('A').withCard(1,1);\n"}, contains=("Generated 1 instance(s)",))

    def inventory(self):
        cases = json.loads((self.root / "ci/retirement-fallbacks.json").read_text(encoding="utf-8"))
        require(len({c["id"] for c in cases}) == len(cases), "Duplicate fallback inventory entries")
        for case in cases:
            self.run(case["id"], case["tool"], case["args"], files={"model.cfr": case["model"]},
                     fallback=True, contains=case.get("contains", ()))
        return [{"id": c["id"], "reason": c["reason"], "action": c["action"]} for c in cases]

    def wiki_adapter(self, checkout, ghc):
        # Compile the real consumer module, not a reimplementation of its decoder.
        require(shutil.which(ghc) and shutil.which("dot"), "The wiki integration requires GHC, aeson, async and Graphviz")
        build = self.directory / "wiki-build"
        build.mkdir()
        executable = build / "wiki-retirement"
        subprocess.run([ghc, "-v0", "-i" + str(checkout / "src"), "-odir", str(build), "-hidir", str(build),
                        "-o", str(executable), str(self.root / "ci/WikiRetirement.hs")], check=True, timeout=180)
        self.attempts.unlink(missing_ok=True)
        env = dict(self.env, CLAFERC=str(self.bundle / "claferc"))
        run = subprocess.run([str(executable)], env=env, cwd=build, capture_output=True, text=True, encoding="utf-8", timeout=180)
        require(run.returncode == 0 and not self.attempts.exists(), "Wiki adapter integration failed\n" + run.stdout + run.stderr)
        self.results.append({"case": "wiki-adapter", "status": "native", "exit": 0})


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("--wiki-adapter", type=Path)
    parser.add_argument("--ghc", default="ghc", help="GHC matching the installed adapter libraries")
    parser.add_argument("--report", type=Path)
    parser.add_argument("--require-retired", action="store_true", help="Fail while the inventory still contains compiler dependencies")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="clafer-retirement-") as temporary:
        suite = Suite(args.root.resolve(), Path(temporary).resolve())
        # Positive control proves the fallback detector works before trusting native results.
        suite.detector_control()
        suite.native()
        remaining = suite.inventory()
        if args.wiki_adapter:
            suite.wiki_adapter(args.wiki_adapter.resolve(), args.ghc)
        report = {"version": 1, "native_checks_passed": True, "retirement_ready": not remaining and args.wiki_adapter is not None,
                  "remaining_fallbacks": remaining, "wiki_adapter_checked": args.wiki_adapter is not None,
                  "cases": suite.results}
        if args.report:
            args.report.parent.mkdir(parents=True, exist_ok=True)
            args.report.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
        print("Native retirement checks passed; remaining compiler dependencies:")
        for case in remaining:
            print(f"  {case['id']}: {case['action']}")
        require(not args.require_retired or report["retirement_ready"],
                "Retirement requires an empty fallback inventory and the real wiki adapter check")


if __name__ == "__main__":
    main()
