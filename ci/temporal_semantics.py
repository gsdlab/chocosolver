#!/usr/bin/env python3
"""Check Java temporal lowering against independent LTL semantics using nuXmv.

Reference formulas and recursive monitors adapted from gsdlab/clafer's
MIT-licensed test/patterns/check-patterns.py at
83085855355374e5c3769912b60ede83a4c9c7f3. See frontend/TEMPORAL_SEMANTICS.md
for sources, assumptions, coverage and tool installation.
Copyright 2012-2019 Generative Software Development Lab.
Copyright 2019-2026 Waterloo Intelligent Systems Engineering Lab, University of Waterloo.
Distributed under the repository's MIT license (LICENSE).
"""

import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

# The scope of a pattern, as positions of the trace (Dwyer et al., ICSE 1999):
#   globally           every position
#   before r           the positions before the first r, if r occurs
#   after q            the positions from the first q on
#   between q and r    each interval from a q (without r) up to the next r, if r occurs
#   after q until r    each interval from a q (without r) up to the next r, or forever
#
# In the references, START is a q without r, OPEN holds inside an interval of between or
# after-until (since the latest START, no r), and CLOSED requires the interval to end with r.
START = "(q & !r)"
OPEN = f"(!r S {START})"            # at a position of an interval, from some START, without r since
SINCE_LAST_START = f"!{START} S"    # x since the latest START: (SINCE_LAST_START s) at p

# lonce: p becomes true at most once (one block of p) in each interval;
# BLOCKS holds at a p that ends a second block in the interval of some START
BLOCKS = f"(p & !r & Y (!r S (!p & !r & (!r S (p & !r & {OPEN})))))"

REFERENCES = {
    # absence
    ("never", ""): "G !p",
    ("never", "before"): "F r -> G ((!O r) -> !p)",
    ("never", "after"): "G ((O q) -> !p)",
    ("never", "between"): f"G (({OPEN} & F r) -> !p)",
    ("never", "after until"): f"G ({OPEN} -> !p)",
    # universality
    ("always", ""): "G p",
    ("always", "before"): "F r -> G ((!O r) -> p)",
    ("always", "after"): "G ((O q) -> p)",
    ("always", "between"): f"G (({OPEN} & F r) -> p)",
    ("always", "after until"): f"G ({OPEN} -> p)",
    # existence: a p in the scope, in every interval
    ("sometime", ""): "F p",
    ("sometime", "before"): "F r -> F (p & !O r)",
    ("sometime", "after"): "F q -> F (p & O q)",
    # an r that closes an interval: since the latest START (without r since), a p
    ("sometime", "between"): f"G ((r & Y {OPEN}) -> Y ({SINCE_LAST_START} (p & !r)))",
    ("sometime", "after until"): f"G ((r & Y {OPEN}) -> Y ({SINCE_LAST_START} (p & !r))) & G (({START} & G !r) -> F p)",
    # bounded existence: at most one block of p
    ("lonce", ""): "!F (p & F (!p & F p))",
    ("lonce", "before"): "F r -> !F (p & F (!p & F (p & !O r)))",
    ("lonce", "after"): "!F (O q & p & F (!p & F p))",
    ("lonce", "between"): f"G !({BLOCKS} & F r)",
    ("lonce", "after until"): f"G !{BLOCKS}",
    # precedence, s must precede p: every p in the scope has an s at or before it, in the scope
    ("precede", ""): "G (p -> O s)",
    ("precede", "before"): "F r -> G ((p & !O r) -> O s)",
    ("precede", "after"): "G ((p & O q) -> O (s & O q))",
    ("precede", "between"): f"G ((p & {OPEN} & F r) -> ({SINCE_LAST_START} s))",
    ("precede", "after until"): f"G ((p & {OPEN}) -> ({SINCE_LAST_START} s))",
    # response, s must follow p: every p in the scope has an s at or after it, in the scope
    ("follow", ""): "G (p -> F s)",
    ("follow", "before"): "F r -> G ((p & !O r) -> F (s & !O r))",
    ("follow", "after"): "G ((p & O q) -> F s)",
    ("follow", "between"): f"G ((p & {OPEN} & F r) -> (!r U (s & !r)))",
    ("follow", "after until"): f"G ((p & {OPEN}) -> (!r U (s & !r)))",
}

SCOPES = {"": "", "before": " before r", "after": " after q",
          "between": " between q and r", "after until": " after q until r"}


def clafer_pattern(kind, scope):
    pattern = f"s must {kind} p" if kind in ("precede", "follow") else f"{kind} p"
    return pattern + SCOPES[scope]


# --- the explicit core expressions, which clafer writes with every operand in parentheses

TOKEN = re.compile(r"\s*(some [pqrs]\b|no [pqrs]\b|\(#[a-z]\) >= 1|\(#[a-z]\) = 0|<=>|=>|&&|\|\||!|\(|\)|[UWFGX]\b"
                   r"|previous\b|once\b|historically\b|since\b|triggered\b)")

# the past-time operators of Clafer, and NuSMV's
PAST_UNARY = {"previous": "Y", "once": "O", "historically": "H"}
PAST_BINARY = {"since": "S", "triggered": "T"}


def tokens(text):
    pos, out = 0, []
    text = text.strip()
    while pos < len(text):
        m = TOKEN.match(text, pos)
        if not m:
            raise ValueError(f"cannot read {text[pos:]!r} in {text!r}")
        out.append(m.group(1))
        pos = m.end()
    return out


def to_smv(text):
    """The SMV formula of an explicit core expression over the atoms."""
    toks = tokens(text)
    pos = 0

    def operand():
        nonlocal pos
        t = toks[pos]
        pos += 1
        if t.startswith("some ") or t.startswith("no "):
            return t[-1] if t.startswith("some ") else f"!{t[-1]}"
        if t.startswith("(#"):  # (#p) >= 1 is p, (#p) = 0 is !p
            return t[2] if t.endswith(">= 1") else f"!{t[2]}"
        if t == "(":
            e = expression()
            if pos >= len(toks) or toks[pos] != ")":
                raise ValueError(f"Expected closing parenthesis: {toks[pos:]}")
            pos += 1
            return f"({e})"
        if t in ("!", "F", "G", "X"):
            return f"{t} {operand()}"
        if t in PAST_UNARY:
            return f"{PAST_UNARY[t]} {operand()}"
        raise ValueError(f"unexpected {t!r} in {text!r}")

    def expression():
        nonlocal pos
        left = operand()
        if pos < len(toks) and toks[pos] in ("<=>", "=>", "&&", "||", "U", "W", "since", "triggered"):
            op = toks[pos]
            pos += 1
            right = operand()
            if op == "W":  # nuXmv has no weak until: a W b is b V (a | b)
                return f"({right} V ({left} | {right}))"
            return f"{left} {dict({'<=>': '<->', '=>': '->', '&&': '&', '||': '|', **PAST_BINARY}).get(op, op)} {right}"
        return left

    e = expression()
    if pos != len(toks):
        raise ValueError(f"Unexpected trailing tokens: {toks[pos:]}")
    return e


# --- the references as Clafer constraints

SMV_TOKEN = re.compile(r"\s*(<->|->|[!&|()]|[pqrs]\b|[XFGYOHUST]\b)")
SMV_TO_CLAFER = {"&": "&&", "|": "||", "->": "=>", "<->": "<=>",
                 "Y": "previous", "O": "once", "H": "historically", "S": "since", "T": "triggered"}


def to_clafer(reference):
    """The Clafer constraint of a reference, with every operand in parentheses. NuSMV's
    precedences, from the loosest: <->, ->, |, &, the binary temporal operators, the unary ones."""
    toks, pos = [], 0
    while pos < len(reference.strip()):
        m = SMV_TOKEN.match(reference, pos)
        if not m:
            raise ValueError(f"cannot read {reference[pos:]!r}")
        toks.append(m.group(1))
        pos = m.end()
        while pos < len(reference) and reference[pos].isspace():
            pos += 1
    pos = 0

    def unary():
        nonlocal pos
        t = toks[pos]
        pos += 1
        if t in "pqrs":
            return f"(some {t})"
        if t == "(":
            e = level(0)
            if pos >= len(toks) or toks[pos] != ")":
                raise ValueError(f"Expected closing parenthesis: {toks[pos:]}")
            pos += 1
            return e
        if t in ("!", "X", "F", "G", "Y", "O", "H"):
            return f"({SMV_TO_CLAFER.get(t, t)} {unary()})"
        raise ValueError(f"unexpected {t!r} in {reference!r}")

    levels = [("<->",), ("->",), ("|",), ("&",), ("U", "S", "T")]

    def level(i):
        nonlocal pos
        if i == len(levels):
            return unary()
        left = level(i + 1)
        while pos < len(toks) and toks[pos] in levels[i]:
            op = toks[pos]
            pos += 1
            right = level(i + 1) if op != "->" else level(i)  # -> is right-associative
            left = f"({left} {SMV_TO_CLAFER.get(op, op)} {right})"
        return left

    e = level(0)
    if pos != len(toks):
        raise ValueError(f"Unexpected trailing tokens: {toks[pos:]}")
    return e


PAST_ENCODING = """MODULE main
VAR
  p : boolean; a : boolean; b : boolean;
  mPrevious : boolean; mWeakPrevious : boolean; mOnce : boolean;
  mHistorically : boolean; mSince : boolean; mTriggered : boolean;
ASSIGN
  init(mPrevious) := FALSE;
  init(mWeakPrevious) := TRUE;
  init(mOnce) := p & a;
  init(mHistorically) := p & a;
  init(mSince) := p & b;
  init(mTriggered) := b;
  next(mPrevious) := p & a;
  next(mWeakPrevious) := !p | a;
  next(mOnce) := next(p) & (next(a) | (p & mOnce));
  next(mHistorically) := next(p) & next(a) & (!p | mHistorically);
  next(mSince) := next(p) & (next(b) | (next(a) & p & mSince));
  next(mTriggered) := next(b) & (next(a) | !p | mTriggered);
"""

PAST_CASES = [
    ("previous a", "mPrevious"),
    ("!(previous (no a))", "mWeakPrevious"),
    ("once a", "mOnce"),
    ("historically a", "mHistorically"),
    ("a since b", "mSince"),
    ("a triggered b", "mTriggered"),
]


def run(command, timeout, env=None):
    """A tool failure is never a semantic success or a skipped case."""
    result = subprocess.run(command, capture_output=True, text=True,
                            encoding="utf-8", timeout=timeout, env=env)
    if result.returncode:
        raise RuntimeError(f"{command[0]} failed:\n{result.stdout}{result.stderr}")
    return result.stdout


def verdict(output):
    # Each generated SMV file has exactly one property. nuXmv prints its formula,
    # not its NAME; ignore banners and require one complete property verdict.
    lines = [line for line in output.splitlines() if line.startswith("-- specification ")]
    result = re.fullmatch(r"-- specification .+\s+is (true|false)\s*", lines[0]) if len(lines) == 1 else None
    if result is None:
        raise RuntimeError(f"Expected exactly one nuXmv property verdict:\n{output}")
    return result.group(1) == "true"


def core_formula(output):
    assertions = re.findall(r"^assert \[(.*)\]\s*$", output, re.M)
    if len(assertions) != 1:
        raise ValueError(f"Expected one core assertion:\n{output}")
    return to_smv(assertions[0])


def past_formula(output):
    """Abstract the actual Java Alloy assertion for one fixed context identity.

    p is that identity's parent's existence, a and b are independent global
    propositions. Reject unfamiliar syntax instead of dropping it.
    """
    assertions = re.findall(r"^assert \w+ \{ all self_ : ctx \| always "
                            r"\(self_ in alive_ctx implies \((.*)\)\) \}\s*$", output, re.M)
    if len(assertions) != 1:
        raise ValueError(f"Expected one lifetime-bounded Alloy assertion:\n{output}")
    formula = assertions[0]
    for source, atom in (("some self_.(@p_ctx :> alive_p)", "p"),
                         ("some alive_a", "a"), ("some alive_b", "b"),
                         ("no alive_a", "!a"), ("no alive_b", "!b")):
        formula = formula.replace(source, atom)
    operators = {"not": "!", "and": "&", "or": "|", "before": "Y",
                 "once": "O", "historically": "H", "since": "S", "triggered": "T"}
    tokens = re.findall(r"[a-zA-Z_]+|[^\s]", formula)
    allowed = set(operators) | {"p", "a", "b", "(", ")", "!"}
    if not tokens or any(t not in allowed for t in tokens):
        raise ValueError(f"Unsupported Alloy formula: {formula}")
    return " ".join(operators.get(t, t) for t in tokens)


class Suite:
    def __init__(self, jar, java, nuxmv, work, timeout):
        self.work, self.nuxmv, self.timeout = work, nuxmv, timeout
        self.results = []
        # This directory cannot be executed, even if a Haskell binary is on PATH
        # or next to the compiler JAR. Clear JVM options that could override it.
        blocked = work / "haskell-unavailable"
        blocked.mkdir()
        self.compiler = [java, f"-Dclafer.executable={blocked}", "-jar", str(jar)]
        self.env = dict(os.environ)
        for name in ("JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS"):
            self.env.pop(name, None)

    def compile(self, name, source, mode):
        model = self.work / f"{name}.cfr"
        model.write_text(source, encoding="utf-8")
        args = ["-m", mode, "-o", "-s"] + (["--core"] if mode == "clafer" else [])
        output = run(self.compiler + args + [str(model)], self.timeout, self.env)
        (self.work / f"{name}.{'core.cfr' if mode == 'clafer' else 'als'}").write_text(output, encoding="utf-8")
        return output

    def check(self, name, formula, reference, *, past=False, expected=True):
        smv = self.work / f"{name}.smv"
        model = PAST_ENCODING if past else ("MODULE main\nVAR\n"
                "  p : boolean; q : boolean; r : boolean; s : boolean;\n")
        specification = f"({formula}) <-> ({reference})"
        if past:
            specification = f"G (p -> ({specification}))"
        smv.write_text(model + f"LTLSPEC NAME equivalent := {specification}\n", encoding="utf-8")
        output = run([self.nuxmv, str(smv)], self.timeout)
        (self.work / f"{name}.log").write_text(output, encoding="utf-8")
        actual = verdict(output)
        if not actual and "Trace Type: Counterexample" not in output:
            raise RuntimeError(f"nuXmv reported false without a counterexample:\n{output}")
        ok = actual == expected
        self.results.append({"case": name, "passed": ok, "expected_equivalent": expected})
        print(f"{'OK' if ok else 'DIFF'} {name}", flush=True)
        if not ok:
            print(output, flush=True)
        return ok

    def verify(self):
        # Both oracle verdicts must work. The second control catches accidentally
        # unbounded history across a parent's disappearance and reappearance.
        self.check("control_equivalent", "G p", "!F !p")
        self.check("control_different", "F p", "G p", expected=False)
        self.check("control_previous_lifetime", "O a", "mOnce", past=True, expected=False)
        atoms = "p ?\nq ?\nr ?\ns ?\n"
        for (kind, scope), reference in REFERENCES.items():
            name = re.sub(r"\W", "_", f"{kind}_{scope}")
            for suffix, constraint in (("", clafer_pattern(kind, scope)),
                                       ("_reference", to_clafer(reference))):
                case = name + suffix
                output = self.compile(case, atoms + f"assert [ {constraint} ]\n", "clafer")
                self.check(case, core_formula(output), reference)
        for index, (constraint, monitor) in enumerate(PAST_CASES):
            name = f"past_{index}"
            source = "a ?\nb ?\np ?\n  ctx ?\n    assert [ " + constraint + " ]\n"
            output = self.compile(name, source, "alloy")
            self.check(name, past_formula(output), monitor, past=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--jar", type=Path, required=True, help="Packaged Java claferc JAR")
    parser.add_argument("--java", default=shutil.which("java"), help="Java 21+ executable")
    parser.add_argument("--nuxmv", default="nuXmv", help="nuXmv executable")
    parser.add_argument("--timeout", type=float, default=60, help="Seconds allowed per process")
    parser.add_argument("--keep", type=Path, help="Parent directory for a fresh evidence directory")
    args = parser.parse_args()
    if not args.jar.is_file() or not args.java or args.timeout <= 0:
        parser.error("A compiler JAR, Java executable and positive timeout are required")
    if args.keep:
        args.keep.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="temporal-semantics-") as temporary:
        work = (Path(tempfile.mkdtemp(prefix="run-", dir=args.keep.resolve()))
                if args.keep else Path(temporary))
        suite = Suite(args.jar.resolve(), args.java, args.nuxmv, work, args.timeout)
        error = None
        try:
            suite.verify()
        except (OSError, ValueError, RuntimeError, IndexError, subprocess.TimeoutExpired) as failure:
            error = str(failure)
            print(f"ERROR: {error}", file=sys.stderr)
        passed = error is None and all(r["passed"] for r in suite.results)
        (work / "results.json").write_text(json.dumps({"passed": passed, "error": error,
                                                      "checks": suite.results}, indent=2) + "\n", encoding="utf-8")
        if args.keep:
            print(f"Evidence: {work}")
        print("Temporal semantics passed" if passed else "Temporal semantics failed")
        return 0 if passed else 1


if __name__ == "__main__":
    sys.exit(main())
