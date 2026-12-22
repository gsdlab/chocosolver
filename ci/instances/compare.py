"""Compare complete formal instance sets, retaining instance IDs and reference values.

Adapted from Frank Zeyda's Sigil-Logic/chocosolver f66654fb:
https://github.com/Sigil-Logic/chocosolver/commit/f66654fb5806aa7420d497c24d010d45f593dbdf
The original MIT permission notice is retained in LICENSE.
"""
import argparse
from pathlib import Path
import re
import sys

BEGIN = re.compile(r"^=== (Instance|Counterexample) (\d+) Begin ===$")
END = re.compile(r"^--- (Instance|Counterexample) (\d+) End ---$")

def split_blocks(text: str) -> list[tuple[str, list[str]]]:
    """Split a dump into (kind, lines) blocks.

    Every `=== <Kind> <n> Begin ===` must be closed by the matching
    `--- <Kind> <n> End ---` (same kind, same number); blocks must be numbered
    1, 2, 3, ... in order.  Anything else — a nested or stray marker, a
    mismatched close, a gap in numbering, a missing close — is a malformed dump.
    """
    blocks: list[tuple[str, list[str]]] = []
    cur: list[str] | None = None
    kind, number = "", 0
    for raw in text.splitlines():
        line = raw.rstrip()
        m = BEGIN.match(line)
        if m:
            if cur is not None:
                raise ValueError(f"nested Begin marker: {line!r}")
            kind, number = m.group(1), int(m.group(2))
            if number != len(blocks) + 1:
                raise ValueError(f"unexpected block number {number} (expected {len(blocks) + 1})")
            cur = []
            continue
        m = END.match(line)
        if m:
            if cur is None:
                raise ValueError(f"End marker without Begin: {line!r}")
            if (m.group(1), int(m.group(2))) != (kind, number):
                raise ValueError(f"End marker {line!r} does not close '{kind} {number}'")
            blocks.append((kind, cur))
            cur = None
            continue
        if cur is not None and line != "":
            if line.lstrip().startswith(("===", "---")):
                raise ValueError(f"malformed marker: {line!r}")
            cur.append(line)
        elif line:
            raise ValueError(f"unexpected text outside an instance: {line!r}")
    if cur is not None:
        raise ValueError("unterminated instance block (truncated dump?)")
    return blocks

def parse_tree(lines: list[str]) -> list[tuple[str, list]]:
    root: list = []
    stack: list[tuple[int, list]] = [(-1, root)]
    for line in lines:
        if "\t" in line[:len(line) - len(line.lstrip())]:
            raise ValueError(f"tab indentation: {line!r}")
        indent = len(line) - len(line.lstrip(" "))
        if indent % 2:
            raise ValueError(f"odd indentation: {line!r}")
        depth = indent // 2
        while stack[-1][0] >= depth:
            stack.pop()
        if stack[-1][0] != depth - 1:
            raise ValueError(f"indentation jump: {line!r}")
        node = (line.strip(), [])
        stack[-1][1].append(node)
        stack.append((depth, node[1]))
    return root

def canon(node: tuple[str, list]) -> str:
    text, children = node
    sub = sorted(canon(c) for c in children)
    return "\n".join([text] + ["  " + l for s in sub for l in s.split("\n")])

def canon_instance(lines: list[str]) -> str:
    return "\n".join(sorted(canon(n) for n in parse_tree(lines)))

def instances(text: str, expected_count: int, kind: str = "Instance") -> frozenset[str]:
    blocks = split_blocks(text)
    if expected_count < 0 or len(blocks) != expected_count:
        raise ValueError(f"expected {expected_count} complete blocks, found {len(blocks)}")
    if any(k != kind for k, _ in blocks):
        raise ValueError(f"expected only {kind} blocks")
    return frozenset(canon_instance(lines) for _, lines in blocks)


def read(path: Path, count: int, kind: str = "Instance") -> frozenset[str]:
    # A missing file must never become an empty solution set.
    return instances(path.read_text(encoding="utf-8"), count, kind)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("expected", type=Path)
    parser.add_argument("actual", type=Path)
    parser.add_argument("--expected-count", required=True, type=int)
    parser.add_argument("--actual-count", required=True, type=int)
    parser.add_argument("--kind", choices=["Instance", "Counterexample"], default="Instance")
    args = parser.parse_args()
    try:
        expected = read(args.expected, args.expected_count, args.kind)
        actual = read(args.actual, args.actual_count, args.kind)
    except (OSError, UnicodeError, ValueError) as error:
        print(f"Invalid instance capture: {error}", file=sys.stderr)
        return 2
    if expected != actual:
        print(f"Instance sets differ: {len(expected - actual)} missing, {len(actual - expected)} unexpected",
              file=sys.stderr)
        return 1
    print("Complete instance sets match")
    return 0


if __name__ == "__main__":
    sys.exit(main())
