# String enumeration follow-up

[Issue #65](https://github.com/gsdlab/chocosolver/issues/65) reports a model with
one distinct instance whose string-valued siblings can be assigned in 8! ways.
The graph matcher removes renamed copies from the output, but previously Z3 still
had to search those assignments before reporting exhaustion.

Static sibling symmetry now compares inexpensive integer keys for strings. Each
literal in the model has its own rank; all other strings share one fallback rank.
The constraints order interchangeable slots without restricting the string domain.
Computed and unbounded strings remain supported, and exact graph comparison still
removes residual duplicates. This deliberately avoids general string ordering,
which previously made the `oclBench_b1` relational model much slower.

## Measurements

The baseline is the [reviewed benchmark stack](https://github.com/kbak/chocosolver/commit/54b7bbf4ba0fcab6ded0586e90195ceb290b8dd6).
The new build adds literal keys. Times below include JVM startup, frontend,
encoding and the requested search. Each cell is the median of three sequential
fresh-JVM trials on the Ryzen 9 9950X3D2 / WSL2 host, with Java 21, a 4 GiB heap,
a 32 MiB stack and a 15-second whole-process deadline. Workloads were randomized
within each repetition and build order was alternated. No local test suite or
build ran during the measurements; the host was not exclusively reserved.

| Workload | Before (s) | Literal keys (s) |
|---|---:|---:|
| Four string values, complete enumeration | 0.478 | 0.453 |
| Eight string values, complete enumeration | timeout >15 | 0.529 |
| Twelve string values, complete enumeration | timeout >15 | 0.856 |
| `oclBench_b1`, first instance | 0.630 | 0.655 |
| Dissertation Linux, first instance | 2.974 | 2.974 |
| Boolean 256, first instance | 0.731 | 0.755 |
| Eight integers, complete permutation enumeration | 0.453 | 0.453 |
| Complete Pareto front, 201 vectors | 1.309 | 1.309 |
| Five-objective phone, 32 vectors | 1.032 | 1.057 |
| Past operators 24, first trace | 0.579 | 0.579 |

Both timeout rows were censored in every baseline repetition. Every new string
trial returned exactly one instance and proved exhaustion. The benchmark runner
checks that complete count, so returning early cannot count as a speedup.
[Measurements](string-enumeration.csv) retain all repetitions and available phases.

The selected controls show no material slowdown. The largest median increase is
about 0.025 seconds, which is too small to distinguish reliably from variation on
this shared host. This does not establish performance for every string workload.
The earlier [backend comparison](performance-refresh.md) and
[review-fix report](review-fixes.md) remain unchanged.

## Correctness and remaining limits

Regressions cover the eight-value example, Pareto ties, escaped literals, and
computed strings absent from the literal table. An independent exhaustive Choco
comparison checks mixed string/integer sibling instances and their decoded
witnesses. Full local verification and packaged-backend checks pass.

The keys form a preorder: different strings outside the literal table share a key.
Those cases can still leave expensive permutations for the graph matcher, as can
the existing cutoff for generators that rename many incoming references. There
is no claim that arbitrary string graphs now enumerate efficiently. Temporal
identity rules and numeric semantics are unchanged.

`prepare.py` adds `enumerate-strings-4`, `enumerate-strings-8`,
`enumerate-strings-12` and `corpus-string-relations`; the standard benchmark runner
can select these alongside the existing controls. The relational source comes
from the pinned compiler corpus already used by the suite.
