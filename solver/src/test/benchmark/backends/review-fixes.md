# Z3 review fixes: distinct results and performance

The review fixes remove renamed copies of static instances and equivalent temporal
lassos. They also make large or infinite primitive enumeration explicit at the CLI,
route static real/double models to Z3, and explain strict definedness for optional
attributes. The integer, real and binary64 semantics are unchanged.

This follow-up checks the completed PR stack against the previously published
stack. The [earlier comparison](performance-refresh.md) remains the full comparison
with patched Alloy; Alloy's implementation was not changed by these review fixes.

## Published optimization examples

These models come from the pinned
[ClaferCaseStudies sources](https://github.com/gsdlab/ClaferCaseStudies/tree/034a07892a29803a94289f1b51491fd467a340c0/PlainClafer/PreviousWork).
The runner migrates legacy primitive-reference colons to arrows and retains each
model's integer bounds and companion scope file. Both backends enumerate all
optimal instances, with printing disabled. Output counts are reported separately;
they need not equal the number of distinct instances.

| Model | Z3 outputs | Choco outputs | Z3 (s) | Choco (s) |
|---|---:|---:|---:|---:|
| Driver | 6 | 6 | 9.083 | 5.124 |
| Presentation | 3 | 3 | 3.020 | 7.879 |
| Data-center TSAP | 1 | 1 | 0.665 | 0.615 |
| Data-center SSAP | 2 | 2 | 0.715 | 0.565 |
| Data-center ISAP | 192 | 192 | 1.717 | 0.865 |
| Two windows | 5 | 5 | 7.278 | 2.469 |
| Data-center WSAP (follow-up) | 86 | 226 | 1.567 | 0.966 |

Times are medians of three sequential, randomized, fresh-JVM trials on the same
Ryzen 9 9950X3D2 / WSL2 host, using Java 21, a 4 GiB heap and a 32 MiB stack.
They include startup, frontend, encoding and complete enumeration. The host was
not reserved exclusively. No test suite ran concurrently with these trials.
The deadline was 120 seconds per trial. The original rows use the reported expected counts
from [issue #59](https://github.com/gsdlab/chocosolver/issues/59). WSAP was added
later on `release-0-6-1` at `8776196a`, with the same measurement settings;
[its measurements](wsap-conformance.csv) are separate from the historical rows.

WSAP is covered by a [separate conformance check](wsap-conformance.md): Z3 emits
86 optimal instances and Choco emits 226, all at `total_free = 1`. Independent
assignment enumeration and decoded-witness checks show that these represent the
same 86 distinct allocations; Choco retains renamed copies of identical services.

The old Z3 output counts included duplicates, so a shorter complete-enumeration
run does not by itself measure a solver speedup: the requested result contract
has changed. In particular, the two-window case now finishes with 5 distinct
optimal instances. [Case measurements](review-cases.csv) retain all repetitions.

`review-cases.py` reproduces this comparison from a local checkout of the linked
ClaferCaseStudies revision. It takes `--source`, a fresh `--output` directory,
and optionally `--jar`, `--repeats` and `--timeout`. It keeps model sources in the
result directory and fails if a reported count is not reproduced. The published
models are not copied into this repository.

## Before/after controls

These controls use the existing benchmark driver and prepared inputs with matched
integer bounds and declaration scopes. Each trial starts a fresh JVM with the
same heap and stack as above and a 30-second whole-process deadline. Trials are
sequential and randomized within each run; before and after runs alternate order
across three repetitions. The earlier build is the [published stack before the review fixes](https://github.com/kbak/chocosolver/commit/53284ebbd5e2af16dafacfd69df6d0848f406706).
The new build includes the [static, temporal and performance fixes](https://github.com/kbak/chocosolver/commit/1d9bd557374df8abc3aa1787b2eb4896bf7140d4).

| Workload | Z3 before (s) | Z3 after (s) | Choco before (s) | Choco after (s) |
|---|---:|---:|---:|---:|
| Dissertation Linux, first instance | 2.671 | 2.949 | 4.865 | 4.79 |
| Dissertation car feature model, first instance | 0.554 | 0.579 | 0.604 | 0.579 |
| Dissertation eShop feature model, first instance | 0.604 | 0.63 | 0.68 | 0.655 |
| Boolean 256, first instance | 0.705 | 0.756 | 9.058 | 8.834 |
| Permutation 64, first instance | 0.529 | 0.529 | 0.378 | 0.403 |
| Dense integer 24, first instance | 0.604 | 0.604 | 0.453 | 0.453 |
| Complete Pareto front, 201 vectors | 1.259 | 1.309 | 0.579 | 0.579 |
| Five-objective phone, 32 vectors | 1.032 | 1.057 | 0.63 | 0.63 |
| 32-state cycle, bound 31 (UNSAT) | 4.257 | 4.081 | — | — |
| 32-state cycle, bound 32 (SAT) | 4.433 | 4.383 | — | — |
| Past operators 24, first trace | 0.554 | 0.579 | — | — |

The controls caught a large-model regression in the initial symmetry setup:
recursive hashing of slot and declaration records made Linux take 28.63 seconds.
Using slot IDs and declaration identity removes that work without changing the
symmetry constraints. The final median is **2.949 seconds for Z3**, compared with
**2.671 seconds before** and **4.790 seconds for Choco**.

There is still a measured Linux overhead of 0.278 seconds (about 10%), mostly in
encoding. This is disclosed rather than described as regression-free. The other
Z3 controls remain close to their earlier timings; the largest increase is about
0.05 seconds. Choco's controls are also close to their earlier timings. All
selected feasibility outcomes and complete Pareto fronts agree. The remaining
cost and the separate dense-integer and temporal-encoding limitations should
inform further optimization; these results do not justify a universal backend
ranking.

The [control measurements](review-controls.csv) include frontend, encoding and
search times, output counts and exhaustion status. Small timing differences on
this shared host are not evidence of a regression or its absence.

The eight-element permutation enumeration is intentionally separate from the
timing table: old Z3 returned its first 10 renamed assignments in 0.453 s
without exhausting search; new Z3 returns the sole distinct instance and proves
exhaustion in 0.453 s. Choco also returns one instance. This is a
correction to the output contract, not a like-for-like speedup claim.

## Correctness boundaries

Small exhaustive comparisons check complete distinct static solution sets against
Choco, then independently check decoded witnesses. Choco itself can emit renamed
copies on some reference graphs, so comparison uses an independent brute-force
renaming oracle rather than assuming raw counts are equal. The witness checker
retains every source and pinning constraint, chooses witness identities before
searching source references, and tries two Choco symmetry strategies within its
existing budget. It fails if neither establishes a result. Mutation
checks reject wrong primitive values, parent partitions and reference targets.

Temporal tests compare complete small behavior sets with Alloy. Independent word
comparisons check lasso normalization, while identity tests distinguish keeping an
instance alive from replacing it. One global identity bijection is used across
all states. Repeated states with different futures are not collapsed.

The selected controls do not prove that every workload is regression-free. Dense
integer search and temporal encoding remain optimization opportunities. The
pre-existing Choco tax-rules discrepancy was subsequently resolved by the
[empty disjoint domain correction](choco-disjoint-quantifiers.md); the historical
comparison still excludes it from rankings. Automatic selection changes only for static
real/double models that Choco cannot encode; shared static models still use Choco
and temporal models still use Alloy unless a backend is selected explicitly.
