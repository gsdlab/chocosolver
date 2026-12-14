# Backend performance after the frontend and solver changes

**Alloy build used in the main comparison:** Alloy 6.2.0 with the parser and
Pardinus patches from [Alloy PR #355](https://github.com/AlloyTools/org.alloytools.alloy/pull/355),
plus a locally built Release MiniSat library. These columns do not measure stock
Alloy 6.2.0, which remains the dependency used by normal Maven builds. The
[native-library comparison](#native-minisat-sensitivity) separates the bundled
and local MiniSat results; both use the patched Alloy code. For a stock-versus-patched
comparison on the archived Linux model, see the
[matched release comparison](../../../../../alloy/patches/results.md#matched-linux-release-comparison),
whose different timing boundary is described there.

The [review-fix follow-up](review-fixes.md) records the later enumeration fixes,
published case-study counts, and before/after regression measurements.

The large-model changes make Z3 and Choco practical on the dissertation's Linux
feature model. They do not make Z3 uniformly faster: Choco still wins the dense
integer and complete-front workloads, while Z3 wins the planted Boolean workload
and the longer temporal scenarios. Fixed Alloy completes substantially more of
the comparison when the static encoding and an optimized native solver build are
used.

## What changed

The performance commit caches frontend name/hierarchy lookups, indexes Z3 slots
and containment, specializes simple cardinalities, and constructs the solver for
tracked unsat cores only when requested. Choco now propagates changes through
indexed constraints and reuses cardinality witnesses. These changes remove
repeated frontend and encoding work; they do not change the agreed strict
expression definedness or binary64 semantics.

The Alloy candidate includes the parser and bundled Pardinus changes in
[Alloy PR #355](https://github.com/AlloyTools/org.alloytools.alloy/pull/355).
The main comparison also uses a local Release MiniSat build. Its effect is
measured separately below; it is not part of that PR.

## Matched comparisons

Times are medians of three sequential, randomized, fresh-JVM trials on the same
Ryzen 9 9950X3D2 / WSL2 host with Java 21, a 4 GiB Java heap and a **32 MiB stack**.
The host was not reserved exclusively. Small timing differences are not decisive.
The broad run uses a 15-second whole-process deadline. After an inconclusive
trial, further repeats of that case/backend are skipped; every completed trial
is retained in the [comparison data](performance-refresh.csv). Timeouts and
capacity failures are not completion times or UNSAT answers.

All backends receive the same resolved input, declaration scopes, and signed
integer range. Timings include startup, frontend, encoding and the requested
search/decoding. The static Alloy column additionally includes external Clafer
compilation of the shared explicit IR. The temporal column uses the Java temporal
encoding, including for static inputs. These are separate paths, not equivalent
implementations with a solver switch.

Alloy uses MiniSat, partial-instance inference enabled, symmetry 20, forbidden
overflow, and no decomposition. Temporal trials use an explicitly selected exact
length, not Alloy's default search through all lengths up to the bound. The
cycle workloads have independently known SAT/UNSAT outcomes at their period and
one state below it.

| Workload | Z3 | Choco | Patched Alloy static | Patched Alloy temporal |
| --- | ---: | ---: | ---: | ---: |
| Planted Boolean model, 256 variables | 0.71 s | 8.94 s | 1.96 s | 2.17 s |
| Dissertation eShop (`REAL-FM-4`) | 0.55 s | 0.58 s | 1.11 s | 1.31 s |
| Dissertation OCL family (`b1`) | 0.63 s | 0.71 s | 0.93 s | 1.31 s |
| 64-value permutation | 0.55 s | 0.40 s | 10.31 s | 8.80 s |
| Dense integer system, 64 variables | >15 s | 0.58 s | >15 s | capacity limit |
| Complete 201-vector Pareto front | 1.33 s | 0.60 s | — | — |
| Published phone, five-objective complete front | 1.06 s | 0.66 s | — | — |
| 32-state cycle, bound 32 (SAT) | 4.58 s | — | — | 10.45 s |
| 32-state cycle, bound 31 (UNSAT) | 4.43 s | — | — | 9.91 s |
| 24 nested past operators, bound 4 | 0.58 s | — | — | >15 s |

A dash means the backend/mode is not compared by this harness. In particular,
Alloy optimization is not measured; this is not a claim that other Alloy tools
cannot optimize. The full comparison also includes published configuration
models, smaller bounds, enumeration, integer-width sweeps and numeric capability
checks. The binary64 model is rejected by the external static compiler, rather
than being a successful Alloy solve.

## Isolating the performance commit

The preserved build before the performance commit and the current build were
run with the same heap, stack, input, timing boundaries and search requests.
Only Z3 and Choco are used here, so Alloy/native changes cannot explain the
before/after differences.

| Workload | Z3 before | Z3 after | Choco before | Choco after |
| --- | ---: | ---: | ---: | ---: |
| Planted Boolean model, 256 variables | 0.83 s | 0.71 s | 11.86 s | 8.94 s |
| Dissertation eShop (`REAL-FM-4`) | 0.83 s | 0.55 s | 1.03 s | 0.58 s |
| Dissertation OCL family (`b1`) | 0.65 s | 0.63 s | 0.71 s | 0.71 s |
| Complete 201-vector Pareto front | 1.28 s | 1.33 s | 0.60 s | 0.60 s |
| Dense integer system, 64 variables | >15 s | >15 s | 0.58 s | 0.58 s |
| 32-state cycle, bound 32 (SAT) | 5.39 s | 4.58 s | — | — |

The eShop improvement is clear in both backends, and the longer temporal case
also improves. No large slowdown appeared in these controls. Z3's complete-front
median increases from 1.28 to 1.33 seconds, about 4%; these short runs on a shared
host do not establish a significant regression or prove its absence.

## Linux and the stack limit

| Linux pipeline | Total | Frontend | Encoding | Search and decoding |
| --- | ---: | ---: | ---: | ---: |
| Fresh Clafer → Z3 | 2.90 s | 1.30 s | 1.06 s | 0.24 s |
| Fresh Clafer → Choco | 4.94 s | 1.31 s | 3.32 s | 0.14 s |

These are repeated successful runs with the enlarged stack and a 30-second
whole-process budget. Startup is included in total time, and medians of individual
phases need not add to the median total. The earlier pre-performance build had
exceeded a two-minute budget in encoding; it is retained in the
[earlier Linux investigation](alloy-follow-up.md).

The separate archived-Alloy diagnostic takes **14.61 seconds**, comprising about
9.70 seconds parsing/setup and 4.75 seconds translation/search, plus startup.

The Java temporal Alloy encoding initially overflowed the default stack.
Increasing the stack to 32 MiB removed that error, but the translation then
exceeded Kodkod's tuple-index capacity: 6,802 universe atoms with ternary
relations. Additional stack or heap cannot remove that representation limit.

The fresh static pipeline exceeded its 90-second budget in the external Clafer
compiler, before Alloy parsing or solving. Separately, the archived static Alloy
model completes with a required nonempty Linux root. That measurement includes
Alloy parsing/translation/solving but excludes Clafer compilation and uses the
archived encoding/scopes. It cannot be ranked directly against the fresh Z3 and
Choco pipeline. Nor can it be compared directly with the 2013 dissertation time,
whose exact timing boundary is unknown.

## Native MiniSat sensitivity

Both native variants below contain the same Alloy/Pardinus patches. The candidate differs
only in the packaged Linux MiniSat library. The supplemental bundled-library runs
use a 20-second deadline; the main Release-library runs use 15 seconds.

| Workload | Static, bundled | Static, Release | Temporal, bundled | Temporal, Release |
| --- | ---: | ---: | ---: | ---: |
| Planted Boolean model, 256 variables | 2.64 s | 1.96 s | 2.12 s | 2.17 s |
| 64-value permutation | >20 s | 10.31 s | >20 s | 8.80 s |
| 32-state cycle, bound 32 (SAT) | — | — | 10.55 s | 10.45 s |

This supports treating native build configuration as a material benchmark
variable, consistent with the concern in
[Alloy issue #352](https://github.com/AlloyTools/org.alloytools.alloy/issues/352).
The local build uses the AlloyTools MiniSat source; the bundled binary's exact
source revision was not independently established. This therefore measures two
binary distributions, not a controlled compiler-flag-only experiment. The
replacement passed independent small-CNF witness/enumeration checks and the
Alloy/temporal regression checks used for this comparison.

## Correctness and remaining work

The existing test suite passes. Generated expected outcomes and completed Pareto
fronts agree. The benchmark nevertheless found one unresolved cross-backend
conformance discrepancy: **eShopTaxRulesDead is SAT in Z3 and both Alloy encodings,
but UNSAT in Choco**. The declaration scopes agree. Both the old and new Choco
builds return UNSAT, including with basic optimization and symmetry settings,
when using the current fast frontend. The complete preserved older frontend/Choco
pipeline also returns UNSAT under the same bounds. This predates the performance
commit; its root cause has not been isolated. The model is excluded from performance rankings,
and the agreement check deliberately continues to flag it.

The dense 64-variable integer model reaches Z3 search after about 0.55 seconds
of frontend and encoding. Separate 10-second solver probes with the default
solver, QF_LIA, an explicit simplify/solve-eqs/SMT pipeline, and arithmetic solver
2 all return UNKNOWN due to timeout. The default probe spends its budget in
arithmetic processing with many tableau pivots and modest Z3-reported memory;
this is not a stack-limit failure. No solver defaults were changed on this evidence.

With a longer budget, the unchanged production Z3 backend does solve this case:
**38.94 seconds total**, including **38.34 seconds in search**, in one diagnostic
run with a 60-second deadline. This is not a repeated median and does not replace
the censored 15-second comparison. Choco takes about 0.58 seconds end to end,
including only about 0.008 seconds in search. The remaining gap is therefore
arithmetic search performance, not simply insufficient stack or a failed encoding.

The 32-state Z3 cycle spends about 3.5 seconds encoding and 0.75 seconds searching.
Sharing/reducing temporal encoding remains a distinct opportunity from tuning
integer search. Choco's planted Boolean case spends about 8.2 seconds searching,
while Z3 spends about 0.02 seconds there. A backend choice should follow the
constraint structure and required capabilities, not feature count alone.

The next development priorities are to isolate the Choco tax-rules discrepancy,
address Z3's dense integer search, and reduce temporal encoding cost. Keep the
current backend defaults for the shared static fragment until a broader workload
justifies changing them. Static real/double models now select Z3 because Choco
does not support those types; the follow-up explains that capability choice.
