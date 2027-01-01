# Alloy regression investigation

The large Linux translation slowdown is already present in Alloy 6.0. Two
source patches recover most of that cost and also reduce an older parser
bottleneck. They preserve the input constraints, scopes and solver options.
The patches remain an isolated candidate; normal Maven builds still use the
published Alloy dependencies.

These experiments freeze the Clafer frontend used for the initial comparison.
Subsequent frontend, Z3 and Choco-solver optimizations supersede the old integrated
Linux timeout results. They do not change the archived Alloy-file comparison
or the paired attribution of the two upstream patches. The
[latest backend comparison](../../solver/src/test/benchmark/backends/performance-refresh.md)
uses the newer shared frontend and patched Alloy, and reports the native MiniSat
build comparison separately. Use it for current cross-backend timings.

## Matched Linux release comparison

These runs use the same archived Linux Alloy model, containing 6,784 features
and 6,058 constraints. A fact requires the otherwise optional root to be
nonempty. MiniSat, symmetry 20, Skolem depth 0, 4-bit integers, forbidden
overflow and disabled partial-instance inference are fixed. Each release uses
its bundled native MiniSat. There is no Clafer compilation in these timings.

| Release | Parse/setup | Translation and first result | Total in driver |
| --- | ---: | ---: | ---: |
| 4.2, available 2015 distribution | 42.11 s | 4.33 s | 46.44 s |
| 5.1.0 | 42.27 s | 4.12 s | 46.39 s |
| 6.0.0 | 41.77 s | 93.95 s | 135.72 s |
| Published Maven 6.2.0 | 43.47 s | 94.53 s | 138.00 s |
| Patched Maven 6.2.0 | 9.62 s | 4.83 s | 14.35 s |

The patched row reports medians of three trials; the release baselines are
single controlled trials. Each timing column is summarized independently.
Patched whole-process times range from 14.41 to 14.76 seconds, including JVM
startup and the runner's exit-detection delay. The stock 6.2 process took
138.17 seconds. See the [phase measurements](linux-versions.csv).

All runs produce a nonempty satisfying configuration. The patched and stock
6.2 runs have identical CNF sizes: 83,738 variables and 125,095 clauses.
Alloy 6.0 produces those sizes too; 5.1 produces a smaller CNF. The measured
6.2 delay is overwhelmingly before the CNF callback, not in the SAT search.
Matching sizes and SAT status are useful guards, not a proof of equivalence.

The machine is an AMD Ryzen 9 9950X3D2 with Linux/WSL2 and Temurin Java 21;
Linux runs have a 4 GiB heap cap. Trials use fresh JVMs without JIT warmup;
OS caches remain shared. Benchmark jobs are sequential, but the host is not
reserved exclusively. These are current-machine release comparisons.
The dissertation's 8.935-second Linux result used 2013 hardware and an unknown
timing boundary, so it is not a matched speedup baseline.

## What changed

Alloy 6 introduced temporal analysis through Pardinus. In its symbolic-bound
resolution, even non-temporal expressions are evaluated by constructing a
complete one-state temporal instance for every lower/upper-bound evaluation.
That copies all relation mappings and their tuples repeatedly.

A Java Flight Recorder profile of the stock Linux run concentrates execution
samples in `PardinusBounds.resolve`, `TemporalInstance` construction and
`stateIdomify`. The symbolic-bound patch evaluates expressions without temporal
operators directly and supplies only referenced relation mappings. It retains
the full universe and integer bounds, and preserves complement/reification
precedence. Bounds with temporal operators use the original path. A bounds-only
pilot reduced translation and first-result time to 4.66 seconds while parsing
still took 41.51 seconds.

The parser's name resolution separately scans every signature's fields for
each lookup. This cost is already visible in Alloy 4 and 5; it is not a new
Alloy 6 regression. A field-name index, active only after fields are resolved
and only until parsing returns, reduces this phase to about 9.6 seconds.
The [patch notes and semantic conditions](README.md#changes-and-semantic-conditions)
link the relevant upstream code and temporal integration commit.

## Inference-enabled eShop

On the same generated static `REAL-FM-4` Alloy file, with inference enabled,
8-bit integers, MiniSat and a 4 GiB heap, stock 6.2 takes 24.92 seconds of
whole-process time. The patched median is 1.06 seconds, with a range of
1.06–1.14 seconds. Translation and first result fall from 24.45 to 0.58 seconds.
The stock row is one matched trial; the patched row has three.
Both are SAT with 2,100 CNF variables and 2,916 clauses.

This variant has 291 clafers; it is not the dissertation's 287-feature eShop
row. Partial-instance inference repeatedly resolves symbolic bounds during
approximation, magnifying the same cost. The patch helps with inference both
on and off; no production default is changed.

## Temporal and small-model controls

The [small-model comparison](small-models.csv) reports three trials per case,
using a 1 GiB heap and a 15-second whole-process deadline. Inference is disabled
and temporal cycles use exact lengths. Static Clafer compilation, when used,
is included. SAT/UNSAT outcomes and CNF sizes match stock across these controls.

| Workload / encoding | Stock median | Patched median |
| --- | ---: | ---: |
| eShop / temporal at one state | 2.50 s | 1.34 s |
| eShop / static | 1.39 s | 0.86 s |
| Boolean 256 / temporal at one state | 2.12 s | 1.49 s |
| Boolean 256 / static | 2.80 s | 2.72 s |
| 16-state cycle, bound 15, UNSAT | 1.49 s | 1.44 s |
| 16-state cycle, bound 16, SAT | 1.56 s | 1.56 s |
| 32-state cycle, bound 31, UNSAT | 9.37 s | 9.14 s |
| 32-state cycle, bound 32, SAT | 10.51 s | 10.22 s |

The cycle differences are small enough that these trials do not establish a
meaningful temporal performance improvement. The patches target avoidable
translation and lookup work; they do not make all SAT instances easier.

## Broader regression comparison

A second experiment pairs stock and patched fresh-JVM runs in randomized order
on published allocation, ACC and phone examples, dissertation car and family
models, Boolean constraints, permutations, pigeonholes, queens, linear systems,
traffic lights, exact temporal cycles and past operators. Static models use
both compiler encodings, and every case runs with inference enabled and disabled.
Each conclusive configuration has three pairs, with a 1 GiB heap and a
12-second whole-process deadline. Repetitions of an identical inconclusive pair
were curtailed; existing completed trials were retained.

The [paired results](paired-regression.csv) show matching SAT/UNSAT outcomes and
CNF sizes in all conclusive comparisons. The car4d cases time out in both builds
and cannot establish equivalence. No conclusive configuration crosses the
screening threshold of a median slowdown above both 20% and 100 ms, or an
observed peak-memory increase above both 25% and 64 MiB. These are investigation
thresholds, not statistical confidence bounds or guarantees on untested workloads.
One allocation trial had a slower patched outlier. A separate
[five-pair follow-up](allocation-recheck.csv) gives medians of 5.620 seconds
for stock and 5.621 seconds for patched. Stock ranges from 5.569 to 5.622 seconds;
patched ranges from 5.544 to 5.975 seconds. The earlier 9.21-second outlier
did not recur; the new observations do not support a systematic slowdown.

The official Alloy distribution's bundled model corpus also produces identical
parser snapshots: declarations, field types and bounds, function bodies, facts,
commands, and parse errors. The one rejected standalone library input is rejected
identically by both builds. This includes the temporal examples and imported
libraries; it does not replace solving or enumeration checks.

## Upstream validation

The fixes apply directly to [current upstream Alloy](https://github.com/AlloyTools/org.alloytools.alloy/tree/ed89fdb16c58aea17a55e312c44f99e31aa63ee1):
the two edited source files match those in the published Maven sources.
The complete upstream Gradle build and its enabled tests pass on Java 17,
both before and after applying the changes. The added semantic regression tests
also pass in that build. The upstream tests use its existing SAT4J default
factory, avoiding discovery of optional solvers that are absent from its
module-level test classpath.

Alloy disables JUnit in its bundled Pardinus module. To cover that gap, concrete
test classes from [Pardinus's own suite](https://github.com/haslab/Pardinus/tree/d3e7aeac73d052a28cff7f5946c85f745e3ad14c/src/test/java/kodkod/test)
were invoked directly against both upstream builds. A test-only compatibility
copy migrates old SAT-factory names to registered factories; assertions and
problem formulas are unchanged. Symbolic-bound resolution, symbolic symmetry,
reification, temporal translation, past unrolling, slicing, enumeration,
integer/overflow behavior and the applicable solver tests agree.
No new or changed assertion failures were found.

This is **not an all-green result for the legacy Pardinus suite**. Both builds
have the same old hotel run-count assertion failure. Unavailable Electrod/SMV
backends and removed native-solver options also prevent some legacy cases from
running as originally configured. Bounded Glucose temporal identities were
additionally run on their own, excluding only the unavailable external-solver
parameter rows, and pass in both builds. The proof-core stress class initially reached a 45-second runner deadline.
Repeating the complete class with a five-minute budget passes in both builds:
285.94 seconds for stock and 295.50 seconds for patched. The initial timeout
is therefore resolved, not counted as successful validation. External-solver
and removed-API cases remain unverified; shared baseline failures are not
semantic proofs.

The [upstream example benchmarks](upstream-benchmarks.csv) use the authored
Alloy commands and scopes from its bundled address-book, filesystem, list,
Dijkstra, messaging, spanning-tree, handshake, garbage-collection, buffer,
trash and leader examples. Inference is tested both on and off. Pardinus's jobs,
filesystem, ring, hotel and Dijkstra examples run both monolithically and with
decomposed solving. Monolithic runs explicitly merge both bound partitions;
decomposed runs retain the two-part representation. A dedicated process exits
after recording its first result, since decomposed workers can otherwise keep
the JVM alive after solving.

All configurations finish conclusively within their 15-second budgets and
agree on SAT/UNSAT and CNF sizes. Three adjacent randomized stock/patched pairs
per configuration use Java 17, MiniSat and a 1 GiB heap. No configuration exceeds
the same material-slowdown screen used above. Whole-process exit polling can
add up to roughly 50 ms, so the CSV also retains the finer JVM phase timers.
Small subsecond timing differences are not evidence of a solver-speed change.

Before upstream submission, the unavailable external-solver coverage and the
legacy baseline failures should be disclosed and, where possible, exercised
in the maintainers' supported environment. The current results justify review
of the changes; they do not guarantee behavior on every model or platform.

## Review follow-up

The corrected source changes and standalone reproducer are submitted in
[draft PR #355](https://github.com/AlloyTools/org.alloytools.alloy/pull/355).

Independent review identified a compatibility difference in the initial static
fast path. A conditional symbolic bound containing a built-in relation predicate
on a mutable relation was accepted, although the original temporal evaluator
rejects it. The corrected patch invokes the original translator's predicate
validation during relation collection. This preserves the existing rejection for
acyclicity, functions and total ordering, including mutable predicate arguments;
ordinary mutable relational expressions remain supported.

The parser cleanup excludes metadata fields from the ordinary-field index,
avoids allocating empty fallback result lists, and skips inaccessible private
signatures during fallback lookup. It leaves index lifetime and candidate order
unchanged. Added checks cover non-exact bounds' extra constraints exhaustively
on a small universe, nested differences, temporal splitting/merging, defined
fields, appended facts, private transitive imports, metadata-name collisions,
and field lookup after failed resolution.

The corrected candidate passes the complete upstream build and Clafer's Alloy
integration checks. The expanded semantic tests pass against both stock Alloy
and the corrected build; the mutable-predicate test fails on the initial patch,
confirming it detects the compatibility defect. Parser snapshots of the upstream
examples agree. Targeted Pardinus checks have matching results, including the
same unavailable Electrod/NuSMV cases; those cases remain unverified.

The [review benchmark comparison](review-benchmarks.csv) repeats the upstream
examples against stock Alloy, the initial patch and the corrected patch. Results
and CNF sizes agree, and no corrected configuration exceeds the material-slowdown
screen relative to either earlier build. The [large-model recheck](review-large-models.csv)
compares the two candidate versions under the original Java 21 settings. Linux
whole-process medians are 14.43 seconds before the correction and 14.58 seconds
afterward; eShop remains about 0.91 seconds in both. Neither case crosses the
time or memory regression screens. These measurements preserve the earlier
performance conclusion without claiming that small timing differences matter.

For a smaller reproducer, a generated Alloy model with 1,000 independent lone
signatures, each with one empty self-reference field, takes 3.14 seconds to parse
and find a first instance in stock upstream Alloy and 0.95 seconds with the
corrected patch. Both produce SAT with 3,003 variables and 4,002 clauses. A direct
Pardinus example resolving 1,000 symbolic copies of the same singleton relation
reduces resolution time from 1.46 seconds to 0.069 seconds; it checks the resulting
bounds and never invokes a SAT solver. These are medians of three fresh-JVM
Java 17 runs with a 1 GiB heap. The generated Alloy workload uses MiniSat,
symmetry 20, Skolem depth 0 and disabled partial-instance inference.

A separate probe also exposes an existing failure when merging unresolved
symbolic bounds containing difference expressions and then resolving temporal
bounds: complement rewriting creates a mapping whose opposite bound is absent.
Both stock and patched builds fail. This is recorded as a pre-existing Pardinus
issue, not treated as passing coverage or folded into the performance correction.

The larger proposed optimizations remain separate follow-ups: indexing during
field declarations, avoiding full complement-map scans, and sparsifying the
temporal evaluation path. They require additional measurements and invariants
around declaration order, shared/cloned symbolic maps, and temporal expansion.
In particular, changing complement/reification precedence or skipping entries
based only on map size is not justified by the present tests.

## Remaining limits

A single patched boundary pilot still times out at 15 seconds for the
64-value permutation in both encodings. The 64-variable linear case reaches
an Alloy capacity limit in the temporal encoding and times out in the static
encoding. At 12-bit width, the selected fixed-domain model reaches a capacity
limit in the temporal encoding and a stack limit in the static encoding.
These inconclusive cases cannot establish semantic agreement or successful
scalability, and remain separate from the feature-model regression.

The source patches belong upstream in Alloy/Pardinus. The candidate builder
and semantic tests have no Z3 dependency; the benchmark runner used for the
measurements comes from the broader backend benchmark work. Adopting the fixes
by default requires an upstream release or a maintained patched dependency.
