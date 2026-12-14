# Correcting the Alloy comparison

**Historical follow-up:** see the [latest performance comparison](performance-refresh.md)
for current Z3, Choco and patched-Alloy timings, successful Linux runs, and remaining
issues. It supersedes overlapping backend results and development priorities below;
this report retains the earlier configuration and Alloy-version investigation.

The original benchmark overstated Alloy's weaknesses. It used the temporal
encoding for static models, retained an expensive Alloy 6 preprocessing option,
and compared different trace-search strategies. Those timeouts do not establish
a feature-count limit or a general advantage for Z3. The investigation also
found a substantial translation regression between Alloy releases and frontend
alternative expansion that exhausted memory before any backend ran.

## The dissertation is a useful reference, not a matched timing baseline

Table 6.1 of [Bąk's dissertation, pp. 83–84](https://uwspace.uwaterloo.ca/bitstreams/fe498b08-4ee2-4247-9f2e-c1b3fc67d0ee/download#page=97)
reports 8.935 seconds for Linux: 6,784 features and 6,058 constraints. The stated
machine was a 2.4 GHz Core 2 Duo laptop with 8 GB RAM, running Linux and MiniSat.
The text identifies Alloy-to-CNF translation as the bottleneck and describes
SAT solving as taking at most hundreds of milliseconds.

The precise historical timing boundary is unknown; the author no longer recalls
whether loading and compilation were included. We therefore retain parsing,
translation and solving separately, and use comparisons on today's machine to
identify version changes. The selected `REAL-FM-4` eShop variant has 291 clafers;
it must not be identified with the dissertation's 287-feature eShop row.

## What was wrong with the configuration

The compiler's [static Alloy generator](https://github.com/gsdlab/clafer/blob/6ca00eae77186514f344f2317b45441d37b5b069/src/Language/Clafer/Generator/Alloy.hs)
still implements `one`/`lone` signature and containment optimizations. The
benchmark bypassed it by using the Java temporal generator at one state. The
new `alloy-static` comparison sends the common resolved IR through the static
compiler and applies the same declaration bounds and integer width. Its
external compiler startup and rechecking are included in end-to-end time.

Alloy 6's optional `inferPartialInstance` optimization is another substantial
cost on nested feature models. Profiling the eShop case found repeated
`Simplifier.simplify_in` → `A4Solution.approximate` → `PardinusBounds.resolve`
calls. The [implementation](https://github.com/AlloyTools/org.alloytools.alloy/blob/v6.2.0/org.alloytools.alloy.core/src/main/java/edu/mit/csail/sdg/translator/A4Solution.java)
clones and resolves bounds for each approximation. Disabling inference reduced
the observed Alloy-only eShop run from roughly 24 seconds to 1.2 seconds.
This option is a heuristic: disabling it is not a universal improvement.

The options sweep covered MiniSat, MiniSat Prover, Glucose and SAT4J; symmetry
settings 20 and 0; Skolem depths 0 and 1; and parallel decomposition. Changing
the SAT engine did not cure the translation-heavy cases. Parallel decomposition
did not finish the selected pilot workloads within the deadline. These are
observations about this sample, not recommendations for every Alloy model.
The [option pilot measurements](alloy-options-pilot.csv) retain each outcome
and configuration. Each is a single run with a 15-second deadline, before the
frontend fix; they are diagnostic evidence rather than a ranking of SAT engines.

For a 32-state cycle, the default temporal run had only reached lengths 18–19
when the deadline expired. A single exact-length run avoids repeating shorter
checks. The generated cycle has an independently known period, so bounds N−1
and N provide UNSAT and SAT controls for this experiment. The benchmark now
records the actual command and distinguishes this setting from searching 1..N.

## Corrected small-model comparison

These are medians of three sequential, randomized, fresh-JVM runs, with a 1 GiB
heap and a 15-second whole-process deadline. Alloy uses MiniSat, symmetry 20,
Skolem depth 0, no decomposition, inference disabled, and exact lengths for the
temporal cycle cases. Overflow remains forbidden. The static and temporal
encodings are separate columns; external static compilation has additional cost.
The host is the same Ryzen 9 9950X3D2, Linux/WSL2 and Java 21 environment as the
original experiment. The reruns include the frontend fix below. Benchmark jobs
did not overlap, but the machine was not reserved exclusively for benchmarking.
The [corrected measurements](alloy-follow-up.csv) include timing ranges, phases,
memory observations and the separate Linux timeouts. All small-model trials
completed, agreed across backends, and matched known SAT/UNSAT controls.

| Workload | Z3 | Choco | Alloy static | Alloy temporal |
| --- | ---: | ---: | ---: | ---: |
| 256-feature planted Boolean model | 0.83 s | 11.23 s | 2.80 s | 2.12 s |
| eShop `REAL-FM-4` | 0.86 s | 1.08 s | 1.39 s | 2.50 s |
| 16-state cycle, bound 16, SAT | 1.18 s | — | — | 1.56 s |
| 16-state cycle, bound 15, UNSAT | 1.06 s | — | — | 1.49 s |
| 32-state cycle, bound 32, SAT | 6.33 s | — | — | 10.51 s |
| 32-state cycle, bound 31, UNSAT | 5.85 s | — | — | 9.37 s |

The temporal difference is considerably smaller than the initial comparison
suggested. At 32 states Z3 also used about twice the observed process memory of
Alloy. Z3's win on the planted Boolean workload remains meaningful against
Choco, but the Alloy comparison no longer supports the earlier timeout-based
argument. The 64-value permutation still timed out in both Alloy encodings in
the solver-option pilots; that is a different workload from a Boolean feature
model.

## The Linux version comparison

Both releases read the same archived `.als` file, with a fact requiring a
nonempty `Linux_Kernel_Configuration`. The archived root is `lone`; accepting an
empty root would not demonstrate a usable configuration. Both use Java 21,
a 4 GiB heap, 4-bit integers, the original declaration scopes, forbidden
overflow, symmetry 20, and each release's bundled MiniSat. No Clafer compilation
is included in this table.

| Release / inference | Parsing and setup | Translation and first result | Outcome |
| --- | ---: | ---: | --- |
| Alloy 4.2 / on | 42.59 s | 4.50 s | SAT, nonempty root |
| Alloy 4.2 / off | 42.11 s | 4.33 s | SAT, nonempty root |
| Alloy 6.2 / off | 43.47 s | 94.53 s | SAT, nonempty root |

The 4.2 inference-on row is a median of repeated runs; the other rows are
diagnostic runs. The available [official 4.2 distribution](https://alloytools.org/download.html)
is dated February 2015 and is not asserted to be the exact 2013 thesis binary.
MiniSat binaries can differ between releases, but almost all of the measured
gap occurs before the SAT call: the Alloy 6 run took about 0.09 seconds from
its CNF callback to the first result. That interval includes result construction,
so it is not a pure SAT timer. An earlier Alloy 6 pilot also took about
96 seconds in translation and first-result work; the table uses the repeat
with no overlapping benchmark job. The [version measurements](alloy-linux-versions.csv)
retain the separate phases, root witness and CNF sizes.

This points to an Alloy translation regression, not an inherent inability to
solve thousands of features. Parser time is large in both releases and is a
separate issue. The original `.cfr` also exceeded a two-minute compilation
budget in the current Haskell compiler; the precompiled Alloy results must not
be presented as measurements of that full pipeline.

## Frontend hardening and remaining work

The Java frontend initially exhausted 4 GiB on Linux before reaching a solver.
Presence coercion duplicated identical typed expressions, and navigation allowed
an implicit Boolean alternative to continue through `.parent` as an empty
clafer type. Long nested constraints formed Cartesian products of those
alternatives. The fix removes identical presence derivations while preserving
their order and rejects Boolean navigation. Regression coverage checks long
nested shorthand against explicit presence tests, including capture mode, and
checks that a captured Boolean cannot be navigated.

After the fix, the Linux frontend completes in about 29 seconds. Both Z3 and
Choco then reach the 120-second whole-process deadline during encoding, before
search, with a 4 GiB heap cap. These runs establish progress past the frontend
failure, not successful Linux solving through either integrated backend. They
are separate from the archived Alloy-file comparison above.

The full build and tests pass, including the frontend regression coverage.
Remaining performance work is to profile Linux encoding in Z3 and Choco,
investigate Alloy 6 translation with inference disabled, reduce the repeated
symbolic-bound work observed with inference enabled, and investigate Alloy
parser scaling. Production solver defaults remain unchanged by this benchmark
work. Z3 should be justified by its numeric and temporal capabilities and by
measured workload-specific benefits, with the corrected Alloy baselines
included in any performance claim.
