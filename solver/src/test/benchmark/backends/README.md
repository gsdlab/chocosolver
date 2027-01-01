# Backend benchmarks

This suite compares Z3, Choco-solver and Alloy using the same Java frontend, declaration
scopes, and explicit integer endpoints. It contains published web-tool examples,
compiler scenarios, optional dissertation models, and generated boundary sweeps.
Results are workload-specific; capability coverage is reported separately from
speed. No backend is assumed to win.

Start with the [full backend comparison](performance-refresh.md) and its
[full measurements](performance-refresh.csv). They compare the optimized frontend,
Z3 and Choco-solver against patched Alloy, including the larger-stack Linux rerun,
a separate native MiniSat build comparison, and remaining correctness issues.
Z3 wins the measured 256-variable Boolean case and longer temporal cycles; Choco-solver
wins the dense integer and complete-front workloads. These are workload-specific
results.

The [Z3 enumeration follow-up](z3-enumeration-regression.md) investigates the
cardinality-encoding regression and records repeated enumeration and broader controls.

The [review-fix follow-up](review-fixes.md) checks distinct optimal-instance counts
from the published case studies and measures before/after controls for the static
and temporal review fixes. It preserves the earlier patched-Alloy comparison.

The [WSAP conformance check](wsap-conformance.md) explains why Choco-solver emits 226
optimal instances while Z3 emits 86, and independently checks the same 86 allocations.

The [string-enumeration follow-up](string-enumeration.md) measures literal-key
symmetry, complete string permutation counts, and the older string-heavy control.

The [allocation follow-up](allocation-bounds.md) checks structural candidate
bounds, the AADL case study, timeout diagnostics, and performance controls.
The [reference-search follow-up](reference-search.md) measures the subsequent
AADL search changes and their regression controls.
The [scopes enumeration follow-up](scopes-stability.md) investigates the runtime
variability reported after those changes and compares the fix with both baselines.
The [certified-witness follow-up](certified-witnesses.md) measures first-result
latency and complete Pareto enumeration after reusing an already proven optimum.
The [default-timeout follow-up](reference-set-equality.md) measures direct
reference-set assignments and reuse of the feasible solver for Pareto ties.

The [Choco-solver setup follow-up](choco-domain-addition.md) checks the fragmented-domain
addition regression and repeated case-study controls.
The [Choco-solver reference-uniqueness follow-up](choco-reference-uniqueness.md) checks
set keys with child structure and incoming references, including repeated
case-study and generated-size performance controls.

The [Choco-solver quantifier correction](choco-disjoint-quantifiers.md) explains the
tax-rules discrepancy and provides a minimal reproducer.

The [original December measurements](results-2026-12-12.md) and
[Alloy correction](alloy-follow-up.md) are historical experiments. The latest
comparison supersedes overlapping backend timings; the earlier reports preserve
the configurations and version investigations behind those measurements.

## Sources

`sources.json` pins the [ClaferMooVisualizer examples](https://github.com/gsdlab/ClaferMooVisualizer/tree/05b552cffd20ef05fb8ebdc8d2045e1cfdcd8363/Server/Examples)
and [ClaferConfigurator examples](https://github.com/gsdlab/ClaferConfigurator/tree/e6ebae98953e06944d6a3c1843464baeacf3d6f9/Server/Examples).
These cover decimal bike costs, adaptive cruise control, service allocation, and
mobile phones with one or five objectives. Source downloads remain in ignored
build output, retaining their upstream licenses. Only old primitive-reference
colons in `allocation` and `pt` are migrated to arrows.

The temporal examples come from the sibling compiler's
[positive corpus](https://github.com/gsdlab/clafer/tree/6ca00eae77186514f344f2317b45441d37b5b069/test/positive):
the traffic-light cycle and history scenarios, and the distributed TLS handshake.
ClaferIG's [model tests](https://github.com/gsdlab/claferIG/blob/master/test/model-tests.hs)
also use the compiler's positive corpus. The live model-wiki endpoint was not
accessible during source selection; the versioned web-tool and compiler copies
give reproducible inputs.

An optional dissertation archive supplies the SPLOT car and larger eShop feature
model, Linux 2.6.32, eShop tax-rules metamodel and OCL family example. Originals
are read without modification. The
preparation manifest records primitive-reference migration and the OCL model's
legacy `.ref` spelling as `.dref`. Historical `.als` files are used only for
separate Alloy-version comparisons: their old compiler, scopes and semantic
choices may differ from freshly compiled Clafer inputs.

## Run

Build the reactor with Java 21, including test compilation and the assembled
CLI JAR. From the repository root:

```sh
mvn -B -ntp -DskipTests package
python3 solver/src/test/benchmark/backends/prepare.py --fetch --clafer ../clafer
# Optional: append --archive models.zip to include the dissertation cases.
python3 solver/src/test/benchmark/backends/run.py --repeats 3 --timeout 30 \
  --backends z3,choco,alloy-static,alloy --clafer clafer
```

`--filter` selects workload IDs by regular expression; `--backends z3,choco`
selects backends. `--output` selects a fresh result directory. Raw JSONL, phase
snapshots, process logs, an environment record, summary CSV, and agreement checks
are retained. Do not overwrite a result directory to combine trials from
different builds. Source and model hashes are recorded for local reproduction.
The optional `--stop-inconclusive-repeats` stops further repetitions of a
case/backend after a timeout, error, or unsupported result, retaining every trial
already completed. This policy is recorded in the environment metadata and is off
by default. Report censored or mixed outcomes explicitly; do not rank them by a
success-only median.

`alloy-static` invokes the Haskell compiler's static generator on the common Java
frontend's explicit IR, retaining unused declarations just as the integrated
comparison does. It then applies the same declaration scopes and bitwidth to the
Alloy command. Unmatched scope names are errors. Compiler startup, rechecking the
explicit model, and generation are included in encoding time; this is an external
compiler baseline, not a newly integrated Java static backend. Temporal inputs
are excluded from this path. The compiler version is recorded.

Options for controlled experiments include `--alloy-solver` (`minisat.prover`,
`minisat`, `glucose`, `sat4j`), `--alloy-symmetry`, `--alloy-skolem-depth`,
`--alloy-decompose` (0/off, 1/hybrid, 2/parallel), `--alloy-threads`, and
`--no-alloy-infer-partial-instance`. The default retains Alloy's partial-instance
inference; disabling it tests an optional translation optimization without
changing the constraints. Solver availability is checked, with no silent
fallback. Non-prover solvers do not provide the same unsat-core capability.
Use separate result directories for each configuration; all options are recorded.

`--alloy-exact-steps` measures a single exact-length temporal command instead of
Alloy's default search through lengths 1..N. Keep this experiment separately
labeled. On the generated N-state cycles, the period provides an independent
lower bound: the N−1 case is UNSAT and N is SAT. Do not interpret a change in
trace-search strategy as an improvement to the SAT solver itself.

`--heap` changes the Java heap cap; `--stack` changes the thread stack. Large-model
investigations should explicitly choose both memory and time budgets. An `alloy-file` manifest entry measures an
existing `.als` file separately from Clafer frontend work. Its optional
`required_signature` adds a nonempty-root fact, which is necessary for the
archived Linux encoding. Such a trial is not an end-to-end comparison with a
freshly compiled `.cfr` model.
Preparation with the dissertation archive includes `linux-archived-nonempty`
for this purpose; select it with `--backends alloy-file`. The input stays
unchanged, and the driver records the added root requirement and resulting
root cardinality.

`LegacyAlloyBenchmark.java` is an optional, separately compiled Alloy 4.2 driver
for diagnosing version changes on identical static `.als` inputs. It uses the
same bitwidth, overflow policy, root requirement, and phase boundaries. Obtain
the legacy JAR from the [official download page](https://alloytools.org/download.html),
record its exact distribution, and compile with `-sourcepath ''` against that
JAR into a separate directory. Its command arguments are `source progress solver
inferPartialInstance bitwidth requiredSignature`; supported solver names are
`minisat`, `minisat.prover`, and `sat4j`. Native MiniSat needs the platform library
from the same legacy distribution on `java.library.path`. Never mix the Alloy 4
and Alloy 6 JARs or classes on one classpath. The currently linked 4.2 distribution
dates from 2015; it is not asserted to be the precise binary used in the thesis.

## What is measured

Each trial runs in a fresh JVM with a 1 GiB Java heap by default. Trials run sequentially in
a seeded randomized order, with no JIT warmup. Thus these are cold-process
measurements, including native loading and frontend work; repeated application
sessions can have different costs. OS file caches are shared; a fresh process
does not imply a cold filesystem cache. The wall-clock deadline includes startup,
frontend, construction, solving and decoding. A killed process is a timeout,
never an UNSAT result. Native allocations can exceed the Java heap limit.

The driver records frontend, encoding and search phases as well as whole-process
time. Alloy's search phase includes Kodkod translation and SAT compilation;
these phase timings are not interchangeable with Z3's SMT check or Choco-solver's
search. The Alloy trial stops after its first feasibility result without calling
`next()`, which would solve for another instance. Z3 and Choco-solver decode the
requested solutions; Alloy feasibility does not include XML serialization.
Linux memory observations use the child's reported high-water RSS while it is
alive; the final peak can be missed and other platforms report no memory value.
Process exit is sampled every 25 ms, so wall-clock timings include up to one
sampling interval of detection delay. The JVM's phase timers use nanosecond clocks.
The runner also stops external compiler descendants when a deadline expires.
Reported RSS covers the JVM, not the external compiler's peak. Generated Alloy,
the actual command, SAT variable/clause counts and time to CNF are retained to
distinguish translation cost from SAT search. The driver class is fingerprinted
in addition to the packaged application.

The `alloy` backend uses the current Java temporal Alloy translation at a one-state
trace bound for static inputs. Its results must be labeled as that encoding,
not as the performance of the static ClaferIG path. Use `alloy-static` for the
compiler's static baseline. Temporal comparisons use
the same maximum trace bound. Integer widths are explicit and Alloy overflow
is forbidden. Primary workloads use adequate small widths; a separate sweep
holds the actual value domain fixed while increasing bitwidth. These comparisons
exclude intentional strict-definedness differences and floating-point arithmetic.

Feasibility agreement and known generated outcomes are checked. Complete Pareto
fronts are compared as sets of exact objective vectors; counts of instances are
not used to infer semantic equivalence because symmetry breaking differs.
Decimal objective values are normalized to their declared scale. A capped or
timed-out Pareto enumeration is not a complete front. Existing conformance tests
provide independent witness validation; benchmark status agreement alone is not
a correctness proof for each timed model.

## Generated boundaries

| Family | Controlled change | Known outcome / purpose |
| --- | --- | --- |
| Boolean clauses | 16, 64, 256 optional features, four clauses per feature | Planted satisfying assignment; Boolean encoding and propagation |
| Permutations | 8, 24, 64 distinct integer references | SAT; all-different propagation and symmetry |
| Pigeonholes | 4, 8, 12, 24, 48 holes; equal or one extra pigeon | SAT or UNSAT by injectivity; proof cost |
| N-queens | 8, 12, 16 queens | SAT; integer search with disequalities and diagonal constraints |
| Linear systems | 8, 24, 64 variables | Positive, diagonally dominant system with known unique solution |
| Bitwidth | 8, 10, 12, 14 bits, fixed eight-variable problem | Same actual value constraints; integer encoding cost |
| Pareto fronts | 11, 51, 201 nondominated vectors | Complete finite front, no numeric ties |
| Objective count | First 1–5 objectives of the same published phone model | Holds feasible configurations fixed while varying objectives |
| Enumeration | First ten ACC or permutation solutions | User-visible enumeration cost; symmetry remains backend-specific |
| Temporal cycles | 4, 8, 16, 32 states; bounds N−1 and N | UNSAT then SAT; bounded temporal proof cost |
| Past depth | 1, 3, 6, 12, 24 nested `previous` operators | SAT; history expansion |
| Nonlinear bounds | N=8, 32, 128; x,y in 1..N and xy=N²−1 | UNSAT; nonlinear reasoning and required bitwidth |
| Capability | Exact real root, sorted binary64 fold, explicit temporal objectives | Supported or explicitly unsupported; not a speed ranking |

Use the raw failure and timeout rows when interpreting a sweep. A smaller
median among only successful trials is not evidence that a backend handles
the whole family better.
