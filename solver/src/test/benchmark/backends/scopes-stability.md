# Stabilizing bounded enumeration of `scopes.cfr`

This follows up on the [runtime regression reported while reviewing #80](https://github.com/gsdlab/chocosolver/pull/80#issuecomment-7706863217).
The affected operation is enumeration of 200 distinct instances. First-instance
latency alone does not reproduce it.

## Before and after #80

The two baselines are the first parent of the #80 merge and the merge itself.
The comparison uses the same [published `scopes.cfr`](https://github.com/gsdlab/clafer/blob/6ca00eae77186514f344f2317b45441d37b5b069/test/positive/scopes.cfr),
with its original bounds and no companion scope override. Each build gets eleven
fresh Java 21 processes on the same WSL2 host. Build order is randomized within
each round; processes run sequentially, without concurrent builds or tests.
The heap is 4 GiB, the stack 32 MiB, and garbage collection uses the JVM defaults.
Printing is disabled. Whole-process timings include startup, parsing, encoding,
and bounded enumeration, with a 60-second deadline. Every trial returned 200
instances; these runs do not establish exhaustion of the model.

| Build | Median whole-process time (s) | Range (s) |
|---|---:|---:|
| Release immediately before #80 | 3.678 | 2.991–3.853 |
| Release with #80 merged | 9.342 | 2.408–9.531 |
| With this fix | 2.709 | 2.133–2.914 |

The fix reduces the median by 71% relative to the merged #80 build and by 26%
relative to its parent. The narrower range is an observation from these trials,
not a guarantee of deterministic runtimes. An earlier exploratory run also
found an outlier before #80; this is not a claim that #80 introduced all
nondeterminism.
[Individual measurements](scopes-stability.csv) retain every trial.
[The comparison runner](scopes-stability.py) accepts preserved builds and the
model, randomizes their order, and retains incomplete and timed-out trials.

## What varied

Repeated diagnostic runs produced identical initial SMT formulas within each
build, including assertion order. That does not support an identity-map
iteration explanation for this case. Native Z3 expression IDs did vary.
A slow post-#80 run explored 648 candidates to return 200 distinct instances;
the exact graph matcher discarded the isomorphic duplicates. A pre-#80 run
needed 216 candidates for the same requested output count.

In two diagnostic runs with Java garbage collection disabled, both the native
expression IDs and the complete enumeration sequence repeated exactly. This
supports an interaction between expression lifetime and solver search choices;
it does not isolate the responsible Z3 heuristic. Z3's Java binding releases
native references through a [JVM phantom-reference queue](https://github.com/Z3Prover/z3/blob/z3-5.3.3/src/api/java/Z3ReferenceQueue.java),
so collection can change native object lifetimes. Disabling garbage collection
is not part of the fix or the reported benchmark configuration.

## Change and semantic boundary

For a static set-reference group that does not use the leaf-ordering shortcut,
search now fixes each absent head's internal reference to its own negative slot
ID and applies `Distinct` directly to the reference variables. Previously the
arguments of `Distinct` were conditional expressions selecting a live target or
a negative padding value.

Live target IDs are positive, and the negative values are unique. Therefore
uniqueness still constrains exactly the live heads. Every original observable
assignment extends to a search assignment by choosing those negative values for
absent heads; every search assignment satisfies the original guarded uniqueness
constraint. Dereference is guarded by head presence, so a Clafer expression
cannot observe the chosen value of an absent reference. The change adds no
ordering requirement to live references and remains linear in group size.

This preserves the [declaration-local set-key requirement](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-structure.md).
Assertions and source-mapped unsat cores retain the original formula with
unconstrained absent-reference values. Temporal frames retain their existing
encoding because a reference variable can be shared across frames. The static
leaf-ordering optimization responsible for #80's AADL gain also stays in place.

Restoring pairwise uniqueness for the affected groups was tried separately. It
reduced duplicate candidates but remained slower than the selected encoding.

## Regression checks

The full regression suite and packaged-backend smoke checks pass. New checks
compare every observable presence/target/child assignment of a small optional
reference model between the original and search domains. Separate checks cover
free absent-reference values in assertion/core solving and temporal frames.
Existing differential tests cover sets, bags, inheritance, nested parents,
incoming references, explicit object positions, optimization, and temporal
behavior.

The broader controls compare the merged #80 build with this fix, using three
fresh JVMs per build, alternating build order and randomizing workloads. All
paired satisfiability results, solution counts and exhaustion states agree.
Medians are shown below; [measurements](scopes-stability-controls.csv) retain the
individual trials and phase timings.

| Control | With #80 (s) | With this fix (s) |
|---|---:|---:|
| Dissertation Linux, first instance | 2.949 | 3.025 |
| Boolean 256, first instance | 0.781 | 0.781 |
| Relational strings, first instance | 0.655 | 0.680 |
| Twelve string values, complete enumeration | 0.831 | 0.831 |
| Eight integers, complete permutation enumeration | 0.479 | 0.479 |
| Sixty-four integers, first instance | 0.554 | 0.554 |
| 24 reference targets, SAT | 0.504 | 0.504 |
| 24 reference targets, pigeonhole UNSAT | 0.454 | 0.453 |
| Published adaptive cruise control, first instance | 0.479 | 0.478 |
| Published allocation, first instance | 0.554 | 0.529 |
| Dense linear arithmetic, first instance | 0.630 | 0.604 |
| Complete Pareto front, 201 vectors | 1.335 | 1.360 |
| Five-objective phone, 32 vectors | 1.108 | 1.108 |
| Temporal cycle, UNSAT bound | 4.409 | 4.308 |
| Temporal cycle, first trace | 4.736 | 4.685 |
| Past operators 24, first trace | 0.604 | 0.604 |

No material slowdown appears in these controls. Differences of a few hundredths
of a second are within host and process-sampling variation. This does not
establish that every workload is regression-free.

### Longer case-study controls

The published AADL and automotive sources use the same pinned
[case-study collection](https://github.com/gsdlab/ClaferCaseStudies/tree/034a07892a29803a94289f1b51491fd467a340c0).
Their original integer bounds and companion scope files are retained; only
legacy primitive-reference colons are migrated to arrows. Fresh JVMs run
sequentially with alternating build order, the same heap and stack as above,
and a 180-second whole-process deadline. AADL uses an explicit 30-second limit
per solver check and enumerates all optima. The automotive controls stop at
the stated instance limit.

AADL and Driver Power Window each have three repetitions per build. An apparent
Door Locks slowdown in the initial three repetitions prompted two additional
paired runs; the table includes all five. Every trial is retained in the
[case-study measurements](scopes-stability-cases.csv).

| Case | With #80: median (range), seconds | With this fix: median (range), seconds | Outcome |
|---|---:|---:|---|
| AADL | 95.877 (91.467–96.485) | 98.735 (92.117–110.519) | Complete; 7 optima |
| Driver Power Window | 3.622 (3.571–3.722) | 3.671 (3.571–3.722) | 300 instances |
| Door Locks | 63.547 (61.747–67.710) | 61.793 (57.684–69.562) | First instance |

The expanded Door Locks comparison does not retain the initial slowdown: its
median falls from 63.547 to 61.793 seconds, while the means are nearly identical
(63.929 and 63.839 seconds). All requested case-study outcomes agree.

The AADL median is about 3% higher in this sample, with overlapping ranges;
all runs preserve #80's improvement from inconclusive search to complete optimal
enumeration at the same check budget. Its default ten-second optimization budget
is not changed by this patch.

Separate encoding diagnostics produced identical initial SMT formulas between
builds for both AADL and Door Locks, with different native expression IDs.
These controls still exhibit solver/JVM variation; the narrower `scopes.cfr`
range does not imply deterministic behavior for every model.

An independent validation run pins every decoded AADL solution into Choco under
the original constraints and scopes. All seven witnesses are valid, each has
`total_latency = 10`, and Z3 proves exhaustion. This validation is separate from
the timing trials.
