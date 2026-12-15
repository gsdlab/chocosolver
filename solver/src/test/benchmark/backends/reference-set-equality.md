# AADL under the default optimization timeout

Follow-up to [issue #66](https://github.com/gsdlab/chocosolver/issues/66), after the
[allocation](allocation-bounds.md), [reference search](reference-search.md),
[scopes stability](scopes-stability.md), and [certified witness](certified-witnesses.md) changes.

## Change and semantic conditions

AADL repeatedly assigns a set of reference heads to known ports or flow elements.
The previous encoding tested set membership in both directions. Search already
ordered interchangeable reference heads, but still had to discover their target
assignments through those membership constraints.

For one complete sibling group of interchangeable static set-reference leaves,
search now assigns the first live head to the first present target identity,
the second to the second, and so on. Duplicate target identities share a presence
guard, and an extra position detects more targets than available heads. The
absence marker is negative, distinct from every object identity including root.
The equivalence relies on the existing live prefix and strictly increasing target
order. It applies to equality and inequality in any Boolean position; it does
not introduce a new symmetry assumption.

A required equality can additionally define each reference variable directly,
allowing Z3 to eliminate it. This needs stronger conditions: the equality must
hold whenever the head is present, and target guards must depend only on presence.
The recognizer follows positive conjunctions and implications guarded only by
that head or its ancestors. It does not extract definitions from negations,
disjunctions, or unrelated conditions. An absent reference is unobservable and
receives one canonical value; subsequent equalities cannot assign a conflicting
second value to it. Guards that depend on reference values do not qualify.

Filtered or incomplete groups, groups spanning parent partitions, mixed concrete types,
bag references, children, incoming references, explicit object tables, and temporal
frames retain the general path. Assertion checks and unsat cores retain the
original unordered constraints and arbitrary inactive values. Definedness is
tracked independently and is unchanged.

Pareto enumeration also reuses the feasible-search solver for tied instances.
Objective equalities and instance blockers live in a pushed scope, which is
removed before advancing or skipping a batch. The cut for the completed vector
is added afterward. Earlier front cuts cannot remove a tie at the newly certified
vector. A separate solver continues to prove nondominance over the original
feasible domain; a timeout never counts as an optimality proof. Instance order
can change.

## Comparison method

The baseline is the certified-witness implementation from #94, including #93.
Both builds use the same published
[case-study revision](https://github.com/gsdlab/ClaferCaseStudies/tree/034a07892a29803a94289f1b51491fd467a340c0),
with the existing legacy primitive-reference syntax adaptation and original
companion scopes. The [case-study runner](review-cases.py) checks complete optimal
instance counts. The default 10-second optimization check budget, allocation
limit, and model integer bounds are unchanged. This is a budget per solver check,
not a limit on the duration of an entire run.

Runs use sequential fresh Java 21 processes on the same WSL2 host, a 4 GiB heap,
32 MiB stack, normal garbage collection, and randomized build order in each round.
No benchmarks run concurrently with builds or tests. Whole-process time includes
startup, frontend work, encoding, enumeration, and shutdown. First-instance time
starts at search and includes certification. The separate general controls use
the [benchmark runner](run.py); the earlier variability case uses the
[scopes runner](scopes-stability.py).

## Default-budget results

AADL completed with all seven optimal instances in each of three candidate runs.
The baseline returned UNKNOWN before producing an instance in all three runs.
Candidate whole-process times were 26.924–28.426 seconds, with a median of
28.177 seconds; the first certified instance arrived after a search-phase median
of 16.535 seconds. These totals can exceed ten seconds because the timeout applies
to each solver check. The native optimizer can consume its budget before the
fallback solver finds and certifies a solution.

| Case | First optimum before (s) | First optimum after (s) | Whole run before (s) | Whole run after (s) | Optimal instances |
|---|---:|---:|---:|---:|---:|
| aadl | UNKNOWN | 16.535 | UNKNOWN (26.023 s to stop) | 28.177 | 7 |
| driver | 0.124 | 0.224 | 1.867 | 1.517 | 6 |
| two-window | 0.960 | 1.416 | 4.873 | 4.823 | 5 |
| presentation | 0.078 | 0.092 | 1.066 | 0.966 | 3 |
| isap | 0.037 | 0.037 | 1.166 | 1.166 | 192 |
| ssap | 0.024 | 0.024 | 0.615 | 0.565 | 2 |
| tsap | 0.025 | 0.025 | 0.615 | 0.615 | 1 |

Times are medians of three fresh processes per build. The baseline AADL stopping
time is not a completion time and must not be used to calculate a speedup ratio.
[Individual trials](reference-set-equality-cases.csv) include the first and last
returned-instance times as well as the final outcome.

There is a first-result trade-off on smaller cases: driver rises from 0.124 to
0.224 seconds and two-window from 0.960 to 1.416 seconds. Driver's complete run
improves from 1.867 to 1.517 seconds; two-window's whole-process medians are nearly
unchanged at 4.873 and 4.823 seconds. This change does not improve every latency
metric. Smaller differences on the other cases are comparable to process startup
variation and the runner's polling granularity.

## Regression controls

The [broader controls](reference-set-equality-controls.csv) also have three trials
per build. All statuses, requested instance counts, and exhaustion flags agree.
This covers satisfiable and unsatisfiable static models, strings, reference
permutations, the Linux feature model, generated Pareto fronts, multiple
objectives, and temporal bounds and policies. Bounded first-instance checks are
not described as exhaustive enumeration.

| Control | Whole run before (s) | Whole run after (s) | Requested result |
|---|---:|---:|---|
| front-200 | 1.183 | 0.881 | 201 complete Pareto vectors |
| pareto-phone5 | 0.957 | 0.881 | 32 complete optimal instances |
| objective-count-4 | 0.831 | 0.780 | 23 complete optimal instances |
| dissertation-linux | 2.849 | 2.823 | first instance |
| cycle-32-bound-31 | 4.182 | 4.131 | UNSAT |
| cycle-32-bound-32 | 4.533 | 4.460 | first trace |
| temporal-objective-initial | 0.479 | 0.478 | 2 complete optimal traces |
| temporal-objective-worst | 0.479 | 0.478 | 1 complete optimal trace |

The [enumeration controls](reference-set-equality-enumeration.csv) retain the
previous `scopes.cfr` workload. Both builds returned the requested 200 instances
in every trial. Whole-process medians were 2.661 seconds before and 2.610 after;
ranges were 2.295–9.180 and 2.601–2.666 seconds respectively. Three runs are a
regression check, not a guarantee that solver variability has disappeared.

A separate DoorLocks first-instance spot check completed in 62.456 seconds before
and 41.665 seconds after. Both returned one instance as requested. This single
pair is not sufficient to claim a general speedup. No significant whole-run
slowdown was observed in this sample; the smaller-case first-result trade-off
above remains visible.

## Larger-budget compatibility check

One additional matched pair uses the previously documented 30-second per-check
budget. Both builds enumerate all seven optima. Whole-process time falls from
101.389 to 51.127 seconds; the first certified instance falls from 51.213 to
36.841 seconds. [The measurements](reference-set-equality-extended-budget.csv)
are a single pair, not a repeated speedup estimate. The default-budget candidate
runs are faster than this larger-budget run: increasing a per-check limit does
not guarantee lower end-to-end time.

## Validation

The full regression suite and packaged-backend checks pass. New checks compare
the ordered equality with ordinary set equality, including optional and duplicate
targets, empty sets, excess targets, and root identity. Observable assignments
are checked before and after adding direct definitions. Boundary cases cover
conditional equalities, mixed groups, non-leaf and bag references, and temporal
frames. Pareto coverage includes complete ties, skipped batches, multiple
nonlinear fronts, strict objective definedness, and temporal policies.

Choco independently accepts every returned AADL instance at latency 10, with the
original scopes, and Z3 proves exhaustion after seven instances. This validation
also uses Z3's unchanged default optimization timeout.

## Optimize startup and completion follow-up

The measurements above describe #95. This follow-up compares directly against
that implementation, with the same AADL source, scopes, integer bounds and
10-second budget per solver check.

For static models with object references, native Optimize now uses its
incremental mode. This avoids the eager variable elimination and bounded-integer
conversion in [Z3's Optimize preprocessing](https://github.com/Z3Prover/z3/blob/master/src/opt/opt_context.cpp),
which can turn reference equalities into expensive bit-vector searches. Numeric-only,
Boolean-only and temporal models retain their existing preprocessing. Applying
alternative preprocessing globally slowed a Boolean control; mixed reference
and arithmetic controls were also checked before choosing this mode.

A separate change avoids searching for another objective vector after a single
objective has been independently certified. With one scalar objective, an UNSAT
dominance query excludes every strictly better value, so all attained optima have
the certified value. Enumeration still visits its tied instances, or lets the
caller skip them explicitly. Multiple-objective search, strict definedness and
unbounded/unattained-objective handling retain their existing behavior. Instance
order can change.

The comparison uses three sequential fresh Java 21 processes per build and case,
with randomized case/build order, a 4 GiB heap and 32 MiB stack on the same WSL2
host. First-instance time starts at search and includes certification; complete-run
time includes startup, encoding, enumeration and shutdown. Local builds and tests
do not overlap these timing runs.

| Measurement | Before (s) | After (s) |
|---|---:|---:|
| AADL, first certified optimum | 16.249 | 9.144 |
| aadl, complete enumeration | 28.026 | 19.756 |
| driver, complete enumeration | 1.567 | 1.567 |
| two-window, complete enumeration | 4.824 | 4.824 |
| presentation, complete enumeration | 0.966 | 1.016 |
| isap, complete enumeration | 1.216 | 1.066 |
| ssap, complete enumeration | 0.565 | 0.565 |
| tsap, complete enumeration | 0.615 | 0.615 |

Every published case retained its complete optimal-instance count. AADL still
returns seven instances at latency 10. Peak resident memory is approximately
3 GiB on both builds. The final version also avoids the extra memory use
observed in an earlier preprocessing-only candidate. Differences of about
0.05 seconds on the smaller cases are comparable to process startup variation
and the runner's polling granularity.

Repeated controls retain the complete generated Pareto fronts, objective vectors,
and temporal-policy results. Boolean knapsack, binary-integer knapsack and mixed
reference/knapsack controls are checked against independently computed optima;
these request the first optimal instance rather than exhaustive tie enumeration.
The larger Boolean knapsack cases remain inconclusive on both builds at the
existing budget. Broader spot checks cover the Linux model, strings, permutations,
published Pareto models and satisfiable/unsatisfiable temporal bounds. No significant
slowdown was observed in these selected controls; this is not a universal claim
about solver heuristics.

Full regression verification and packaged-backend checks pass. New regression
checks cover reference choices and their complete ties, large integer bounds
with and without references, and completing or skipping a single-objective batch.
Independent Choco validation also checks each decoded AADL witness against the
original constraints and scopes.
