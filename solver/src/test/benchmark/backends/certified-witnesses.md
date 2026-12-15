# Returning the certified Pareto witness

This is a partial follow-up to [AADL performance issue #66](https://github.com/gsdlab/chocosolver/issues/66).
It improves the path from an optimality proof to the first returned instance.
At this revision, feasibility at the default optimization timeout remained open.
The subsequent [default-timeout follow-up](reference-set-equality.md) records the
reference encoding and solver reuse that address it.

## Change and semantic conditions

Pareto search obtains a feasible model, then asks whether another feasible model
can improve an objective without worsening the others. Only an UNSAT answer to
that query certifies the candidate. Previously, after that proof, a separate
solver had to find an instance at the same objective vector before any result
could be returned.

The backend now returns the certified candidate first and blocks its observable
assignment in the solver enumerating the remaining ties. The original feasible
domain, strict objective definedness, exact comparisons, and separate dominance
proof remain intact. Assertion checking and unsat cores retain their base model.
Skipping an unconsumed Pareto batch discards its cached witness, and stale batch
iterators remain invalid. Instance ordering may change.

A model with no objectives follows its existing enumeration path. No solver
parameters, timeout defaults, model scopes, or integer ranges change.

## Comparison method

The baseline includes the scopes-stability fix in #93. Both builds use the same
published [Clafer case studies](https://github.com/gsdlab/ClaferCaseStudies/tree/034a07892a29803a94289f1b51491fd467a340c0),
with only the existing migration of legacy primitive-reference syntax and the
original companion scopes. The [case-study runner](review-cases.py) checks the
complete expected optimal-instance counts.

Each build gets three fresh Java 21 processes per case on the same WSL2 host,
with 4 GiB heap, 32 MiB stack, normal garbage collection, and no concurrent
builds or tests. Each round runs the baseline and then the candidate. A solver
check has a 30-second budget; the whole process has a 180-second deadline. Whole-process
time includes startup, frontend work, encoding, complete enumeration, and
shutdown. Time to the first instance starts at the search phase and includes
certification of its objective vector. These are different timing boundaries.

## Results

| Case | First optimum before (s) | First optimum after (s) | Complete run before (s) | Complete run after (s) | Optimal instances |
|---|---:|---:|---:|---:|---:|
| aadl | 69.876 | 61.806 | 97.985 | 102.046 | 7 |
| driver | 0.197 | 0.132 | 2.218 | 1.968 | 6 |
| two-window | 1.327 | 1.024 | 5.678 | 5.225 | 5 |
| presentation | 0.123 | 0.082 | 1.116 | 1.116 | 3 |
| isap | 0.052 | 0.038 | 1.216 | 1.267 | 192 |
| ssap | 0.032 | 0.025 | 0.615 | 0.615 | 2 |
| tsap | 0.036 | 0.025 | 0.615 | 0.615 | 1 |

These are medians of three runs per build. Every run completed with the expected
optimal-instance count. [Individual measurements](certified-witnesses-cases.csv)
retain every trial.

AADL's first-result median fell by about 12%. Its first-result ranges were
64.282–86.466 seconds before and 52.815–62.421 seconds after. Complete AADL
enumeration did not show the same speedup: its median rose by about 4%, with
overlapping whole-process ranges of 96.079–111.719 seconds before and
100.236–110.970 seconds after. This is a first-result improvement, not evidence
of faster exhaustive AADL search.

The driver and two-window cases also improved. Smaller whole-process differences
are comparable to startup variation and the runner's polling granularity; the
table does not establish a speedup or slowdown from those differences alone.

The [broader controls](certified-witnesses-controls.csv) also use three runs per
build, through the [general benchmark runner](run.py), with a 30-second process
deadline and the default 10-second optimization check budget. The generated 201-point front improved from 1.360 to 1.259 seconds,
the four-objective case from 0.957 to 0.881 seconds, and the published phone
case from 1.083 to 1.007 seconds. Initial-state and worst-case temporal
optimization retained their complete counts and approximately 0.504-second
whole-process medians. Statuses, counts, and exhaustion flags matched across
all controls; the bounded linear control stops at its requested first solution.
No material slowdown was observed in this control sample.

## Validation

Full regression verification and packaged backend checks pass. Coverage includes
all ties, skipped batches, nonlinear objectives, unbounded and unattained bounds,
static and temporal optimization, and the existing differential checks.
Choco independently accepts each of the seven returned AADL instances, all with
latency 10, and Z3 conclusively exhausts their optimal objective vector.

## Remaining AADL work

This does not resolve the initial feasibility bottleneck under the default
10-second optimization check budget: separate first-instance checks of both
builds remained inconclusive at that budget. AADL still needs the larger budget
used in the comparison. A first-result improvement is useful for bounded requests and
interactive use; it does not by itself establish faster complete enumeration.

The subsequent [default-timeout follow-up](reference-set-equality.md) compares against
this implementation. The measurements above describe the earlier change in isolation.
