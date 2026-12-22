# Static allocation follow-up

[Issue #66](https://github.com/gsdlab/chocosolver/issues/66) reports that
`AADL_Complete` exceeds Z3's default candidate limit and still times out when that
limit is raised. The allocation change removes candidates that existing structural
constraints already rule out. It does not reduce the requested declaration scopes.

## Why the allocation was large

Candidates have fixed parents. Copying a declaration's global scope under every
possible parent can therefore allocate many more candidates than can be alive.
For a set reference, siblings must refer to distinct live targets: their number
cannot exceed the target's global scope. A reference to a target with scope zero
cannot be alive at all, even if it is a bag reference. Concrete instances also
count against the global scopes of their supertypes.

The allocator now applies those consequences to static candidate counts. It keeps
the original layout for temporal models, where identities can replace each other
over time, and for explicit object tables, which address allocated positions.
Bag references to nonempty targets are not reduced to the target count.

With the published AADL scope file, allocation falls from **18,662 to 5,779
candidates**, about 69%, and fits the default limit of 10,000.

| Declaration | Before | After |
|---|---:|---:|
| `flowElements` | 6,084 | 1,716 |
| `Fproperties` | 5,776 | 0 |
| `Cfeatures` | 2,904 | 1,672 |
| `Iconnections` | 1,089 | 187 |
| `Cproperties` | 484 | 0 |

For acyclic effective containment, an allocation preflight reports the exact total
and largest contributors before creating native variables. Recursive containment
retains a clearly labeled incremental lower bound. Pareto eligibility checking
also avoids redundant native-wrapper work and cooperates with the encoding deadline;
the supported arithmetic fragment and optimality certification are unchanged.

The [reference-search follow-up](reference-search.md) measures the subsequent
search improvements against the current release. Its AADL timings supersede the
historical search diagnostics below.

## AADL search

The source is the pinned
[AADL_Complete model](https://github.com/gsdlab/ClaferCaseStudies/blob/034a07892a29803a94289f1b51491fd467a340c0/PlainClafer/PreviousWork/Other/AADLToClafer/AADL_Complete.cfr)
and its companion scope file. Legacy primitive-reference colons are changed to
arrows, including declarations without a space before the colon. The original
integer bounds of −100 through 100 and all declared scopes are retained. The
model is not vendored into this repository.

The baseline rejects the model at the default allocation limit. The changed
packaged CLI reaches search, but checks limited to 10 or 30 seconds still return
inconclusive without an instance in the measured trials. A timeout is not an
UNSAT result and does not certify a complete optimum set. The diagnostic now names
the effective limit and explains that `--timeout` is in milliseconds per solver
check, separately from encoding and total enumeration time.

An API diagnostic did enumerate and exhaust all seven optimal instances, each
with `total_latency = 10`. This establishes that the reduced domain can solve the
model, but does not make short CLI budgets reliable. Diagnostic timings are not
used to claim a solver speedup.

The packaged CLI also completes with `--timeout 120000`, returning all seven
instances and proving exhaustion. That single diagnostic trial took **211.147
seconds**. Choco completes the same adapted source and scopes in a median of
**2.219 seconds** over three fresh-JVM trials. The API diagnostic found
`total_latency = 10` for each of its seven optima.

| AADL configuration | Outcome | Whole-process time (s) |
|---|---|---:|
| Previous Z3 build, default slot limit | Allocation rejected | 0.866 |
| Allocation bounds, 10-second checks | Inconclusive; no instance | 33.839 |
| Allocation bounds, 30-second checks | Inconclusive; no instance | 75.482 |
| Allocation bounds, 120-second checks | Complete; 7 optimal instances | 211.147 |
| Choco, unchanged solver | Complete; 7 optimal instances | 2.219 (median) |

The Z3 entries are individual bounded diagnostic trials, not median performance
estimates. They use sequential fresh JVMs with Java 21, a 4 GiB heap and a 32 MiB
stack. The successful Z3 trial had a separate 300-second whole-process deadline.
[Measurements](aadl-allocation.csv) preserve the inconclusive outcomes and the
first/last emitted-instance search times where available. Failed trials are not
ranked as fast solutions. The control results below use repeated measurements.

This closes the allocation investigation and provides a working CLI setting,
but **does not make AADL competitive with Choco or reliable under the default
optimization budget**. Further Z3 search work remains in #66. Increasing a limit
is an explicit user choice; the backend does not silently replace the configured
budget or weaken optimality certification.

## Controls and reproduction

The controls compare the literal-string-key build with the additional allocation
and optimization-setup changes. They use the same protocol as the
[string-enumeration experiment](string-enumeration.md): three sequential,
fresh-JVM repetitions per build, randomized workloads, alternating build order,
Java 21, a 4 GiB heap and a 32 MiB stack on the Ryzen 9 9950X3D2 / WSL2 host.
No local tests or builds overlapped these measurements; the host was shared.

| Control | Literal keys (s) | Allocation bounds (s) |
|---|---:|---:|
| Dissertation Linux, first instance | 2.974 | 2.998 |
| Boolean 256, first instance | 0.755 | 0.730 |
| Relational string model, first instance | 0.655 | 0.655 |
| Twelve string values, complete enumeration | 0.856 | 0.856 |
| Eight integers, complete permutation enumeration | 0.453 | 0.453 |
| Complete Pareto front, 201 vectors | 1.309 | 1.309 |
| Five-objective phone, 32 vectors | 1.057 | 1.058 |
| Past operators 24, first trace | 0.579 | 0.579 |

There is no material slowdown in these selected controls. Differences around
0.025 seconds are too small to separate from host variation. Complete counts and
Pareto fronts agree; this is not a claim that every model is regression-free.
[Control measurements](allocation-controls.csv) retain every repetition and phase.

Allocation regressions cover inherited scopes, required multiplicities, per-parent
set bounds, bags, empty targets, recursive containment, temporal identities and
explicit atom positions. Small exhaustive Choco comparisons independently check
solution sets and decoded witnesses. Full local verification and packaged-backend
checks pass.

`review-cases.py` includes `aadl`, selected with `--filter '^aadl$'`. It accepts
`--backends`, `--solver-timeout` in milliseconds, `--z3-max-slots`, and a separate
whole-process `--timeout` in seconds. The runner preserves source bounds and scope
files, retains partial Z3 progress, and requires all seven instances plus successful
completion before marking an AADL trial valid. A timeout after seven outputs would
still be incomplete. Use a fresh result directory for each configuration.
