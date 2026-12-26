# AADL reference-search follow-up

[Issue #66](https://github.com/gsdlab/chocosolver/issues/66) still exposes a large
search gap after the [allocation fix](allocation-bounds.md). This follow-up
reduces the cost of encoding and searching object-reference collections. It
keeps the original scopes, integer bounds and optimality checks.

## Why reference collections were expensive

AADL contains large collections of set references such as `flowElements` and
`Cfeatures`. Previously, every sibling pair received a uniqueness constraint,
and symmetry setup constructed whole-model permutations even for reference
heads with no children or incoming references. A group of 40 candidate heads
needed 780 pairwise comparisons.

Object-reference uniqueness now uses `Distinct`, with a distinct negative
padding value for each inactive head. Live targets have positive IDs, so padding
cannot collide with a live target. This preserves uniqueness over live heads
without constraining arbitrary absent-reference values.

For static leaf heads of a single concrete declaration, with no incoming
references or subtypes, search can sort their targets directly. Presence is
already a prefix. Strict adjacent ordering therefore enforces set uniqueness
with 39 comparisons for 40 heads, while retaining a representative of every
isomorphism class. Bags use non-strict ordering and keep repeated targets.
General reference graphs, temporal pools and explicit atom positions retain
the general symmetry encoding. Assertion checks and source-mapped unsat cores
keep the unordered domain.

For AADL, the search assertion count falls from 159,802 to 18,412. The candidate
count remains 5,779; this change does not reduce the model's domain. The
[structural contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-structure.md)
requires set keys within each declaration's containment fiber; the optimization
uses that requirement, not a stronger global uniqueness assumption.

## Measurements

The input is the pinned
[AADL_Complete model](https://github.com/gsdlab/ClaferCaseStudies/blob/034a07892a29803a94289f1b51491fd467a340c0/PlainClafer/PreviousWork/Other/AADLToClafer/AADL_Complete.cfr)
with its companion scope file. Only legacy primitive-reference colons are
migrated to arrows. Integer bounds remain −100 through 100. Trials use the
packaged CLI in sequential fresh Java 21 processes, with a 4 GiB heap and
32 MiB stack on the shared WSL2 host. Local builds and tests do not overlap the
reported timing runs. A timeout is inconclusive, never an optimum certificate.

With an explicit 30-second limit per solver check, the changed build completes
all seven optimal instances in all three trials: **102.903 seconds median**,
with a range of 93.315–110.600 seconds. The current release returns inconclusive
without an instance at the same check budget. Choco completes the same source
and scopes in **2.572 seconds median**.

| AADL configuration | Outcome | Whole-process time (s) |
|---|---|---:|
| Current release, default 10-second checks | Inconclusive; no instance | 34.237 |
| Reference ordering, default 10-second checks | Inconclusive; no instance | 26.173 |
| Current release, 30-second checks | Inconclusive; no instance | 74.279 |
| Reference ordering, 30-second checks | Complete; 7 optima in every trial | 102.903 median |
| Choco | Complete; 7 optima in every trial | 2.572 median |

The successful reference-ordering and Choco entries each summarize three trials;
the other entries are single bounded trials. A separate 180-second process
deadline applies throughout. [Measurements](reference-search-aadl.csv) retain
all trials and first/last instance times. Inconclusive runs are not ranked as
fast solutions. The earlier allocation report remains historical; these trials
use the current release after the cardinality and string-union fixes.

This is a partial improvement for #66. The default optimization budget still
times out, and AADL remains much slower than Choco. Selecting `--timeout 30000`
is an explicit user choice; the backend does not silently raise the budget,
reduce scopes, or weaken the independent optimality proof.

A separate phase diagnostic explains the remaining default-budget failure:
Z3's native optimizer first returns UNKNOWN at its ten-second limit, then the
fallback feasibility check also times out before finding a candidate. This is
still a search bottleneck, not an allocation rejection or a failed optimality
certificate. The larger-budget runs independently certify the optimum and
exhaust its ties. Further work should target those reference-domain searches.

The controls use three fresh-JVM repetitions per build, alternating build order
and randomizing workloads. Both builds include the merged [local-cardinality fix](https://github.com/gsdlab/chocosolver/pull/75)
and [string-union fix](https://github.com/gsdlab/chocosolver/pull/76). Medians are shown below; [measurements](reference-search-controls.csv) retain
every repetition, phase and completion state.

| Control | Before (s) | After (s) |
|---|---:|---:|
| Dissertation Linux, first instance | 3.049 | 3.024 |
| Boolean 256, first instance | 0.730 | 0.731 |
| Relational strings, first instance | 0.630 | 0.629 |
| Twelve string values, complete enumeration | 0.805 | 0.806 |
| Eight integers, complete permutation enumeration | 0.453 | 0.453 |
| Sixty-four integers, first instance | 0.529 | 0.529 |
| 24 reference targets, SAT | 0.504 | 0.478 |
| 24 reference targets, pigeonhole UNSAT | 0.428 | 0.428 |
| Published adaptive cruise control, first instance | 0.453 | 0.453 |
| Published allocation, first instance | 0.529 | 0.529 |
| Dense linear arithmetic, first instance | 0.604 | 0.604 |
| Complete Pareto front, 201 vectors | 1.334 | 1.284 |
| Five-objective phone, 32 vectors | 1.057 | 1.057 |
| Temporal cycle, UNSAT bound | 4.156 | 4.181 |
| Temporal cycle, first trace | 4.432 | 4.458 |
| Past operators 24, first trace | 0.579 | 0.579 |

All paired satisfiability results, solution counts and exhaustion states agree.
No material slowdown appears in these selected controls. Differences of a few
hundredths of a second are within host and process-sampling variation; this is
not a claim that every workload is regression-free.

## Regression boundaries

Small exhaustive comparisons with Choco check complete solution sets and decoded
witnesses for sets, bags, separate parents, inherited keys, sparse target IDs,
empty targets, incoming references and child-bearing heads. A separate AADL
validation pins each of the seven decoded Z3 solutions back into Choco with all
original constraints and scopes retained. Every witness is valid, each objective
is `total_latency = 10`, and Z3 proves exhaustion. Direct checks ensure
that absent reference values do not create false conflicts and that assertion
solving still admits unordered target assignments.

The child-bearing example exposed an existing Choco discrepancy:

```clafer
enum T = a | b
R -> T 2
  child ?
```

That release produced repeated targets when the child shapes differed, and the
Z3 performance patch left that Choco behavior unchanged. The subsequent
[reference-uniqueness correction](choco-reference-uniqueness.md) restores the
missing key checks. The differential fixture now checks the original source
and its four valid instances without an extra distinctness constraint.

## Bounded-enumeration follow-up

The review found slower, more variable enumeration on `scopes.cfr` after this
change. The [follow-up comparison and fix](scopes-stability.md) measures the
release before and after #80, simplifies inactive-reference handling in static
search, and checks that the AADL improvement is retained.

The [certified-witness follow-up](certified-witnesses.md) measures a later
first-result improvement while retaining these scope and feasibility limits.
