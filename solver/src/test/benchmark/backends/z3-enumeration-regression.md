# Z3 cardinalities and repeated enumeration

[Issue #70](https://github.com/gsdlab/chocosolver/issues/70) reported slower enumeration of driverPowerWindow after #56, despite a faster first result.

## What changed

The structural encoder began using native pseudo-Boolean `at-most` constraints for upper bounds of one over three or more candidates. Other model cardinalities remained integer arithmetic. In this model, replacing those native constraints with the equivalent arithmetic bound restores repeated-check performance. The two-candidate Boolean shortcut, slot indexes, flattened sums and lazy unsat-core solver remain in place.

The diagnostic comparison found no change to instance-blocking clause construction. Both versions added exactly one clause per returned instance. The new base formula was smaller (11,286 assertions versus 12,439 before #56), but reaching 300 instances required about 17.7 million decisions and 41.4 million propagations, versus 6.6 million and 12.4 million before. Replacing only the larger native at-most constraints reduced those figures to about 6.5 million and 14.0 million. These are diagnostic solver counters, not the final timing measurements below.

## Repeated packaged-CLI measurements

Three sequential fresh-JVM trials per version, requesting 300 instances with printing disabled:

| Version | Whole-process median (s) | Median time after first instance (s) | Median later instances/s |
| --- | ---: | ---: | ---: |
| before | 10.436 | 7.901 | 37.8 |
| release | 23.763 | 22.041 | 13.6 |
| fixed | 9.884 | 8.028 | 37.2 |

Every trial returned the requested 300 instances. This is bounded enumeration, not proven exhaustion. The later-instance rate measures the interval from the first to the 300th emitted instance and excludes frontend/setup time. Whole-process time includes startup, parsing, compilation, solving and decoding.

The comparison before #56 uses `418c8513`; the release comparison uses `c64c959f`, which also includes the merged string-symmetry fix. The corrected implementation is `a44bc247`, based on release `0aed23e7`. The case-study input is pinned to [ClaferCaseStudies 034a0789](https://github.com/gsdlab/ClaferCaseStudies/blob/034a07892a29803a94289f1b51491fd467a340c0/PlainClafer/Automotive/BodyDomain/PowerWindow/driverPowerWindow.cfr), retaining the companion scopes and integer bounds. Only legacy primitive-reference colons are changed to arrows. The reusable `regression-cases.py` runner is added in [#74](https://github.com/gsdlab/chocosolver/pull/74).

Java 21.0.13 on Linux/WSL, a 4 GiB maximum heap and 32 MiB thread stacks were used. Version order alternated across rounds. No other tests, builds or benchmarks ran alongside the measurements.

## Broader controls

Whole-process medians in seconds for the existing benchmark suite, with the same three-round methodology:

| Model | Release | Corrected | Outcome |
| --- | ---: | ---: | --- |
| boolean-256 | 0.731 | 0.730 | SAT |
| cycle-8-bound-7 | 0.579 | 0.554 | UNSAT |
| cycle-8-bound-8 | 0.604 | 0.604 | SAT |
| dissertation-linux | 2.949 | 3.076 | SAT |
| front-200 | 1.284 | 1.309 | SAT |
| pareto-phone5 | 1.057 | 1.057 | SAT |
| past-24 | 0.580 | 0.579 | SAT |
| pigeonhole-24-1 | 0.453 | 0.428 | UNSAT |

The selected controls show no material slowdown. Linux's median increases by about 0.13 seconds (4%); the small sample has overlapping observed ranges. Feasibility, known generated outcomes and complete objective fronts retain their expected results. These are workload-specific controls, not a guarantee about every model.

Full local verification and packaged-backend checks pass. New tests exhaustively check the configurations of wide groups under optional parents. A related regression in the same code is also corrected: a global supertype extent may contain nested subtypes under another parent, so a single possible parent still needs a local extent filter. An explicit-model regression verifies both valid configurations instead of incorrectly reporting UNSAT.

## First-instance and string follow-ups

Separate cold-process runs requesting only one driverPowerWindow instance have medians 1.718 seconds (release) and 1.818 seconds (fixed). The corrected encoding trades about 0.10 seconds of first-result latency for the large reduction in repeated-check time.

The previously fixed string workloads retain their complete result counts:

| Model | Release median (s) | Corrected median (s) |
| --- | ---: | ---: |
| corpus-string-relations | 0.655 | 0.655 |
| enumerate-strings-12 | 0.830 | 0.806 |

These additional controls ran after local verification finished, again as sequential fresh processes with three trials per cell. Individual measurements are in `z3-enumeration-first.csv` and `z3-enumeration-string-controls.csv`.

## Review follow-up: latency trade-offs and the release snapshot

[The review of #75](https://github.com/gsdlab/chocosolver/pull/75#issuecomment-7702403070)
found slower complete driver optimization and a slower first doorLocks instance,
alongside the faster repeated enumeration. This is the remaining performance
note in [the 0.6.1 tracker](https://github.com/gsdlab/chocosolver/issues/85).

Fresh measurements reproduce that historical trade-off. The release snapshot
has lower medians than the pre-#75 baseline for both workloads, while retaining
the repeated-enumeration gain:

| Workload | Before #75 (s) | After #75 (s) | Release snapshot (s) | Outcome in every run |
| --- | ---: | ---: | ---: | --- |
| driver, complete Pareto enumeration | 2.073 | 2.290 | 1.517 | 6 optima; exhausted |
| doorLocks, first instance | 48.106 | 67.740 | 42.191 | 1 instance; bounded |
| driverPowerWindow, 300 instances | 6.469 | 3.598 | 3.450 | 300 instances; bounded |

Each cell is the median of three sequential fresh-JVM runs, with build order
varied between rounds. The versions are the [release immediately before
#75](https://github.com/gsdlab/chocosolver/tree/7eda5ba6872c20de4bb5558ff162469ec02e2c95),
[the #75 merge](https://github.com/gsdlab/chocosolver/tree/469175aa8f804214c5ab6faa8360f59eafafe1e8),
and [the release snapshot after #88](https://github.com/gsdlab/chocosolver/tree/8ddd09bdf257c72fa22dc01e5054634a9722c70a).
The snapshot includes #93–#95; #96 is not included. All use the same Z3 dependency.

Whole-process time includes JVM startup, frontend work, encoding, search and
instance decoding, with printing disabled. The existing pinned case-study inputs
and companion scopes are retained; only legacy primitive-reference colons become
arrows. Each build reads identical model paths. Driver requests up to 100 instances
and exhausts at six; the other workloads stop at the requested count. Java
21.0.13 on Linux/WSL, a 4 GiB heap and 32 MiB stacks match the earlier protocol.
No builds or other benchmark runs overlap these trials.

DoorLocks shows a noticeable timing spread: 41.20–60.57 seconds
before #75, 66.14–98.17 after it, and
39.83–44.03 in the release snapshot. The pre-#75 and release ranges overlap; the lower
release median is not a guarantee for each invocation. The table describes
selected workloads, not a general performance guarantee. [All individual
trials](z3-cardinality-release-controls.csv) retain the search-progress timings
and instance counts.

A separate control restores native `mkAtMost` clauses for upper-bound-one groups
larger than two, leaving the local-parent correction in place. Three alternating
fresh-JVM comparisons on the release snapshot give:

| driverPowerWindow, 300 instances | Whole-process median (s) | Median time after first instance (s) |
| --- | ---: | ---: |
| Current arithmetic encoding | 3.821 | 2.671 |
| Restored native at-most encoding | 7.126 | 6.039 |

Both encodings return the requested 300 instances in every trial, but restoring
native clauses reintroduces the enumeration penalty. The follow-up therefore
retains the current arithmetic encoding. [The native-control trials](z3-cardinality-native-control.csv)
record both startup-inclusive time and the interval from the first to the 300th
instance. These timings cover bounded enumeration, not exhaustion.
