# WSAP: equal allocations, different output counts

The published [optimization_wsap model](https://github.com/gsdlab/ClaferCaseStudies/blob/034a07892a29803a94289f1b51491fd467a340c0/PlainClafer/PreviousWork/Other/CaseStudy2.DataCenterResourceAllocation/optimization_wsap.cfr)
has **86 distinct optimal allocations**. Z3 emits each once. Choco emits 226
optimal instances, which are exactly the same allocations with some identical
service instances renamed. Both maximize `total_free` to **1**. The discrepancy
tracked in [#85](https://github.com/gsdlab/chocosolver/issues/85) does not indicate
missing Z3 allocations or invalid Choco allocations on this model.

## Independent check

There are seven services on three named machines:

| Service | Instances | CPU per instance |
| --- | ---: | ---: |
| Mail | 2 | 4 |
| Search | 2 | 3 |
| Calendar | 2 | 1 |
| Drive | 1 | 2 |

The machine capacities are 10, 16 and 14. The model requires each machine's CPU
load to be **strictly below** its capacity. An independent enumeration checks all
3^7 assignments, rejects capacity violations, and maximizes the number of empty
machines. It finds 226 optimal assignments when service instances are labeled.
Sorting the machine assignments within each service declaration gives 86 classes.
The three named machines and the four different service declarations are never
interchanged.

This comparison checks the decoded instances before removing names: every
service's requirement, its machine reference, the inverse `services` collection,
set-reference uniqueness, machine capacity/utilization, free-machine flag, and
reported objective must agree with the assignment. Those checks establish that
all other values and relations are determined by the allocation, so the key does
not hide another observable difference. Both backends' complete allocation sets
match the independently enumerated set.

| Choco outputs per distinct allocation | Distinct allocations |
| ---: | ---: |
| 1 | 18 |
| 2 | 40 |
| 4 | 24 |
| 8 | 4 |

The multiplicities arise from swapping the two Mail, Search and Calendar service
instances. This explains 226 outputs across 86 allocations. The reference-key
correction in [#84](https://github.com/gsdlab/chocosolver/pull/84) leaves these
counts unchanged: these are legal renamed instances, not repeated set targets.

## Regression coverage and benchmark interpretation

`WsapConformanceTest` contains a compact allocation model using the published
data and an independent finite assignment oracle. It checks both backends'
complete optimal allocation sets and every decoded witness. Setting the
`wsap.model` system property to a migrated copy of the linked published model
also checks the original; both forms pass. Only legacy primitive-reference
colons are migrated to arrows, and the source integer bounds remain -100..100.

The test permits Choco to improve its duplicate elimination later, while
requiring that no distinct allocation disappear or be added. Z3 must emit each
allocation once. It uses no production graph-isomorphism helper as its oracle.

`review-cases.py` now includes WSAP with backend-specific emitted-count
expectations. The case-study table reports emitted outputs separately for each
backend. Its timings measure complete enumeration under those output contracts;
Choco emitting more outputs is not evidence that it finds more distinct answers.
This change adds coverage and clarifies the comparison; it does not change either
backend's search or symmetry-breaking policy.

## Complete-enumeration measurements

Three sequential, randomized fresh-JVM trials on `release-0-6-1` at `8776196a`
used Java 21, a 4 GiB heap and a 32 MiB stack on the same WSL2 host as the
[case-study comparison](review-fixes.md). All builds and tests finished before
these trials. The published source and inferred scopes were retained, with
printing disabled. Whole-process medians were **1.567 seconds for Z3**
and **0.966 seconds for Choco**. Every trial exhausted its optimal
instances with the counts above. [Measurements](wsap-conformance.csv) preserve
the repetitions; they exclude the independent oracle and witness checks.
