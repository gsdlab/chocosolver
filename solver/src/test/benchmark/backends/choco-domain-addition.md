# Fragmented domain addition and Choco setup

[Issue #69](https://github.com/gsdlab/chocosolver/issues/69) reported a doorLocks setup regression after constructive disjunction was enabled in #56. Rewriting a sum repeatedly unions shifted copies of the right-hand domain. When the left operand is a fragmented partial sum, that creates many growing intermediate unions.

Domain addition is commutative. Iterating over the operand with fewer regions reduces that work while retaining the exact pairwise sum, including every hole. Constructive disjunction, its hypotheses, and its deductions remain enabled.

## Repeated case-study controls

Median whole-process seconds to the first instance, including JVM startup, parsing, compilation and solving:

| Model | Before #56 | With #56 | With the domain-addition fix |
| --- | ---: | ---: | ---: |
| doorLocks | 5.175 | 17.758 | 4.073 |
| powerWindow | 3.421 | 2.970 | 3.171 |
| driverPowerWindow | 2.018 | 1.868 | 1.918 |
| driver optimization | 3.973 | 4.372 | 4.073 |
| AADL_Complete | 3.071 | 2.319 | 2.470 |

Each cell contains three fresh JVM trials. Version order alternated between rounds, and model order was shuffled within each round; trials ran sequentially with no other builds or benchmarks running. The small changes on the other models have overlapping observed ranges. This sample supports removing the large doorLocks regression and retaining the larger gains from #56; it is not a claim that every workload gets faster.

The baseline before #56 is `418c8513`. The performance baseline includes #56 at `54b7bbf4`; the additional benchmark code does not change Choco. The fixed implementation is `ff84cf56`, based on release `0aed23e7`. Java 21.0.13 on Linux/WSL, 4 GiB maximum heap and 32 MiB thread stacks were used. Output printing was disabled. The source integer bounds and companion scopes were preserved.

Sources are pinned to [ClaferCaseStudies revision 034a0789](https://github.com/gsdlab/ClaferCaseStudies/tree/034a07892a29803a94289f1b51491fd467a340c0). Only legacy primitive-reference colons were updated to arrows. `regression-cases.py` prepares these cases and records whole-process time and time between enumeration results; `choco-domain-addition.csv` contains the individual setup trials.

The full verification and packaged-backend checks pass. Domain tests compare results with independently enumerated pairwise sums, cover both operand orders, and retain a large sparse-domain regression case.

## Bounded enumeration

The same three-round comparison also requested 300 doorLocks instances. All trials reached that limit; this is bounded enumeration, not a claim of exhaustion.

| Version | Whole-process median (s) | Median time after first instance (s) | Median later instances/s |
| --- | ---: | ---: | ---: |
| before | 8.231 | 3.194 | 93.6 |
| release | 20.409 | 3.284 | 91.1 |
| fixed | 7.179 | 3.362 | 88.9 |

The fix removes the setup penalty while preserving later-instance throughput. Individual measurements are in `choco-domain-addition-throughput.csv`.

## Large sum bounds follow-up

[Issue #81](https://github.com/gsdlab/chocosolver/issues/81) exposed overflow in the backward bounds calculation for addition. The correction uses wider intermediate arithmetic, intersects before converting back to integer bounds, and rejects additions whose initial bounds or constant offset cannot be represented. The fragmented-domain optimization above remains in place.

The same pinned case studies were compared against `release-0-6-1` at `cae5433b`, using three fresh JVM trials per cell. Versions alternated between rounds, model order was shuffled, and trials ran sequentially after all builds and tests finished. The environment, source adaptation, scopes, heap and stack settings match those described above. These are median whole-process seconds:

| Workload | Before the bounds fix | With the bounds fix |
| --- | ---: | ---: |
| doorLocks, first instance | 3.923 | 3.822 |
| powerWindow, first instance | 2.970 | 2.920 |
| driverPowerWindow, first instance | 1.717 | 1.717 |
| driver, first optimum | 4.673 | 4.723 |
| AADL_Complete, first optimum | 2.269 | 2.269 |
| doorLocks, 300 instances | 7.229 | 7.179 |
| driver, complete Pareto front | 5.074 | 5.074 |
| AADL_Complete, complete Pareto front | 2.269 | 2.269 |

All trials preserved the requested or exhausted result counts: doorLocks reached 300 instances, and driver/AADL exhausted their six/seven optima respectively. No material slowdown appeared in these controls; the small timing increases overlap the observed ranges. This checks these workloads, not every possible model. Individual measurements are in [choco-sum-bounds.csv](choco-sum-bounds.csv).
