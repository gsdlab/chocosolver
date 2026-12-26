# Choco set-reference uniqueness

[Issue #82](https://github.com/gsdlab/chocosolver/issues/82) reports repeated targets in a set reference when its sibling heads have different children:

```clafer
enum T = a | b | c
R -> T 2
  child ?
```

Choco's symmetry order compares child structure, reference values and incoming-reference counts. Strictly ordered rows can still have equal reference values if another component distinguishes them. The compiler incorrectly used that order to omit the reference-uniqueness constraint.

The shortcut now requires both rows to contain their actual reference and no child or incoming-reference components. For live siblings under the same parent, the parent and unused-head tie breakers are equal, so strict ordering then implies different reference values. Otherwise uniqueness is enforced explicitly. Mandatory object-reference groups under a single parent use Choco's existing all-different constraint instead of quadratic pairwise checks. Optional heads, multiple parents and primitive references retain guarded checks.

Keys remain local to each declaration and parent, matching the [structural contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-structure.md). Bags retain repeated targets, and absent heads do not acquire uniqueness obligations.

## Correctness boundaries

| Input | Release outputs | Fixed outputs |
| --- | ---: | ---: |
| Reported enum model | 15, including illegal repeated targets | 12 valid instances |
| Both child shapes required | 9, including illegal repeated targets | 6 valid instances |
| Integer references restricted to three values | 15, including illegal repeated values | 12 valid instances |
| String references restricted to three values | 15, including illegal repeated values | 12 valid instances |
| Two incoming bag references, no children | 12, including illegal repeated targets | 9 valid instances |
| Bag version of the reported model | 21 | 21 |
| Anonymous targets (`T 3`) | 5 outputs, including an illegal repeated target | 4 outputs representing 3 valid instances |

The last row retains a pre-existing duplicate labeling of anonymous targets. Both valid labelings were already present in the release. Removing illegal repeated targets does not provide complete isomorphism elimination for Choco.

Exhaustive small-model tests check every decoded sibling key, independently expected instance sets, and agreement with Z3. They cover inheritance, optional heads and parents, separate parents, primitive values, incoming references, and bags. Comparisons across Choco symmetry and optimization modes label auxiliary sets explicitly when full symmetry channels are disabled, then compare instances modulo renaming. The Z3 differential fixture now uses the original source without the redundant distinctness workaround. Full verification and packaged backend checks pass.

## Performance controls

The baseline is `release-0-6-1` at `8776196a`. Each cell below is the median of three fresh JVM trials, with build order alternating between rounds and workloads shuffled within a round. Trials run sequentially with no concurrent local builds or tests. Times include startup, parsing, compilation and the requested search, with instance printing disabled. The environment is Java 21.0.13 on Linux/WSL, with a 4 GiB heap and 32 MiB stack.

The case studies use [ClaferCaseStudies revision 034a0789](https://github.com/gsdlab/ClaferCaseStudies/tree/034a07892a29803a94289f1b51491fd467a340c0), preserving their integer bounds and companion scopes. Only legacy primitive-reference colons are migrated to arrows, as in the [Choco setup controls](choco-domain-addition.md).

| Workload | Release (s) | Fixed (s) |
| --- | ---: | ---: |
| doorLocks, first instance | 3.822 | 3.872 |
| powerWindow, first instance | 2.920 | 2.920 |
| driverPowerWindow, first instance | 1.718 | 1.717 |
| driver, first optimum | 4.673 | 4.723 |
| AADL_Complete, first optimum | 2.218 | 2.269 |
| doorLocks, 300 instances | 7.178 | 7.179 |
| driver, all optima | 5.074 | 5.024 |
| AADL_Complete, all optima | 2.269 | 2.269 |

All case-study trials retain the expected enumeration limits and complete optimization counts: doorLocks reaches 300 instances, while driver and AADL exhaust six and seven optimal instances respectively. [Individual measurements](choco-reference-uniqueness-controls.csv) include search progress as well as whole-process time.

Generated controls use `T n` and `R -> T n`. The child-bearing cases add `child ?` under `R`; the incoming-reference case adds `selector ->> R n`. All request the first instance using inferred declaration scopes. They measure the cost of restoring the key constraints as well as retention of the shortcut for plain reference collections.

| Generated workload | Release (s) | Fixed (s) |
| --- | ---: | ---: |
| leaf-64 | 0.364 | 0.368 |
| leaf-256 | 1.412 | 1.417 |
| children-16 | 0.393 | 0.396 |
| children-32 | 0.447 | 0.454 |
| children-64 | 0.600 | 0.611 |
| children-128 | 1.063 | 1.097 |
| incoming-16 | 0.364 | 0.350 |

The largest generated median increase is about 34 ms (3.2%) at 128 heads with children; the observed before/after ranges overlap there. Plain reference collections remain essentially unchanged. These selected case studies and size controls show no material performance regression; they do not establish a guarantee for every model. [Individual generated measurements](choco-reference-uniqueness-generated.csv) retain all repetitions.
