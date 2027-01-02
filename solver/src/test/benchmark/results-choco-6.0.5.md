# Choco-solver 6.0.5 upgrade

This comparison isolates the dependency upgrade from 6.0.2 to 6.0.5 on
Clafer Java's [0.7.0 code](https://github.com/gsdlab/clafer-java/tree/4fa2eecb52c227b62afe434824beb900495a1e4e).
The full Maven verification passes with both versions. Clafer's arithmetic
propagators and reset wrapper retain their existing implementations. Completed
benchmark cases and the targeted SAT/SMT study show no result regressions.
Hard exhaustive cases remain inconclusive under the stated limits.

## Arithmetic and reset compatibility

The [upstream release](https://github.com/chocoteam/choco-solver/releases/tag/v6.0.5)
fixes instantiated multiplication overflow. It does not make all of Clafer's
arithmetic replacements redundant:

* `PropTimesLong`: upstream's
  [long multiplication entailment](https://github.com/chocoteam/choco-solver/blob/v6.0.5/solver/src/main/java/org/chocosolver/solver/constraints/ternary/PropTimesNaiveWithLong.java)
  now uses a long product for instantiated operands. For two operands in
  `[65536,65537]` and product zero, it still returns `UNDEFINED` before
  instantiation; Clafer detects `FALSE` immediately. Retain this stronger
  reified entailment and the explicit long-comparison opposite.
* `PropSquareLong`: the upstream
  [even-power propagator](https://github.com/chocoteam/choco-solver/blob/v6.0.5/solver/src/main/java/org/chocosolver/solver/constraints/binary/PropPowEven.java)
  and Clafer both narrow a root in `[-100000,100000]` to `[-10,10]` for a
  square in `[0,100]`. This probe does not demonstrate a remaining square
  defect. Keep Clafer's exact long entailment and square-comparison opposite;
  replacing this implementation would require a separate equivalence check.
* `PropDivLong`: upstream
  [division](https://github.com/chocoteam/choco-solver/blob/v6.0.5/solver/src/main/java/org/chocosolver/solver/constraints/ternary/PropDivXYZ.java)
  still loses the valid dividend `-2147483647` when the dividend domain is
  `[-2147483647,-2147483646]`, divisor domain `[2,5]`, and quotient
  `-1073741823`. Clafer retains both valid dividends. Keep the replacement.
* `PropModLong`: upstream
  [variable-divisor remainder](https://github.com/chocoteam/choco-solver/blob/v6.0.5/solver/src/main/java/org/chocosolver/solver/constraints/ternary/PropModXYZ.java)
  still uses 32-bit absolute values and `2 * absMod`, and can scan wide operand
  domains. Keep the existing long-bound implementation and exact opposite.
  The narrow boundary probe agrees with upstream; no new wrong-solution claim
  is made for that probe.

[Solver.reset()](https://github.com/chocoteam/choco-solver/blob/v6.0.5/solver/src/main/java/org/chocosolver/solver/Solver.java)
still clears stop criteria and resets the search clock. `ResetKeepsLimits`
remains necessary to preserve a whole-search deadline across optimization and
enumeration resets. Dedicated tests cover repeated resets after expiry,
retention of an expired deadline when another limit is added, and a fresh
enumeration after exhausting an unlimited solver. Existing optimization and
deadline regressions also pass.

## Packaging

The assembled solver contains `dk.brics:automaton:1.13-1`, including the new
artifact's classes. Its source-distribution notice is preserved in the solver
JAR and release archives; see [the bundled-component notes](../../../../release/THIRD_PARTY.md).

## Regression comparison

The January 1, 2027 measurements use the repository's `StrategyBenchmark`
entry point and `compare.py`, with the same frontend, inferred scopes, and
integer range `-128..127` for both dependency versions. Each model runs in a
fresh JVM, with one untimed warm-up followed by one timed search. Construction
and frontend time are excluded. JVMs run sequentially, pairing versions for
each workload and alternating which version runs first; the workload order
is shuffled with seed 395. The host is Linux x86-64 (WSL2) with Temurin 21.0.13,
a 2 GiB heap and 64 MiB thread stack.

The bounded sample includes eight objective-bearing models from the frozen
positive corpus, plus `enforcingInverseReferences`,
`nested_quantifiers_with_membership`, `scopes`, `product`,
`reminder-modulo_division`, `nested-ifthenelse`, `abstract_multiplicity`, and
`group_cardinality_counts_child_instances`. Strategies are
`failureRateBasedFirst` (the default), `pickOnDom`, and `conflictHistory`.

Workload A requests the first ten instances with a ten-second search limit.
B requests exhaustive enumeration up to 100,000 instances with a five-second
limit; C uses the objective-bearing models with the same instance cap and a
ten-second limit. These B/C limits are shorter than the shell runner defaults:
an initial default-budget run already left inverse-reference enumeration
incomplete on both versions after thirty seconds. A cap or timeout never
establishes a complete count or Pareto front.

### Results

All completed pairs have identical instance counts and search-node counts;
completed C workloads also have identical Pareto fronts. No completion status
changes, errors, or process kills occurred. The comparison found no timing
difference exceeding its existing twofold/one-second rerun threshold.

Times below are totals over cases completed by both versions, in milliseconds.
The ratio is the geometric mean of `(new ms + 1) / (old ms + 1)`, following
`compare.py`. Most completed searches are short and subject to timer/JVM noise;
small ratios around one do not establish a speed improvement.

| Workload | Strategy | Completed in both | 6.0.2 ms | 6.0.5 ms | Time ratio |
| --- | --- | ---: | ---: | ---: | ---: |
| A | `conflictHistory` | 16/16 | 712 | 711 | 0.98 |
| A | `failureRateBasedFirst` | 16/16 | 998 | 872 | 0.97 |
| A | `pickOnDom` | 16/16 | 367 | 349 | 1.01 |
| B | `conflictHistory` | 12/16 | 241 | 246 | 1.01 |
| B | `failureRateBasedFirst` | 12/16 | 204 | 203 | 1.00 |
| B | `pickOnDom` | 12/16 | 231 | 228 | 0.98 |
| C | `conflictHistory` | 7/8 | 232 | 229 | 0.99 |
| C | `failureRateBasedFirst` | 7/8 | 180 | 188 | 1.04 |
| C | `pickOnDom` | 7/8 | 214 | 214 | 1.00 |

B reaches the time limit on `enforcingInverseReferences`,
`nested_quantifiers_with_membership`, `scopes`, and `objectivesMinMax` for
every strategy in both versions. C reaches it on `objectivesMinMax` for every
strategy in both versions. These searches are excluded from the time totals
and complete-result comparisons. This bounded screening does not establish
complete fronts or absence of performance regressions on those workloads.

## SAT/SMT by Example checks

A targeted Choco-solver run of the
[SAT/SMT by Example harness](https://github.com/kbak/ClaferCaseStudies/tree/26632a912d3035be320cacde24647df2123fec67/PlainClafer/SatSmtByExample)
passes on both dependency versions. The selection covers subset sums, Sudoku,
menu ordering, workshop production, queens, assignment, vessel dimensions,
package selection, and small job-shop scheduling. It includes complete
projected instance sets, optimization, and independent witness validation.
Each version is checked against the same independent problem oracles, rather
than comparing enumeration order. The per-process limit is thirty seconds.

These study checks provide additional semantic regression coverage. Their
diagnostic wall-clock durations are not used to claim a speed improvement;
the full multi-hour study and a new comparison of the unchanged Z3 and Alloy
backends are outside this dependency-upgrade check.
