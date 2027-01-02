# Search strategy benchmark

Compares Choco-solver search strategies on Clafer models. The strategy replaces the default
search (`PreferSmallerInstances`: `failureRateBasedFirst` since 0.5.8, i.e., `failureRateBased`
with the ties broken by the first variable instead of at random; `failureRateBased` since 0.5.3,
`minDomLB` before) in each
branching group, through `ClaferCompiler.intStrategyOverride`. The rest of the compilation
is unchanged. `analyze.py` compares the strategies with `minDomLB`.

Requires Maven, Java 21+, Bash and GNU `timeout` (`gtimeout` is also accepted).
The shell runner supports Linux and macOS. It builds the required Maven modules
from this checkout; no Haskell compiler or generated JavaScript is needed.

```
# From the repository root (the model directory is relative to your current directory):
solver/src/test/benchmark/run.sh <dir with .cfr models> [strategy...]
python3 solver/src/test/benchmark/analyze.py solver/target/benchmark/results
```

`run.sh` reads top-level `.cfr` files in place through the Java frontend, preserving
relative imports and inferred scopes. It inspects the parsed objectives, including
imported objectives, to select workload C. It runs three workloads:

* A: the first 10 instances,
* B: all instances, up to 100000, which checks that every strategy finds the same number,
* C: the full Pareto front of the models with objectives, which checks that the fronts are the same.

Each model runs in its own JVM, after one untimed warm-up run. The timed interval
measures search, excluding frontend loading and solver construction. The integer
range remains -128..127, as in the previous runner. Both warm-up and measurement
are covered by the outer process deadline. Reaching workload A's 10-instance target
within the time limit completes as `done`; hitting a time limit, or exceeding the
100000-instance cap in exhaustive workloads B and C (`--exhaustive`), is reported
as `limit` so a capped enumeration is not treated as a completed count or Pareto front.

Invalid models and constructs unsupported by the native Choco-solver frontend produce
`error` rows in A/B and diagnostics under `solver/target/benchmark/logs`. Models
that cannot be classified are excluded from C and remain visible in A/B. A process
that exceeds its outer deadline produces a `killed` row. No compiler fallback is
attempted, and no adjacent `.js` file is generated or read for a `.cfr` input.
Each invocation replaces the previous CSV results and logs in the benchmark output
directory.

The Java benchmark entry point still accepts existing `.js` files for historical
comparisons. Native and historical results should only be compared when model
semantics and scopes agree; frontend fixes may intentionally change legacy behavior.

The dedicated CI smoke check exercises the actual shell runner with Haskell
blocked, including imported objectives, source paths containing spaces, rejected
models, CSV names, and preserved source files.

Nodes and fails are deterministic for most strategies; times are for comparison on the same machine only.

To compare two versions, e.g., of choco-solver, run `run.sh` in a checkout of each and compare
the results with `compare.py <old results> <new results>`. Runs at the same time slow each
other down, so rerun the models whose times differ alone. The comparison of choco-solver 6.0.2
with 4.10.18 is in [results-choco-6.0.2.md](results-choco-6.0.2.md).
The 6.0.5 upgrade and bounded regression comparison are in
[results-choco-6.0.5.md](results-choco-6.0.5.md).

The strategies are listed in [StrategyBenchmark.java](../java/org/clafer/compiler/StrategyBenchmark.java).
`activityBased` restarts the search, so it returns duplicate instances and its counts are wrong.
