# Independent temporal-semantics checks

The `Temporal semantics` workflow checks the packaged Java compiler with Haskell
fallback blocked. It uses NuSMV's complete finite-state LTL model checker over
unconstrained Boolean propositions; these are equivalence checks over infinite
traces, without a user-selected trace-length bound.

The oracle is independent of Java's lowering implementation. The reference formulas
and recursive monitors are adapted from the MIT-licensed
[Clafer pattern suite](https://github.com/gsdlab/clafer/blob/83085855355374e5c3769912b60ede83a4c9c7f3/test/patterns/check-patterns.py).
The scope definitions follow the Dwyer pattern catalogue as documented there.
They describe the intended semantics, not captured compiler output. A discrepancy
requires a semantic investigation; do not regenerate the references from Java or
copy a legacy compiler bug into Java to make a test pass.

## Coverage and assumptions

* Every combination of `never`, `always`, `sometime`, `lonce`, `precede`, and `follow`
  with global, before, after, between, and after-until scope is compiled by
  `claferc -m clafer --core`. Its actual expansion must be equivalent to the
  independent formula. `lonce` means at most one contiguous block, not one state;
  precedence and response allow the matching event in the same state.
* Each reference is also expressed in Clafer using past-time operators and compiled
  through the Java frontend. This checks parsing and core printing of those operators.
* For `previous`, weak previous (`not previous not`), `once`, `historically`,
  `since`, and `triggered`, a nested assertion is compiled to Alloy. The test
  extracts the **actual generated formula**, abstracts its fixed parent's existence
  and its two global operands to Boolean propositions, and checks it against a
  recursive monitor. Equivalence is required whenever the parent exists, including
  after disappearance and reappearance. This abstraction assumes the stable parent
  identity used by the generated model and does not prove relational instance encoding.
* Positive and negative controls exercise both solver verdicts. In particular,
  unbounded `once` must have a counterexample against the lifetime-reset monitor.

For these propositional abstractions, NuSMV proves LTL equivalence. This suite does
not establish correctness of all Clafer semantics, relational encoding, quantifiers,
future-operator lifetime cancellation, or any backend's instance enumeration. The
existing frontend and backend tests remain necessary. The generated SMV model has
one specification; missing or ambiguous verdicts, missing counterexamples, nonzero
tool results, unsupported output syntax and timeouts fail the suite.

## Running locally

Build the frontend and obtain [NuSMV](https://nusmv.fbk.eu/), then run
from the repository root:

```sh
mvn -pl frontend -am -DskipTests package
python3 ci/temporal_semantics.py \
  --jar frontend/target/clafer-frontend-0.7.0-jar-with-dependencies.jar \
  --nusmv /path/to/NuSMV --keep target/temporal-semantics
```

Java 21 or newer is required. `--java` selects its executable; `--timeout` bounds
each compiler or solver process. Without `--keep`, temporary evidence is removed.
With it, a fresh directory holds source models, core/Alloy output, SMV properties,
solver logs (including counterexamples), and the result summary. The workflow
uploads that evidence even on failure. Neither a Haskell compiler nor its source
checkout is needed.

CI pins NuSMV 2.7.0 and verifies its download checksum. It downloads FBK's Linux
binary from the [CoLoMoTo conda channel](https://anaconda.org/colomoto/nusmv), because
FBK's own site rejects automated downloads. nuXmv, which the suite used before, gives
the same verdicts and also works with `--nusmv`. NuSMV is a separate test dependency;
it is not bundled with Clafer's releases. Ordinary Maven builds do not require it.
