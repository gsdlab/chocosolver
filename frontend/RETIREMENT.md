# Haskell compiler retirement contract

The regression gate runs packaged `claferc` and `clafersg` with their configured
legacy compiler replaced by a process that records an attempt and fails. A Java
subprocess control verifies that this detector works before checking the tools.
Each native case fails on **any** compiler attempt, even if the tool hides that
attempt behind a diagnostic. Neither successful model output nor a nonzero exit
status alone establishes independence from Haskell.

The gate covers combined compiler modes, rich/core JSON and explicit validation,
metadata and imported source mappings, stdin, layout, parse/resolution errors,
HTML error output, wiki fragments, Choco/Z3 static solving and Alloy/Z3 temporal
solving. SAT witnesses and an UNSAT result are checked. Unix launchers are tested
from an installed-style directory containing spaces; Windows checks the packaged
JAR entry points (there is no native Windows launcher in this repository).

On Linux CI also builds the **real ClaferWiki adapter** from the pinned revision
of [claferwiki#30](https://github.com/gsdlab/claferwiki/pull/30), then exercises
cross-block references, diagnostics, UTF-8, standalone HTML and both SVG diagrams
against the packaged Java compiler. GHC builds the wiki client, not the Haskell
Clafer compiler. The adapter has no dependency on that compiler library. This
checks the adapter process contract; it does not replace full Gitit deployment
acceptance tests or a downstream-tool dependency audit.

## Running and interpreting the gate

After packaging the Java modules:

```sh
python ci/retirement.py . --report target/retirement.json
python ci/retirement.py . --wiki-adapter ../claferwiki --report target/retirement.json
```

The adapter run requires GHC with `aeson` and `async`, plus Graphviz. CI requires
this check on Linux; other platforms check the Java wiki protocol directly.
The report is included with the CI test artifacts.

[The fallback inventory](../ci/retirement-fallbacks.json) contains executable
examples of unresolved compiler dependencies and the action needed for each.
Every listed case must actually attempt the blocked compiler and fail without
leaving generated output. A case that becomes native fails the inventory check:
move it into the native cases in the same PR that implements it. Do not merely
change the expected result or delete coverage.

A green regression gate means the supported native paths stayed independent and
the recorded gaps still reproduce. **It does not mean Haskell can be retired.**
`--require-retired` additionally requires an empty inventory and the real wiki
adapter check. The inventory records fallback categories with representative
probes, not every possible unsupported model or unknown option. Unsupported
Alloy numeric constructs need an explicit backend/diagnostic policy; their
fallback is not proof that Haskell can solve them. Historical options and legacy
JavaScript consumers need compatibility decisions before removal.

The semantic output comparisons in the existing model JSON, Alloy mapping and
compiler conformance tests remain the parity reference. This gate adds a check
for runtime dependencies and packaged consumer behavior rather than replacing
those comparisons.
