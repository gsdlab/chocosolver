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
JAR entry points, with packaged Windows launchers checked by release acceptance.

On Linux CI also builds the **real ClaferWiki adapter** from the pinned revision
of [claferwiki#30](https://github.com/gsdlab/claferwiki/pull/30), then exercises
cross-block references, diagnostics, UTF-8, standalone HTML and both SVG diagrams
against the packaged Java compiler. GHC builds the wiki client, not the Haskell
Clafer compiler. The adapter has no dependency on that compiler library. This
checks the adapter process contract; it does not replace full Gitit deployment
acceptance tests or a downstream-tool dependency audit.

The cutover also checks retired Choco/AlloyLtl exports and explicit Haskell
selection: they must fail without a compiler attempt, new outputs, or changes to
existing artifacts. Existing JavaScript input must still solve successfully.

## Running and interpreting the gate

After packaging the Java modules:

```sh
python ci/retirement.py . --report target/retirement.json
python ci/retirement.py . --require-retired --wiki-adapter ../claferwiki --report target/retirement.json
```

The adapter run requires GHC with `aeson` and `async`, plus Graphviz. CI requires
this check on Linux; other platforms check the Java wiki protocol directly.
The report is included with the CI test artifacts.

[The fallback inventory](../ci/retirement-fallbacks.json) is empty after the
cutover. Former dependencies have executable native or deliberate-retirement
checks; deleting an inventory entry alone is not sufficient. Any future entry
must still be exercised by the detector and prevents strict retirement.

`--require-retired` requires an empty inventory and the real wiki adapter check.
Linux CI now enforces it. Combined release acceptance applies the same native
and retired-command checks to the candidate archive and requires the full Gitit
and VS Code hosts. Reports distinguish compiler readiness from deployment
migration: optional claferIG still links Haskell's compiler library, and Gitit
itself remains a Haskell host. Those facts do not authorize removing an existing
legacy deployment before its configuration is migrated.

The semantic output comparisons in the existing model JSON, Alloy mapping and
compiler conformance tests remain the parity reference. This gate adds a check
for runtime dependencies and packaged consumer behavior rather than replacing
those comparisons.
