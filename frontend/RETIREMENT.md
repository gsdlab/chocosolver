# Haskell compiler retirement contract

The regression gate runs packaged `claferc` and `clafersg` with their configured
legacy compiler replaced by a process that records an attempt and fails. A Java
subprocess control verifies that this detector works before checking the tools.
Each native case fails on **any** compiler attempt, even if the tool hides that
attempt behind a diagnostic. Neither successful model output nor a nonzero exit
status alone establishes independence from Haskell.

The gate covers combined compiler modes, rich/core JSON and explicit validation,
metadata and imported source mappings, stdin, layout, parse/resolution errors,
HTML error output, wiki fragments, Choco-solver/Z3 static solving and Alloy/Z3 temporal
solving. SAT witnesses and an UNSAT result are checked. Unix launchers are tested
from an installed-style directory containing spaces; Windows checks the packaged
JAR entry points, with packaged Windows launchers checked by the release archive checks.

The real ClaferWiki adapter is tested against the packaged Java compiler in
claferwiki's own CI and in the integration CI of the `clafer-tools` repository,
not here.

The cutover also checks retired Choco-solver/AlloyLtl exports and explicit Haskell
selection: they must fail without a compiler attempt, new outputs, or changes to
existing artifacts. Existing JavaScript input must still solve successfully.

## Running and interpreting the gate

After packaging the Java modules:

```sh
python ci/retirement.py . --report target/retirement.json
python ci/retirement.py . --require-retired --report target/retirement.json
```

The report is included with the CI test artifacts.

[The fallback inventory](../ci/retirement-fallbacks.json) is empty after the
cutover. Former dependencies have executable native or deliberate-retirement
checks; deleting an inventory entry alone is not sufficient. Any future entry
must still be exercised by the detector and prevents strict retirement.

`--require-retired` requires an empty inventory; CI enforces it on every platform.
The release archive checks apply the same native and retired-command checks to the
candidate archive; Gitit and the editors are tested with it in the integration CI of the `clafer-tools` repository. Reports distinguish compiler readiness from deployment
migration: optional claferIG still links Haskell's compiler library, and Gitit
itself remains a Haskell host. Those facts do not authorize removing an existing
legacy deployment before its configuration is migrated.

The semantic output comparisons in the existing model JSON, Alloy mapping and
compiler conformance tests remain the parity reference. This gate adds a check
for runtime dependencies and packaged consumer behavior rather than replacing
those comparisons.
