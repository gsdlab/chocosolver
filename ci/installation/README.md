# Java-only installation coverage

This gate runs `make install` into a directory containing spaces, then exercises the installed tools from unrelated working directories. Its runtime PATH contains only the installed bundle, Java, selected platform utilities, and a compiler tripwire. The tripwire is checked first and every native case must leave it untouched. No Haskell Clafer compiler is installed or invoked.

The gate reuses the native retirement contract for imported models, combined outputs, metadata/source mappings, core/provenance, diagnostics, wiki presentation and the supported Choco-solver, Z3 and Alloy solver paths. Reusing the contract makes newly ported native cases apply to installed bundles too. The packaged language server is driven over JSON-RPC through initialization, outline, diagnostics and shutdown. Alloy Analyzer validation still requires its separately installed validator JAR.

The projects that use the tools (the web tools, the wiki and the editors) are not tested here: they test the tools in their own CI, and together in the integration CI of the `clafer-tools` repository.

Windows checks invoke the installed JARs directly. Unix checks additionally exercise the shipped shell launchers. The native solver libraries are loaded from the packaged JARs.

Build the packages, then run `ci/installation/verify.py ROOT`.

Passing this gate establishes the listed installation paths; it does not declare all legacy commands retired. `ci/retirement.py` separately tracks remaining dependencies, and its strict retirement gate requires an empty inventory.
