# Java-only installation coverage

This gate runs `make install` into a directory containing spaces, then exercises the installed tools from unrelated working directories. Its runtime PATH contains only the installed bundle, Java, selected platform utilities, and a compiler tripwire. The tripwire is checked first and every native case must leave it untouched. No Haskell Clafer compiler is installed or invoked.

The gate reuses the native retirement contract for imported models, combined outputs, metadata/source mappings, core/provenance, diagnostics, wiki presentation and the supported Choco, Z3 and Alloy solver paths. Reusing the contract makes newly ported native cases apply to installed bundles too. The packaged language server is driven over JSON-RPC through initialization, outline, diagnostics and shutdown.

The pinned consumer revisions in `consumers.json` include the pending Java-default migration PRs. The harness loads the actual VS Code extension commands and shared web compiler modules with each application's configuration. UI/server hosting is stubbed; process creation, compiler execution, argument handling, import restrictions and artifact collection are real. It checks the editor's default compilation, validation of native formats, startup version checks and all three web applications' outputs, including ClaferIDE's separate core compilation. This is compiler integration coverage, not a browser or full VS Code UI test. Alloy Analyzer validation still requires its separately installed validator JAR.

On Linux, the existing real ClaferWiki adapter is also compiled and run against the installed launcher, including Graphviz rendering. GHC and its libraries are needed to build that Haskell host adapter; the adapter's runtime environment has no Haskell compiler on PATH. This does not claim Gitit itself has become Java software.

Windows checks invoke the installed JARs directly, as the editor and web integrations do. Unix checks additionally exercise the shipped shell launchers. The native solver libraries are loaded from the packaged JARs.

Build the packages, fetch consumers into a new directory with `ci/installation/fetch.py`, then run `ci/installation/verify.py ROOT --consumers DIRECTORY`. Add `--wiki-adapter CHECKOUT --ghc GHC` for the real wiki adapter. Consumer revisions must match the manifest and tracked sources must be unchanged. Update pins deliberately when their reviewed migration changes land.

Passing this gate establishes the listed installation paths; it does not declare all legacy commands retired. `ci/retirement.py` separately tracks remaining dependencies and its strict retirement gate still requires an empty inventory plus the real wiki check. Static Alloy/claferIG migration remains a later task.
