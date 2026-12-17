# Clafer Java tools

This bundle contains `claferc` (compiler), `clafersg` (solution generator with
Choco, Z3 and temporal Alloy), and `clafer-ls` (language server). It also includes
the Alloy 6.2 validator and Ecore-to-Clafer converter. It contains no Haskell
compiler or toolchain, and does not install a command named `clafer`.

## Release artifacts

The Java release artifacts are `clafer-tools-java-0.6.1.tar.gz` and
`clafer-tools-java-0.6.1.zip`, each with its checksum, `<archive>.sha256`. Both
archives contain the same tools and dependencies, for Linux, macOS and Windows;
their filenames do not select a CPU or OS. They unpack into `clafer-tools-0.6.1/`,
the folder that the Haskell tools' bundle also unpacks into.

## Use an archive

Extract `clafer-tools-java-<version>.tar.gz` on Linux/macOS or the corresponding ZIP on
Windows. Keep the files together, add the extracted directory to `PATH`, and
install a 64-bit Java 21 runtime on `PATH`. The bundled Z3 library on Linux
requires glibc 2.38 or newer (for example, Ubuntu 24.04). Windows includes `.cmd` launchers;
all platforms can also use `java -jar <tool>.jar`. Graphviz is optional on the
host: install it for image rendering, embedded HTML diagrams and DOT validation.

```sh
claferc -m html --self-contained model.cfr
clafersg --file model.cfr --backend choco -n 1
clafersg --file model.cfr --backend z3 -n 1
clafer-ls --stdio
```

Alloy validation and Ecore conversion need the directory containing their JARs:

```sh
claferc -m alloy --validate --tooldir="/path/to/clafer-tools-<version>" model.cfr
claferc -e --tooldir="/path/to/clafer-tools-<version>" model.ecore
```

The Ecore converter writes its translated model to stdout after a conversion
banner. An exception or empty model output is a failure even if the converter
exits successfully. For an editor, select `claferc.jar` or the `claferc` command as its
compiler and `clafer-ls.jar` as its language server. Older editor defaults that
invoke `clafer -m choco` must be migrated first. Existing JavaScript models are
still accepted by `clafersg`; this package does not add a JavaScript exporter.
Retired export/frontend requests fail with migration guidance; installing Haskell
beside this bundle does not enable them. Historical workflows need a separate
legacy release. See the migration guide before changing a deployment. ClaferWiki's adapter can use
this compiler, but its Gitit host is still a separate Haskell application.

CI checks archives on Linux, Windows and Apple Silicon macOS. Intel macOS is a
manual compatibility job. Native solver support follows the bundled Alloy and
Z3 libraries; other CPU/OS combinations have not been certified by this job.

`clafersg` (`clafersg.cmd` on Windows) uses an optimized build of Alloy's MiniSat
prover for the current OS and CPU if the bundle has one in `lib/<os>-<arch>/`
(`linux-x86_64`, `linux-aarch64`, `macos-arm64`, `macos-x86_64`, `windows-x86_64`
or `windows-arm64`), and Alloy's own build otherwise. This archive has none; the
clafer-tools release adds them with `--add` (below).

## Build and check a release candidate

From the source checkout, with Python 3.11+, Maven and JDK 21 installed:

```sh
mvn clean verify
python3 release/package.py [--add DEST=SOURCE ...]
python3 ci/installation/fetch.py ../installation-consumers
python3 ci/release.py --consumers ../installation-consumers
```

The assembler downloads the external JARs pinned in `release/dependencies.json`
and verifies their SHA-256 checksums, including cached copies. An offline build
can supply these files with `--dependencies-dir DIRECTORY`. Maven packages must
already exist and match the current project version. The assembler includes only
explicitly selected files, never the source checkout or the Haskell reference
used by tests. `--add DEST=SOURCE` (repeatable) also bundles the file or folder
SOURCE as DEST, a relative path in the bundle, e.g., `--add lib=libraries/` for
native libraries; it may not replace a bundled file, and the manifest lists it.
`make release` runs the assembler on an existing Maven build.

Archives and their `.sha256` files are written under `target/release` (replacing
earlier ones), alongside the `bundle` directory used by Docker. Each archive includes a manifest of its
contents and dependency origins. Verify the archive checksum before extracting.
Archive timestamps/permissions are normalized; Maven JARs and the image's OS
packages are not claimed to be reproducible. CI uploads candidate archives as
workflow artifacts; publishing a release remains a separate maintainer action.

## Java runtime image

Build from the source checkout after assembling the archives:

```sh
docker build -f release/Dockerfile -t clafer-java:local .
python3 ci/release_container.py clafer-java:local
docker run --rm -v "$PWD:/data" clafer-java:local clafersg --file model.cfr -n 1
docker run --rm -v "$PWD:/data" clafer-java:local claferc -m html model.cfr
```

The image uses a pinned Temurin 21 JRE base on Ubuntu 24.04, includes Graphviz, and defaults to
an unprivileged user (UID/GID 10001). Make the mounted model directory writable
by that user when generating files, or select a suitable `--user UID:GID` on
Linux. Use `--tooldir=/opt/clafer` for Alloy validation or Ecore conversion.
The image contains the same tools as the archives, without Maven, Python, Node
or GHC. CI builds and tests the Linux x86-64 image without pushing it to a
registry. JavaScript/editor/web integration tests run outside the image.


## Combined release acceptance

The `Combined Java release acceptance` workflow packages the current Java revision once. Parallel jobs download that same archive and run the installed compiler/solver, bundled validation tools, language server, the real VS Code extension host, Sublime compiler integration, and the full ClaferIDE, ClaferConfigurator, ClaferMooVisualizer and Gitit browser smokes. VS Code runs a real desktop and language client; Sublime retains its existing host stubs. Web servers and browsers are real. The existing release matrix continues to cover Windows and Apple Silicon; the full combined application run is Linux-only.

`ci/acceptance/consumers.json` pins every consumer and its test harness to an immutable revision, with links to the corresponding reviews. ClaferIDE, ClaferConfigurator, ClaferMooVisualizer and ClaferToolsST use merged `release-0-6-1` revisions. Pending Alloy migrations are excluded until their compiler prerequisites and consumer changes have merged. Updating a pin requires rerunning acceptance. The applications' shared-platform submodules must match the recorded shared-platform revision. Gitit still uses GHC as its host; its plugin must not link the Haskell Clafer compiler, and the smoke blocks legacy compiler invocations.

The wiki pin remains provisional: [claferwiki#32](https://github.com/gsdlab/claferwiki/pull/32) depends on [claferwiki#30](https://github.com/gsdlab/claferwiki/pull/30), and both must complete review and merge before this gate is ready to merge. Then update the wiki pin to the merged release revision and rerun the complete acceptance workflow. A passing run against the provisional pin does not clear that dependency.

The Gitit consumer has a 180-minute job budget for a cold build of its Haskell host and dependencies; other consumers retain their 75-minute budget. The longer budget applies even when the Stack cache is empty.

Every job verifies the archive checksum and the extracted file checksums. The final job requires a passing report for every component, matching archive contents and consumer revisions. Missing, skipped, failed, duplicate or mismatched reports cannot produce acceptance. Browser traces and process logs are retained separately from the final report.

For local use, build and package the Java tools as described above, then run `python ci/acceptance.py prepare --consumers /path/to/consumers` into a new directory. Install each web application's locked npm dependencies and Playwright Chromium; build the pinned wiki's Gitit/plugin with Stack. Install VS Code's locked npm dependencies and provide Xvfb for its desktop smoke. Run `python ci/acceptance.py run --component NAME --archive ARCHIVE --sha256 CHECKSUM --consumers DIRECTORY --report REPORT` for every component listed by `--help`, and aggregate their reports with `python ci/acceptance.py aggregate --reports DIRECTORY --sha256 CHECKSUM --output REPORT`.

The installation component must pass the native and retired-command contract with an empty fallback inventory, including packaged static/temporal Alloy solving, assertions, exports, compiler options, scopes, reloads and saved XML import for Java parity. The Haskell `clafer` and `claferIG` executables are blocked by tested tripwires and must not appear in the Java archive. The pinned IDE, Configurator, VS Code and Sublime consumers use Java Alloy; final acceptance also requires the real Gitit and VS Code host/command checks. A successful report sets `compiler_retirement_ready` while keeping `haskell_retirement_declared` false: separate Haskell `clafer`/`claferIG` installations and private deployment cutover remain separate. The VS Code Alloy terminal checks live in clafer-vscode's extension-host suite, and the manual "Java upgrade acceptance" workflow covers editor upgrades. This workflow neither publishes a release nor changes a deployment.
