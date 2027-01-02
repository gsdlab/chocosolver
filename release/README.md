# Clafer Java tools

This bundle contains `claferc` (compiler), `clafersg` (solution generator with
Choco-solver, Alloy and Z3, the last two for static and temporal models), and `clafer-ls` (language server). It also includes
the Alloy 6.2 validator and Ecore-to-Clafer converter. It contains no Haskell
compiler or toolchain, and does not install a command named `clafer`.

## Release artifacts

The Java release artifacts are `clafer-tools-java-<version>.tar.gz` and
`clafer-tools-java-<version>.zip`, each with its checksum, `<archive>.sha256`. Both
archives contain the same tools and dependencies, for Linux, macOS and Windows;
their filenames do not select a CPU or OS. They unpack into `clafer-tools-<version>/`,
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
legacy release. See the [migration guide](../MIGRATING_TO_JAVA.md) before changing a deployment. ClaferWiki's adapter can use
this compiler, but its Gitit host is still a separate Haskell application.

CI checks archives on Linux, Windows and Apple Silicon macOS. Intel macOS is a
manual compatibility job. Native solver support follows the bundled Alloy and
Z3 libraries; other CPU/OS combinations have not been certified by this job.

`clafersg` (`clafersg.cmd` on Windows, and direct `java -jar clafersg.jar`
invocations) uses optimized builds of MiniSat and of Alloy's MiniSat prover for
the current OS and CPU, each if the bundle has a loadable copy in
`lib/<os>-<arch>/` (`linux-x86_64`, `linux-aarch64`, `macos-arm64`,
`macos-x86_64`, `windows-x86_64` or `windows-arm64`), and Alloy's own build,
where it has one, otherwise. Bundled libraries take precedence over
`java.library.path`; explicit `-Dalloy.native.lib.<solver>=...` properties
(including `NO`) take precedence over everything. When a bundled library fails
to load on the host (for example, due to an older `glibc`/`libstdc++`), direct
`java -jar` invocations print a one-line notice to `stderr` and fall back to
Alloy's built-in MiniSat rather than dropping to SAT4J. MiniSat solves first,
and the prover finds the unsat cores. The archive that chocosolver builds has
none; the clafer-tools release adds them with `--add` (below).

## Build and check a release candidate

From the source checkout, with Python 3.11+, Maven and JDK 21 installed:

```sh
mvn clean verify
python3 release/package.py [--add DEST=SOURCE ...] [--doc-ref REF]
python3 ci/release.py
```

The assembler downloads the external JARs pinned in `release/dependencies.json`
and verifies their SHA-256 checksums, including cached copies. An offline build
can supply these files with `--dependencies-dir DIRECTORY`. Maven packages must
already exist and match the current project version. The assembler includes only
explicitly selected files, never the source checkout or the Haskell reference
used by tests. Packaged Markdown guides (`README.md`, `clafersg-README.md`,
`CHANGES.md`, `THIRD_PARTY.md`, `MIGRATING_TO_JAVA.md`,
`lsp/README.md`, `docs/*.md`, and the user-facing `frontend/` specs) have their
relative links updated for the bundle layout, with links to repository-only
files rewritten to GitHub URLs at `--doc-ref` (defaulting to the Maven version
in `pom.xml`) and verified before archiving. `--add DEST=SOURCE` (repeatable)
also bundles the file or folder SOURCE as DEST, a relative path in the bundle,
e.g., `--add lib=libraries/` for native libraries; it may not replace a bundled
file, and the manifest lists it. `make release` runs the assembler on an
existing Maven build.

The Z3 user guide is `docs/z3.md`; the developer encoding and conformance notes
in `z3/README.md` stay online, with packaged links pinned to the release revision.
For the website's next release entry, use `docs/z3.md` as the source of its `z3`
manual. Existing versioned manuals retain their original pinned sources.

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
registry. JavaScript/web integration tests run outside the image.


## Integration with the projects that use the tools

The web tools (ClaferIDE, ClaferConfigurator, ClaferMooVisualizer), the wiki (claferwiki) and the
editors (clafer-vscode, ClaferToolsST) are tested with these tools in their own CI, and together in
the integration CI of the `clafer-tools` repository, whose submodule pointers name the revisions
that go together. This repository's CI tests only the tools themselves; it checks out no other
project and records no other project's revision.
