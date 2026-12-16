# Clafer Java tools

This bundle contains `claferc` (compiler), `clafersg` (solution generator with
Choco, Z3 and temporal Alloy), and `clafer-ls` (language server). It also includes
the Alloy 6.2 validator and Ecore-to-Clafer converter. It contains no Haskell
compiler or toolchain, and does not install a command named `clafer`.

## Release artifacts

The Java release artifacts are `clafer-java-0.6.1.tar.gz` and
`clafer-java-0.6.1.zip`, accompanied by `SHA256SUMS`. Both archives contain the
same tools and dependencies; their filenames do not select a CPU or OS.
They supersede the earlier `clafer-tools-java-0.6.1-linux-x86_64.tar.gz` bundle,
which omitted the Alloy validator. Use the new archives for release downloads
and editor integration checks.

## Use an archive

Extract `clafer-java-<version>.tar.gz` on Linux/macOS or the corresponding ZIP on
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
claferc -m alloy --validate --tooldir="/path/to/clafer-java" model.cfr
claferc -e --tooldir="/path/to/clafer-java" model.ecore
```

The Ecore converter writes its translated model to stdout after a conversion
banner. An exception or empty model output is a failure even if the converter
exits successfully. For an editor, select `claferc.jar` or the `claferc` command as its
compiler and `clafer-ls.jar` as its language server. Older editor defaults that
invoke `clafer -m choco` must be migrated first. Existing JavaScript models are
still accepted by `clafersg`; this package does not add a JavaScript exporter.
Explicit legacy options and remaining fallback requests require a separately
installed Haskell compiler. Consult the retirement inventory in the source
repository before retiring it for a deployment. ClaferWiki's adapter can use
this compiler, but its Gitit host is still a separate Haskell application.

CI checks archives on Linux, Windows and Apple Silicon macOS. Intel macOS is a
manual compatibility job. Native solver support follows the bundled Alloy and
Z3 libraries; other CPU/OS combinations have not been certified by this job.

## Build and check a release candidate

From the source checkout, with Python 3.11+, Maven and JDK 21 installed:

```sh
mvn clean verify
python3 release/package.py
python3 ci/installation/fetch.py ../installation-consumers
python3 ci/release.py --consumers ../installation-consumers
```

The assembler downloads the external JARs pinned in `release/dependencies.json`
and verifies their SHA-256 checksums, including cached copies. An offline build
can supply these files with `--dependencies-dir DIRECTORY`. Maven packages must
already exist and match the current project version. The assembler includes only
explicitly selected files, never the source checkout or the Haskell reference
used by tests. `make release` runs the assembler on an existing Maven build.

Archives and `SHA256SUMS` are written under `target/release`, alongside the
`bundle` directory used by Docker. Each archive includes a manifest of its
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
