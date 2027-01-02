[![Java 21 backends](https://github.com/gsdlab/clafer-java/actions/workflows/ci.yml/badge.svg)](https://github.com/gsdlab/clafer-java/actions/workflows/ci.yml)

# clafer-java

##### v0.7.0

The Java implementation of [Clafer](http://clafer.org): a compiler (`claferc`),
a solution generator and multi-objective optimizer (`clafersg`) with Choco-solver 6.0.2,
Alloy 6.2.0, and Z3 backends, and a Language Server Protocol server (`clafer-ls`).
The project can be used from the command line or programmatically through the
Java API.

API Javadoc for Clafer 0.7.0, `org.clafer` (`clafersg`, `claferc`, and `clafer-ls`) is
published at [gsdlab.github.io/clafer-java](https://gsdlab.github.io/clafer-java/).

> **Naming note:** `choco-solver` (with a hyphen) refers to the
> [Java constraint programming library](http://choco-solver.org/); `chocosolver`
> is the former name of this repository. In Clafer Tools binary
> distributions, the CLI executable and JAR are named `clafersg` and
> `clafersg.jar` (`chocosolver.jar` is retired).

## Tools at a Glance

| Tool | Module | Artifact | Purpose |
| --- | --- | --- | --- |
| `claferc` | `frontend/` | `org.clafer:clafer-frontend` | Compiles `.cfr` models to explicit Clafer, Alloy 6, typed JSON, HTML, and DOT/CVL diagrams |
| `clafersg` | `solver/` | `org.clafer:clafersg` | Solves static and temporal `.cfr` (and legacy `.js`) models via Choco-solver, Alloy, or Z3; batch, REPL, validation, feasibility, and Pareto MOO |
| `clafer-ls` | `lsp/` | `org.clafer:clafer-language-server` | LSP language server for `.cfr` editors (diagnostics, outline, definition, references, hover, completion, rename) |
| — | `alloy/` | `org.clafer:clafer-alloy` | Alloy 6.2 / Kodkod backend for static and temporal solving |
| — | `z3/` | `org.clafer:clafer-z3` | Z3 backend with bundled native libraries for static/temporal solving, Pareto MOO, unbounded feasibility, and k-induction |

All Java tools run natively on Java 21 without a Haskell `clafer` installation.
Migrating from legacy Haskell workflows? Start with the
[migration guide](MIGRATING_TO_JAVA.md) and
[runnable examples](examples/migration/README.md).

## Installation

### Prerequisites

* **Java 21+** (64-bit, e.g., [Adoptium Temurin](https://adoptium.net/)).
* **Maven** (only when building from source; resolves Choco-solver, Alloy, and Z3 dependencies automatically).
* **Graphviz** (optional; required only to render DOT graphs to images or embed diagrams with `claferc --add-graph`).

### Binary distributions & release archives

* Download Clafer Tools bundles from
  [Clafer Tools - Binary Distributions](http://wiselab.uwaterloo.ca/clafer-tools-binary-distributions),
  unpack them, and add the directory to your `PATH`.
* To build or inspect the standalone Java-only ZIP/TAR archives (with Unix/Windows
  launchers, offline `docs/`, Alloy validator, and Ecore converter) or the Docker
  runtime image, see the [release guide](release/README.md).

### Building from source

```bash
git clone https://github.com/gsdlab/clafer-java.git
cd clafer-java
mvn install -DskipTests
```

This builds the executable JARs:

* `frontend/target/clafer-frontend-0.7.0-jar-with-dependencies.jar`
* `solver/target/clafersg-0.7.0-jar-with-dependencies.jar`
* `lsp/target/clafer-language-server-0.7.0-jar-with-dependencies.jar`

To install `claferc`, `clafersg`, `clafer-ls`, their launcher scripts, and the
guides under `docs/` into a target directory:

```bash
make install to=<target path>
```

### Maven dependency

To use the solver programmatically in a Maven project:

```xml
<dependency>
    <groupId>org.clafer</groupId>
    <artifactId>clafersg</artifactId>
    <version>0.7.0</version>
</dependency>
```

## Quick Start

```sh
# Generate up to 5 instances (backend selected automatically)
clafersg --file model.cfr -n 5

# Interactive REPL
clafersg --file model.cfr --repl

# Multi-objective Pareto optimization with Z3
clafersg --backend z3 --file model.cfr --moo -n 10

# Check assertions with exit codes (0 = pass, 2 = fail/undefined, 3 = inconclusive)
clafersg --file model.cfr -v --exit-code

# Compile to styled HTML and simplified / CVL Graphviz diagrams
claferc -m html -m graph -m cvlgraph --self-contained --add-comments model.cfr

# Start the language server on stdin/stdout
clafer-ls --stdio
```

Run `clafersg --help` or `claferc --help` for the complete option list.

## Documentation

| Guide | Topics covered |
| --- | --- |
| [CLI & REPL Guide](docs/cli.md) | `clafersg` modes, option reference, `--backend` selection, [instance names & JSON format 2](docs/cli.md#instance-names-and-json-compatibility), scopes & `.cfr-scope`, explicit models, Choco-solver escapes, Alloy XML import, and REPL commands |
| [Java & JavaScript API](docs/java-api.md) | Building `AstModel`s in Java, solving, optimization, min-unsat, unsat-core, and the JavaScript API |
| [Language & Backend Semantics](docs/language-and-backends.md) | Relational `inverse`/`closure`/`rclosure`, filtered aggregates (`sum`/`product`/`count`), [static index folds](docs/static-index-folds.md), union/arithmetic precedence, strings & encodings, decimals, `let` value capture, [temporal grid identity scopes](docs/temporal-grid-identities.md), and Choco-solver/Alloy/Z3 differences |
| [Z3 Backend Guide](z3/README.md) | Static/temporal Z3 solving, fixed-width bitvectors (`bv<N>`), Pareto optimization, unbounded feasibility, k-induction, strict definedness, and limits |
| [Language Server (`clafer-ls`)](lsp/README.md) | LSP capabilities, editor wiring, and build artifacts |
| [Migration Guide](MIGRATING_TO_JAVA.md) & [Examples](examples/migration/README.md) | Switching from Haskell `clafer` to `claferc`/`clafersg`, editor/web settings, and retired commands |
| [Web Tool Backend Configuration](docs/web-backends.md) | `backends.json` templates for ClaferIDE, ClaferMooVisualizer, and ClaferConfigurator |
| [Frontend & Compiler Specs](frontend/CLI_COMPATIBILITY.md) | Also: [indexed sequences](frontend/INDEXED_SEQUENCES.md), [HTML/graphs/wiki](frontend/PRESENTATION.md), [model JSON](frontend/MODEL_JSON.md), [Alloy metadata](frontend/ALLOY_METADATA.md), [Alloy escapes](frontend/ALLOY_ESCAPES.md), [temporal semantics](frontend/TEMPORAL_SEMANTICS.md), [retirement gate](frontend/RETIREMENT.md) |
| [Release & Deployment](release/README.md) | Packaging Java archives, Docker image, [deployment preflight](deployment/README.md), and [upgrade checks](ci/upgrade/README.md) |
| [Benchmarks](solver/src/test/benchmark/backends/README.md) | Cross-backend comparisons ([performance refresh](solver/src/test/benchmark/backends/performance-refresh.md), [review follow-up](solver/src/test/benchmark/backends/review-fixes.md)) |

## Editors & Web Tools

* **Editors:** [clafer-vscode](https://github.com/gsdlab/clafer-vscode) (VS Code, runs `clafer-ls`) and [ClaferToolsST](https://github.com/gsdlab/ClaferToolsST) (Sublime Text 4).
* **Web tools:** [ClaferIDE](https://github.com/gsdlab/ClaferIDE), [ClaferMooVisualizer](https://github.com/gsdlab/ClaferMooVisualizer), and [ClaferConfigurator](https://github.com/gsdlab/ClaferConfigurator) (see [web backend configuration](docs/web-backends.md)).

## Development & CI

* Run the full test suite: `mvn -B -ntp verify`
* Conformance tests run against the [bundled frozen reference](reference/README.md) with no Haskell compiler or sibling checkout required (optional live comparison uses `-Dclafer.live=true` with a matching pinned compiler on `PATH`).
* Pull requests run `Java 21 backends` on Linux, Windows, and Apple Silicon macOS (`macos-15`), plus [temporal-semantics checks](frontend/TEMPORAL_SEMANTICS.md) with NuSMV and [Java-only installation checks](ci/installation/README.md). To check Intel macOS, trigger **Actions → Java 21 backends → Run workflow** with **Run only Intel macOS compatibility checks** enabled.
* Downstream integrations (web tools, wiki, and editors) are verified in their own repositories and in the `clafer-tools` integration CI.

## Contributors

* [Jimmy Liang](https://gsd.uwaterloo.ca/jliang.html) — original main developer, Choco backend.
* [Kacper Bąk](https://kacper.me/) — main developer of the Java frontend (`claferc`) and the Z3 backend; Alloy and Choco backends, `clafersg`, language server.
* [Michał Antkiewicz](https://uwaterloo.ca/waterloo-intelligent-systems-engineering-lab/profiles/michal-antkiewicz), Research Engineer — release management, development, testing.
* [Alexandr Murashkin](https://gsd.uwaterloo.ca/amurashk.html) — CLI, stress testing.
* [Ed Zulkoski](https://gsd.uwaterloo.ca/ezulkosk.html) — connectivity constraints.
* [Jordan Ross](https://gsd.uwaterloo.ca/j25ross.html) — stress testing.

## Need Help?

* Visit the [Clafer website](http://clafer.org).
* Report bugs or request features in the [issue tracker](https://github.com/gsdlab/clafer-java/issues).
