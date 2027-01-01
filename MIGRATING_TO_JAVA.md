# Migrating to the Java Clafer tools

Use `claferc` to compile a model or generate artifacts, `clafersg` to find
instances and optimize, and `clafer-ls` for editor language services. `clafersg`
reads `.cfr` directly: generating a JavaScript model is not a prerequisite.

This guide applies to Clafer Tools 0.6.1 and later. The 0.6.1+ releases of the editors, the web
tools and the wiki use the Java tools by default, with the settings shown here.
The [parity tracker](https://github.com/gsdlab/chocosolver/issues/117) records what
remains. The Haskell `clafer` and `claferIG` are still released, but nothing below
needs them.

## Install the tools

Use a 64-bit Java 21 runtime on `PATH` and a matching Java tools bundle containing
`claferc.jar`, `clafersg.jar`, and `clafer-ls.jar`. The Java release archives,
`clafer-tools-java-<version>.tar.gz` and `.zip`, also contain the Alloy validator and
the Ecore converter. See the [release guide](release/README.md) for platform
requirements, assembly and the runtime image.

Keep the bundle together and put its directory on `PATH`. Unix launchers and the
bundle's Windows `.cmd` launchers provide the same commands. You can
also invoke a tool with `java -jar /path/to/claferc.jar` and its normal arguments.

```sh
java -version
claferc --version
clafersg --version
clafer-ls --version
```

Building from source uses Maven to resolve the solver libraries. The existing
`make install` installs the Java tools built by Maven; it does not fetch the
separate Alloy validator or Ecore converter. Graphviz is needed for rendered
images and embedded diagrams, but not for generating DOT text.

## Replace the compile-to-JavaScript step

| Existing workflow | Java-first workflow |
| --- | --- |
| `clafer -m choco model.cfr`, then solve `model.js` | `clafersg --file model.cfr -n 1` |
| `clafer -m clafer --meta-data model.cfr` | `claferc -m clafer --meta-data model.cfr` |
| Core explicit output | `claferc -m clafer --core --record-provenance --meta-data model.cfr` |
| HTML or model diagrams | `claferc -m html -m graph -m cvlgraph --self-contained model.cfr` |
| Typed model JSON | `claferc -m json model.cfr` |
| Alloy output and source mapping | `claferc -m alloy -a --meta-data model.cfr` |
| Existing or handwritten JavaScript input | Keep `clafersg --file model.js -n 1` |

Keep imported `.cfr` files and any `.cfr-scope` sidecars with the model. Compiler
`-m json` describes a **model**; solver `--json` describes **solutions**. Explicit
output and its scope sidecar can also be passed directly to `clafersg`.

The [runnable examples](examples/migration/README.md) exercise imports, combined
outputs, metadata, optimization, temporal solving, errors and JavaScript input.
They include expected outcomes and work without generating JavaScript.

## Select a backend deliberately

`--backend choco` selects static Choco-solver solving. `--backend z3` supports static
and temporal models, including unbounded integers, exact reals, binary64 doubles,
and fixed-width bitvectors (`bv<N>`).
`--backend alloy` supports static and temporal models, without optimization, and
replaces claferIG for both. The default, `auto`, selects Choco-solver for a static model,
Z3 for a static model with `real` or `double` or a static/temporal model with `bv<N>`,
and Alloy for other temporal models.

These backends need not enumerate the same solutions in the same order, and
their arithmetic domains differ. Preserve the model's scopes and explicit
integer bounds when checking a migrated workflow. See the
[Z3 guide](z3/README.md) for numeric semantics, optimization guarantees and
inconclusive results. A timeout is not evidence that a model is unsatisfiable.

## Validation and diagnostics

```sh
claferc -m clafer -m json --validate model.cfr
claferc -m alloy --validate --tooldir="/path/to/java-tools" model.cfr
```

Explicit/JSON validation runs in Java. Alloy validation needs `alloy6.2.0.jar`
in `--tooldir`; diagram validation and embedding need Graphviz on `PATH`.
Ecore conversion likewise needs its separate converter:

```sh
claferc -e --tooldir="/path/to/java-tools" model.ecore
```

Ecore conversion requires `ecore2clafer.jar`, which the release archives include. It prints a conversion banner followed by the translated
model, so do not save the whole console output as an unmodified `.cfr` file.

Check the process result before consuming generated files. An invalid model may
produce an HTML diagnostic page while leaving earlier successful artifacts on
disk. Do not treat an existing `.als` or JSON file as proof that the latest build
succeeded. Java semantic diagnostics use `file:line:column: message`; some parse
errors retain the legacy multiline form. The Sublime package handles both.
In VS Code, enable the Java language server for live diagnostics and check the
compiler output panel when a build fails.

## Update editor settings

User settings override new defaults. Remove `"-m", "choco"` from custom compiler
arguments when migrating to Java; do not delete existing `.js` input models.

For [VS Code](https://github.com/gsdlab/clafer-vscode):

```json
{
  "clafer.toolsPath": "/path/to/java-tools",
  "clafer.compiler": "claferc",
  "clafer.arguments": ["-m", "alloy", "-m", "clafer", "-m", "html", "--self-contained"],
  "clafer.languageServer": true
}
```

For [Sublime Text](https://github.com/gsdlab/ClaferToolsST),
in the **Clafer Tools** user settings:

```json
{
  "tools_path": "/path/to/java-tools",
  "compiler": "claferc",
  "clafer_args": ["-m", "alloy", "-m", "clafer", "-m", "html", "--self-contained"]
}
```

On Windows use a JSON path such as `"C:/Clafer Tools"`. Both integrations prefer
`claferc.jar` in a selected tools folder and invoke Java directly. Their Validate
commands supply `--validate` and `--tooldir`, and their Alloy instance commands run
`clafersg --backend alloy`, for static and temporal models. Sublime uses Terminus
for instance commands.

## Update web applications and the wiki

Use the 0.6.1+ releases of [ClaferIDE](https://github.com/gsdlab/ClaferIDE),
[ClaferConfigurator](https://github.com/gsdlab/ClaferConfigurator) and
[ClaferMooVisualizer](https://github.com/gsdlab/ClaferMooVisualizer), each with the
[shared web platform](https://github.com/gsdlab/ClaferToolsUICommonPlatform) that
its submodule names. They use `claferc` by default; set `"compiler": "claferc"` in
`Server/config.json` if an older configuration selects `clafer`. Make Java and the
bundle visible on the **server process's** `PATH`. The compiler setting may also
point to `claferc.jar`. Restart the server after changing configuration.

Their Choco-solver backend consumes `clafer_source` (`.cfr`), not exported JavaScript.
ClaferIDE's and ClaferConfigurator's `alloyIG` backends run `clafersg --backend alloy`,
for static models too. In a customized `Server/Backends/backends.json`, replace
`claferIG` commands with the ones of the release rather than only the tool's name:
the arguments differ.

With [claferwiki](https://github.com/gsdlab/claferwiki) 0.6.1+, place
`claferc` on the wiki process's `PATH` or set `CLAFERC` to its executable path.
`CLAFERC` is a path, not a shell command or JAR path. The adapter calls
`claferc --wiki`; Graphviz renders diagrams. The Gitit host still needs GHC even
though rendering no longer needs the Haskell Clafer compiler.

## Retired compiler commands

The Java cutover retires these requests with a nonzero status and migration
instructions, without invoking Haskell or changing existing artifacts:

| Retired request | Replacement |
| --- | --- |
| `claferc -m choco model.cfr` | `clafersg --file model.cfr`; remove Choco-solver export from editor/compiler arguments. |
| `clafersg --haskell-frontend --file model.cfr` | Remove `--haskell-frontend`; Java compilation is always used for source input. |
| `claferc -m AlloyLtl model.cfr` | `claferc -m alloy model.cfr` for native Alloy 6 output. |

The decision follows the [export-consumer audit](frontend/CHOCO_EXPORT_AUDIT.md).
Existing and handwritten `.js` files still load, native `[choco| ... |]` escapes
still run, and frozen `.js.reg` references remain independent test oracles.
A retired mode in `//# OPTIONS` also fails when it selects the output. An explicit
native `-m` on the command line continues to override model output-mode defaults.
Mixed native/retired output requests fail before publishing any artifact.

For historical JavaScript export, invoke an explicitly selected legacy `clafer`
release directly. For old solver behavior use that release's matching solver;
installing Haskell beside the current Java bundle does not re-enable forwarding.
Keep those tools in a separate directory. The Java bundle does not install a
`clafer` alias or overwrite a legacy installation. Editor legacy compiler settings
and claferIG backends remain separate compatibility choices.

Before removing Haskell from a deployment, use the combined reviewed versions
and run [strict retirement checks](frontend/RETIREMENT.md) and the
[integration tests](release/README.md#integration-with-the-projects-that-use-the-tools).
They establish compiler independence for the tested workflows. It does
not migrate private server configurations, retire claferIG, or remove Gitit's
Haskell host. Keep any intentionally retained legacy installation explicit.
