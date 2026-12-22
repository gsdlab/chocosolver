# Java-first examples

Use Java 21 and the Java tools on `PATH`, as described in the
[migration guide](../../MIGRATING_TO_JAVA.md). Run these commands from this
folder, preserving the imported files beside the models. Generated artifacts
are ignored by Git. No example calls the Haskell compiler.

## Solve source directly

```sh
clafersg --backend choco --file model.cfr --json -n 1
clafersg --backend z3 --file model.cfr --json -n 1
```

Each command finds a device with `wireless` present and storage between 2 and 4.
The first instance and enumeration order can differ between backends. The model
imports `library.cfr`; it does not need a compiled `.js` file.

## Generate outputs and use explicit input

```sh
claferc -m clafer -m json -m alloy -m html -m graph -m cvlgraph --self-contained --add-comments --meta-data -a model.cfr
clafersg --backend choco --file model.des.cfr -n 1
claferc -m clafer --core --record-provenance --meta-data model.cfr
clafersg --backend choco --file model.core.cfr -n 1
```

The combined request writes explicit Clafer, typed model JSON, Alloy, HTML, DOT
and CVL DOT outputs, name/scope metadata and Alloy source maps. Imported
declarations are included. The rich/core explicit models and their accompanying
scope files can both be solved directly. Compiler model JSON is distinct from
the solution JSON printed by `clafersg --json`.

## Validate and render

```sh
claferc -m clafer -m json --validate model.cfr
claferc -m alloy --validate --tooldir="/path/to/java-tools" model.cfr
claferc -m html --self-contained --add-comments --add-graph model.cfr
```

Replace the tools-directory placeholder with the folder containing
`alloy6.2.0.jar`. The final command requires Graphviz on `PATH` and embeds an SVG
at the model's `//# GRAPH` directive. Generating DOT alone does not need Graphviz.

## Optimize

```sh
clafersg --backend choco --file optimize.cfr -n 1
clafersg --backend z3 --file optimize.cfr -n 1
```

Both commands minimize `device.storage` and produce an optimum of 2. Optimization
is declared in the source; it does not require inspecting generated JavaScript.

## Generate a temporal trace

```sh
clafersg --backend alloy --file temporal.cfr --json -n 1
clafersg --backend z3 --file temporal.cfr --json -n 1
```

Both return a trace satisfying `G F active`, with the source's trace-length bound.
The exact states and loop can differ. `--backend alloy` solves static models too:

```sh
clafersg --backend alloy --file model.cfr --json -n 1
```

## Check errors and existing JavaScript input

```sh
claferc -m clafer invalid.cfr
clafersg --backend choco --file handwritten.js -n 1
```

The first command intentionally fails and reports `MissingType` on line 2.
Check the command's result before reading output artifacts. The second command
finds an instance containing `A` from the handwritten JavaScript model. JavaScript
input remains supported even when no JavaScript exporter is installed.
