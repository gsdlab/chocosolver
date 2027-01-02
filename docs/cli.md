# `clafersg` CLI & REPL Guide

`clafersg` (invoked as `clafersg` or `java -jar clafersg.jar`) solves static and
temporal Clafer models (`.cfr`), explicit models, and legacy JavaScript models
(`.js`). Run `clafersg --help` for the complete flag reference.

## Execution Modes

`clafersg` operates in one of five modes:

* **Batch instance generation (default)** — enumerates solutions up to `-n` (selected when none of `-v`, `--z3-check-feasibility`, and `--repl` are given and the model does not contain optimization objectives).
* **Multi-objective optimization (`--moo`)** — computes Pareto-optimal solutions (both Choco-solver and static Z3 optimize automatically whenever a model has objectives; `--moo` selects MOO output formatting, and temporal Z3 objectives require `--z3-temporal-objectives`).
* **Validation (`-v`)** — checks all assertions in the model. Add `--exit-code` to return `0` if all assertions hold/are proved, `2` if any fails or is undefined, `3` if inconclusive (e.g., k-induction), and `1` on errors.
* **Unbounded Z3 temporal feasibility (`--z3-check-feasibility [MAX_K]`)** — checks whether an infinite temporal trace exists up to depth `MAX_K` (default `20`; requires `--backend z3`) without checking assertions. Add `--exit-code` to return `0` for `HAS_RUN`, `2` for `NO_RUN`, `3` for `UNKNOWN`, and `1` on errors.
* **Interactive REPL (`--repl`)** — steps through instances or traces interactively, adjusts scopes, checks assertions, runs k-induction / feasibility checks, and computes unsat cores.

## Common Options

Run `clafersg --help` for full option descriptions and defaults.

### Input & compilation

| Option | Description |
| --- | --- |
| `--file <file>` | Input model in `.cfr` (rich or explicit) or `.js` format |
| `--explicit` | Read `.cfr` directly as an explicit model (automatic if line 1 is `//# OPTIONS --explicit`) |
| `--import <file\|URL>` | Compile additional Clafer file/URL together with `--file` (repeatable) |
| `--import-root <dir>`, `--public-imports`, `--import-base <URL>` | Restrict local/URL imports and specify base URL (same semantics as `claferc`) |
| `-i`, `--flatten-inheritance` | Expand safe inheritance in the Java compiler, retaining observable or recursive types |
| `-l`, `--no-layout` | Ignore indentation and use explicit braces |
| `-c`, `--check-duplicates` | Require unique declaration names across model and imports |
| `-f`, `--skip-resolver` | Treat declaration names as UIDs (requires unique names without apostrophes; semantic checks remain active) |
| `--ss`, `--scope-strategy <none\|simple>` | Compiler scope inference (`simple` by default; overrides `//# OPTIONS`; legacy `full` is unsupported) |
| `--alloy-solution`, `--alloysolution <xml>` | Decode a saved Alloy XML instance/trace using `--file model.cfr` without solving |

### Backend, scopes & numeric bounds

| Option | Description |
| --- | --- |
| `--backend <auto\|choco\|alloy\|z3>` | Solver backend (default: `auto`) |
| `--scope <N>` | Default global scope for declarations without an inferred or explicit scope |
| `--scope-file <file>` | Read per-clafer scopes from a `.cfr-scope` file (defaults to `<model>.cfr-scope` if present) |
| `--minint <N>`, `--maxint <N>` | Lower and upper integer bounds (supported for both static and temporal models) |
| `--decimal-digits <N>` | Override the model's decimal scale (fractional digits) |
| `-b`, `--bitwidth <N>` | Initial Alloy integer bitwidth (`4..30`, default `4`) |
| `--tl <N>` | Maximum trace length for Alloy or Z3 temporal models (default: model value or `10`) |
| `--search <strategy>` | Choco-solver search strategy: `PreferSmallerInstances`, `PreferLargerInstances`, or `Random` |

### Z3-specific options

| Option | Description |
| --- | --- |
| `--timeout <ms>` | Per-check Z3 timeout in ms (default: unlimited for bounded solving, `10000` for optimization, k-induction, and unbounded feasibility; `0` restores defaults) |
| `--z3-encoding-timeout <ms>` | Cooperative Z3 encoding deadline (total encoding/checking budget under `--z3-k-induction`) |
| `--z3-k-induction [MAX_K]` | Unbounded temporal safety verification up to depth `MAX_K` (default `20`; requires `--backend z3 -v`) |
| `--z3-check-feasibility [MAX_K]` | Check unbounded temporal model feasibility (whether an infinite trace exists) up to depth `MAX_K` without checking assertions (default `20`; requires `--backend z3`) |
| `--z3-temporal-objectives <initial\|worst>` | Explicit policy required for optimization over temporal models |
| `--z3-improvement-limit <N>` | Max guided Pareto improvements per vector (default `256`) |
| `--z3-max-slots <N>` | Max Z3 candidate slots (default `10000`) |
| `--z3-enumerate-all` | Allow exhaustive Z3 batch enumeration over potentially infinite primitive domains |

### Output & control

| Option | Description |
| --- | --- |
| `-n <N>` | Maximum number of instances/traces to generate |
| `--exit-code` | With `-v`: exit `0` (all hold/proved), `2` (fail/undefined), `3` (inconclusive). With `--z3-check-feasibility`: exit `0` (`HAS_RUN`), `2` (`NO_RUN`), `3` (`UNKNOWN`) |
| `--all [scope]` | Save solutions to `<model>.1.data`, `<model>.2.data`, … (up to `-n`), using `.cfr-scope` if present or the given global scope (default global scope: `1`) |
| `--savedir <dir>` | Output directory for `--all` |
| `--output <file>` | Write instances to a file |
| `-j`, `--json` | Emit format 2 JSON objects per solution with `uid` and `declarationUid` (implies `--useuids`) |
| `--dot` | Emit solutions as Graphviz DOT (`<model>.<n>.dot` with `--all`) |
| `-u`, `--useuids` | Show qualified instance names throughout the tree (e.g., `Car__name`); JSON includes `declarationUid` |
| `--prettify`, `--addtypes` | Pretty-print text output; optionally include super clafers |
| `--diff` | Start the REPL in diff mode (toggled with `d`) |
| `--noprint`, `--time`, `--dataFile <file>` | Suppress printing; print total search time; record per-instance timings |
| `--version`, `--help` | Display version or full CLI help |

## Selecting a Backend

`clafersg` integrates three solvers in the same JVM:

* **`auto` (default):**
  * **Choco-solver** for static models without `real`, `double`, or `bv<N>`.
  * **Z3** for static models using `real` or `double`, and for static or temporal models using fixed-width bitvectors (`bv<N>`).
  * **Alloy** for other temporal models.
  * When `auto` picks a backend, it announces its choice (an explicit `--backend` is not announced). If Choco-solver rejects a Java-loaded `.cfr` model because an addition exceeds Choco-solver's 32-bit range, `auto` retries with Z3 (announcing the switch on stderr) while preserving Choco-solver's effective integer reference bounds (including the lower bound inferred from `--maxint`). This retry supports objectives, assertions, saved instances, and REPL startup; an active REPL keeps its backend. Explicit `--backend choco`, `.js` input, and models with Choco-solver escapes keep the range error, and Choco-solver-only `--search` options are rejected if a switch to Z3 is required.
* **`choco`:** Static models only. Prints a hint to use Z3 if a static model fails solely due to unsupported `real`/`double`/`bv<N>` types.
* **`alloy`:** Static and temporal rich `.cfr` models (including assertions, `--all`, JSON/DOT, and REPL) via Alloy 6.2.0. Uses bounded signed bitwidth arithmetic and does not optimize objectives or execute Choco-solver escapes. Passing `-b`/`--bitwidth` does not switch a static model away from its default backend; pass `--backend alloy` explicitly.
* **`z3`:** Static and temporal models with unbounded integers, exact reals, binary64 doubles, native strings, fixed-width bitvectors (`bv<N>`), Pareto optimization, unbounded temporal feasibility, and unbounded k-induction. Temporal objectives require `--z3-temporal-objectives initial` or `--z3-temporal-objectives worst`. See the [Z3 backend guide](../z3/README.md) for full details.

Temporal models accept `--scope`, `--maxint`, and `--minint` just like static
ones. `--useuids`, `--json`, `--all`, `--savedir`, and `--dot` work for both
static and temporal models, saving files as `model.cfr.1.data`, etc. Enumeration
order is solver-dependent.

```sh
clafersg --backend z3 --file model.cfr --json -n 5
clafersg --backend z3 --file model.cfr --moo --all --savedir solutions -n 5
clafersg --backend z3 --file model.cfr --repl
clafersg --backend z3 --file model.cfr -v
```

> **Comparing backends:** Choco-solver defaults to `-128..127` for integer references, whereas explicit `--backend z3` leaves omitted endpoints unbounded. Pass explicit `--minint` and `--maxint` bounds when comparing results or Pareto fronts across backends. See [Language & Backend Semantics](language-and-backends.md#integer-bounds-and-overflow) and the [backend benchmark suite](../solver/src/test/benchmark/backends/README.md).

Choco-solver resolves integer bounds from `//# OPTIONS`, then the `.cfr-scope` file, then the command line, before checking whether the range is empty. A CLI bound replaces only that endpoint; an explicit opposite endpoint from the source or scope file is preserved. When the lower endpoint is implicit, `--maxint N` uses `-(N + 1)` as its lower default. For example, source `--minint=200` can be completed by CLI `--maxint 300`; without a compatible upper bound, Choco-solver asks for one instead of printing a stack trace.

## Instance Names and JSON Compatibility

Instances are named by a short containment-path suffix, for example `Rack__cost`.
Qualification considers every possible containment context in the model, including
inherited children, so an optional branch appearing does not rename another branch.
The tree shows local labels; references and diffs use qualified names. `--useuids`
shows qualified instance names throughout the tree. Declaration UIDs do not change.

Repeated instances of one declaration under one parent use `$1`, `$2`, etc.
Numbers are reserved whenever the model allows repetition, even if only one is
present. Temporal declarations that can be replaced reserve numbers too: identity
is retained across absence and reappearance. Numbers follow first appearance,
with backend identity breaking simultaneous ties; values never determine numbers.
A fork preserves names in its retained prefix while its schema and identity bounds
are unchanged. Reloads and scope/bitwidth changes start a new naming context.
Independent solutions and backends do not promise a common identity for anonymous
siblings. Distinct values alone do not establish such a correspondence.

Path segments escape delimiter characters with UTF-8 percent encoding; ordinary
single interior underscores remain readable. Ambiguous inherited local names add
`@` and an escaped declaration UID. Recursive paths can use an explicit `@root__`
anchor. These are presentation conventions, not Clafer syntax or semantic identity.

`--json` emits format 2: each state/instance has `formatVersion: 2`; nodes have
`uid` (qualified instance ID) and `declarationUid` (the compiler declaration UID),
alongside the existing `ident`, `super`, `reference`, `cardMin`, `cardMax`,
`value`, and `elements` metadata (and a trace's `states` and `loop`).
Object-reference `value` equals the target node's `uid`. Consumers must use
`declarationUid` for feature/objective/type lookup rather than stripping `$n`
from instance names. Format 2 emits decimal values uniformly as JSON numbers
across Choco-solver and Z3 (for example `"value":2.5`; format 1 emitted Choco-solver decimals
as strings); integer, string, double, real (`{"type":"real","exact":...}`), and
bitvector (`{"type":"bv",...}`) JSON representations are unchanged.
Use `--moo --json` for machine consumption and new variant uploads. The coordinated
web updates also read legacy text and JSON; human-readable text no longer carries
enough information to recover declaration IDs by parsing labels.

This separation follows the reference semantics' [shared identity and parent
contract](https://github.com/gsdlab/clafer-semantics/blob/eb574e0285acff177ce0e30e5ec17bf24f3ded45/docs/behavioral-traces.md#shared-identities-and-presence)
and the reference compiler's [identity-based names and metadata](https://github.com/gsdlab/clafer-compiler-lean/blob/b15dfa007e6a0387e9fad136c1060f8cfbd5500d/ClaferCompiler/Backend/Alloy/Names.lean).
The naming implementation is tested against these boundaries; it does not add a
formal proof of the Java serializer or change solver semantics.

## Compilation, Imports, and Explicit Models

* **Direct `.cfr` compilation:** `.cfr` inputs are compiled in-process by the Java frontend without generating an intermediate `.js` file. Diagnostics report source positions (`model.cfr:3:6: ...`) and are final — `clafersg` never falls back to Haskell (`--haskell-frontend` returns a migration error; see [MIGRATING_TO_JAVA.md](../MIGRATING_TO_JAVA.md)). Existing `.js` files still run via `--file model.js`.
* **Source compiler flags:** `-i`, `-l`, `-c`, `-f`, and `--ss` apply across Choco-solver, Alloy, and Z3 (including REPL reloads and instance metadata). They require rich `.cfr` input and cannot be combined with `.js` files or `--explicit`. See [frontend/CLI_COMPATIBILITY.md](../frontend/CLI_COMPATIBILITY.md) for compiler flag details.
* **Multi-file models:** Models can import other files via `//# OPTIONS --import ...` or `--import <file|URL>` on the command line (see [Models in several files](https://github.com/gsdlab/clafer#models-in-several-files)). Compiler errors identify the originating file.
* **Explicit models:** Static rich explicit (`claferc -m clafer --meta-data model.cfr`, which writes `model.des.cfr` and `model.des.cfr-scope`) and core explicit (`claferc -m clafer --core --meta-data model.cfr`) models are read directly without running the full resolver (`ToCore` lowers rich explicit models to core). In an explicit model, nothing is left implicit: every name is a UID, every cardinality and group cardinality, `this`, `parent`, and `dref` are written out, and nesting uses braces. Line 1 carries `//# OPTIONS --explicit` (which for the Clafer compiler means `-f -k -l --ss=none`, allowing any filename; pass `--explicit` for files without that line). `clafersg` yields the same instances for the explicit model and its scope file as for `model.cfr`, and reports errors in an edited explicit model at its own source positions (e.g., `model.des.cfr:3:5: ...`). See [Clafer's rich and core explicit models](https://github.com/gsdlab/clafer/blob/master/doc/rich-and-core-explicit.md).

## Scopes and `.cfr-scope` Files

The compiler infers a scope for each clafer from its multiplicities. On Choco-solver and Z3, `--scope N` only supplies a fallback default for declarations without an inferred or explicit scope — it does **not** override compiler-inferred scopes (for example, `A 3` still has scope 3 under `--scope 2`). To override a specific clafer's scope, use a `.cfr-scope` file or the REPL's `s <UID> <N>` command.

Place `<model>.cfr-scope` beside the model (or pass `--scope-file <file>`):

```json
[
  {"lpqName": "Component__Cfeatures", "scope": 132},
  {"lpqName": "Flow__flowElements", "scope": 234}
]
```

* Names use the clafer's UID (least-partially-qualified name separated by `__`, e.g., `Cfeatures`, `Component__Cfeatures`, or `root__Component__Cfeatures`) or a partial suffix matching all clafers whose path ends with it. The legacy `::` separator (`Component::Cfeatures`, `::Component::Cfeatures`) is also accepted.
* This is the format that `claferc --meta-data`, claferIG, and the REPL's `saveScopes` write, and that claferIG reads.
* `clafersg` prints `Using the scopes from <file>` when applying a scope file; referencing an unknown clafer name is an error.
* Reducing scopes can speed up solving, but too-small scopes exclude valid instances — verify results against the inferred scopes when completeness matters.

## Choco-solver Escapes

Certain low-level solver API features (such as direct Choco-solver-specific constraints)
can be embedded in Choco-solver escape blocks:

```clafer
[choco|
// JavaScript API code inserted verbatim after the Java-constructed model
|]
```

All `[choco| ... |]` blocks are concatenated in import/source order without added separators and run in Rhino in a single shared JavaScript context after the Java frontend builds the model. Declarations are bound as `$uid` (e.g., `$Car`), and escapes can add declarations, constraints, scopes, objectives, and assertions. Imported escape blocks obey the same import restrictions as the rest of the model, and script errors report source locations.

## Importing Saved Alloy Solutions

Saved Alloy XML instances and traces (legacy static or Java-generated) can be decoded and formatted without re-running a solver:

```sh
clafersg --file model.cfr --alloy-solution saved.xml
clafersg --file model.cfr --alloysolution saved.xml --json --output saved.json
clafersg --file model.cfr --alloysolution saved.xml --dot
```

Pass the original rich `.cfr` source (with its imports and compiler options) so names and encoded string literals match the XML. Import validates XML structure and model names, but does not re-solve or re-verify constraints against later edits. Solver options such as scopes, enumeration limits, and `--repl` cannot be combined with `--alloy-solution`.

## Interactive Mode (REPL)

Running `clafersg --file model.cfr --repl` produces the first instance (or trace) and waits for commands:

```text
Type 'help' for the list of available REPL commands

=== Instance 1 Begin ===

Bob
  owns -> car
car
  transmission
    manual
  drivenBy -> Bob

--- Instance 1 End ---


Choco> h
'h'elp                              Print the REPL commands.
'n'ext                              Generate the next instance.
<enter>                             Generate the next instance.
'p'rettify                          Toggle prettify on/off.
'r'eload                            Reload the model from its file: a .cfr file is compiled again.
'u'nsatCore                         Compute the set of contradicting constraints if any.
min'U'nsat                          Compute the minimal UnSAT core and a near-miss example.
'S'etGlobalScope <value>            Set the global scope to the <value>.
's'etScope <claferUID> <value>      Set the scope of the given clafer to the <value>.
'I'ncGlobalScope <value?>           Increase the global scope by <value> or 1 by default.
'i'ncScope <claferUID> <value?>     Increase the scope of the given clafer by the <value> or 1 by default.
sa'v'eScopes                        Save the current scopes to a .cfr-scope file.
'scope'                             Print the global scope and the scope of each clafer.
'm'axInt <value>                    Set the largest allowed integer to <value>.
ma'x'imize <claferUID>              Find a solution where <claferUID>.dref is maximal.
minimi'z'e <claferUID>              Find a solution where <claferUID>.dref is minimal.
sta't's                             Display statistics about the current search.
'O'ptions                           Display the current solver options.
strate'g'y <smaller|larger|random>  Set search strategy to prefer smaller, prefer larger, or random.
'o'ptimizations                     Toggle optimizations basic/full.
symmetry'B'reaking                  Toggle symmetry breaking basic/full.
'd'iff                              Show each next instance as its changes from the previous one, or in full.
sav'e'                              Save the instances shown so far to <model file name>.<number>.data.
'dot'                               Save the most recent instance as a Graphviz graph.
'f'ind <name>                       Print the clafer with the given name of the most recent instance.
'check' <line?>                     Check the assertions (on the line) within the scopes, and show a counterexample of each one that fails.
'q'uit                              Exit the REPL session.
```

Commands accept either the full name (e.g., `IncGlobalScope`) or the single-quoted shortcut (e.g., `I`). Shortcuts are case-sensitive (`i` is `incScope`, `I` is `IncGlobalScope`).

On **temporal models** (Alloy or Z3), the REPL uses the trace exploration commands from `claferIG` — including `check`, `fork`, `config`, `tl`, unsat cores, near-misses, and `--diff` / `d` across states (plus `ki [MAX_K]` and `feasible [MAX_K]` on Z3).
