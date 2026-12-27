[![Build Status](https://secure.travis-ci.org/gsdlab/chocosolver.svg)](http://travis-ci.org/gsdlab/chocosolver)

# chocosolver

##### v0.6.2

An instance generator and multi-objective optimizer backend for [Clafer](http://clafer.org) using the Choco 6.0.2 constraint programming library. There are two ways to use the project:
programmatically via the Java API or via the command-line interface (CLI).

The CLI also includes Alloy for static and temporal models and a [Z3 backend](z3/README.md)
for static and temporal models, with Pareto optimization over integer, decimal and real objectives.
Temporal optimization requires an explicit initial-state or worst-case policy.
Z3 supports unbounded integers, exact reals, binary64 doubles and native strings;
its native libraries are bundled with the Maven dependency.

The API documentation (javadoc) of all the Java tools of Clafer 0.6.2, `org.clafer` (clafersg, claferc and clafer-ls), is at [gsdlab.github.io/chocosolver](https://gsdlab.github.io/chocosolver/).

The CLI is used by
[ClaferIDE](https://github.com/gsdlab/ClaferIDE),
[ClaferMooVisualizer](https://github.com/gsdlab/ClaferMooVisualizer), and [ClaferConfigurator](https://github.com/gsdlab/ClaferConfigurator).

Note: the name "choco-solver" refers to the [Java library for Constraint Programming](http://choco-solver.org/), whereas "chocosolver" (without the "-") is the name of this project. We might change the name in the future to avoid confusion.

## Contributors

* [Jimmy Liang](http://gsd.uwaterloo.ca/jliang), Ph.D. Candidate. Main developer.
* [Michal Antkiewicz](https://uwaterloo.ca/wise-lab/profiles/michal-antkiewicz), Research Engineer. Release Management, development, testing.
* [Alexandr Murashkin](http://gsd.uwaterloo.ca/amurashk). CLI, stress testing.
* [Jordan Ross](http://gsd.uwaterloo.ca/j25ross). Stress testing.

## Getting Clafer Tools

For the Java 0.6.1 tools, start with the [migration guide](MIGRATING_TO_JAVA.md)
and [runnable examples](examples/migration/README.md). They cover direct `.cfr`
solving, native compilation, editor/server settings and remaining legacy workflows.

### Installation from binaries

Binary distributions of Clafer Tools can be downloaded from [Clafer Tools - Binary Distributions](http://wiselab.uwaterloo.ca/clafer-tools-binary-distributions).

1. download the binaries and unpack `<target directory>` of your choice
2. add the `<target directory>` to your system path so that the executables can be found

### Java-only release archives

The Java tools can be packaged as ZIP/TAR archives with Unix and Windows launchers,
the Alloy validator and Ecore converter, or as a Java runtime image with Graphviz.
See [the release guide](release/README.md) for assembly, installation and verification.
CI uploads tested archives as workflow artifacts; it does not publish releases.
The bundle requires Java 21 and does not install the legacy `clafer` command.

### Integration with text editors:

* VS Code: [clafer-vscode](https://github.com/gsdlab/clafer-vscode), which runs the language server below.
* Sublime Text 4: [ClaferToolsST](https://github.com/gsdlab/ClaferToolsST).

### The language server

`clafer-ls` (`clafer-ls.jar`, in the binary distribution next to `clafersg.jar`) is the Clafer language server, for any editor with a [Language Server Protocol](https://microsoft.github.io/language-server-protocol/) client. It speaks JSON-RPC on stdin and stdout (`clafer-ls`, or `java -jar clafer-ls.jar`; `--stdio` is accepted). With the Java frontend, it checks the open `.cfr` documents and the files they import on every edit, and gives:

* the errors, at their characters (UTF-16), an error in an imported file also on the first line of the model,
* the outline (document symbols), also of a model with errors,
* go to definition, find references and hover, of clafers and of the locals of quantifiers and `let`,
* completion of the names in scope, and after a `.` of the children of a path,
* rename of a clafer or a local, refused for a name that is reserved or already taken.

It is the module `lsp/` (the artifact `clafer-language-server`), built on [Eclipse LSP4J](https://github.com/eclipse-lsp4j/lsp4j); `mvn package` writes `lsp/target/clafer-language-server-0.6.2-jar-with-dependencies.jar`, and `make install` copies it as `clafer-ls.jar`, with the launcher `clafer-ls`.

### Relational inverse and transitive closure

Use `inverse(r)`, `closure(r)`, and `rclosure(r)` for relational inverse,
transitive closure (one or more steps), and reflexive transitive closure (zero
or more steps) over binary relations between clafers:

```clafer
abstract Person
  friend -> Person *
  [ all p : Person | p in this.inverse(friend) <=> this in p.friend ]
  [ this not in this.closure(friend) ]        // acyclic
  [ this in this.rclosure(friend) ]           // reflexive reachability

abstract Service
  machine -> Machine
abstract Machine
  [ some this.inverse(Service.machine) ]      // qualify owner when domain != range
```

`inverse`, `closure`, and `rclosure` are contextual built-in calls recognized
only when immediately followed by `(` with no space, so they do not become
reserved words (if a clafer has one of these names and is followed by a
parenthesized expression on the same line, put a space before `(`).
Inside the argument `r`:

* A child reference clafer (bare `friend` or owner-qualified `Service.machine`)
  denotes the binary relation from its owner to its target clafer.
* A non-reference child clafer denotes its containment relation; `C.parent`
  denotes `C`'s single-step parent relation (not multi-level ancestors), and
  `C.dref` denotes `C`'s reference relation.
* Binary relations can be combined with `++`, `--`, `**`, composition `.`,
  domain/range restriction (`<:`, `:>`), and nested `inverse(...)` / `closure(...)` /
  `rclosure(...)` (for example, undirected reachability `this.closure(edge ++ inverse(edge))`).
  Because `++`, `--`, and `**` bind tighter than `<:` and `:>`, parenthesize
  restricted operands inside unions/differences/intersections, e.g.
  `(N1 <: succ) ++ (N2 <: succ)`.
* `closure(r)` and `rclosure(r)` require compatible clafer domain and range
  types; references to primitive types (`-> integer`, `-> string`, etc.) are
  rejected. Binary relations are consumed by joining with a set (`x.r`) or
  counting with `#`, rather than direct relation equality or subset.

All three operators are supported across the Choco, Z3, and Alloy backends,
including temporal models where the underlying relations change over time
(note that Z3's `closure`/`rclosure` encoding is practical up to about 15–20 nodes).

### Filtered aggregates

Use `sum v : D where P | e` or `product v : D where P | e` to fold a numeric
expression over the selected instances of a clafer domain. For example:

```clafer
abstract Server
  ram -> integer
  [ sum v : VM where v.host = this | v.ram <= ram ]
VM 3
  host -> Server
  ram -> integer = 2
s0 : Server
  [ ram = 4 ]
s1 : Server
  [ ram = 4 ]
```

The local `v` is in scope in the filter and body; `this` still names the enclosing
server. Reserved navigation names such as `this` cannot be used as binders.
Each domain instance contributes once, even if several contribute the same
number. An empty selection yields `0` for `sum` and `1` for `product`. The filter
must be defined for every member of the domain. The body needs to be defined only
for selected members: `sum v : VM where 1 = 0 | 1 / 0` is zero, but an undefined
filter invalidates the aggregate. Integer collections in the body use the usual
arithmetic coercion (an empty collection is zero).

Z3 also accepts exact `decimal`, `real`, and `bv<N>` bodies. Empty selections
retain the body's numeric type; bitvector sums and products wrap at their declared
width. Choco and Alloy continue to diagnose unsupported real and bitvector
theories. Floating-point `double` bodies are not supported by filtered aggregates.

Use `(count v : D where P)` to count selected instances. It desugars to
`(sum v : D where P | 1)` and works on all three backends. `count` remains a legal
identifier outside this form. Parentheses delimit the predicate when comparing
the count, for example `[(count v : VM where v.host = s0) = 2]`.

The body extends through arithmetic and stops before comparisons. Parenthesize a
comprehension when using it inside arithmetic, for example
`1 + (sum v : VM where v.host = s0 | v.ram)`. `where` remains a legal identifier
outside its delimiter position. Choco and Z3 use bounded per-instance terms;
Alloy uses a quantified sum or finite exact-domain cases for a product. Existing
backend integer bounds and Alloy's modular arithmetic still apply.

The definedness contract follows
[`Fold.evalFiltered` and `foldFiltered_eq_guarded_sum` in clafer-semantics](https://github.com/gsdlab/clafer-semantics/blob/9c5eab9835c04ed78891c148bfa0a7dec691a693/Clafer/Behavioral/FilteredAggregate.lean).
The original integer fragment and precedence follow
[clafer-compiler-lean's elaboration](https://github.com/gsdlab/clafer-compiler-lean/blob/c125294348797e4ac99acb0701a77e74f796d40c/ClaferCompiler/Frontend/Behavioral/Expressions.lean)
and [parser](https://github.com/gsdlab/clafer-compiler-lean/blob/c125294348797e4ac99acb0701a77e74f796d40c/ClaferCompiler/Frontend/Behavioral/Parser.lean).
These are semantic references; the Java lowering is covered by regression tests,
not by the Lean compiler's preservation proofs.

### Union and arithmetic precedence

Union (`,` or `++`) binds tighter than arithmetic (`+`, `-`, `*`, `/`, `%`).
For example, `1 + 1, 3` means `1 + (1 ++ 3)`, whose integer value is 5.
Write `(1 + 1), 3` for the set containing 2 and 3.
Similarly, write `("a" + "x"), ("b" + "x")` for a set of concatenated strings.
Without those parentheses, `"a" + "x", "b" + "x"` concatenates a set;
Z3's strict definedness requires each concatenation operand to have one value.

The Java frontend warns when an arithmetic operand is an unparenthesized union.
`clafersg` prints these warnings on stderr, and the language server reports them
as warnings at the union operator. Parenthesizing the union explicitly also
silences the warning when that grouping is intended. Parsing and solver
semantics are unchanged.

### HTML and model diagrams

`claferc -m html --self-contained --add-comments model.cfr` writes linked,
styled source to `model.html`. `-m graph` writes a simplified model diagram to
`model.dot`; `-m cvlgraph` writes the CVL diagram to `model.cvl.dot`. These three
modes can be combined and run entirely in Java. Graphviz is needed only when
rendering DOT to an image or embedding diagrams with `--add-graph`.

The `claferc --wiki` interface provides HTML fragments, diagrams, statistics and
diagnostics to ClaferWiki without a Haskell compiler dependency. See
[the presentation interface](frontend/PRESENTATION.md) for options, the protocol
and compatibility details.

### Installation from the source code

## Prerequisites

* [Java 21+](https://adoptium.net/), 64-bit.
* [Maven](https://maven.apache.org/) for building from source. Maven resolves the
  Choco, Alloy and Z3 dependencies; they do not need a separate solver installation.
* Graphviz for rendered model diagrams, if used. Native library/platform requirements
  are described in the Java bundle's release guide.

The Java tools never start the Haskell compiler. Retired command requests fail
with migration guidance; see the [cutover policy](MIGRATING_TO_JAVA.md#retired-compiler-commands).
Legacy claferIG and historical reproduction workflows need a separate installation.

## Installation

Install the API and the CLI.

```bash
git clone https://github.com/gsdlab/chocosolver.git
cd chocosolver
mvn install -DskipTests
```

Include the following XML snippet in your POM to use the API in your Maven project.

```xml
<dependency>
    <groupId>org.clafer</groupId>
    <artifactId>clafersg</artifactId>
    <version>0.6.2</version>
</dependency>
```

The CLI is installed to `solver/target/clafersg-0.6.2-jar-with-dependencies.jar`;
however, in the Clafer Tools binary distribution it is called `clafersg.jar`, with its launcher `clafersg`, the Clafer solution generator
(`chocosolver`, its old name, is deprecated: Clafer Tools 0.6.0 no longer installs it, nor `chocosolver.jar`). The language server is `lsp/target/clafer-language-server-0.6.2-jar-with-dependencies.jar`, called `clafer-ls.jar` there.

You can deploy the files the same way as in Clafer Tools binary distribution by executing

```bash
make install to=<target path>
```

### Important: branches must correspond

All related projects are following the *simultaneous release model*.
The branch `master` contains releases, whereas the branch `develop` contains code under development.
When building the tools, the branches should match.
Releases from branches `master` are guaranteed to work well together.
Development versions from branches `develop` should work well together but this might not always be the case.

The compiler also supports native [model JSON](frontend/MODEL_JSON.md), including
combined output requests alongside explicit models, Alloy and presentation.

Conformance tests use the [bundled frozen reference](reference/README.md), including
captured `let` bindings and decoded JavaScript strings. No Haskell compiler or
neighboring checkout is needed. Optional live comparisons require
`-Dclafer.live=true` and the matching pinned compiler on `PATH`.



### Continuous integration

The [temporal-semantics suite](frontend/TEMPORAL_SEMANTICS.md) independently checks Java pattern expansions and past-time Alloy formulas with nuXmv, with Haskell fallback blocked.

Pull requests run the Java 21 backend checks on Linux, Windows and
Apple Silicon macOS 15 (`macos-15`). To check Intel macOS, open **Actions →
Java 21 backends → Run workflow**, select the branch, and enable **Run only Intel
macOS compatibility checks**. That manual run checks only Intel macOS and does not cancel normal CI.
Leave the option disabled to run the normal three-platform checks manually.

# Getting started with the CLI

For usage instructions, start the CLI using the command `clafersg --help`, or

```sh
java -jar clafersg.jar --help

Option                                  Description
------                                  -----------
--alloysolution, --alloy-solution       Import a saved Alloy XML solution using --file model.cfr,
  <File: Alloy XML file>                  without solving.
--all [Integer: global scope]           Save the instances, or the traces of a temporal model,
                                          to <model>.1.data, <model>.2.data, ... (at most -n of
                                          them), as claferIG's --all: with the scopes of the
                                          model's .cfr-scope file, if it exists, otherwise with the
                                          given global scope (default: 1).
--addtypes                              Add the super clafer of each clafer to the prettified
                                          output (the default output always has them).
--backend <auto|choco|alloy|z3>         Solver: auto (Choco for static, Z3 for static real/double,
                                          Alloy for temporal), choco, alloy, or z3 (default: auto).
-b, --bitwidth <Integer>                Alloy integer bitwidth (4..30, default 4); raised when
                                          literals or scopes require it.
-c, --check-duplicates                  Require unique declaration names, including imports.
--dataFile <File: text file>            Text file to store time (in seconds) to find each instance.
--decimal-digits <Integer>              Specify the number of fractional digits of decimals
                                          (overrides the model's).
--diff                                  In the REPL, show each next instance, or state of a trace,
                                          as its changes from the previous one ('d' toggles it), as
                                          claferIG's --diff.
--dot                                   Show the solutions as Graphviz graphs, and save them to
                                          <model>.<n>.dot with --all, as claferIG's --dot.
--exit-code                             With -v, exit with 2 if any assertion fails or is
                                          undefined, 3 if inconclusive (k-induction), or 0 if all
                                          hold. With --z3-check-feasibility, exit with 0 if
                                          feasible (HAS_RUN), 2 if proved empty (NO_RUN), or 3 if
                                          inconclusive (UNKNOWN).
--explicit                              The .cfr model is an explicit model (as 'clafer -m
                                          clafer' prints it): read it directly, without the
                                          Clafer compiler. A model whose first line is '//#
                                          OPTIONS --explicit' is one without this option.
-f, --skip-resolver                     Treat declaration names as UIDs; require unique names
                                          without apostrophes.
--file <File: Clafer model file (.cfr), Input file in .cfr or .js format.
  explicit or not, or Clafer Javascript
  file (.js)>
--haskell-frontend                      Retired: remove this option to compile .cfr with Java.
--help                                  Show help.
-i, --flatten-inheritance               Expand safe inheritance using the Java compiler.
--import <Clafer file or URL>           Compile the .cfr model together with the given Clafer
                                          file or URL, relative to the current directory
                                          (repeatable); a model also imports files with
                                          --import in its //# OPTIONS directive.
--import-base <URL>                     The URL from which the model's text was read, as
                                          clafer's --import-base.
--import-root <DIR>                     Allow only local imports inside DIR (repeatable), as
                                          clafer's --import-root.
-j, --json                              Show the solutions as JSON, one line for each, and save
                                          them so with --all, as claferIG's --json (which implies
                                          --useuids).
-l, --no-layout                         Ignore indentation and use explicit braces.
--maxint <Integer>                      Specify maximum integer value.
--minint <Integer>                      Specify minimum integer value.
--moo                                   Run in multi-objective optimization mode.
-n <Integer>                            Specify the maximum number of instances.
--noprint                               Don't print the instances to the console or a file.
--output <File: text file>              Output instances to the given file.
--public-imports                        Allow only URL imports from public addresses, as
                                          clafer's --public-imports.
--prettify                              Use simple and pretty output format (not formal).
--repl                                  Run in REPL (interactive) mode.
--savedir <DIR>                         The directory under which --all saves the solutions, as
                                          claferIG's --savedir.
--scope <Integer>                       Override the default global scope value.
--scope-file <File: scope file>         Read the scopes of clafers from the given .cfr-scope
                                          file (by default, from the model's .cfr-scope file,
                                          e.g., model.cfr-scope, if it exists).
--search <ClaferSearchStrategy>         PreferSmallerInstances/PreferLargerInstances/Random.
--ss, --scope-strategy <none|simple>    Compiler scope analysis: none or simple; overrides file
                                          options.
--time                                  Time how long it takes to find all instances.
--timeout <Integer>                     Z3 timeout per solver check, in milliseconds
                                          (default: unlimited for bounded solving, 10000 for
                                          optimization, k-induction, and unbounded feasibility; 0
                                          uses defaults).
--tl <Integer>                          Maximum trace length for Alloy temporal models or
                                          --backend z3 (default: source value or 10).
--z3-check-feasibility [Integer: MAX_K] Check unbounded temporal model feasibility (whether an
                                          infinite trace exists) up to depth MAX_K without checking
                                          assertions (default: 20; requires --backend z3).
--z3-encoding-timeout <Integer>         Cooperative Z3 construction deadline in milliseconds.
--z3-k-induction [Integer: MAX_K]       Check temporal assertions via unbounded k-induction up to
                                          depth MAX_K (default: 20; requires --backend z3 and -v).
--z3-temporal-objectives <policy>       Explicit initial or worst temporal objective policy.
--z3-improvement-limit <Integer>        Maximum guided Pareto improvements per vector (default: 256).
--z3-max-slots <Integer>                Maximum Z3 candidate slots (default: 10000).
--z3-enumerate-all                     Explicitly request exhaustive Z3 enumeration.
-u, --useuids                           Show qualified instance names throughout the tree
                                          (e.g., Car__name); JSON includes declarationUid.
-v                                      Run in validation mode; checks all assertions.
--version                               Display the tool version.
```

The CLI supports five modes of operation:

* `-v` - validation mode (add `--exit-code` to return `0` if all assertions hold/are proved, `2` if any fails or is undefined, `3` if inconclusive, and `1` on errors),
* `--z3-check-feasibility [MAX_K]` - unbounded Z3 temporal model-feasibility mode without checking assertions (add `--exit-code` to return `0` for `HAS_RUN`, `2` for `NO_RUN`, `3` for `UNKNOWN`, and `1` on errors),
* `--repl` - interactive mode,
* `-moo` - batch multi-objective optimization mode, and
* (default) batch instance generation mode.

The last mode is selected when none of `-v`, `--z3-check-feasibility`, and `--repl` are given and the model does not contain optimization objectives.

A `.cfr` file is compiled by the Java frontend, in the same JVM, without writing a `.js` file: it reads the model and its imports, resolves it and computes its scopes as the Clafer compiler does, so it gives the same instances as `model.js`, and the compiler's errors at their positions, e.g., `model.cfr:3:6: Name resolver: 'c' not found ...`. The REPL's `reload` compiles the `.cfr` file again.
Choco escapes (`[choco| ... |]`) run in Rhino after the Java frontend constructs the model. All bodies are concatenated in import/source order, without added separators, and share one JavaScript context. Declarations are available as `$uid` (for example `$Car`); escapes can add constraints, declarations, scopes, objectives and assertions through the existing JavaScript API. Imported blocks follow the same import restrictions as the rest of the model. Script errors identify the source location and do not retry compilation with Haskell.

Java diagnostics are final: invalid syntax, unresolved names, import errors and unsupported constructs return a nonzero status without retrying another compiler. `--haskell-frontend` is recognized only to return a migration error. Existing `.js` models still run directly with `clafersg --file model.js`.

Choco does not solve temporal models: `clafersg` solves them with Alloy 6.2.0, in the same JVM, as claferIG does (the module `alloy/`). It prints the traces, up to `-n`, and `clafersg --repl` on a temporal model is claferIG's REPL, with its traces, unsat cores, near-misses and `check`, `fork`, `config` and `tl`. On a static model, the REPL also has claferIG's `d`, `e`, `f`, `dot`, `scope` and `check`, which checks each assertion on its own within the scopes and shows a counterexample of each one that fails. `--diff` starts the REPL in the diff view, and a temporal model takes `--scope`, `--maxint` and `--minint` as a static one does.

clafersg supports `--useuids`, `--json`, `--all`, `--savedir` and `--dot` for static and temporal models, and saves files as `model.cfr.1.data`, etc. Instance names follow the [stable naming contract](#instance-names-and-json-compatibility); JSON includes explicit declaration metadata. Alloy finds temporal traces; static instances use Choco by default. Select `--backend alloy` to use Alloy for static instances too. Enumeration order is solver-dependent.
Select `--backend z3` to solve static or temporal models containing `real` and `double`.
The default `--backend auto` selects Z3 for static models whose only Choco capability
errors concern `real` or `double`. Other static models use Choco, and temporal
models use Alloy. `auto` prints which backend it chose; a backend chosen with
`--backend` is not announced. If Choco cannot represent an addition
within the requested integer bounds, `auto` retries Java-loaded `.cfr` input with
Z3 and announces the switch on stderr. It preserves Choco's effective integer
reference bounds, including the lower endpoint inferred from `--maxint`. The
retry also supports objectives, assertions, saved instances, and REPL startup;
an active REPL keeps its backend. Explicit `--backend choco`, JavaScript input,
models with Choco escapes retain the range error. Choco-only `--search` options
are rejected if a switch to Z3 is needed. Explicit `--backend choco` gives
a Z3 hint when a static model fails only because Choco cannot solve these types.
`--backend choco` explicitly selects static Choco solving; `--backend alloy`
selects Alloy for static or temporal rich `.cfr` input, including assertions,
`--all`, JSON/DOT output and the REPL. Alloy uses bounded integer arithmetic
and does not optimize objectives or execute Choco escapes. Z3 supports
bounded temporal traces with future and past operators, lifetime cancellation,
and the shared trace views and exploration commands. `--tl N` overrides the
trace bound for Z3 or Alloy temporal models, including automatic Alloy selection.
For Alloy, `-b N` / `--bitwidth N` sets the initial integer bitwidth (default 4).
Literals, scopes and `--minint` / `--maxint` may raise it; the resulting signed
range is not an exact interval constraint. These flags do not switch a static
model away from its default backend: select Alloy explicitly to use bitwidth.
Temporal objectives require
`--z3-temporal-objectives initial` or `--z3-temporal-objectives worst`.

```sh
clafersg --backend z3 --file model.cfr --json -n 5
clafersg --backend z3 --file model.cfr --moo --all --savedir solutions -n 5
clafersg --backend z3 --file model.cfr --repl
clafersg --backend z3 --file model.cfr -v
```

Integer bounds affect which solutions and Pareto points are feasible. Choco uses
`-128..127` by default for integer references; explicit Z3 solving leaves omitted
integer endpoints unbounded. Set both `--minint` and `--maxint` to the same values
when comparing the backends. For example, `ClaferToolsDemo_Adding_Quality.cfr`
has the same 10 Pareto points on both backends with `-128..127`, and the same 16
with `-128..1000`: the six additional points have costs above 127. A report of
all optima is relative to the effective bounds.

With static Z3 models, objectives automatically select Pareto optimization. Only solutions with
a proof that no feasible dominator exists are emitted. Open or unbounded real
objectives, timeouts and incomplete searches can report **inconclusive**, which
never means that no solution exists or an assertion holds. `--timeout` bounds
each Z3 check in milliseconds (defaulting to unlimited for bounded solving and 10,000 ms
for optimization, k-induction, and `--z3-check-feasibility`; pass `--timeout <ms>` to change it);
`--z3-improvement-limit` bounds guided improvements per Pareto vector. See the
[Z3 guide](z3/README.md) for the batch API, scope precedence, limits, strict
definedness and deliberate differences from Alloy arithmetic.

Rich `.cfr` input also accepts the compiler switches used by claferIG:
`-i` / `--flatten-inheritance`, `-l` / `--no-layout`, `-c` / `--check-duplicates`,
`-f` / `--skip-resolver` and `--ss` / `--scope-strategy`. They apply to Choco,
Alloy and Z3, including reloads and instance metadata. `-f` requires unique UID
names without apostrophes; it does not disable semantic checking. Flattening
uses the Java compiler's safe expansion, retaining observable or recursive types.

`--ss=none` disables compiler scope inference; `--ss=simple` enables it and is
the default. An explicit command-line strategy overrides `//# OPTIONS` values.
Solver scope files and `--scope` still control solving separately. The legacy
`full` strategy is unsupported and gives an error. These source options require
rich Java input and cannot be combined with JavaScript, `--explicit` or
`--haskell-frontend`.

The [backend benchmark suite](solver/src/test/benchmark/backends/README.md) compares
published models and generated size sweeps across Z3, Choco and Alloy, including
complete Pareto fronts, temporal bounds, encoding limits and whole-process timeouts.
The [full backend comparison](solver/src/test/benchmark/backends/performance-refresh.md)
shows Z3 ahead on the 256-variable Boolean case and longer temporal cycles, and
Choco ahead on dense integer constraints and complete Pareto fronts, with patched
Alloy included in the comparison.
The [review-fix follow-up](solver/src/test/benchmark/backends/review-fixes.md) adds
published case-study counts and checks performance after the enumeration fixes.

An explicit model is read directly, without the Clafer compiler (chocosolver 0.5.7), by the frontend module (`frontend/`, see [Clafer's rich and core explicit models](https://github.com/gsdlab/clafer/blob/master/doc/rich-and-core-explicit.md)): chocosolver solves the static explicit models, the rich one, `claferc -m clafer --meta-data model.cfr`, and the core, `claferc -m clafer --core --meta-data model.cfr`. It lowers the rich model to the core as the compiler does (`ToCore`).
It is a Clafer model with nothing left implicit, as `claferc -m clafer --meta-data model.cfr` writes it to `model.des.cfr`, with every scope in `model.des.cfr-scope`: every name is a UID, every card and group card, `this`, `parent` and `dref` are written out, and nesting is in braces.
Its first line, `//# OPTIONS --explicit`, marks it, for chocosolver and for the Clafer compiler (for which it means `-f -k -l --ss=none`), so the file can have any name; `--explicit` marks a model without that line.
chocosolver gives the same instances for the explicit model and its scope file as for `model.cfr`, and reports the errors of an edited one with their positions, e.g., `model.des.cfr:3:5: ...`.
A model can consist of several files (Clafer 0.5.4): the files that the model imports with `--import` in its `//# OPTIONS` directive are compiled with it, and `--import=FILE` on the command line adds a file (see [Models in several files](https://github.com/gsdlab/clafer#models-in-several-files)).
The compiler's errors give the file in which they are (`Compile error at lib.cfr:3:11...`).

The scopes come from the model: the compiler infers a scope for each clafer from the multiplicities.
On Choco and Z3, `--scope N` supplies a default only for declarations without
their own scope. It does not override compiler-inferred scopes. By default, rich `.cfr`
models already have those, so changing `--scope` alone does not change their
bounds. For example, `A 3` still has three instances with `--scope 2`. To change
a declaration's bound, use its `lpqName` entry in a scope file or the REPL's
`s UID N` command.

A `.cfr-scope` file next to the model (`model.cfr-scope` for `model.cfr` or `model.js`), or the one given by `--scope-file`, sets the scopes of the clafers that it lists, e.g., smaller ones for a faster instance generation:

```
[
{"lpqName": "Component__Cfeatures", "scope": 132},
{"lpqName": "Flow__flowElements", "scope": 234}
]
```

A name is a clafer's UID or a (partially) qualified name, which sets the scopes of all the clafers whose names, with their parents', end with it.
Since Clafer 0.5.7, the UID of a clafer is its least-partially-qualified name, with `__` between the names: `Cfeatures` if no other clafer is named so, `Component__Cfeatures` for the one in `Component` otherwise, and `root__Cfeatures` for a top-level one that is the end of another clafer's path.
So `Cfeatures` names all of them, `Component__Cfeatures` those in a `Component`, and `root__Component__Cfeatures` the one in a top-level `Component`.
The older form with `::` is read too: `Component::Cfeatures` is `Component__Cfeatures`, and `::Component::Cfeatures` is `root__Component__Cfeatures`.
This is the format that `claferc --meta-data`, claferIG's and the REPL's `saveScopes` write, and that claferIG reads.
The CLI prints `Using the scopes from model.cfr-scope` when it uses such a file; a name that is not of a clafer in the model is an error.
A scope that is too small excludes instances, so the instances with a smaller scope should be checked against those with the inferred one.
Certain low-level solver API features (such as direct Choco-specific constraints)
can be added directly via Choco escapes, as follows:


```
[choco|
<your code to be inserted verbatim at the end of the generated output>
|]
```

Saved Alloy solutions can be decoded without running a solver:

```sh
clafersg --file model.cfr --alloy-solution saved.xml
clafersg --file model.cfr --alloysolution saved.xml --json --output saved.json
clafersg --file model.cfr --alloysolution saved.xml --dot
```

Use the original rich `.cfr` source, including its imports and compiler options,
so names and encoded string literals match the saved XML. Both legacy static
instances and Java-generated instances/traces are supported. Import checks the
XML structure and model names; it does not re-solve the model or certify that a
saved witness satisfies subsequently changed constraints. Solver controls such
as scopes, enumeration and `--repl` cannot be combined with import.

### CLI interactive mode

When running the interactive mode, the CLI automatically produces an instance and then is ready to accept commands.
Here is an example session:

```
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
'S'etGlobalScope <value>            Set the global scope to the <value> .
's'etScope <claferUID> <value>      Set the scope of the given clafer to the <value>.
'I'ncGlobalScope <value?>           Increase the global scope by <value> or 1 by default.
'i'ncScope <claferUID> <value?>     Increase the scope of the given clafer by the <value>  or 1 by default.
sa'v'eScopes                        Save the currect scopes to a .cfr-scope file.
'scope'                             Print the global scope and the scope of each clafer.
'm'axInt <value>                    Set the largest allowed integer to <value>.
ma`x`imize <claferUID>              Find a solution where <claferUID>.dref is maximal.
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
'q'uit                              Exit the REPL sesssion.

Choco>
```

Each command can be invoked using a full name, e.g., `IncGlobalScope`, or using a shortcut, e.g., `I`, as indicated by `'I'`.
The CLI is case sensitive, that is, `i` is for `incScope` command, whereas, `I` is for `IncGlobalScope`.

## Getting Started with the Java API

The javadoc of the API is at [gsdlab.github.io/chocosolver](https://gsdlab.github.io/chocosolver/).

In general, the CLI classes are good examples of using the API:

* [Main.java](solver/src/main/java/org/clafer/cli/Main.java) - this is the main class of `clafersg.jar`.
* [Validate.java](solver/src/main/java/org/clafer/cli/Validate.java) - checks assertions (run with `-v`).
* [REPL.java](solver/src/main/java/org/clafer/cli/REPL.java) - read, eval, print loop (interactive interface, run with `--repl`).
* [Normal.java](solver/src/main/java/org/clafer/cli/Normal.java) - runs batch instance generation or multi-objective optimization up to the given limit of instances (provided using `-n`) or unlimited (by default).
* [Utils.java](solver/src/main/java/org/clafer/cli/Utils.java) - various shared utils.

Consider the following Clafer model.

```
Installation
    xor Status
        Ok
        Bad
    Time -> integer
        [this > 2]
```

Below is an example of using the API to build the model above. [AstModel](https://gsdlab.github.io/chocosolver/org/clafer/ast/AstModel.html) represents the implicit "root" of the model.
Every Clafer in the model is nested below it.

```java
import org.clafer.ast.*;
import static org.clafer.ast.Asts.*;

public static void main(String[] args) {
    AstModel model = newModel();

    AstConcreteClafer installation = model.addChild("Installation").withCard(Mandatory);
        // withCard(Mandatory) and withCard(1, 1) is the same. Pick the one you find more readable.
        AstConcreteClafer status = installation.addChild("Status").withCard(1, 1).withGroupCard(1, 1);
            AstConcreteClafer ok = status.addChild("Ok").withCard(Optional);
            // withCard(Optional) and withCard(0, 1) is the same.
            AstConcreteClafer bad = status.addChild("Bad").withCard(0, 1);
            // Note that ok and bad have an explicit optional cardinality, whereas
            // it was implicit in the oringal model.
        AstConcreteClafer time = installation.addChild("Time").withCard(1, 1).refTo(IntType);
            time.addConstraint(greaterThan(joinRef($this()), constant(2)));
            // Note that joinRef is explicit whereas it was implicit in the original model.
}
```

The [Asts](https://gsdlab.github.io/chocosolver/org/clafer/ast/Asts.html) class provides all the functions required for building the model. See the previous link for a list of all the supported expressions. More examples of building models: [structure](https://github.com/gsdlab/chocosolver/blob/master/solver/src/test/java/org/clafer/SimpleStructureTest.java), [expressions](https://github.com/gsdlab/chocosolver/blob/master/solver/src/test/java/org/clafer/SimpleConstraintTest.java), [quantifiers](https://github.com/gsdlab/chocosolver/blob/master/solver/src/test/java/org/clafer/QuantifierTest.java), and [attributed feature models](https://github.com/gsdlab/chocosolver/blob/master/solver/src/test/java/org/clafer/FeatureModelTest.java#L229).

### Finding Instances

The next step is to solve the model.

```java
import org.clafer.compiler.*;
import org.clafer.scope.*;

public static void main(String[] args) {
    ...
    ClaferSolver solver = ClaferCompiler.compile(model,
        Scope.setScope(installation, 1).setScope(status, 1).setScope(ok, 1).setScope(bad, 1).setScope(time, 1)
        // Set the scope of every Clafer to 1. The code above could be replaced with
        // "Scope.defaultScope(1)".
        .intLow(-16).intHigh(16));
        // intLow is the "suggested" lowest integer for solving. intHigh is the "suggested"
        // highest integer.
    // find will return true when the solver finds another instance.
    while (solver.find()) {
        // Print the solution in a format similar to ClaferIG.
        System.out.println(solver.instance());
    }
}
```

### Finding Optimal Instances

Optimizing on a single objective is supported. Suppose we wanted to optimize on the expression "sum time".

```java
import org.clafer.objective.*;
...
ClaferOptimizer solver = ClaferCompiler.compile(model,
    Scope.defaultScope(1).intLow(-16).intHigh(16),
    Objective.maximize(sum(global(time))));
while (solver.find()) {
    // The instances where time is maximal.
    System.out.println(solver.instance());
}

solver = ClaferCompiler.compile(model,
    Scope.defaultScope(1).intLow(-16).intHigh(16),
    Objective.minimize(sum(global(time))));
while (solver.find()) {
    // The instances where time is minimal.
    System.out.println(solver.instance());
}
```

The compiler can accept multiple objectives, in which case it will solve for all the Pareto-optimal solutions.

### Finding Min-Unsat

Consider the following Clafer model.
```clafer
Mob
Duck ?
Witch ?
Floats ?
[Floats => Duck]
[Floats <=> Witch]
[!Duck]
[Witch]
```
The model is overconstrained and has no solutions. The solver can help here as well.

```java
AstModel model = newModel();
AstConcreteClafer mob = model.addChild("Mob").withCard(0, 1);
AstConcreteClafer duck = model.addChild("Duck").withCard(0, 1);
AstConcreteClafer witch = model.addChild("Witch").withCard(0, 1);
AstConcreteClafer floats = model.addChild("Floats").withCard(0, 1);
model.addConstraint(some(mob));
model.addConstraint(implies(some(floats), some(duck)));
model.addConstraint(ifOnlyIf(some(floats), some(witch)));
model.addConstraint(none(duck));
model.addConstraint(some(witch));

ClaferUnsat unsat = ClaferCompiler.compileUnsat(model, Scope.defaultScope(1));
// Print the Min-Unsat and near-miss example.
System.out.println(unsat.minUnsat());
```

The above code will print two things.
First it will print "#(Witch) >= 1" which is the constraint that is unsatisfiable in the model, i.e., the last constraint that enforces there to be some witch.
Next, it will print the near-miss example `Mob#0`.
It means that removing the `some(Witch)` constraint would make the model satisfiable and an example of a solution (after removing the constraint), is the instance with exactly one mob and nothing else.
For this example, the min-unsat is not unique, so it is possible that the library may report another set of constraints although the set of constraints is guaranteed to have a size of one.

### Finding Unsat-Core

The above example found that removing one constraint will *fix* the model but you may be wondering why the model cannot have a witch.
In this case, it is more useful to compute the unsat-core instead.

```java
ClaferUnsat unsat = ClaferCompiler.compileUnsat(model, Scope.defaultScope(1));
// Print the Unsat-Core.
System.out.println(unsat.unsatCore());
```
The above code will print the last 4 constraints which are the constraints that are mutually unsatisfiable. What this means is that if you removed all constraints but these 4, the model is still unsatisfiable. The set of constraints is not guaranteed to be minimal but will likely be small.

### Javascript vs Java

If you prefer to use the Javascript API over the Java API:
```java
import org.clafer.javascript.Javascript;

public static void main(String[] args) {
    Javascript.readModel(
                "scope({Installation:1, Status:1, Ok:1, Bad:1, Time:1});" +
                "intRange(-16, 16);" +
                "Installation = Clafer('Installation').withCard(1, 1);" +
                ...
}
```

## Configuring as a Web Tool Backend

These examples pass the original `.cfr` model directly to `clafersg`; they do not require `-m choco` export. See the [consumer audit](frontend/CHOCO_EXPORT_AUDIT.md) for remaining compatibility users.

The configuration is done in the `<host-tool-path>/Server/Backends/backends.json` file, where `<host-tool-path>` is a path to the web-based tool (`ClaferIDE`, etc.) you want to configure to use `clafersg` as a backend.

* An example configuration for [ClaferIDE](https://github.com/gsdlab/ClaferIDE):

```json
{
    "backends": [
        {
            "id": "chocoIG",
            "label": "Choco-based (IG + MOO)",
            "tooltip": "An instance generator and multi-objective optimizer based on Choco 6 solver library",
            "accepted_format": "clafer_source",
            "tool": "java",
            "tool_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--file=$filepath$", "--repl", "--prettify"],
            "tool_version_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--version"],
            "scope_options": {
                "set_default_scope" : {"command": "SetGlobalScope $value$\n", "label": "Default:", "argument": "--scope=$value$", "default_value": 1},
                "set_individual_scope": {"command": "setScope $clafer$ $value$\n"},
                "inc_all_scopes" : {"command": "IncGlobalScope $value$\n", "label": "All:", "default_value": 1},
                "inc_individual_scope": {"command": "incScope $clafer$ $value$\n"},
                "produce_scope_file" : {"command": "saveScopes\n"},
                "set_int_scope" : {"command": "maxInt $value$\n", "label": "Max. integer:", "argument": "--maxint=$value$", "default_value": 127}
            },
            "control_buttons": [
                {"id": "next_instance", "command": "n\n", "label" : "Next", "tooltip": "Next Instance"},
                {"id": "reload", "command": "r\n", "label" : "Reload", "tooltip": "Reload the model preserving scopes and other settings"},
                {"id": "quit", "command": "q\n", "label" : "Quit", "tooltip": "Exit the IG safely"}
            ],
            "presentation_specifics": {
                "prompt_title": "Choco> "
            }
        },
    ]
}

```

* An example configuration for [ClaferMooVisualizer](https://github.com/gsdlab/ClaferMooVisualizer):

```json
{
    "backends": [
        {
            "id": "choco_moo",
            "label": "Choco-based (MOO with magnifier)",
            "tooltip": "A multi-objective optimizer based on Choco 6 solver library",
            "accepted_format": "clafer_source",
            "tool": "java",
            "tool_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--file=$filepath$", "--moo"],
            "tool_version_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--version"],
            "optimization_options": {
                "set_int_scope" : {"label": "Max. integer:", "argument": "--maxint=$value$", "default_value": 127},
                "set_default_scope" : {"label": "Default scopes:", "argument": "--scope=$value$", "default_value": 25}
            }
        },
    ]
}
```

* An example configuration for [ClaferConfigurator](https://github.com/gsdlab/ClaferConfigurator):

```json
{
    "backends": [
        {
            "id": "chocoIG",
            "label": "Choco-based (IG + MOO)",
            "tooltip": "An instance generator based on Choco 6 solver library",
            "accepted_format": "clafer_source",
            "tool": "java",
            "tool_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--file=$filepath$", "--repl"],
            "tool_version_args": ["-jar", "/home/<user>/bin/clafersg.jar", "--version"],
            "scope_options": {
                "set_default_scope" : {"command": "SetGlobalScope $value$\n"},
                "set_individual_scope": {"command": "setScope $clafer$ $value$\n"},
                "inc_all_scopes" : {"command": "IncGlobalScope $value$\n"},
                "inc_individual_scope": {"command": "incScope $clafer$ $value$\n"},
                "set_int_scope" : {"command": "maxInt $value$\n", "default_value": 127}
            },
            "control_buttons": [
                {"id": "next_instance", "command": "n\n", "label" : "Next", "tooltip": "Next Instance"},
                {"id": "reload", "command": "r\n", "label" : "Reset", "tooltip": "Reset instance generation, applied scopes and other settings"},
                {"id": "quit", "command": "q\n", "label" : "Quit", "tooltip": "Exit the IG safely"}
            ],
            "presentation_specifics": {
                "prompt_title": "",
                "no_more_instances": "No more instances found. Please consider increasing scopes"
            }
        },
    ]
}
```

**Notes**:

* If you make any changes to the `backends.json`, restart the web-tool completely to make the changes take effect.
* If you done your configuration properly, the tool will restart successfully and the backend should be listed in the `Backends` dropdown list.
If the tool does not start, the reason may be either a syntax error in the `backends.json` file, or the paths specified in it are not correct or lead to an inaccessible `jar` file.
Also, check the `eXecute` permission on the `jar` file.

## Strings

Comments, string literals and backend escape blocks accept Unicode. Names keep
the existing ASCII and Latin-1 letter rules. In the full-language frontend, source
columns count Unicode code points, with tabs expanded to stops every eight
columns; editor ranges use UTF-16. Constraint labels and unsat-core text use the
same code-point columns, including text after emoji and tabs.

The Java frontend decodes string literals before solving: `"a" + "x"` has the
value `ax`, `""` is empty, and `\"`, `\\`, `\n` and `\t` denote characters.
Quoted text inside a value is preserved and escaped when written as a model or
JSON. Java and JavaScript callers pass the string value directly to `constant`.

Choco's length and character bounds still apply. Its default alphabet is printable
ASCII; a scope-file entry such as `{"chars": [1, 255]}` admits Latin-1 characters,
including newline and tab. When a decoded literal contains characters outside
that range, the Choco CLI warns on stderr, naming the escaped literal and the
effective `chars` bounds after scope-file overrides. Repeated occurrences of the
same value produce one warning per model load. The warning does not change the
alphabet or reject the model: a constant-only comparison or an unused branch may
still be satisfiable. Adjust `chars` if the literal must be stored in a string
reference. Z3 strings are not restricted to Choco's alphabet and do not produce
this warning. Choco counts string length and alphabet bounds in UTF-16 code
units: an emoji uses two units, and both must fit the configured alphabet.
Alloy maps string literals to integer IDs and preserves their Unicode spelling
when displaying solutions; these literals are not constrained by Choco's alphabet.

## Decimals

A `decimal` has a fixed number of fractional digits, the decimal scale of the model, and is solved as an integer: with 2 digits, `19.99` is `1999`.
`real` (the mathematical reals) and `double` (IEEE 754 floating point) are unsupported on Choco; use Z3 (`--backend z3`, or `auto` for a static model).
Clafer 0.5.5 compiles decimals to the Javascript format ([clafer#102](https://github.com/gsdlab/clafer/pull/102)), so a `.cfr` model with decimals works with `--file`:

```
price -> decimal = 19.99
```

compiles to

```
defaultScope(1);
stringLength(16);
decimalScale(2);

$price = Clafer("price").withCard(1, 1);
$price.refToUnique(Decimal);
Constraint(implies(some(global($price)), equal(joinRef(global($price)), decimal("19.99"))));
```

`decimalScale(2)` is the number of fractional digits: clafer's default is the most fractional digits of the literals, and `--decimal-digits` of either tool overrides it.
`decimalRange("0", "1000")` limits the decimals; without it, the range is the largest that fits.

* `+`, `-`, comparisons, `%`, `sum`, `min`, `max`, the set operations and `if then else` are exact.
  Integers mix with decimals: `100 * price` is exact.
* `decimal * decimal` and divisions with a decimal round to the scale, half away from zero: `19.99 * 0.13 = 2.5987` is `2.6`, and `20.0 / 3` is `6.67`.
  A division of integers stays an integer division: `2 / 3` is `0`.
* Equality is exact, after rounding, so a constraint holds only on the grid of the scale: `x * x = 2` has no instance with 2 digits, since `1.41 * 1.41` is `1.99` and `1.42 * 1.42` is `2.02`.
  Either use more digits (with `--decimal-digits=4`, `x` is `±1.4142`), or allow a tolerance with two inequalities: `[ x * x >= 1.98 && x * x <= 2.02 ]` gives `x` is `±1.41` and `±1.42`.
* The default range is the largest whose scaled values fit Choco's integers: about ±214748.35 with 2 digits, ±21474835 with 0.
  A decimal reference cannot be beyond it, so an instance whose total does not fit is excluded.
* Instances print decimals in their shortest form with at least one fractional digit: `199.0`, `12.5`.
* An optimization objective over decimals reports the scaled value in `ClaferOptimizer.optimalValues()`, e.g. `1449` for `14.49`.
* Not supported yet: `product` of decimals, and a set of integers compared with a set of decimals (single values and constants are converted).

`src/test/resources/optimization/decimal_bike.js` is an attributed feature model with decimal costs, a rounded tax and an average weight, as compiled by clafer; the model is in its first lines.


Z3 preserves unbounded primitive arithmetic. When primitive domains may be very large
or infinite, batch enumeration without `-n` stops after at most 100 instances and
prints a notice. Use `-n N` to choose an output limit, or `--z3-enumerate-all` to
explicitly request exhaustive enumeration, which may never finish. This also applies
to saved instances and ties at Pareto points; the interactive REPL remains incremental.
`--z3-max-slots N` raises the allocation limit without changing model scopes.

## Let value capture

All Java source entry points retain `let` bindings, including the language server
and automatic backend selection. `let old = v.dref in X (old = 1)` captures the
current target value; `let head = v in X (head.dref = 2)` captures the object
identity and reads its reference in the next state. Empty sets and lexical
shadowing follow the same rule. See the [capture decision](https://github.com/gsdlab/clafer/issues/132)
and [formal capture contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-formulas.md#let-capture-and-substitution).

The `sum` or `product` of a bound name is that of the bound expression, in the state of
the `let`: equal values of different references count each time, although the captured
set has them once. An explicit model writes it `sum old`, without the `.dref` that
`sum v.dref` has.

Explicit models use the same `let name = value in body` spelling. Parenthesize
a compound value, as in `let n = (x + y) in n > 0`. The earlier explicit
`let(name, value, body)` spelling remains accepted with the same semantics.

Z3 and Alloy support temporal capture; Choco supports static capture. An unused
binding still requires a defined RHS: `[ let bad = 1 / 0 in 1 = 1 ]` has no
instance on any backend. Ordinary negation, disjunction and implication cannot
remove that requirement. An absent optional declaration does not require its
initializer to be defined.

Alloy freezes sets using atom variables bounded by the selected scopes, including
empty sets. Changing scopes in the REPL or loading a scope file rebuilds that
encoding. Large captures can therefore make Alloy formulas larger. Integer
bitwidth, supported primitive operations and assertion reporting remain backend
specific; Choco and Alloy report a failed assertion where Z3 can distinguish an
undefined witness from a false one. Choco retains its existing scalar string
rules; use Z3 when strict singleton extraction from string collections matters.

The historical `ToIr.LetMode.SUBSTITUTE` remains available only as an explicit
Java compatibility option. It is not selected by a source CLI or the language
server and can change temporal meaning or erase unused undefined operands.
`clafersg` never retries a rejected model with Haskell, and `--haskell-frontend`
now returns a migration error. The compiler fallback inventory is empty; packaged
retirement checks also exercise the rejected commands and preserved JavaScript input.

## Semantic Differences with the Alloy backend

Consider the following constraint.

```
[5 + 5 = -6]
```

For this backend, the constraint is always unsatisfiable.
For the Alloy backend, the constraint can be satisfied, depending on the set bitwidth.
Why? In the default bitwidth of 4, the number succeeding 7 is -8. Hence 5 + 5 is translated to 5 -> 6 -> 7 -> -8 -> -7 -> -6, hence the constraint is true.
For any other bitwidth, the constraint is false.
Overflow can be a problem for low bitwidths when dealing with arithmetic (in the new Alloy there's an option which prevents overflows).
Numeric group cardinalities are protected from wraparound: the Alloy backend
raises the bitwidth to count all possible direct and inherited children within
the current scopes, including after interactive scope changes. A `10..10` group
therefore requires ten children even when it offers many optional choices.
Choco uses bounded 32-bit integers. Addition now reports an explicit range error
if its inferred bounds or constant offset cannot be represented, instead of
wrapping them around. These bounds are computed from the initial integer scope,
so a large `--maxint` can trigger this error even when other constraints eventually
restrict the references to small values. The default `auto` mode retries with Z3
as described above. With explicit Choco selection, use tighter
`--minint`/`--maxint` bounds or select `--backend z3`. This check applies to
addition; it does not provide
a general overflow guarantee for every arithmetic operation.

## Possible Future Work?

* API for choosing branching strategy. Two reasons. The advantage of constraint programming is the ability to tune the solver to the specific problem. Choosing the right branching strategy can make a world of difference. Secondly, it allows the user to control the order of instances generated. For example, the user would like to see instances where Feature A is present and Feature B is absent before any other instances. This can be done by choosing the branching strategy.

# Need help?

* Visit [language's website](http://clafer.org).
* Report issues to [issue tracker](https://github.com/gsdlab/chocosolver/issues)

### Frozen compiler reference

The normal build uses the [bundled reference suite](reference/README.md), captured from the pinned Haskell compiler. It needs neither a Haskell compiler nor a neighboring Clafer checkout. Parser, scopes, CLI artifacts and solver comparisons run against these independent fixtures; intentional bug fixes have explicit semantic checks.

### Native compatibility options

`claferc -e --tooldir=DIR model.ecore` invokes `DIR/ecore2clafer.jar` with Java and preserves nonzero converter exit statuses. A reported Java stack trace or empty model output also returns failure, even when the converter exits successfully. The converter is still a separate tool; its bundled EMF libraries are loaded directly for compatibility with Java 21. Paths containing spaces are passed as single arguments. Missing input or converter files are native errors.

Formatted help runs without Haskell: `--help=html`, `--help=text`, `--help=all`, `--help=one`, `--help=def`, or a wrap width such as `--help=80`. Selectors can be combined with commas. The content describes the Java compiler; HTML is an escaped preformatted block, and wrapping keeps whole words.

`--nl` / `--new-layout` follows the [experimental Haskell resolver](https://github.com/gsdlab/clafer/blob/160d8512936e6fa20afc4f85b53a4f17b891f344/src/Language/Clafer/Front/LayoutResolver.hs): only spaces count for indentation, empty lines are removed and exact `//# FRAGMENT` lines become a space before layout, and brackets inside comments, strings and escape bodies still affect its bracket counter. It is deliberately distinct from normal layout. `--no-layout` takes precedence. Native diagnostics retain the original source positions, including blank lines and imports; malformed trailing indentation reports an error where the legacy resolver could crash.

### Java-only installation checks

CI exercises the [installed compiler, solvers and language server](ci/installation/README.md) with isolated compiler lookup, and the strict retirement gate requires an empty compiler fallback inventory. The projects that use the tools (the web tools, the wiki and the editors) test them in their own CI, and together in the integration CI of the `clafer-tools` repository.

## Instance names and JSON compatibility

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
alongside the existing `ident`, type, cardinality, value and child metadata.
Object-reference `value` equals the target node's `uid`. Consumers must use
`declarationUid` for feature/objective/type lookup rather than stripping `$n`
from instance names. Format 2 emits decimal values uniformly as JSON numbers
across Choco and Z3 (for example `"value":2.5`; format 1 emitted Choco decimals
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
