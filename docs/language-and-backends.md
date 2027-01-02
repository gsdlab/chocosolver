# Language Features & Backend Semantics

Notes on Clafer language constructs implemented in the Java frontend and on
semantic differences across the Choco-solver, Alloy, and Z3 backends.

For related specifications, see also:

* [Indexed finite sequences and parameterized abstractions](../frontend/INDEXED_SEQUENCES.md)
* [Compile-time index folds](static-index-folds.md)
* [Temporal grids and identity scopes](temporal-grid-identities.md)
* [Z3 backend guide](../z3/README.md) (reals, doubles, fixed-width bitvectors `bv<N>`, Pareto MOO, temporal traces, unbounded feasibility, k-induction)
* [Independent temporal-semantics checks](../frontend/TEMPORAL_SEMANTICS.md)

## Relational Inverse and Transitive Closure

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

All three operators are supported across the Choco-solver, Z3, and Alloy backends,
including temporal models where the underlying relations change over time
(note that Z3's `closure`/`rclosure` encoding is practical up to about 15–20 nodes).

## Filtered Aggregates

Use `sum v : D where P | e` or `product v : D where P | e` to fold a numeric
expression over selected instances of a clafer domain:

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

* The binder `v` is in scope in both the filter `P` and body `e`; `this` still names the enclosing clafer. Reserved navigation names (such as `this`) cannot be used as binders.
* Each domain instance contributes once, even when several yield the same number. An empty selection evaluates to `0` for `sum` and `1` for `product`.
* **Definedness:** `P` must be defined for every member of `D`; `e` only needs to be defined for selected members (`sum v : VM where 1 = 0 | 1 / 0` evaluates to `0`, whereas an undefined filter invalidates the aggregate). Integer collections in `e` follow the usual arithmetic coercion (empty collection → `0`).
* **Typed numeric bodies (Z3):** Z3 also accepts exact `decimal`, `real`, and `bv<N>` bodies. Empty selections retain the body's numeric type; bitvector sums and products wrap at their declared width. Choco-solver and Alloy continue to diagnose unsupported real and bitvector theories. Floating-point `double` bodies are not supported by filtered aggregates.
* **Count comprehensions:** Use `(count v : D where P)` to count selected instances. It desugars to `(sum v : D where P | 1)` and works on all three backends. `count` remains a legal identifier outside this form. Parenthesize the predicate when comparing the count, for example `[(count v : VM where v.host = s0) = 2]`.
* **Precedence:** The body extends through arithmetic and stops before comparisons. Parenthesize a comprehension inside outer arithmetic, e.g., `1 + (sum v : VM where v.host = s0 | v.ram)`. `where` remains a legal identifier outside its delimiter position.
* **Backends:** Choco-solver and Z3 lower to bounded per-instance terms; Alloy uses a quantified sum or finite exact-domain cases for products. Backend integer bounds and Alloy's modular arithmetic still apply.

The definedness contract follows
[`Fold.evalFiltered` and `foldFiltered_eq_guarded_sum` in clafer-semantics](https://github.com/gsdlab/clafer-semantics/blob/9c5eab9835c04ed78891c148bfa0a7dec691a693/Clafer/Behavioral/FilteredAggregate.lean).
The original integer fragment and precedence follow `clafer-compiler-lean`'s
[elaboration](https://github.com/gsdlab/clafer-compiler-lean/blob/c125294348797e4ac99acb0701a77e74f796d40c/ClaferCompiler/Frontend/Behavioral/Expressions.lean)
and
[parser](https://github.com/gsdlab/clafer-compiler-lean/blob/c125294348797e4ac99acb0701a77e74f796d40c/ClaferCompiler/Frontend/Behavioral/Parser.lean).
(These are semantic references; the Java lowering is validated by regression tests rather than Lean preservation proofs.)

## Union and Arithmetic Precedence

Union (`,` or `++`) binds tighter than arithmetic (`+`, `-`, `*`, `/`, `%`):

* `1 + 1, 3` parses as `1 + (1 ++ 3)` (value `5`). Write `(1 + 1), 3` for the set `{2, 3}`.
* Write `("a" + "x"), ("b" + "x")` for a set of concatenated strings; without parentheses, `"a" + "x", "b" + "x"` concatenates a set, which Z3's strict definedness rejects unless each operand has a single value.

The Java frontend warns when an arithmetic operand is an unparenthesized union
(`clafersg` prints warnings on stderr; `clafer-ls` reports them at the union
operator). Explicit parentheses around the union silence the warning when that
grouping is intended. Parsing and solver semantics are unchanged.

## Strings and Unicode

* **Unicode & columns:** Comments, string literals, and backend escape blocks accept Unicode; identifier names keep the existing ASCII and Latin-1 letter rules. Frontend columns count Unicode code points (tabs expanded to 8-column stops), while `clafer-ls` editor ranges use UTF-16. Constraint labels and unsat-core text use code-point columns, including after emoji and tabs.
* **Literal decoding:** The Java frontend decodes string literals before solving (`"a" + "x"` is `ax`, `""` is empty, and `\"`, `\\`, `\n`, `\t` denote characters). Quotes inside values are preserved and escaped when emitting models or JSON. Java and JavaScript API callers pass decoded string values directly to `constant`.
* **Choco-solver alphabet & length bounds:** Choco-solver defaults to printable ASCII and counts string length and character bounds in UTF-16 code units (an emoji uses two units). A scope-file entry such as `{"chars": [1, 255]}` admits Latin-1 characters including newline and tab. When a decoded literal contains characters outside the effective `chars` range, the Choco-solver CLI warns once per distinct literal on stderr without rejecting the model (a constant-only comparison or unused branch may still be satisfiable; widen `chars` if the literal must be stored in a string reference).
* **Z3 & Alloy:** Z3 strings are not restricted to Choco-solver's alphabet and do not emit that warning. Alloy maps string literals to integer IDs and preserves their Unicode spelling in solution output.

## Decimals

A `decimal` has a fixed number of fractional digits (the model's *decimal scale*)
and is solved as a scaled integer on Choco-solver (with scale 2, `19.99` is `1999`).
Mathematical `real` and IEEE 754 `double` are unsupported on Choco-solver; use Z3
(`--backend z3`, or `--backend auto` for static models).

For example, `price -> decimal = 19.99` compiles in the JavaScript format
([clafer#102](https://github.com/gsdlab/clafer/pull/102)) to:

```javascript
defaultScope(1);
stringLength(16);
decimalScale(2);

$price = Clafer("price").withCard(1, 1);
$price.refToUnique(Decimal);
Constraint(implies(some(global($price)), equal(joinRef(global($price)), decimal("19.99"))));
```

* **Scale & range:** The default scale is the maximum fractional digit count among literals in the model; `--decimal-digits` overrides it. `decimalRange("0", "1000")` bounds decimal references; by default Choco-solver uses the largest range whose scaled values fit 32-bit integers (about `±214748.35` at scale 2, `±21474835` at scale 0), excluding instances whose totals overflow it.
* **Rounding & exactness:** `+`, `-`, comparisons, `%`, `sum`, `min`, `max`, set operations, and `if then else` are exact, including mixed integer/decimal expressions like `100 * price`. `decimal * decimal` and divisions involving a decimal round half away from zero to the scale (`19.99 * 0.13 = 2.6`, `20.0 / 3 = 6.67`); integer-only division stays integer division (`2 / 3 = 0`).
* **Grid equality:** Equality is exact after rounding, so `x * x = 2` has no solution at scale 2 (`1.41 * 1.41 = 1.99`, `1.42 * 1.42 = 2.02`). Increase `--decimal-digits` (e.g., `4` gives `±1.4142`) or bound a tolerance (`[ x * x >= 1.98 && x * x <= 2.02 ]`).
* **Formatting & API:** Instances print decimals in shortest form with at least one fractional digit (`199.0`, `12.5`). `ClaferOptimizer.optimalValues()` returns the scaled integer (e.g., `1449` for `14.49`).
* **Limitations:** `product` of decimals and comparing a set of integers directly with a set of decimals are not yet supported (single values and constants are converted).
* See [decimal_bike.js](../solver/src/test/resources/optimization/decimal_bike.js) for an attributed feature model example with decimal costs, rounded tax, and average weight.

## `let` Value Capture

All Java source entry points (CLI, API, and `clafer-ls`) use value-capture
semantics for `let` bindings:

* `let old = v.dref in X (old = 1)` captures the current target value.
* `let head = v in X (head.dref = 2)` captures the object identity and dereferences it in the next state.
* Empty sets and lexical shadowing follow the same rule. See the [capture decision](https://github.com/gsdlab/clafer/issues/132) and the [formal capture contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-formulas.md#let-capture-and-substitution).
* `sum` or `product` over a bound name sums/multiplies the bound expression in the state of the `let` (equal values from distinct references each contribute, even though the captured set deduplicates them). In explicit models, write `sum old` (without `.dref`).
* Explicit models use `let name = value in body` (parenthesize compound values, e.g., `let n = (x + y) in n > 0`); the legacy `let(name, value, body)` spelling remains accepted.
* **Definedness:** Even an unused binding requires a defined RHS: `[ let bad = 1 / 0 in 1 = 1 ]` is unsatisfiable on every backend, and negation/disjunction/implication do not remove that requirement. An absent optional declaration does not require its initializer to be defined.
* **Backend notes:** Z3 and Alloy support temporal capture; Choco-solver supports static capture. Alloy freezes captured sets with scope-bounded atom variables (rebuilt on REPL scope changes, which can enlarge Alloy formulas for large captures). Choco-solver and Alloy report a failed assertion where Z3 distinguishes an undefined witness from a false one; Choco-solver keeps its existing scalar string rules (use Z3 for strict singleton extraction from string collections).
* The legacy `ToIr.LetMode.SUBSTITUTE` remains only as an explicit Java API compatibility option and is never selected by the CLI or language server.

## Backend Differences & Bounds

### Integer bounds and overflow

* **Choco-solver:** Uses bounded 32-bit integers with a default integer reference range of `-128..127`. Addition reports an explicit range error if inferred bounds or constant offsets cannot be represented instead of silently wrapping around. Because bounds are inferred from the initial integer scope, a large `--maxint` can trigger this error even if later constraints narrow the values. Under `--backend auto`, `clafersg` retries with Z3 while preserving Choco-solver's effective integer reference bounds; with explicit `--backend choco`, tighten `--minint`/`--maxint` or switch to `--backend z3`. (This range check applies to addition, not every arithmetic operator.)
* **Z3:** Preserves unbounded primitive arithmetic when `--minint`/`--maxint` are omitted. When comparing Choco-solver and Z3 (including Pareto fronts), pass identical `--minint` and `--maxint` flags — for example, `ClaferToolsDemo_Adding_Quality.cfr` yields 10 Pareto points on both backends under `-128..127`, and 16 under `-128..1000` (the 6 additional points have costs above 127). A report of all optima is relative to the effective bounds.
* **Alloy:** Uses signed two's-complement bitwidth arithmetic (`-b`/`--bitwidth`, default `4`, i.e., `-8..7`), which wraps on overflow:

  ```clafer
  [5 + 5 = -6]
  ```

  This constraint is unsatisfiable on Choco-solver and Z3, but **satisfiable** on Alloy at bitwidth 4 (`7 + 1` wraps to `-8`, so `5 + 5 = -6`). Literals, scopes, and `--minint`/`--maxint` can raise Alloy's bitwidth, though the resulting signed power-of-two range is not an exact interval constraint. Numeric group cardinalities are protected from wraparound: the Alloy backend raises the bitwidth enough to count all direct and inherited children within the active scopes (including after interactive scope changes), so a `10..10` group always requires 10 children.

### Z3 enumeration limits and inconclusive results

* When primitive domains may be very large or infinite, Z3 batch enumeration without `-n` stops after at most 100 instances and prints a notice (also applies to saved instances and ties at Pareto points; the REPL stays incremental). Pass `-n N` for a custom limit or `--z3-enumerate-all` for exhaustive enumeration (which may not terminate).
* With static Z3 models, objectives automatically enable certified Pareto optimization (only solutions proven undominated are emitted). Open or unbounded real objectives, timeouts (`--timeout`), or hitting `--z3-improvement-limit` can report **inconclusive**, which never implies unsatisfiability or that an assertion holds. See the [Z3 backend guide](../z3/README.md) for full details.
