# Indexed Finite Sequences and Parameterized Abstractions

The Java frontend (`org.clafer.frontend`) supports compile-time indexed finite
sequences (fixed-length arrays), static `for`/`if` elaboration, and size- and
type-parameterized abstract clafers. All constructs lower in `StaticExpansion`
into plain static Clafer declarations and constraints before symbol analysis,
name/type resolution, and backend compilation, so Choco-solver, Z3, Alloy, `claferc`,
and `clafer-ls` benefit automatically with zero runtime coordinate-search
overhead.

## Indexed Clafer Declarations

Declare fixed-length 1D or multi-dimensional sequences by attaching adjacent
compile-time integer dimensions `[N]` directly after the clafer name:

```clafer
bit[8] ?
cell[9][9] : Digit
byte[32] -> integer
    [ this >= 0 && this <= 255 ]
```

- Dimensions must evaluate at compile time to non-negative integers (`0..N-1`).
- Each element lowers to a static sibling clafer named `name_i0` (or
  `name_i0_i1_...` for multi-dimensional sequences), inheriting the declaration's
  modifiers, group cardinality, super clafer, reference, cardinality,
  initializer, transition, and body. Expanded element names must not collide
  with sibling or inherited declarations in the same scope hierarchy.
- Abstract clafers cannot declare array dimensions; nest indexed sequences
  inside an abstract clafer instead.
- A zero-length sequence (`extra[0] ?`) emits zero clafers while still recording
  its dimension metadata so out-of-bounds accesses are diagnosed and boundary
  instantiations (such as `extra[N - 1]` at `N = 1`) work cleanly.

### Whitespace Before Constraints

Because `[` immediately adjacent (with no whitespace) after a clafer name or
expression parses as an indexed sequence dimension (`bit[8]`) or subscript
(`cell[r][c]`), an inline constraint written directly after a declaration must
include whitespace (a space or newline) before `[`:

```clafer
a -> integer [ a > 3 ]
b : A [ 1 = 1 ]
c -> integer = 3 [ c = 3 ]
```

Such a constraint belongs to the level of the declaration, not to the declared
clafer: `this` is not `a`. Put a nested constraint below the declaration, indented.

Writing the constraint without a space (such as `a -> integer[ a > 3 ]`,
`b : A[ 1 = 1 ]`, or `c -> integer = 3[ c = 3 ]`) is now rejected as an
invalid subscript or dimension with a diagnostic suggesting a space before `[`.

## Indexing, Slicing, and Wildcards

In expressions (constraints, assertions, objectives, initializers, transitions,
and reference targets), indexed clafers support:

| Form | Meaning |
| --- | --- |
| `cell[r][c]` | Single element (`cell_r_c`), bounds-checked (`0 <= idx < size`) |
| `cell[r][0..8]` | Inclusive slice (`cell_r_0 ++ ... ++ cell_r_8`); empty (`lo > hi`) lowers to `noclafer` |
| `cell[*][c]` | Full-dimension wildcard (`0..size-1`) |
| `cell[r]` | Partial indexing (omitted trailing dimensions default to `*`) |
| `bit`, `board.cell` | Bare sequence name (all dimensions default to `*`) |

Relational join (`.`) distributes across slices and wildcards, producing a
balanced union tree (`O(log N)` depth):

```clafer
// Row, column, and 3x3 box uniqueness in 9x9 Sudoku
for r in 0..8
    [ #(cell[r][0..8].dref) = 9 ]
for c in 0..8
    [ #(cell[0..8][c].dref) = 9 ]
for br in 0..2
    for bc in 0..2
        [ #(cell[br * 3 .. br * 3 + 2][bc * 3 .. bc * 3 + 2].dref) = 9 ]
```

Index and slice expressions support compile-time integer arithmetic
(`+`, `-`, `*`, `/`, `%`, unary `-`), comparisons, Boolean connectives,
`if ... then ... else ...`, and `min (...)` / `max (...)` (parenthesizing
arithmetic operands inside `,` because `,` binds tighter than `+`/`-` in Clafer,
e.g., `max (0, (r - 1))`).

## Static `for` Loops and `if` Blocks

Use `for var in lo..hi` (contextual keyword `for`: existing clafers named `for`
continue to compile) and element-level `if cond` / `else if` / `else` to expand
constraints, assertions, objectives, nested loops, or conditional declarations
at compile time:

```clafer
final tape
    c[5] ?
[ initially (tape.c[0] && no tape.c[1..4]) ]
for i in 0..4
    [ X tape.c[i] <=> tape.c[(i + 4) % 5] ]
```

- Loop ranges are inclusive (`lo..hi`); when `lo > hi`, zero iterations run.
- Loop variables may be used in index expressions, nested loop bounds,
  parameterized cardinalities, template arguments, and integer expressions
  inside constraints (`[ p[i].rank = i + 1 ]`).
- Quantifier (`all`, `some`, ...) and `let` bindings shadow outer loop variables
  and template parameters of the same name, and member names after `.` are never
  substituted.

## Parameterized Abstract Clafers

Abstract clafers may declare one or more compile-time parameters in `<...>`:

```clafer
abstract Word<N>
    bit[N] ?

abstract Grid<R, C, T>
    cell[R][C] : T

abstract Group<S>
    s[S] -> Golfer
    members -> Golfer S
    [ members.dref = s[0..S-1].dref ]
```

- Arguments can be compile-time integer expressions (`Word<8>`, `Word<N + 1>`)
  or type/clafer expressions (`Grid<9, 9, Digit>`, `Box<Word<8>>`).
- Integer parameters may also appear in cardinalities and group cardinalities
  (`members -> Golfer S`, `1..S`, `0..(S - 1)`, `S..*`).
- Instantiations are monomorphized on demand and deduplicated by canonical
  argument value (`Word<4>` and `Word<2 + 2>` share one `abstract Word_4`).
  Distinct instantiations (`Word<4>` and `Word<8>`) lower to independent
  `abstract` clafers, so any abstract multiplicity on a parameterized abstract
  applies independently per monomorphization; to enforce a shared multiplicity
  across sizes, extend a common non-parameterized super-abstract.
- Templates support inheritance (`abstract SquareGrid<N, T> : Grid<N, N, T>`),
  nested templates (`Outer<2>.Inner<3>`), self-references (`peer -> SelfRef<N> ?`),
  recursive instantiation with a static `if` base case, and cross-file `--import`.
- Parameter names follow Clafer identifier rules: reserved keywords (including
  temporal operators `F`, `G`, `U`, `W`, `X`) cannot be parameter names.

## Lowering Limits and Tooling

- Template instantiation depth is bounded (`64`) and total generated elements
  are bounded (`100,000`) to turn runaway recursion or huge allocations into
  positioned compile diagnostics rather than stack overflows or OOMs.
- Expanded nodes keep their original `SourceSpan` so diagnostics, `--core
  --record-provenance`, unsat cores, and `clafer-ls` navigation point back to
  the authored source lines.
- Models that do not use these constructs (with whitespace before inline `[`
  constraints) bypass `StaticExpansion` in O(n) with identical parse trees,
  IR, scopes, and backend encodings.

### Aggregate occurrences and empty selections

Each individual slice visits each selected slot once. A user-written union keeps
its operand occurrences for aggregation: `sum (a[0..1] ++ a[1..2])` counts `a[1]`
twice, just as spelling out the individual indices or using a `let` binding does.
Set comparisons and cardinality retain their ordinary set semantics.

An empty trailing slice still evaluates its receiver. An undefined receiver does
not become defined merely because the selected range is empty. Empty decimal
sums retain the decimal type, including its distinction from `double`.
