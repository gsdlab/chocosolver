# clafer-z3

The first static milestone of the Z3 backend. It depends on `clafer-frontend`
and `tools.aqua:z3-turnkey`, with no dependency on Choco or the Alloy solver.
TurnKey supplies the native libraries; no system Z3 installation is required.

This milestone is a Java API. CLI selection (`--backend z3`) and optimization
belong to phase 3; temporal solving belongs to phase 4. The default CLI behavior
is unchanged.

```java
try (var backend = new Z3Backend(ToIr.toIr("x -> real\n[ x * x = 2 ]\n"))) {
    var instance = backend.nextInstance(); // null means conclusive exhaustion
    System.out.println(instance);
}
```

Use the `Z3Options` constructor for explicit scope overrides, integer endpoints,
timeouts, resource limits and instance naming. An omitted integer endpoint is
unbounded; the frontend's implicit `[-128,127]` and string-length defaults do
not restrict Z3. Explicit `//# OPTIONS --minint` and `--maxint` endpoints are
honored individually. `.cfr-scope` and CLI loading are integration work for phase 3;
callers can already pass resolved bounds through `Z3Options`.

## Encoding and supported static fragment

`SlotAllocator` gives each concrete candidate identity a fixed parent. Every
parent partition has enough candidates to use the declaration's scope, with a
separate global bound across partitions. Presence implies parent presence;
prefix ordering reduces absent-slot symmetry in this static milestone. Slots
retain reference-head identity, including repeated bag targets. Abstract extents
are unions of concrete subtype extents. Multiplicity, nested abstract bounds,
effective groups and inherited constraints are encoded over these extents.

`StructuralEncoder` tracks source constraints, scope/cardinality/group bounds,
reference obligations and structural clauses for unsat-core reporting.
`ExpressionEncoder` expands finite quantifiers and carries definedness separately
from guarded values. It supports navigation, dereference, parent, cardinality,
sum, Boolean connectives, conditionals, equality/inclusion, comparisons, primitive
arithmetic and the frontend IR's string concatenation, length, prefix and suffix.
The latter three string operators are available through `ExplicitParser`/IR;
the existing rich-source parser does not expose them. Rich source concatenation
uses `+`. The backend does not introduce a second source parser.

`SolverSession` separates enumeration from the unchanged model used for assertions
and unsat cores. Blocking clauses include presence and only live reference values.
They distinguish observable slot assignments, not arbitrary absent-reference
completions. Complete isomorphism elimination is not claimed.

`ModelDecoder` copies values out of the native context. Integers and decimals
are exact; real results retain either a normalized rational or Z3's exact
algebraic `root-obj` expression. The shared `Sugarer`, JSON and solution views
work with these values. Closing the backend releases its native context; copied
instances remain usable.

## Arithmetic and definedness

The accepted semantics follows the formalization's
[strict partial domain](https://github.com/kbak/clafer-semantics/blob/main/docs/behavioral-structure.md)
and [finite integer-set conversion](https://github.com/kbak/clafer-semantics/blob/main/docs/behavioral-structure.md#integer-set-conversion).
The latter extends the historical
[singleton extraction contract](https://github.com/kbak/clafer-semantics/blob/main/docs/integer-extraction.md)
with a distinct operation for finite arithmetic operands.
An ordinary implication or conditional does not suppress undefined operands.
For example, `false => (1 / 0 = 0)` is undefined. Constraints require both
definedness and truth when their attachment exists. An absent attachment does
not impose that constraint. Assertions report undefined witnesses separately
from false counterexamples; neither is reported as an assertion holding.

- Integers are mathematical integers. Division truncates toward zero, with a
  matching signed remainder. Division and remainder by zero are undefined.
  Finite integer/decimal/real collections in arithmetic contribute the sum of
  their distinct values; the empty collection contributes zero. Relational
  equality retains the distinction between an empty collection and `{0}`.
- Decimals are scaled unbounded integers at the frontend's model scale.
  Multiplication and division round half away from zero, following the
  [decimal specification](https://github.com/gsdlab/clafer/blob/master/doc/decimal-numbers.md).
- Reals use exact Z3 arithmetic, including algebraic nonlinear solutions.
- Doubles use binary64 and round-to-nearest, ties-to-even. Signed zero,
  subnormals, infinities and NaN are supported. Double division by zero follows
  IEEE arithmetic; its infinity/NaN result is a defined floating-point value.
  Numeric equality and order use IEEE comparisons. Membership and reference
  uniqueness use value identity, preserving ordinary set laws; in particular
  signed zeros are distinct identities and NaN is a single identity.
  The remainder operator uses IEEE remainder. Implicit extraction of doubles
  currently requires a singleton; order-dependent floating-point collection
  folds are not part of this milestone.
- Conversion from double to real is defined only for finite values. This is an
  explicit qualification of the existing frontend's `double`-below-`real`
  hierarchy. Z3's otherwise unspecified conversion of NaN/infinity is never
  accepted as a real value. The implementation follows the
  [SMT-LIB binary floating-point theory](https://smt-lib.org/theories-FloatingPoint.shtml),
  which abstracts NaN payloads and does not model signaling NaNs or exception flags.

JSON retains existing values unchanged. Big integers and decimals are JSON
numbers, so consumers must use arbitrary-precision parsing to retain them.
Reals use `{"type":"real","exact":"..."}`. Nonfinite doubles use
`{"type":"double","value":"NaN"}`, `"Infinity"` or `"-Infinity"`;
finite doubles are JSON numbers, including `-0.0`.

## Comparison with Alloy

The existing [Clafer Alloy translation](https://github.com/gsdlab/chocosolver/blob/master/frontend/src/main/java/org/clafer/alloy/AlloyInput.java)
rejects decimal, real and double references. These Z3 features have no Alloy
counterpart to compare. Alloy integers are bounded by bitwidth, with overflow
behavior controlled by its solver options. Z3 integers have no implicit bitwidth.

Alloy's [integer module](https://github.com/AlloyTools/org.alloytools.alloy/blob/master/org.alloytools.alloy.core/src/main/resources/models/util/integer.als)
totalizes division: `1/0` is `-1`, and `0/0` is `0`. Here both are undefined.
Consequently models and assertions involving zero divisors, including under a
false ordinary implication, can have different results. This difference is
already recorded in Clafer's
[temporal errata](https://github.com/gsdlab/clafer/blob/master/doc/temporal-semantics-errata.md#open).
Differential comparison must use the shared defined fragment, matching bounds
and sufficient ranges for every intermediate arithmetic result. Agreement on
that fragment does not establish agreement outside it.

The Lean behavioral qualification does not cover decimal, real, binary64 or
string computation. Those encodings have executable regression tests here;
this implementation makes no claim of a Lean proof for the Z3 compiler.

## Milestone boundaries

Nonliteral initializers are explicitly rejected in this first milestone. The
frontend's current `ToCore` rewrites declaration guards to ordinary implication,
while the strict semantics exempts inactive declaration guards but keeps ordinary
implication strict. Admitting possibly partial RHSs requires retaining a
definedness companion from the rich initializer through lowering; source-origin
comments alone must not determine semantics. Literal initializers are total
and safe under either form. See the formalization's
[guard distinction](https://github.com/kbak/clafer-semantics/blob/main/docs/behavioral-past.md#initializer-birth-tests).

Reference target refinement, full relational algebra, closure, casts, constant
relation tables, connectedness, extrema and products remain phase 2 work.
Unsupported constructs raise `UnsupportedModel` with a source span, even when
they occur in an unused declaration. Optimization and temporal models are
explicitly rejected. `fork` and `config` report their temporal milestone
requirement; reload, scopes, assertions, next and unsat cores are available.

Slot allocation can grow as the product of ancestor scopes. `maxSlots` rejects
excessive allocations rather than silently shrinking a domain. Enumeration of
unbounded primitive assignments may never finish. Nonlinear integer arithmetic
and mixed theories may be inconclusive: Z3 `UNKNOWN`, including timeouts and
resource exhaustion, raises `Z3Backend.Inconclusive` with the solver's reason.
It never means UNSAT, exhausted enumeration, or an assertion holding.

Run the Maven reactor tests with the sibling Clafer checkout available. The
focused tests cover numeric edge cases, strict definedness, absent instances,
tracked abstract constraints, inherited groups, scope partitioning, assertions,
native solver resource exhaustion and shared output compatibility.
