# clafer-z3

The static Z3 backend. It depends on `clafer-frontend`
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
sum/product, extrema, Boolean connectives, conditionals, equality/inclusion,
comparisons, primitive arithmetic and the frontend IR's string concatenation,
length, prefix and suffix. Guarded tuples support union, difference, intersection,
composition, domain/range restriction, inverse, transitive/reflexive closure,
casts and constant relation tables. Closure uses a finite reachability matrix;
no SMT quantifiers or matching heuristics are involved.
The latter three string operators are available through `ExplicitParser`/IR;
the existing rich-source parser does not expose them. Rich source concatenation
uses `+`. The backend does not introduce a second source parser. Relational operations
which the rich grammar does not expose can likewise be supplied through the
existing explicit IR.

Reference refinements keep one target per head, constrained by every inherited
reference domain and set key. Different concrete declarations inheriting a
parentless abstract reference can share targets, following
[the set-key regression](https://github.com/gsdlab/clafer/blob/master/test/positive/set_reference_keys.cfr).
Containment recursion is expanded only as far as the identity scopes permit.
Concrete-super inheritance is supported in explicit IR; the shared rich parser
still admits abstract superclasses only.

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
  Empty extrema return an empty collection. Explicit sums/products count head
  occurrences, retaining repeated union operand positions; their empty identities
  are zero and one. These are distinct from implicit set-to-number coercion.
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

`GuardedLowering` carries initializer identity through `ToCore`: an opaque,
fresh marker replaces each RHS during lowering and is associated with the original
resolved expression. Only the implications introduced around those markers are
declaration guards. The evaluator restores the RHS in its original environment;
user-written implications, including ones inside that RHS, remain strict. This
supports nonliteral initializers without interpreting provenance comments as
semantics. Inherited obligations remain attached to their original declaration.
See the formalization's
[initializer contract](https://github.com/kbak/clafer-semantics/blob/main/docs/behavioral-initializers.md).

Object constants in explicit tables use zero-based candidate indices within the
named type's pool; object identities survive casts. Numeric downcasts filter out
values outside the target domain, while widening double to real still demands a
finite value. Reflexive closure requires a finite object universe; an unbounded
primitive universe is explicitly rejected. Floating-point collection folds remain
unsupported because they would require an additional ordering policy.

`connected` preserves the explicit Choco IR contract: every selected node must
reach every selected node in the supplied relation. Directed mode requires
nonempty paths; undirected mode permits identity paths, and callers supply a
symmetric relation. Paths may use nodes outside the selected set.

Unsupported constructs raise `UnsupportedModel` with a source span. Optimization
and temporal models are explicitly rejected. `fork` and `config` report their
temporal milestone requirement; reload, scopes, assertions, next and unsat cores
are available.

Slot allocation can grow as the product of ancestor scopes. `maxSlots` rejects
excessive allocations rather than silently shrinking a domain. Enumeration of
unbounded primitive assignments may never finish. Nonlinear integer arithmetic
and mixed theories may be inconclusive: Z3 `UNKNOWN`, including timeouts and
resource exhaustion, raises `Z3Backend.Inconclusive` with the solver's reason.
It never means UNSAT, exhausted enumeration, or an assertion holding.

Run the Maven reactor tests with the sibling Clafer checkout available. The
focused tests cover arithmetic, strict domains, initializer guards, inheritance,
refinement, bags, relational operations, closure, enumeration and shared output.
`Z3StaticConformanceTest` lives in the solver's tests, with a test-only dependency
on Z3; the Z3 module has no Choco dependency. It discovers the positive corpus,
compares feasibility on the shared static fragment with matching integer/scoping
bounds, and asks Choco to validate each decoded Z3 witness up to atom renaming.
Synthetic reference selectors pin the entire tree, values and aliases without
expanding a Cartesian product of existential binders. Temporal models and
Choco-unsupported primitive types are classified separately. Objectives are
removed only for this feasibility check (including `decimals.cfr`); no optimality
claim is made. Dedicated Z3 regressions also exercise `reals.cfr` and strings.
Timeouts and solver errors fail the comparison instead of counting as agreement.
