# clafer-z3

The static Z3 backend. It depends on `clafer-frontend`
and `tools.aqua:z3-turnkey`, with no dependency on Choco or the Alloy solver.
TurnKey supplies the native libraries; no system Z3 installation is required.

Select it with `clafersg --backend z3 --file model.cfr`. Static instance generation,
Pareto optimization, `--all`, `--repl`, and assertion validation (`-v`) use Z3.
Temporal solving belongs to phase 4: an explicit Z3 request for a temporal model
reports that limitation. The default CLI routing remains Choco for static models
and Alloy for temporal models.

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
honored individually. CLI loading also honors integer ranges explicitly supplied
by a `.cfr-scope` file, with individual CLI endpoints taking precedence. Setting
only `--maxint` does not invent a lower bound, and vice versa.

## CLI

```sh
clafersg --backend z3 --file model.cfr --json -n 5
clafersg --backend z3 --file model.cfr --all --savedir solutions --dot -n 5
clafersg --backend z3 --file model.cfr --repl --diff
clafersg --backend z3 --file model.cfr -v
```

The shared Java frontend reads rich and explicit `.cfr` models, including imports
and their access restrictions. `--explicit` or the model's `//# OPTIONS --explicit`
directive selects the existing explicit parser. JavaScript input, Choco escapes,
`--haskell-frontend`, and Choco's `--search` strategies are not Z3 inputs.
`--json` implies UID names and retains the existing JSON schema. `--dot`,
`--useuids`, `--addtypes`, `--output`, `--noprint`, `--time` and `--dataFile` work in
batch mode. As in the existing CLI, `--json` takes precedence over `--noprint`.

Scopes start from frontend inference (1 for explicit declarations without a scope
file). A global `--scope`, the scope file's `defaultScope`, or `--all`'s global
scope when there is no scope file replaces these defaults. Explicit `lpqName`
entries in the scope file then override the global scope; exact UIDs take
precedence over qualified or suffix names. `--scope-file` selects a file;
otherwise `model.cfr-scope` beside `model.cfr` is used. `--decimal-digits` overrides
the file's `decimalDigits`, then the model's inferred scale. Excess precision in
a decimal literal is an error, not a rounding operation.

Only declaration scopes, integer endpoints and decimal precision are imported
from scope files. Choco-specific `mul`, `decimal`, `chars` and `stringLength`
ranges do not bound Z3 arithmetic or strings. Integer endpoints retain the
existing CLI's signed 32-bit argument syntax; the Java API accepts arbitrary
`BigInteger` bounds and unbounded references can exceed 32 bits in either API.

In the REPL, `next`, `check`, `scope [UID N]`, `r`/`reload` and `unsatCore` use the
Z3 backend, alongside the shared JSON, graph, diff and save views. A scope change
or reload restarts optimization and enumeration. Reload rereads model imports
and scope files; explicit REPL scope overrides remain in force. `fork`, `config`
and temporal solving require phase 4.

## Pareto optimization

Integer, decimal and real objectives are evaluated in source order, preserving
each minimize/maximize direction. All objectives must be defined. These domain
conditions constrain optimization only: `check` and `-v` still inspect the entire
admissible model, including nonoptimal instances and instances with undefined
objectives. Unsat cores likewise refer to the base model.

For linear integer/real arithmetic, `ParetoSearch` uses Z3 `Optimize` with
`priority=pareto`. Nonlinear arithmetic and mixed string/FP theories use an
incremental `Solver` search. A native optimization `UNKNOWN` or error also switches
to that search. Each candidate is improved under exact no-worse bounds until a
separate query proves that no feasible solution improves at least one objective
without worsening another. Only that query's UNSAT result certifies optimality.
Comparisons retain exact integer, scaled-decimal, rational and algebraic values;
there is no floating-point epsilon approximation.

The next search excludes the certified vector and everything it dominates.
A separate solver enumerates observable assignments tied at that vector. These
constraints never affect dominance proofs, assertion checks, or the base model.
`nextInstance()` streams all ties before advancing to the next vector; the CLI's
normal and `--all` modes use this interface. Objectives activate optimization
without needing `--moo`; the existing `--moo` flag is accepted.

To skip ties, or to work with one vector at a time, use the batch API:

```java
try (var backend = new Z3Backend(ToIr.toIr(source))) {
    Z3Backend.ParetoBatch batch;
    while ((batch = backend.nextParetoBatch()) != null) {
        System.out.println(batch.values()); // immutable, exact objective values
        var instance = batch.nextInstance();
        // Continue batch.nextInstance() for ties, or advance to the next batch.
    }
}
```

Advancing invalidates the previous batch iterator. Values and decoded instances
remain usable after reload or close. `objectiveValues()` gives the latest vector
when using `nextInstance()` directly. A model without objectives uses ordinary
enumeration and cannot provide Pareto batches.

Real optima need not be attained, and a front or a set of ties can be infinite.
Native bounds alone are insufficient to certify an optimum: see Z3's
[arithmetic optimization](https://microsoft.github.io/z3guide/docs/optimization/arithmeticaloptimization/)
and [Pareto priority](https://microsoft.github.io/z3guide/docs/optimization/combiningobjectives/).
Optimization checks default to a 10-second timeout each, with at most 256 guided
improvements per vector. Use `--timeout` and `--z3-improvement-limit`, or
`Z3Options`, to adjust those limits. A zero timeout uses this optimization default
and leaves ordinary feasibility checks without a timeout. Exhausting either limit
raises `Inconclusive`; it does not claim infeasibility, optimality, or completion.
An open or unbounded objective may therefore report inconclusive rather than a
separate proof of nonattainment. The CLI exits unsuccessfully and keeps any
already emitted certified solutions. `-n` limits emitted instances, not proofs;
use the batch API to advance past an infinite set of ties.
Guided search over dense real values can also exhaust its improvement budget
when an optimum exists: reaching the budget proves nothing about attainability.

## Encoding and supported static fragment

`SlotAllocator` gives each concrete candidate identity a fixed parent. Every
parent partition has enough candidates to use the declaration's scope, with a
separate global bound across partitions. Presence implies parent presence;
lexicographic constraints reduce sibling-slot symmetries, including renamed object references. Slots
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
completions. Enumeration also removes isomorphic instances; see the distinct-instance contract below.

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

Unsupported constructs raise `UnsupportedModel` with a source span. Double,
string and object objectives and temporal models are explicitly rejected.
`fork` and `config` report their
temporal milestone requirement; reload, scopes, assertions, next and unsat cores
are available.

Slot allocation can grow as the product of ancestor scopes. `maxSlots` rejects
excessive allocations rather than silently shrinking a domain. Exhaustive enumeration of
unbounded primitive assignments may never finish; the CLI applies the output safeguard described below. Nonlinear integer arithmetic
and mixed theories may be inconclusive: Z3 `UNKNOWN`, including timeouts and
resource exhaustion, raises `Z3Backend.Inconclusive` with the solver's reason.
It never means UNSAT, exhausted enumeration, or an assertion holding.
This includes satisfiable combinations of nonlinear real constraints and binary64
references; a separate check of each theory can succeed while their combination
remains inconclusive.

Run the Maven reactor tests with the sibling Clafer checkout available. The
focused tests cover arithmetic, strict domains, initializer guards, inheritance,
refinement, bags, relational operations, closure, enumeration and shared output.
`Z3StaticConformanceTest` lives in the solver's tests; the Z3 module has no Choco
dependency. It discovers the positive corpus,
compares feasibility on the shared static fragment with matching integer/scoping
bounds, and asks Choco to validate each decoded Z3 witness up to atom renaming.
Synthetic reference selectors pin the entire tree, values and aliases without
expanding a Cartesian product of existential binders. Temporal models and
Choco-unsupported primitive types are classified separately. Objectives are
removed only for this feasibility check (including `decimals.cfr`); no optimality
claim is made. Dedicated Z3 regressions also exercise `reals.cfr` and strings.
Timeouts and solver errors fail the comparison instead of counting as agreement.
Optimization tests separately check complete finite Pareto fronts, mixed
directions, ties, exact decimal/rational/algebraic optima, fallback search,
strict objective domains, assertion isolation and inconclusive termination.
CLI subprocess tests cover the selector, default routing, model loading, output,
optimization, validation, saving and the REPL.

## Distinct instances and CLI limits

Enumeration and Pareto ties return one representative of each typed containment/reference
graph up to instance renaming. Primitive values, containment, inheritance declaration
UIDs and reference edges remain observable. Search constraints compare assignments with
sibling-subtree permutations, remapping incoming references as well. An exact graph
isomorphism check removes residual duplicates; matching degree/color summaries alone
is insufficient. Explicit object constant tables pin slot identities, so their identities
are retained. Assertions and unsat cores use the original feasible domain.

The CLI automatically selects Z3 for static real/double models that Choco cannot encode.
Explicit Choco selection still reports the capability error. Z3 integer, real, decimal
and string semantics do not acquire implicit finite bounds. Potentially very large or
infinite primitive enumeration defaults to 100 outputs unless `-n N` or
`--z3-enumerate-all` is supplied. The check is conservative: constraints can make such a
model finite. A finite real interval still has infinitely many values. The same output
limit applies to Pareto ties and `--all`; validation and interactive requests are exempt.

Allocation errors identify the declaration, a lower bound on the required number of
slots, and the configured limit. Use `--z3-max-slots N` (default 10000), or reduce scopes.
Increasing the limit permits allocation; it does not guarantee a fast solve.

## Optional attributes and strict definedness

An ordinary implication or conditional requires its operands to be defined. Therefore
`[ some A => A.d > 0.5e0 ]` fails when optional `A` is absent: scalar double extraction
needs exactly one distinct value. String extraction has the same requirement. Integer
extraction instead sums distinct values and gives zero for an empty collection. This is
the deliberate strict-definedness contract described above, including the cited Lean
semantics; it is not short-circuit evaluation.

Attach a conditional feature's constraint inside that feature:

```clafer
A ?
  d -> double
  [ d > 0.5e0 ]
[ no A ]
```

This is satisfiable because constraints attached to absent instances are inactive.
When a definedness obligation belongs to an unsat core, CLI diagnostics identify the
constraint and scalar-extraction locations and explain this workaround.
