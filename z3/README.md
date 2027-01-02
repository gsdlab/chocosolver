# clafer-z3: encoding and developer notes

<a id="clafer-z3"></a>

For backend selection, model semantics, CLI/API usage, proof outcomes, timeouts,
and exit codes, read the [Z3 Backend User Guide](../docs/z3.md). That guide ships
in the binary distribution. These implementation and conformance notes stay in
the source repository.

The cited formal contracts justify the stated assumptions; they are not a Lean
proof of this Java compiler.

## Module dependencies

The static, bounded temporal, and unbounded verification Z3 backend. It depends on `clafer-frontend`
and `tools.aqua:z3-turnkey`, with no dependency on Choco-solver or the Alloy solver.
TurnKey supplies the native libraries; no system Z3 installation is required.

## Candidate allocation

Static allocation uses inherited global scopes and the target scope of injective
object references to avoid candidates that cannot be alive. A reference to an
empty target allocates no candidates, including for bag references. Bag references
to nonempty targets retain their multiplicity domain. These reductions do not
lower the requested global scopes. Explicit object-table positions retain their
original allocation layout, including in temporal models.

Temporal allocation caps a `final` child's candidates at its upper multiplicity
when its parent has static presence. It also reserves identities for other
initially live parents: with at least `M` such parents and at least `l` children
per parent at time zero, a child scope `S >= M*l` permits at most
`S - (M-1)*l` identities under any one parent. Mandatory multiplicities and
generated `initial` constraints supply these lower bounds; disjoint direct
subtypes contribute to abstract parent counts. A bounded iteration propagates
the counts through nesting without assuming cyclic obligations are live.
Parents may disappear or appear later, but T1 fixes each identity's parent and
the global trace-wide scope remains enforced. Optional children outside a static
final chain and without an initial-presence obligation retain their full temporal
capacity.

These reductions follow the static-final and pigeonhole capacity theorems and
pool-restriction results in
[clafer-semantics](https://github.com/gsdlab/clafer-semantics/tree/4ea46577405174d39d3f20e39b4500c78484cd2c/Clafer/Behavioral)
and the initial-population analysis in
[clafer-compiler-lean](https://github.com/gsdlab/clafer-compiler-lean/blob/d014885624f894a665d799970e7e0d6d5a229550/ClaferCompiler/Backend/Alloy/Behavioral/Full/StaticFinality.lean).
They apply to bounded traces and k-induction; they do not identify distinct
optional leaf identities or infer additional static declarations.

## Certified Pareto search

For linear integer/real arithmetic and pure bitvector models, `ParetoSearch` uses Z3 `Optimize` with
`priority=pareto`. Nonlinear arithmetic and mixed string/FP theories use an
incremental `Solver` search. A native optimization `UNKNOWN` or error also switches
to that search. Each candidate is improved under exact no-worse bounds until a
separate query proves that no feasible solution improves at least one objective
without worsening another. Only that query's UNSAT result certifies optimality.
Comparisons retain exact integer, scaled-decimal, rational and algebraic values;
there is no floating-point epsilon approximation.

The next search excludes the certified vector and everything it dominates.
The feasible model used to certify a vector is returned as its first tied instance.
The feasible-search solver enumerates the remaining observable assignments in a
pushed scope, with that first assignment already blocked. This retains learned
search state. Advancing or skipping a batch pops its objective equalities and
instance blockers before adding the cut that excludes that vector. Dominance
proofs still use a separate solver over the original feasible domain. Instance
order can change; skipping a batch discards its unused witness.
These constraints never affect dominance proofs, assertion checks, or the base model.
See the [first-witness comparison](../solver/src/test/benchmark/backends/certified-witnesses.md)
for the earlier AADL and optimization measurements, and the
[default-timeout follow-up](../solver/src/test/benchmark/backends/reference-set-equality.md)
for the subsequent reference encoding and solver reuse.

## Past-time history expansion

Past truth can change on successive visits to the same physical state. For each
loop choice, the encoder adds virtual visits through the maximum past nesting
depth `D`, including the previous-state test in `initially`. With period `L = T-k`,
there are `T + D*L` evaluation positions; only the final stable period loops.
Past evaluation follows the actual prefix history, never a predecessor invented
at time zero. Future evaluation traverses the finite reachable orbit.

The bound uses the PLTL stabilization result in
[Biere et al., Proposition 5.2 and Section 5.1](https://lmcs.episciences.org/2236).
Its application assumes the chosen physical lasso and a fixed captured
valuation: static observations are periodic immediately, each enclosing past
operator needs at most one additional loop traversal, and future/Boolean
operators preserve the established period. Lifetime guards are periodic state
predicates; domain demands obey the same history bound. Finite quantification
combines these valuations without changing the bound. This argument and the
independent recurrence tests are not a Lean proof of this Java compiler.

## Temporal verification algorithms

The verifier follows the soundness contract formalized in
[`clafer-semantics`](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-k-induction.md):

- **T1 trace-wide scopes:** non-primitive declaration scopes are tracked across
  unbounded time with a monotone `everAlive` history latch; primitive domains
  are not finitely scoped by identity bounds.
- **Compositional temporal testers:** model constraints compile into 1-step
  Pnueli–Zaks temporal testers. Dropping Büchi fairness while keeping all 1-step
  tester equations is sound for safety proofs (including under `not`, `no`,
  `one`, and `lone`) and exact without fairness on the `IsPositiveSafety`
  fragment. Finite object captures cross arbitrary temporal operators;
  frame-dependent primitive/set captures (such as
  `let old = x.dref in X (x = old + 1)`) are supported at 1-step depth, while
  general unbounded freeze-LTL reports `INCONCLUSIVE`.
- **Deterministic safety monitors & split checks:** past-only and safety future
  assertions (`G`, `!F`, `X`, `W`, `!U`, `finally`, guarded implications,
  conjunctions, Boolean combinations of `X`-headed formulas such as
  `X p => X q` or `X p || X q`, and 1-step relational `let`/`all` + `X`) dualize
  deterministically to past invariants preserving T2 parent-lifetime
  cancellation. Strict `Defined` is checked separately before signed `Truth`.
- **Invariant strengthening & CHC/IC3 escalation:**
  - *Simultaneous k-induction:* all checked assertions in a model are solved
    together using Houdini subset shrinking, so mutually inductive assertions
    strengthen one another while false assertions are cleanly peeled off and
    reported individually.
  - *Lightweight candidate invariant synthesis:* when plain `k = 1` does not
    immediately close, a 1-inductive template Houdini pass synthesizes sound
    state-local bounds, pairwise numeric relations, and mode-presence invariants
    (e.g., discovering `x >= 0` to prove `y >= 0` under `y' = y + x`).
  - *Z3 Spacer CHC (IC3/PDR) fallback:* pre-Spacer safety `Step(k)` unrolling is
    capped (`k <= 4`) to avoid quadratic `SimplePath` growth at large `MAX_K`,
    while bounded `Base` checks still certify counterexamples up to `MAX_K`.
    Assertions over `Bool`/`Int`/`Decimal`/`Real`/`BitVec` that pass `Base` without a
    k-inductive proof escalate to Z3's built-in `Fixedpoint` (`engine=spacer`,
    `spacer.global=true`) over the same 1-step temporal-tester transition system,
    synthesizing linear invariants (such as `y >= 2 * x` across mode switches);
    only Spacer-ineligible constructs (such as `double`/`string` or nonlinear
    theories) and assertions with multi-step dead-end lookahead fall back to
    deeper `Step(k)`.
- **Full LTL & liveness-to-safety (`l2s`):**
  - Every future fixpoint temporal tester (`G`, `W`, `F`, `U`, plus strict
    `Defined` latches) emits its T2 parent-lifetime Büchi fairness signal.
  - For liveness assertions (`F`, `U`, `G F`, `F G`, `-->>`, arbitrary PLTL
    combinations) and fairness-dependent safety assertions on models with
    dropped fairness, `L2SChecker` applies Biere's liveness-to-safety
    transformation (`saved` loop snapshot + generalized Büchi `seenFair` +
    `seenViol`), strengthens both `cur` and `saved` snapshots with
    observable-state-invariant (`FairObsCongruence`-preserving) 1-inductive
    slot bounds, Houdini `LemmaTemplate`s (synthesized lazily for pure-liveness
    models too), and already-proved state-local safety assertions, runs bounded
    `Base(0..MAX_K)` fair-lasso search ahead of capped `l2s` `Step(1..2)` and
    Z3 Spacer CHC (falling back to deeper `Step(k)` only when Spacer reports an
    unsupported theory), and deduplicates always-violated initial assertions
    (such as `assert [ 1 = 0 ]`) against cached model emptiness.
  - **Feasibility-first ordering & finite-state proof boundary (`finite_buchi_l2s_sound`):**
    bounded `NoInitPath` and lasso `Base` feasibility run upfront so satisfiable
    models cache `HAS_RUN` cheaply and `NoInitPath` models short-circuit
    immediately; when bounded search finds no fair lasso on a provably
    finite-state model, model emptiness is proved once via `l2s` Spacer before
    per-assertion `l2s` escalation. `l2s` proofs (`PROVED` and `NO_RUN`) are
    gated to provably finite-state models (pure object/boolean models,
    fixed-width `bv<N>` models, explicitly `--minint`/`--maxint`-bounded integers, or discrete
    `integer`/`decimal` slots proved bounded by 1-induction from model
    declarations and constraints alone, independent of assertions; dense `real`,
    `double`, `string`, and unbounded integers are not treated as finite). On
    infinite-state models, `l2s` is used only to find and certify fair lasso
    counterexamples and otherwise reports `INCONCLUSIVE`.

## Structural encoding

`SlotAllocator` gives each concrete candidate identity a fixed parent. Every
parent partition has enough candidates to use the declaration's scope, with a
separate global bound across partitions. Presence implies parent presence;
lexicographic constraints reduce sibling-slot symmetries, including renamed object references. Slots
retain reference-head identity, including repeated bag targets. Abstract extents
are unions of concrete subtype extents. Multiplicity, nested abstract bounds,
effective groups and inherited constraints are encoded over these extents.

`StructuralEncoder` tracks source constraints, scope/cardinality/group bounds,
reference obligations and structural clauses for unsat-core reporting.
Object-reference uniqueness uses one `Distinct` expression per sibling group:
active references contain positive target IDs, and each inactive reference gets
its own negative padding value. This is equivalent to pairwise uniqueness over
live siblings; arbitrary values in absent references remain unobservable.

For static leaf reference heads with no incoming references or subtypes,
search orders the live targets directly. Existing prefix presence plus strict
adjacent ordering enforces set uniqueness; bag targets use non-strict ordering.
These restrictions choose representatives under renaming and retain every
isomorphism class. References with children or observable identities, temporal
pools, and explicit object tables retain the general search encoding. Assertions
and source-mapped cores always keep the unordered uniqueness domain.

When a complete group of these interchangeable set-reference heads is compared
with known object identities, search compares each ordered head with the
corresponding present target. Optional targets are ordered by identity and
duplicates are combined as set elements. If the equality is required whenever a
head is present and the target guards depend only on presence, search can also
define the reference directly, choosing a single arbitrary value for an absent
head. This allows Z3 to eliminate determined reference variables. Conditional
and negated equalities do not supply those definitions. The original equality
and strict definedness remain in the assertion/core domain. Filtered or mixed
sibling groups, bags, temporal frames, and observable head identities keep their
general encoding.

For other static groups of set references to objects, search fixes absent heads to distinct
negative internal values and applies `Distinct` to the reference variables
directly. This avoids conditional arguments without changing observable values
or ordering live targets. Assertions and cores keep absent values unconstrained;
temporal frames keep the guarded encoding because references can be shared
across frames. See the [scopes enumeration comparison](../solver/src/test/benchmark/backends/scopes-stability.md).

## Enumeration and assertion isolation

`SolverSession` separates enumeration from the unchanged model used for assertions
and unsat cores. Blocking clauses include presence and only live reference values.
They distinguish observable slot assignments, not arbitrary absent-reference
completions. Enumeration also removes isomorphic instances; see the [distinct-instance contract](../docs/z3.md#distinct-instances-and-cli-limits).

## Initializer lowering

`GuardedLowering` carries initializer identity through `ToCore` using a fresh
transparent wrapper around each RHS. Lowering can still inspect its temporal
operators, preserve their original attachment, and transport parent navigation.
Only implications introduced outside those wrappers are declaration guards;
source implications inside the RHS remain strict. This supports nonliteral
initializers without interpreting provenance comments as semantics. Inherited obligations remain attached to their original declaration.
See the formalization's
[initializer contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-initializers.md).

## Conformance and regression tests

Run the Maven reactor tests against the [bundled frozen reference](../reference/README.md),
following the [build instructions](../README.md#development--ci). The
focused tests cover arithmetic, strict domains, initializer guards, inheritance,
refinement, bags, relational operations, closure, enumeration and shared output.
`Z3StaticConformanceTest` lives in the solver's tests; the Z3 module has no Choco-solver
dependency. It discovers the positive corpus,
compares feasibility on the shared static fragment with matching integer/scoping
bounds, and asks Choco-solver to validate each decoded Z3 witness up to atom renaming.
Synthetic reference selectors pin the entire tree, values and aliases without
expanding a Cartesian product of existential binders. Temporal models and
Choco-solver-unsupported primitive types are classified separately. Objectives are
removed only for this feasibility check (including `decimals.cfr`); no optimality
claim is made. Dedicated Z3 regressions also exercise `reals.cfr` and strings.
Timeouts and solver errors fail the comparison instead of counting as agreement.
Optimization tests separately check complete finite Pareto fronts, mixed
directions, ties, exact decimal/rational/algebraic optima, fallback search,
strict objective domains, assertion isolation and inconclusive termination.
CLI subprocess tests cover the selector, default routing, model loading, output,
optimization, validation, saving and the REPL.

`Z3TemporalConformanceTest` discovers the temporal positive corpus and compares
feasibility and assertion results with Alloy at matching scopes and trace bounds.
Integer reference ranges match the bitwidth selected to include model literals;
agreement remains qualified by the no-overflow condition described in the [user guide](../docs/z3.md#comparison-with-alloy). For every Z3 trace and counterexample, a separate
Alloy solve pins its observable relations under a consistent atom renaming,
then pins their period forever from the loop entry. This validates the infinite
word, not only its finite prefix. Mutation tests reject wrong values and loop
edges. The routine corpus bound is 3; `z3.temporal.length` selects larger bounds
and `z3.temporal.filter` selects filenames. Inconclusive results fail comparisons.
`TemporalHistoryTest` separately compares nested future/past evaluation with
Boolean recurrences over short words, all loop entries and lifetime gaps. Focused
tests cover native numeric/string traces, strict domains, initializer attachment,
finality, replacement, assertion isolation, exploration, and resource exhaustion.

## String enumeration

String coordinates use integer ranks for literals appearing in the model. This avoids
factorial enumeration of literal-valued sibling permutations without adding general
string lexicographic comparisons, which can slow mixed string/reference models.
Strings outside the literal list remain allowed and share a fallback rank; exact graph
comparison still handles remaining duplicates. This is a search optimization, not a
finite string domain or a guarantee of efficient enumeration for every string model.

## Graph isomorphism

Search constraints compare assignments with sibling-subtree permutations, remapping incoming references as well. An exact graph
isomorphism check removes residual duplicates; matching degree/color summaries alone
is insufficient.

## User guide section links

Older links to this README can use the corresponding section below to reach the
user guide. Released website manuals continue to use their pinned source revision;
when adding the next release, select `docs/z3.md` for the website's `z3` manual.

### CLI

See [CLI](../docs/z3.md#cli) in the user guide.

### Pareto optimization

See [Pareto optimization](../docs/z3.md#pareto-optimization) in the user guide.

### Temporal traces

See [Temporal traces](../docs/z3.md#temporal-traces) in the user guide.

### Unbounded safety verification (k-induction)

See [Unbounded safety verification (k-induction)](../docs/z3.md#unbounded-safety-verification-k-induction) in the user guide.

### Encoding and supported static fragment

See [Encoding and supported static fragment](../docs/z3.md#supported-static-fragment) in the user guide.

### Arithmetic and definedness

See [Arithmetic and definedness](../docs/z3.md#arithmetic-and-definedness) in the user guide.

### Comparison with Alloy

See [Comparison with Alloy](../docs/z3.md#comparison-with-alloy) in the user guide.

### Lowering and limits

See [Lowering and limits](../docs/z3.md#lowering-and-limits) in the user guide.

### Distinct instances and CLI limits

See [Distinct instances and CLI limits](../docs/z3.md#distinct-instances-and-cli-limits) in the user guide.

### Optional attributes and strict definedness

See [Optional attributes and strict definedness](../docs/z3.md#optional-attributes-and-strict-definedness) in the user guide.

### Distinct temporal behaviors

See [Distinct temporal behaviors](../docs/z3.md#distinct-temporal-behaviors) in the user guide.
