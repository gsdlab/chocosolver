# clafer-z3

The static and bounded temporal Z3 backend. It depends on `clafer-frontend`
and `tools.aqua:z3-turnkey`, with no dependency on Choco-solver or the Alloy solver.
TurnKey supplies the native libraries; no system Z3 installation is required.

Select it with `clafersg --backend z3 --file model.cfr`. Static instances, temporal
traces, Pareto optimization, `--all`, `--repl`, and assertion validation
(`-v`) use Z3. The default, `--backend auto`, selects Z3 for static models with `real`
or `double`, for static or temporal models with fixed-width bitvectors (`bv<N>`),
Choco-solver for other static models and Alloy for other temporal models. Temporal objectives require an explicit policy:
`--z3-temporal-objectives initial` or `--z3-temporal-objectives worst`.
Existing calls without a policy continue rejecting temporal objectives.

Equality-guarded integer quantifiers such as
`all v : integer | x = v => X (x = v + 1)` capture the value at the binding
state. Z3 accepts one integer variable, equality in either direction, and
additional conjunction guards, provided the capture, guard and body use operations
whose definedness it can establish: integer literals and references, navigation,
integer addition/subtraction/multiplication, comparisons, set operations,
cardinality, Boolean connectives, conditionals and temporal formulas.
Division, casts, aggregates and nested bindings in the guard/body currently need
an explicit model rewrite; unsupported primitive quantifiers report a source
position and `let` guidance.

The automatic rewrite is `let v = e in (one v => body(v))`, retaining any
additional guard inside the implication. Here `e` is the resolved integer
expression: `x = v` captures the set `x.dref`, while `(x + 0) = v` captures its
arithmetic value (zero for an empty integer set). The singleton guard preserves
vacuity for empty and multi-valued set equality. A manual bare `let` rewrite is
equivalent only for a defined singleton and a guard/body defined for **every**
integer, including values that fail the equality guard. Implication does not
suppress undefined operands. These conditions follow the equality modes and
strict D3 results in
[clafer-semantics' LetCapture](https://github.com/gsdlab/clafer-semantics/blob/817ffe9/Clafer/Behavioral/LetCapture.lean)
and the captured-collection/definedness contract in
[clafer-compiler-lean](https://github.com/gsdlab/clafer-compiler-lean/blob/b15dfa007e6a0387e9fad136c1060f8cfbd5500d/ClaferCompiler/SemanticsBridge/Behavioral/Formula.lean).

```java
try (var backend = new Z3Backend(ToIr.toIr("x -> real\n[ x * x = 2 ]\n", ToIr.LetMode.CAPTURE))) {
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

Use the same explicit lower and upper integer bounds when comparing Choco-solver and
Z3 results, including Pareto fronts. A value outside Choco-solver's default range can
be feasible with Z3's unbounded defaults; that difference alone does not indicate
a missing solution. See the [integer-bound comparison](../docs/language-and-backends.md#integer-bounds-and-overflow) in
the language and backend semantics guide.

Automatic retry after a Choco-solver addition-range error deliberately preserves the
integer reference domain of the original Choco-solver request. In that case, both
endpoints are carried over, including Choco-solver's inferred lower endpoint for
`--maxint`. Reloading an interactive model rereads its companion scope file.
Explicit `--backend z3` retains the endpoint policy above.

## CLI

Temporal optimization uses the same certified Pareto search as static models.
`initial` evaluates every objective at time zero. `worst` minimizes the largest
value of a minimization objective, or maximizes the smallest value of a
maximization objective, across the entire infinite trace, including its prefix.
The finite reduction includes all virtual visits needed for past-time formulas
to stabilize. Every selected evaluation must be defined; objective domains do
not restrict independent assertion checks. Integer, decimal and real objectives
retain exact comparison and decoding.

The API policy is `Z3Options.TemporalObjectivePolicy.INITIAL` or `WORST`;
older constructors retain `REJECT`. Temporal Pareto batches expose `nextTrace()`
and `nextSolution()`, and block the entire trace and loop choice when enumerating
ties. With objectives, `fork` and `config` start a new Pareto search under the
requested restriction and previously emitted trace exclusions, invalidating old
batch iterators. These restrictions persist for subsequent exploration; reload
restores the original domain. This policy is an extension agreed for this backend,
not a claim that Alloy defines temporal objectives or that Lean proves this
optimizer implementation.

```sh
clafersg --backend z3 --file model.cfr --json -n 5
clafersg --backend z3 --file model.cfr --all --savedir solutions --dot -n 5
clafersg --backend z3 --file model.cfr --repl --diff
clafersg --backend z3 --file model.cfr -v
```

The shared Java frontend reads rich and explicit `.cfr` models, including imports
and their access restrictions. `--explicit` or the model's `//# OPTIONS --explicit`
directive selects the existing explicit parser. JavaScript input, Choco-solver escapes,
`--haskell-frontend`, and Choco-solver's `--search` strategies are not Z3 inputs.
`--json` implies UID names and retains the existing JSON schema. `--dot`,
`--useuids`, `--addtypes`, `--output`, `--noprint`, `--time` and `--dataFile` work in
batch mode. As in the existing CLI, `--json` takes precedence over `--noprint`.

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

When acyclic containment exceeds `--z3-max-slots`, the error reports the exact
candidate total and its largest declaration contributors before allocating native
variables. Recursive containment retains an incremental lower-bound diagnostic.
The limit counts candidate identities, which can exceed the global population
scope because candidates have fixed parents.

Scopes start from frontend inference. A global `--scope`, the scope file's
`defaultScope`, or `--all`'s global scope when there is no scope file supplies
bounds only for declarations without their own scope (for example, declarations
in an explicit model without a companion scope file). It does not replace
compiler-inferred bounds: `A 3` remains satisfiable with `--scope 2`, and `A 2..3`
can still have three instances. Without inference or a supplied default, the
default is 1. Explicit `lpqName` entries in the scope file override inferred and
default bounds, including deliberately smaller bounds; exact UIDs take
precedence over qualified or suffix names. `--scope-file` selects a file;
otherwise `model.cfr-scope` beside `model.cfr` is used. `--decimal-digits` overrides
the file's `decimalDigits`, then the model's inferred scale. Excess precision in
a decimal literal is an error, not a rounding operation.

Only declaration scopes, integer endpoints and decimal precision are imported
from scope files. Choco-solver-specific `mul`, `decimal`, `chars` and `stringLength`
ranges do not bound Z3 arithmetic or strings. Integer endpoints retain the
existing CLI's signed 32-bit argument syntax; the Java API accepts arbitrary
`BigInteger` bounds and unbounded references can exceed 32 bits in either API.

In the REPL, `next`, `check`, `ki [MAX_K]`, `feasible [MAX_K]`, `scope [UID N]`, `r`/`reload` and `unsatCore` use the
Z3 backend, alongside the shared JSON, graph, diff and save views. A scope change
or reload restarts optimization and enumeration. Reload rereads model imports
and scope files; explicit REPL scope overrides remain in force. `fork` and `config`
work on temporal models. `tl N` changes their maximum trace length.

## Pareto optimization

Integer, decimal, real and fixed-width bitvector (`bv<N>`, compared unsigned) objectives are evaluated in source order, preserving
each minimize/maximize direction. All objectives must be defined. These domain
conditions constrain optimization only: `check` and `-v` still inspect the entire
admissible model, including nonoptimal instances and instances with undefined
objectives. Unsat cores likewise refer to the base model.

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
`nextInstance()` streams all ties before advancing to the next vector; the CLI's
normal and `--all` modes use this interface. Objectives activate optimization
without needing `--moo`. With `--moo`, and without `--useuids`, `--addtypes` or
`--json`, the CLI prints typed text with local labels, for example:

```
aBike : Bike
  Frame : Feature
    cost -> real = 250.0
    weight -> real = 9.8
  total -> real = 282.5
  weight -> real = 9.8
```

All views use the [shared instance naming contract](../docs/cli.md#instance-names-and-json-compatibility).
Repeated siblings are numbered from `$1` under each parent; references use the
same qualified IDs as JSON, with primitive types `int`, `decimal`, `real`,
`double`, `string`, `bv<N>` or the UID of the referenced clafer. Numbers are
never in scientific notation, and decimals have at least one fractional digit.
A real with a finite decimal expansion prints as
that decimal; any other real stays exact, as a fraction `n/d` (e.g. `1/3`) or an
SMT-LIB `(root-obj ...)`. JSON keeps every real exact (`"exact":"49/5"`).
Use `--moo --json` for ClaferMooVisualizer and new variant uploads: format 2
separates instance IDs from `declarationUid`, which consumers use for objectives.
Legacy text uploads remain supported by the updated web tools.
The REPL's last messages are the Alloy REPL's: `No more instances found. Try
increasing the scopes ...` and `No more traces found. ...`.

To skip ties, or to work with one vector at a time, use the batch API:

```java
try (var backend = new Z3Backend(ToIr.toIr(source, ToIr.LetMode.CAPTURE))) {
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
Optimization, k-induction, and unbounded feasibility (`--z3-check-feasibility`)
solver checks default to a 10-second timeout each (Spacer CHC defaults to 5
seconds), and optimization allows at most 256 guided
improvements per vector. Use `--timeout` (milliseconds per solver check) and `--z3-improvement-limit`, or
`Z3Options`, to adjust those limits. A zero timeout uses these defaults
and leaves ordinary bounded solving checks without a timeout. On the CLI, Z3
optimization announces the active per-check timeout on startup (including a
`--timeout <ms>` hint when the 10-second default is active), and timeout
cancellations (`UNKNOWN: timeout` or `UNKNOWN: canceled`) report the active
per-check limit and how to raise it via `--timeout`. Exhausting either limit
raises `Inconclusive`; it does not claim infeasibility, optimality, or completion.
An open or unbounded objective may therefore report inconclusive rather than a
separate proof of nonattainment. The CLI exits unsuccessfully and keeps any
already emitted certified solutions. `-n` limits emitted instances, not proofs;
use the batch API to advance past an infinite set of ties.
Guided search over dense real values can also exhaust its improvement budget
when an optimum exists: reaching the budget proves nothing about attainability.

## Temporal traces

```sh
clafersg --backend z3 --file temporal.cfr --tl 10 --json -n 1
clafersg --backend z3 --file temporal.cfr --tl 10 -v
clafersg --backend z3 --file temporal.cfr --repl --diff
```

The source trace bound defaults to 10. `--tl N` overrides it for Z3, including
for an otherwise static model interpreted as a temporal one. The Java API takes
`Z3Options.traceLength` (0 means source/default), `nextTrace()` or `nextSolution()`.
A trace contains `T` physical states and a loop index `k`: its last successor is
state `k`. Shorter lassos can be represented by extending their prefix along the
same infinite word, so feasibility covers lassos with at most `T` states. This
is bounded model checking: UNSAT or an assertion holding applies only within
these identity and trace bounds, not to all infinite executions.

Candidate identities have fixed types and parents across the trace. Scope bounds
the union of identities that appear, while multiplicities bound each state's
population. A child can disappear, reappear, or be replaced by another identity;
there is no per-state prefix symmetry constraint on temporal pools. Globally
final declarations share presence and reference variables across frames. Other
finality constraints use the frontend lowering, including final references,
final target images, and resets at lifetime gaps. Enums and their literals remain
static. Decoding uses a shared identity census across all states.

The evaluator follows the [temporal errata](https://github.com/gsdlab/clafer/blob/master/doc/temporal-semantics-errata.md)
and the formalization's [formula contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-formulas.md)
and [past contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-past.md):

- Source negations are normalized before applying lifetime guards. Future
  obligations lapse at the first absence of the original attachment's fixed
  parent. Past operators stop at the parent's most recent absence. Quantifiers
  do not change that attachment. `one` and `lone` retain classical counting negation.
- Quantifiers capture identities or primitive values at binding time; navigation
  reads current relations. Standalone `this` is filtered by presence, whereas
  direct `this.parent` begins at the captured identity. Dereferencing an absent
  head gives an empty set: equality to a value fails, inequality can hold.
- Definedness is strict throughout each active temporal window, including times
  after an eventuality has already been witnessed. Inactive `initially`/`finally`
  anchors and declaration guards suppress their bodies' domains. Ordinary source
  implication and conditionals do not. Assertions test classical failure of the
  interpreted formula, separately from undefinedness.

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

`next` returns a different infinite behavior: equivalent lassos and renamed
instances of an earlier trace are skipped (see
[Distinct temporal behaviors](#distinct-temporal-behaviors)). `fork STATE` uses zero-based indices, fixes the preceding
states, and requires the chosen state to differ. `config` excludes the current
globally final assignment, including live final reference values. Without any
such declarations there is only one configuration. `tl N`, scope changes and
reload restart enumeration. These exploration restrictions never constrain
assertion checking or base-model unsat cores.

Construction expands each possible loop separately and caches expression results
by time, captured environment and polarity. Deep past nesting, large identity
pools, long traces and quantified formulas can be expensive. The implementation
rejects trace bounds above 1000 and history expansions above 10000 positions per
loop, in addition to `maxSlots`; it never silently reduces a requested bound.
Solver timeouts apply to checks, not Java encoding construction.

## Unbounded safety verification (k-induction)

```sh
clafersg --backend z3 --z3-k-induction 20 --file counter.cfr -v
clafersg --backend z3 --z3-check-feasibility 20 --file scenario.cfr --exit-code
clafersg --backend z3 --file counter.cfr --repl   # then type: ki 20  or  feasible 20
```

Bounded lasso checking (`--tl N`) proves assertions only up to trace length `N`
and misses diverging infinite-state traces (such as an unbounded counter
`x := 0`, `x' = x + 1`). `--z3-k-induction [MAX_K]` (default `MAX_K = 20`;
requires `--backend z3` and `-v`), `--z3-check-feasibility [MAX_K]` (default
`MAX_K = 20`; requires `--backend z3`), the REPL `ki [MAX_K]` and
`feasible [MAX_K]` commands, and the Java API methods
`Z3Backend.checkAssertionsByKInduction(...)`,
`Z3Backend.checkModelFeasibility(...)`, and
`Z3Backend.proveNoInfiniteTrace(maxDepth)` run SMV-style k-induction over all
infinite traces (`t : Nat`) within the non-primitive identity scopes while
keeping primitive domains (`integer`, `decimal`, `real`, `double`, `string`)
unbounded unless explicitly bounded.

`MAX_K` limits proof induction. Counterexample certification can search farther:
its default horizon is `max(10, MAX_K, --tl)` (with `--tl` omitted when unset),
for both safety lasso suffixes and fair `l2s` lassos. For example,
`--z3-k-induction 3 --tl 14` permits certification through depth 14 without
running induction steps beyond 3; finite-state `l2s` still tries Spacer at
`min(MAX_K, 6)`. The Java overload taking `(maxDepth, maxSuffixLength)` uses
the explicit suffix bound, with fair-lasso search through at least `maxDepth`.
Exhausting certification depth without a witness does not prove the assertion.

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
- **Outcomes (`Z3Backend.InductionStatus`):**
  - `PROVED`: holds for all infinite traces within the identity scopes (by
    observational-congruence simple-path k-induction at depth `k`, strengthened
    with simultaneous/Houdini lemmas, by Z3 Spacer CHC/IC3, or by finite-state
    `l2s` for full LTL/liveness). Whenever no assertion already established
    emptiness or a certified trace, k-induction checks whether the model itself
    admits an infinite trace (a certified lasso, or a certified fair lasso when
    the model has fairness constraints) or is empty (`VACUOUS`, applied
    uniformly to every non-certified assertion in the run, even when no
    assertion was proved). When neither a certified model trace nor emptiness
    can be established (for example, on an infinite-state model with no lasso,
    or when the check runs out of depth or time),
    `InductionResult.traceEstablished()` is `false` and the CLI/REPL appends
    `; it was not established that the model has an infinite trace.`
  - `VACUOUS`: holds vacuously because the model has no infinite trace
    (`NoInitPath`) or no fair infinite trace (proved by finite-state `l2s`).
  - `COUNTEREXAMPLE` / `UNDEFINED`: certified infinite-trace `Solution.Trace`
    witness backed either by an `IsPositiveSafety` lasso suffix or a fair `l2s`
    Büchi lasso satisfying every model fairness constraint.
  - `UNCONFIRMED_COUNTEREXAMPLE` / `UNCONFIRMED_UNDEFINED`: finite BMC prefix
    violating the property when no infinite lasso suffix could be certified
    (e.g., diverging non-lasso infinite-state counter); kept distinct from
    certified traces.
  - `INCONCLUSIVE`: depth budget reached, Z3 `UNKNOWN`/timeout, infinite-state
    liveness assertion without a lasso counterexample, or construct outside the
    supported fragment. Earlier decided assertions are preserved when an
    encoding timeout occurs later in a multi-assertion run.
- **Streaming results:** the CLI and REPL print and flush each proved or certified
  assertion as it is decided, so later slow assertions do not hide earlier results.
  Result lines are printed in **decision order** (not source order). A quick
  bounded trace-existence probe (up to depth 4, `NoInitPath` and short lassos
  only) runs up front under a short time cap (at most 1,000 ms, and at most a
  quarter of any remaining `--z3-encoding-timeout` budget; skipped when that
  share is below 50 ms) so ordinary satisfiable models print each proof once
  without the trace-existence qualifier while leaving budget for assertion
  checking. The upfront probe counts toward `--z3-encoding-timeout`. When the
  upfront probe is inconclusive, early proofs carry the qualifier above, and
  later evidence of a trace or model emptiness produces an `Updated result:`
  diagnostic at the same source location (final feasibility resumes from the
  first unchecked depth rather than repeating completed probe steps).
  Unconfirmed failures and inconclusive outcomes are printed when checking
  finishes. The API overload `checkAssertionsByKInduction(maxDepth, maxSuffixLength, listener)`
  sends the same updates synchronously; the latest notification for an assertion
  is authoritative. Its returned list retains final results in source order,
  regardless of notification order. Validation exit codes use these final results.
- **Direct unbounded model feasibility (`--z3-check-feasibility [MAX_K]` / `feasible [MAX_K]` / `Z3Backend.checkModelFeasibility(...)`):**
  - Checks whether a temporal model admits any infinite trace (or fair infinite
    trace when the model contains liveness/fairness constraints) without
    compiling or checking any `assert` blocks in the model, and without
    building bounded `--tl` trace frames.
  - Unlike `--z3-k-induction`, direct feasibility does **not** run the short
    capped upfront probe (there are no assertions to reserve budget for, and
    every `HAS_RUN` witness is decoded): every solver query uses the full
    per-query `--timeout` (default 10,000 ms; Spacer CHC 5,000 ms) under the
    shared `--z3-encoding-timeout` budget.
  - Returns `Z3Backend.FeasibilityResult` with three-valued
    `Z3Backend.FeasibilityStatus`:
    - `HAS_RUN`: a certified infinite trace (lasso on pure-safety models, or
      fair Büchi lasso via `l2s` on fair models) was found, with its decoded
      `Solution.Trace` witness. Sound on both finite-state and infinite-state
      models (`l2sSystem_emptiness_certifies_hasFairRun`). The CLI prints a
      `HAS_RUN:` verdict and shows the witness trace unless `--noprint` is set
      (honoring `--json`, `--dot`, and `--output`).
    - `NO_RUN`: proved that no infinite trace satisfies the model, either via
      `NoInitPath(0..MAX_K)` (sound on arbitrary state spaces) or via
      finite-state `l2s` emptiness (strictly gated to provably finite-state
      models; `counter_l2s_emptiness_unsound_infinite`). The CLI prints a
      `NO_RUN:` verdict with the proof detail.
    - `UNKNOWN`: neither a certified infinite trace nor emptiness could be
      established within `MAX_K` and the active time/encoding budgets. The CLI
      prints an `UNKNOWN:` verdict with the reason.
  - `Z3Backend.proveNoInfiniteTrace(maxDepth)` remains available for bounded
    prefix-impossibility checking (`NoInitPath(0..maxDepth)`) alone without
    lasso certification or finite-state `l2s` emptiness.
  - `--z3-check-feasibility` cannot be combined with `-v`, `--all`, `--repl`,
    `--moo`, or `--z3-k-induction`.
- **Timeouts and CI exit codes:**
  - `--timeout MS` limits each Z3 solver query separately, not the whole run.
    K-induction and unbounded feasibility solver checks default to 10,000 ms per
    query (Spacer CHC to 5,000 ms).
  - `--z3-encoding-timeout MS` sets a cooperative Z3 encoding timeout normally,
    and under `--z3-k-induction` or `--z3-check-feasibility` acts as a
    cooperative total elapsed-time budget for the call — shared across the
    upfront feasibility probe, assertions, phases, and the final feasibility
    check under k-induction, or across `NoInitPath`, lasso search, and
    finite-state `l2s` emptiness under direct feasibility (default: unlimited).
    Elapsed solver time counts toward this budget, but expiration is checked
    between queries and during encoding: it does not interrupt an active Z3
    query. Pair it with `--timeout` to bound query overruns. Completed results
    are preserved; unfinished assertions become `INCONCLUSIVE` unless model
    emptiness was proved. For example:
    `clafersg --backend z3 --file model.cfr -v --z3-k-induction 20 --timeout 5000 --z3-encoding-timeout 60000`.
    An external process kill cannot produce those remaining diagnostics, although
    already-flushed results remain available.
  - By default, `clafersg -v` and `clafersg --z3-check-feasibility` exit with
    `0` regardless of the verification verdict (and `1` on CLI, compilation, or
    solver errors). Pass `--exit-code` for script/CI status codes:
    - With `-v` (supported on Choco-solver, Alloy, and Z3): `0` when all assertions
      hold or are proved (including `VACUOUS` proofs and `PROVED` assertions
      where model trace existence was not established, or when no assertions
      exist), `2` when any assertion fails or is undefined (including
      unconfirmed failure prefixes), `3` when no assertion failed but at least
      one is inconclusive, and `1` for errors.
    - With `--z3-check-feasibility` (Z3): `0` for `HAS_RUN` (certified infinite
      trace found), `2` for `NO_RUN` (proved no infinite trace), `3` for
      `UNKNOWN` (inconclusive), and `1` for errors.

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
[strict partial domain](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-structure.md)
and [finite integer-set conversion](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-structure.md#integer-set-conversion).
The latter extends the historical
[singleton extraction contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/integer-extraction.md)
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
  requires a singleton. Explicit `sum` and `product` collect referenced or
  primitive set values, preserving distinct head occurrences and repeated union operands,
  sort them in ascending numeric order, then fold from +0 or +1 with binary64
  rounding at every step. Negative zero precedes positive zero; the canonical
  NaN sorts after all numbers. Inactive heads contribute nothing. Empty folds
  return +0 and +1. The frontend preserves the whole union for these folds;
  splitting it into separately rounded subfolds would change the result.
  A name bound by `let` is captured with the occurrences of its values, so its
  aggregate is that of the bound expression, sorted and rounded as a whole.
- Fixed-width bitvectors (`bv<N>` for `1 <= N <= 65536`, e.g. `bv8`, `bv16`, `bv32`,
  `bv64`, `bv65`, `bv128`) lower directly to Z3's native `BitVecSort(N)` (`QF_BV`).
  Hex (`0x...`) and binary (`0b...`) integer literals with optional `_` digit separators
  are supported and contextually coerced to the expected `bv<N>` width when in
  `[-2^(N-1), 2^N - 1]`. Closed constant integer expressions using `+`, `-`, `*`, `/`,
  `%`, and unary `-` are folded with exact integer arithmetic before range-checking (so
  `255 + 1` is rejected for `bv8`), whereas expressions containing bitvector or
  conditional subexpressions (such as `(255 ^ 0) + 1` or
  `(if f then 255 else 255) + 1`) wrap modulo $2^N$. Widths never coerce implicitly and cannot mix with symbolic
  `integer` without explicit `bv<N>(expr)`, `toUInt(x)`, `toSInt(x)`, `zext(x, W)`,
  `sext(x, W)`, `extract(x, hi, lo)`, or `bvconcat(a, b, ...)`.
  The indices of `extract` and target widths of `zext`/`sext` accept constant integer
  expressions using `+`, `-`, `*`, `/`, `%`, and unary `-`, including expanded loop
  variables (e.g. `extract(w, i * 8 + 7, i * 8)`). These arguments are evaluated
  with exact integer arithmetic before bounds checking; division truncates toward
  zero, and zero divisors and symbolic arguments are rejected.
  `+`, `-`, `*`, and unary `-` wrap modulo $2^N$; `/`, `%`, `<`, `<=`, `>`, and `>=` are
  unsigned (`udiv`, `urem`, `ult`, `ule`, `ugt`, `uge`), while `sdiv`, `srem`, `slt`,
  `sle`, `sgt`, and `sge` provide signed two's-complement semantics. Bitwise `~`, `&`,
  `|`, `^`, shifts `<<`, `>>` (arithmetic), `>>>` (logical), and rotations `rotl`/`rotr`
  (static or symbolic unsigned `bv<N>` amounts, with negative literal shift/rotate counts
  rejected at compile time) lower directly to Z3 bitvector operations. Built-in calls
  require an immediately adjacent `(` (`extract(x, 7, 0)`) so whitespace-separated
  constraints such as `[ extract (a = b) ]` remain unambiguous. `&` has bitwise precedence
  (below `+`, `-`, shifts, `.`, and `++`) while retaining deprecated set intersection on
  non-bitvectors outside a bitvector context (including `some A & B`); inside an expected
  `bv<N>` context or `bv<N>(...)` call, `&` is always bitwise `bvand` (so `bv8(6 & 3)` is
  `0x02`, and `bv8(n & 5)` with an `integer` `n` is rejected rather than interpreted as
  set intersection). Use `**` when mixing set intersection with `#`, `++`, or `.`.
  Division and remainder by zero are strictly undefined,
  as is scalar extraction of an empty or multi-valued bitvector collection. `sum` and
  `product` fold modulo $2^N$ with identities `0` and `1`; `min`, `max`, and Pareto
  objectives compare unsigned. Bitvector values print in zero-padded hex (`0x...`) and
  serialize in JSON as `{"type":"bv","width":N,"hex":"0x...","unsigned":"..."}`.
  Models with `bv<N>` where `N > 8` default to the 100-instance batch enumeration limit
  unless `-n` or `--z3-enumerate-all` is given.
- Conversion from double to real is defined only for finite values. This is an
  explicit qualification of the existing frontend's `double`-below-`real`
  hierarchy. Z3's otherwise unspecified conversion of NaN/infinity is never
  accepted as a real value. The implementation follows the
  [SMT-LIB binary floating-point theory](https://smt-lib.org/theories-FloatingPoint.shtml),
  which abstracts NaN payloads and does not model signaling NaNs or exception flags.

JSON retains existing values unchanged. Big integers and decimals are JSON
numbers, so consumers must use arbitrary-precision parsing to retain them.
Reals use `{"type":"real","exact":"..."}`. Fixed-width bitvectors use
`{"type":"bv","width":N,"hex":"0x...","unsigned":"..."}` (with `unsigned` as a decimal
string so 64-bit and wider values retain full precision). Nonfinite doubles use
`{"type":"double","value":"NaN"}`, `"Infinity"` or `"-Infinity"`;
finite doubles are JSON numbers, including `-0.0`.

## Comparison with Alloy

The existing [Clafer Alloy translation](../frontend/src/main/java/org/clafer/alloy/AlloyInput.java)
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

The Z3 CLI retains source `let` bindings using Lean's
[evaluated-set capture contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-formulas.md#let-capture-and-substitution).
`let old = v.dref in X (old = 1)` captures the current target value before moving
to the next state. `let head = v in X (head.dref = 2)` instead captures the head
identities and reads their references at the later state. Bindings capture whole
sets, including empty sets, and remain defined only when the RHS is defined,
even if the body never uses it. The body retains the original attachment and
source sign.

All Java source paths now retain bindings by default, including the language
server, Choco-solver, Alloy, and automatic backend selection. Choco-solver evaluates static
bindings in their lexical environment. Alloy freezes values with finite tuples
of atom variables, with padding for empty sets; the encoding is regenerated when
solver scopes change. This implements the [capture decision](https://github.com/gsdlab/clafer/issues/132).
Capture tests compare static results across all three backends and temporal
results and witnesses between Z3 and Alloy.

`ToIr.LetMode.SUBSTITUTE` is an explicit legacy compatibility option, never a
backend default. Passing already substituted IR to `Z3Backend` retains that IR's
meaning. Explicit models print `let name = value in body`; the earlier
`let(name, value, body)` spelling is still accepted. Both use `Ir.Call`, with the
name bound only in the body, and retain capture through parsing and core lowering.
Scope hints expand bindings only in the same-state syntactic forms understood by
the scope analyzer; they do not evaluate temporal captures by substitution.

Existing primitive restrictions still apply: Alloy uses bounded integers and
literal string IDs; Choco-solver retains its scalar string operations and extraction
rules. Z3 distinguishes undefined assertions from false assertions, whereas
Choco-solver and Alloy report either as a failed assertion. The shared integer fragment
requires defined RHS values even for unused bindings and under Boolean operators.

The Lean behavioral qualification does not cover decimal, real, binary64 or
string computation. Those encodings have executable regression tests here;
this implementation makes no claim of a Lean proof for the Z3 compiler.

## Lowering and limits

`GuardedLowering` carries initializer identity through `ToCore` using a fresh
transparent wrapper around each RHS. Lowering can still inspect its temporal
operators, preserve their original attachment, and transport parent navigation.
Only implications introduced outside those wrappers are declaration guards;
source implications inside the RHS remain strict. This supports nonliteral
initializers without interpreting provenance comments as semantics. Inherited obligations remain attached to their original declaration.
See the formalization's
[initializer contract](https://github.com/gsdlab/clafer-semantics/blob/main/docs/behavioral-initializers.md).

Object constants in explicit tables use zero-based candidate indices within the
named type's pool; object identities survive casts. Numeric downcasts filter out
values outside the target domain, while widening double to real still demands a
finite value. Reflexive closure requires a finite object universe; an unbounded
primitive universe is explicitly rejected.

`connected` preserves the explicit Choco-solver IR contract: every selected node must
reach every selected node in the supplied relation. Directed mode requires
nonempty paths; undirected mode permits identity paths, and callers supply a
symmetric relation. Paths may use nodes outside the selected set.

Unsupported constructs raise `UnsupportedModel` with a source span. Double,
string and object objectives are explicitly rejected. Temporal objectives require
an explicit initial-state or worst-case policy.

Slot allocation can grow as the product of ancestor scopes. `maxSlots` rejects
excessive allocations rather than silently shrinking a domain. Exhaustive enumeration of
unbounded primitive assignments may never finish; the CLI applies the output safeguard described below. Nonlinear integer arithmetic
and mixed theories may be inconclusive: Z3 `UNKNOWN`, including timeouts and
resource exhaustion, raises `Z3Backend.Inconclusive` with the solver's reason.
It never means UNSAT, exhausted enumeration, or an assertion holding.
This includes satisfiable combinations of nonlinear real constraints and binary64
references; a separate check of each theory can succeed while their combination
remains inconclusive.

`--z3-encoding-timeout MS` (API `encodingTimeoutMillis`) adds a cooperative
deadline during construction, independently of the per-check search timeout.
Zero leaves construction unlimited. Checks cover allocation, expression
expansion, floating-point sorting, and tracked constraints. This is not a hard
process deadline: a frontend pass or individual native call can run until the
next checkpoint. The benchmark runner separately limits the whole JVM process.

Run the Maven reactor tests with the sibling Clafer checkout available. The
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
agreement remains qualified by the no-overflow condition described above. For every Z3 trace and counterexample, a separate
Alloy solve pins its observable relations under a consistent atom renaming,
then pins their period forever from the loop entry. This validates the infinite
word, not only its finite prefix. Mutation tests reject wrong values and loop
edges. The routine corpus bound is 3; `z3.temporal.length` selects larger bounds
and `z3.temporal.filter` selects filenames. Inconclusive results fail comparisons.
`TemporalHistoryTest` separately compares nested future/past evaluation with
Boolean recurrences over short words, all loop entries and lifetime gaps. Focused
tests cover native numeric/string traces, strict domains, initializer attachment,
finality, replacement, assertion isolation, exploration, and resource exhaustion.

## Distinct instances and CLI limits

Enumeration and Pareto ties return one representative of each typed containment/reference
graph up to instance renaming. Primitive values, containment, inheritance declaration
UIDs and reference edges remain observable. Search constraints compare assignments with
sibling-subtree permutations, remapping incoming references as well. An exact graph
isomorphism check removes residual duplicates; matching degree/color summaries alone
is insufficient. Explicit object constant tables pin slot identities, so their identities
are retained. Assertions and unsat cores use the original feasible domain.

String coordinates use integer ranks for literals appearing in the model. This avoids
factorial enumeration of literal-valued sibling permutations without adding general
string lexicographic comparisons, which can slow mixed string/reference models.
Strings outside the literal list remain allowed and share a fallback rank; exact graph
comparison still handles remaining duplicates. This is a search optimization, not a
finite string domain or a guarantee of efficient enumeration for every string model.


The CLI automatically selects Z3 for static real/double models and for static or
temporal bitvector (`bv<N>`) models that Choco-solver and Alloy cannot encode.
Explicit Choco-solver and Alloy selection still reports the capability error. Z3 integer, real, decimal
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

## Distinct temporal behaviors

Trace enumeration, Pareto ties, saved traces and REPL exploration return one
representative of each infinite behavior. Equivalent lasso loop choices are blocked
together. A shortest prefix and primitive cycle identify the represented word;
repeated states with different futures remain distinct. The printed trace retains
the requested frame bound, so REPL state indexes keep their meaning.

Identity renaming uses one bijection across the complete trace, preserving births,
disappearances, reappearances, primitive values and reference edges. Independently
renaming each state would lose observable identity changes. Assertions still check
the original feasible domain. Forks stay anchored to the last emitted trace even
when duplicate candidates are skipped.
