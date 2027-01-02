# Java & JavaScript API Guide

The full Javadoc for `org.clafer` is published at
[gsdlab.github.io/clafer-java](https://gsdlab.github.io/clafer-java/).

The CLI classes are good end-to-end references for using the API:

* [Main.java](../solver/src/main/java/org/clafer/cli/Main.java) — entry point of `clafersg.jar`.
* [Validate.java](../solver/src/main/java/org/clafer/cli/Validate.java) — assertion validation (`-v`).
* [REPL.java](../solver/src/main/java/org/clafer/cli/REPL.java) — interactive REPL (`--repl`).
* [Normal.java](../solver/src/main/java/org/clafer/cli/Normal.java) — batch instance generation and multi-objective optimization.
* [Utils.java](../solver/src/main/java/org/clafer/cli/Utils.java) — shared formatting and helper utilities.

## Building a Model

Consider this Clafer model:

```clafer
Installation
    xor Status
        Ok
        Bad
    Time -> integer
        [this > 2]
```

[AstModel](https://gsdlab.github.io/clafer-java/org/clafer/ast/AstModel.html)
represents the implicit root under which all clafers are nested, and
[Asts](https://gsdlab.github.io/clafer-java/org/clafer/ast/Asts.html) provides
builders for expressions and constraints:

```java
import org.clafer.ast.*;
import static org.clafer.ast.Asts.*;

public static void main(String[] args) {
    AstModel model = newModel();

    AstConcreteClafer installation = model.addChild("Installation").withCard(Mandatory);
        // withCard(Mandatory) is equivalent to withCard(1, 1).
        AstConcreteClafer status = installation.addChild("Status").withCard(1, 1).withGroupCard(1, 1);
            AstConcreteClafer ok = status.addChild("Ok").withCard(Optional);
            // withCard(Optional) is equivalent to withCard(0, 1).
            AstConcreteClafer bad = status.addChild("Bad").withCard(0, 1);
            // Optional cardinalities are explicit in the API even when implicit in Clafer.
        AstConcreteClafer time = installation.addChild("Time").withCard(1, 1).refTo(IntType);
            time.addConstraint(greaterThan(joinRef($this()), constant(2)));
            // joinRef is explicit in the API.
}
```

More API examples live in the test suite:
[structure](../solver/src/test/java/org/clafer/SimpleStructureTest.java),
[expressions](../solver/src/test/java/org/clafer/SimpleConstraintTest.java),
[quantifiers](../solver/src/test/java/org/clafer/QuantifierTest.java), and
[attributed feature models](../solver/src/test/java/org/clafer/FeatureModelTest.java#L229).

## Finding Instances

```java
import org.clafer.compiler.*;
import org.clafer.scope.*;

public static void main(String[] args) {
    ...
    ClaferSolver solver = ClaferCompiler.compile(model,
        Scope.setScope(installation, 1).setScope(status, 1).setScope(ok, 1).setScope(bad, 1).setScope(time, 1)
        // Equivalent shorthand: Scope.defaultScope(1)
        .intLow(-16).intHigh(16));
        // intLow / intHigh set the suggested integer range for solving.
    while (solver.find()) {
        System.out.println(solver.instance());
    }
}
```

With full symmetry breaking (the default), Choco-solver returns one representative of
each complete typed containment/reference graph when static reference ordering
cannot eliminate every target-ID isomorphism, including cyclic references and
multi-source references targeting interchangeable objects. This also applies to
equivalent optimal instances. Exact graph comparison preserves concrete
declarations, primitive values, and incoming references. If any explicit
object-ID constant occurs in constraints or objectives, comparison
conservatively preserves all allocated object identities; uniqueness then uses
that fixed-identity interpretation. It stores representative graphs during
enumeration; memory grows with the number of distinct instances, and the
underlying solver still searches its original assignments. Basic symmetry
breaking retains raw enumeration, and `Random` retains sampling with
replacement. Assertion checking continues to report witnesses for newly failed
assertions.

## Finding Optimal Instances

Single-objective optimization:

```java
import org.clafer.objective.*;
...
ClaferOptimizer solver = ClaferCompiler.compile(model,
    Scope.defaultScope(1).intLow(-16).intHigh(16),
    Objective.maximize(sum(global(time))));
while (solver.find()) {
    // Instances where time is maximal.
    System.out.println(solver.instance());
}

solver = ClaferCompiler.compile(model,
    Scope.defaultScope(1).intLow(-16).intHigh(16),
    Objective.minimize(sum(global(time))));
while (solver.find()) {
    // Instances where time is minimal.
    System.out.println(solver.instance());
}
```

Pass multiple `Objective` arguments to compute all Pareto-optimal solutions.

## Finding Min-Unsat and Unsat-Core

Consider this overconstrained model with no solutions:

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
```

### Min-Unsat (minimal fix + near-miss example)

```java
System.out.println(unsat.minUnsat());
```

Prints a minimal set of constraints whose removal makes the model satisfiable
(here `#(Witch) >= 1`), along with a near-miss instance (`Mob#0`). Min-unsat
sets are not necessarily unique, though the returned set is guaranteed to have
minimum size.

### Unsat-Core (mutually contradicting constraints)

```java
System.out.println(unsat.unsatCore());
```

Prints the mutually unsatisfiable subset of constraints (here the last 4
constraints) explaining *why* the model cannot be satisfied. The core is not
guaranteed to be minimal, but is typically small.

## JavaScript API

Models can also be loaded via the JavaScript API:

```java
import org.clafer.javascript.Javascript;

public static void main(String[] args) {
    Javascript.readModel(
        "scope({Installation:1, Status:1, Ok:1, Bad:1, Time:1});" +
        "intRange(-16, 16);" +
        "Installation = Clafer('Installation').withCard(1, 1);" +
        ...
    );
}
```

`filteredSum(local, domain, filter, body)` and `filteredProduct(local, domain, filter, body)`
construct integer folds over distinct domain instances. Create a fresh `local("x")` for
each aggregate, pass it as the first argument, and use that same object in that aggregate's
filter and body. Do not reuse a local object across aggregates or quantifier bindings,
even if its printed name is unchanged: type analysis stores one type per local object,
so rebinding it over a different type can produce incorrect results or a compilation crash.
For example, two aggregates may each call `local("x")`, but must keep the resulting objects separate.
Each selected instance contributes
once, even when several instances have the same body value. An empty selection yields zero
for a sum and one for a product. These are AST constructors: callers generating models must
also encode any language-level definedness conditions, such as nonzero evaluated divisors.

For programmatic access to the Z3 backend (`Z3Backend` / `Z3Options`), see the
[Z3 backend guide](z3.md).
