package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.ClaferModel.BigIntValue;
import org.junit.Test;
import static org.junit.Assert.*;

public class QuantifierPruningTest {

    private Z3Backend backend(String source) throws Exception {
        ToIr.Result input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input);
    }

    private void sat(String source) throws Exception {
        try (var b = backend(source)) { assertNotNull(b.nextInstance()); }
    }

    private void unsat(String source) throws Exception {
        try (var b = backend(source)) { assertNull(b.nextInstance()); }
    }

    private int countInstances(String source, int limit) throws Exception {
        int count = 0;
        try (var b = backend(source)) {
            while (count < limit && b.nextInstance() != null) count++;
        }
        return count;
    }

    /** Counts top-level conjuncts produced when encoding the final top-level constraint. */
    private int countQuantifiedConjuncts(String source) {
        ToIr.Result input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        var lowering = new GuardedLowering();
        var model = lowering.lower(input);
        Ir.Constraint lastConstraint = null;
        for (Ir.Element e : model.elements()) if (e instanceof Ir.Constraint c) lastConstraint = c;
        assertNotNull("expected a top-level constraint", lastConstraint);
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var slots = new SlotAllocator(session.context, model, input.scopes().orElseThrow(), Z3Options.DEFAULT);
            var expressions = new ExpressionEncoder(session.context, slots,
                    new NumericEncoding(session.context, input.scopes().orElseThrow().decimalDigits()), lowering);
            expressions.analyzeStaticConstants(model);
            expressions.beginConstraint(lastConstraint, slots.root);
            var value = expressions.evaluate(lastConstraint.exp(), new ExpressionEncoder.Environment(slots.root, Map.of()));
            return countAndLeaves(expressions.truth(value));
        }
    }

    private int countAndLeaves(BoolExpr expr) {
        if (expr.isTrue()) return 0;
        if (expr.isAnd()) {
            int total = 0;
            for (Expr<?> arg : expr.getArgs()) total += countAndLeaves((BoolExpr) arg);
            return total;
        }
        return 1;
    }

    @Test public void prunesDistinctFixedSingletonReferencesAndSymmetricPairs() throws Exception {
        // 100 ops across 10 machines (10 per machine): 9,900 ordered pairs reduce to 10 * C(10, 2) = 450.
        StringBuilder sb = new StringBuilder();
        sb.append("//# OPTIONS --minint=0 --maxint=200\n");
        sb.append("abstract Machine\n");
        for (int m = 0; m < 10; m++) sb.append("m").append(m).append(" : Machine\n");
        sb.append("abstract Op\n  machine -> Machine\n  start -> integer\n  duration -> integer\n");
        sb.append("  [ start >= 0 && start + duration <= 200 ]\n");
        for (int j = 0; j < 10; j++) {
            sb.append("Job").append(j).append("\n");
            for (int s = 0; s < 10; s++) {
                int machine = (j + s) % 10;
                sb.append("  s").append(s).append(" : Op\n");
                sb.append("    [ machine = m").append(machine).append(" && duration = 5");
                if (s > 0) sb.append(" && start >= s").append(s - 1).append(".start + s").append(s - 1).append(".duration");
                sb.append(" ]\n");
            }
        }
        sb.append("[ all disj a; b : Op | a.machine = b.machine => (a.start >= b.start + b.duration || b.start >= a.start + a.duration) ]\n");
        String source = sb.toString();

        assertEquals(450, countQuantifiedConjuncts(source));

        try (var b = backend(source)) {
            var sol = b.nextInstance();
            assertNotNull(sol);
            // Verify non-overlap on every machine in the decoded schedule.
            Map<String, List<int[]>> intervalsByMachine = new HashMap<>();
            for (var top : sol.model().topLevel()) {
                if (!top.uid().startsWith("Job")) continue;
                for (var op : top.children()) {
                    String m = null;
                    int start = -1, dur = -1;
                    for (var attr : op.children()) {
                        if (attr.uid().contains("machine")) m = attr.value().toString();
                        else if (attr.uid().contains("start")) start = ((BigIntValue) attr.value()).value().intValueExact();
                        else if (attr.uid().contains("duration")) dur = ((BigIntValue) attr.value()).value().intValueExact();
                    }
                    assertNotNull(m);
                    assertTrue(start >= 0 && start + dur <= 200);
                    intervalsByMachine.computeIfAbsent(m, k -> new ArrayList<>()).add(new int[] { start, start + dur });
                }
            }
            assertEquals(10, intervalsByMachine.size());
            for (var list : intervalsByMachine.values()) {
                assertEquals(10, list.size());
                list.sort(Comparator.comparingInt(a -> a[0]));
                for (int i = 1; i < list.size(); i++)
                    assertTrue("overlap detected", list.get(i)[0] >= list.get(i - 1)[1]);
            }
        }
    }

    @Test public void jobShop3x3OptimizationPreservesOptimalMakespan() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Machine
                m0 : Machine
                m1 : Machine
                m2 : Machine
                Schedule
                  makespan -> integer
                    [ this >= 1 && this <= 20 ]
                abstract Op
                  machine -> Machine
                  start -> integer
                  duration -> integer
                  [ start >= 0 && start + duration <= Schedule.makespan ]
                Job0
                  s0 : Op
                    [ machine = m0 && duration = 3 ]
                  s1 : Op
                    [ machine = m1 && duration = 2 && start >= s0.start + s0.duration ]
                  s2 : Op
                    [ machine = m2 && duration = 2 && start >= s1.start + s1.duration ]
                Job1
                  s0 : Op
                    [ machine = m0 && duration = 2 ]
                  s1 : Op
                    [ machine = m2 && duration = 1 && start >= s0.start + s0.duration ]
                  s2 : Op
                    [ machine = m1 && duration = 4 && start >= s1.start + s1.duration ]
                Job2
                  s0 : Op
                    [ machine = m1 && duration = 4 ]
                  s1 : Op
                    [ machine = m2 && duration = 3 && start >= s0.start + s0.duration ]
                [ all disj a; b : Op | a.machine = b.machine => (a.start >= b.start + b.duration || b.start >= a.start + a.duration) ]
                << minimize Schedule.makespan >>
                """;
        try (var b = backend(source)) {
            var batch = b.nextParetoBatch();
            assertNotNull(batch);
            assertEquals(List.of(new BigIntValue(java.math.BigInteger.valueOf(11))), batch.values());
            assertNotNull(batch.nextInstance());
        }
    }

    @Test public void prunesConjunctionDisjunctionStructuralAndPrimitiveFixedRefs() throws Exception {
        String base = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  code -> integer
                  x -> integer
                a : Op
                  [ machine = m0 && code = 1 && x = 5 ]
                b : Op
                  [ machine = m1 && code = 2 && x = 5 ]
                """;
        // Distinct machines: all 0 surviving clauses!
        assertEquals(0, countQuantifiedConjuncts(base + "[ all disj p; q : Op | p.machine = q.machine => p.x != q.x ]\n"));
        assertEquals(0, countQuantifiedConjuncts(base + "[ all disj p; q : Op | p.machine != q.machine || p.x != q.x ]\n"));
        assertEquals(0, countQuantifiedConjuncts(base + "[ all disj p; q : Op | !(p.machine = q.machine) || p.x != q.x ]\n"));
        assertEquals(0, countQuantifiedConjuncts(base + "[ all disj p; q : Op | (p.machine = q.machine && p.x = q.x) => p.x != q.x ]\n"));
        assertEquals(0, countQuantifiedConjuncts(base + "[ all disj p; q : Op | p.code = q.code => p.x != q.x ]\n"));
        assertEquals(0, countQuantifiedConjuncts(base + "[ no disj p; q : Op | p.machine = q.machine && p.x = q.x ]\n"));
        assertEquals(0, countQuantifiedConjuncts(base + "[ all p : Op | all q : Op | (p != q && p.machine = q.machine) => p.x != q.x ]\n"));

        sat(base + "[ all disj p; q : Op | p.machine = q.machine => p.x != q.x ]\n");
        sat(base + "[ no disj p; q : Op | p.machine = q.machine && p.x = q.x ]\n");
        sat(base + "[ lone disj p; q : Op | p.machine = q.machine && p.x = q.x ]\n");
        unsat(base + "[ some disj p; q : Op | p.machine = q.machine && p.x = q.x ]\n");
        unsat(base + "[ one disj p; q : Op | p.machine = q.machine && p.x = q.x ]\n");

        // Structural singleton reference refinement (no constraint fixing machine).
        String structural = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  x -> integer
                a : Op
                  m -> m0
                  [ machine = m && x = 5 ]
                b : Op
                  m -> m1
                  [ machine = m && x = 5 ]
                """;
        sat(structural + "[ all disj p; q : Op | p.machine = q.machine => p.x != q.x ]\n");

        // Direct structural singleton target on the reference itself.
        String directRefinement = """
                abstract M
                m0 : M
                m1 : M
                abstract Op -> M
                  x -> integer
                a : Op -> m0
                  [ x = 5 ]
                b : Op -> m1
                  [ x = 5 ]
                [ all disj p; q : Op | p.dref = q.dref => p.x != q.x ]
                """;
        assertEquals(0, countQuantifiedConjuncts(directRefinement));
        sat(directRefinement);

        // Lowered initializer `machine -> M = m0` on concrete clafers.
        String initialized = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  x -> integer
                a : Op
                  machine -> M = m0
                  [ x = 5 ]
                b : Op
                  machine -> M = m1
                  [ x = 5 ]
                [ all disj p; q : Op | p.machine = q.machine => p.x != q.x ]
                """;
        // `machine` is a separate clafer per subclass here, test shared inherited `machine` with initializer:
        String sharedInit = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  x -> integer
                a : Op
                  [ machine = m0 && x = 5 ]
                b : Op
                  [ machine = m0 && x = 5 ]
                c : Op
                  [ machine = m1 && x = 5 ]
                [ all disj p; q : Op | p.machine = q.machine => p.x != q.x ]
                """;
        assertEquals(1, countQuantifiedConjuncts(sharedInit));
        unsat(sharedInit);
        sat(initialized.replace("p.machine = q.machine => p.x != q.x", "p != q"));
    }

    @Test public void preservesStrictDefinednessOnDeadBranches() throws Exception {
        String base = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  x -> integer
                  optStr -> string ?
                  optDbl -> double ?
                a : Op
                  [ machine = m0 && x = 1 && no optStr && no optDbl ]
                b : Op
                  [ machine = m1 && x = 2 && no optStr && no optDbl ]
                """;
        // Division by zero inside dead implication/conjunction/disjunction must remain UNDEFINED/UNSAT.
        for (String formula : List.of(
                "all disj p; q : Op | p.machine = q.machine => (p.x / 0 = 1)",
                "all disj p; q : Op | p.machine != q.machine || (p.x / 0 = 1)",
                "all disj p; q : Op | p.machine = q.machine && (p.x / 0 = 1)",
                "some disj p; q : Op | p.machine = q.machine && (p.x / 0 = 1)",
                "no disj p; q : Op | p.machine = q.machine && (p.x / 0 = 1)",
                "all disj p; q : Op | p.machine = q.machine => (p.optStr + q.optStr = \"ab\")",
                "all disj p; q : Op | p.machine = q.machine => (p.optDbl < q.optDbl)")) {
            unsat(base + "[ " + formula + " ]\n");
            try (var b = backend(base + "assert [ " + formula + " ]\n")) {
                assertEquals(formula, Z3Backend.AssertionStatus.UNDEFINED,
                        b.checkAssertions().getFirst().status());
            }
        }
    }

    @Test public void bitVectorOperandsKeepDefinednessAndPruning() throws Exception {
        String base = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  x -> bv8
                a : Op
                  [ machine = m0 && x = 1 ]
                b : Op
                  [ machine = m1 && x = 0 ]
                """;
        // Bitvector operations may be undefined, so a dead branch containing them must not be skipped.
        for (String body : List.of("p.x / q.x = 1", "p.x % q.x = 1", "sdiv(p.x, q.x) = 1")) {
            String formula = "all disj p; q : Op | p.machine = q.machine => " + body;
            unsat(base + "[ " + formula + " ]\n");
            try (var b = backend(base + "assert [ " + formula + " ]\n")) {
                assertEquals(formula, Z3Backend.AssertionStatus.UNDEFINED,
                        b.checkAssertions().getFirst().status());
            }
        }
        // Equality of bitvector references and literals is total: the dead branches are pruned.
        String equal = base + "[ all disj p; q : Op | p.machine = q.machine => (p.x = q.x || p.x = 7) ]\n";
        assertEquals(0, countQuantifiedConjuncts(equal));
        sat(equal);
        unsat(base + "[ some disj p; q : Op | p.machine != q.machine && p.x = q.x ]\n");
    }

    @Test public void optionalTargetsAndOptionalReferencesAreNotUnsoundlyPruned() throws Exception {
        // When both targets m0, m1 and references machine are optional and absent,
        // a.machine = b.machine evaluates to (empty = empty) = true!
        String optionalTargets = """
                abstract M
                m0 : M ?
                m1 : M ?
                abstract Op
                  machine -> M ?
                  v -> integer
                a : Op
                  [ machine = m0 && v = 1 ]
                b : Op
                  [ machine = m1 && v = 1 ]
                [ all disj p; q : Op | p.machine = q.machine => p.v != q.v ]
                """;
        // Valid configurations of (m0, m1): (1,1), (1,0), (0,1); (0,0) is FORBIDDEN because empty = empty!
        assertEquals(3, countInstances(optionalTargets, 10));

        // Optional reference with guarded initializer: both absent => empty = empty => true!
        String optionalGuarded = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M ?
                  v -> integer
                a : Op
                  [ (some machine) => machine = m0 ]
                  [ v = 1 ]
                b : Op
                  [ (some machine) => machine = m1 ]
                  [ v = 1 ]
                [ all disj p; q : Op | p.machine = q.machine => p.v != q.v ]
                """;
        // (a.machine, b.machine) can be (present,present), (present,absent), (absent,present), NOT (absent,absent).
        assertEquals(3, countInstances(optionalGuarded, 10));

        // Optional enclosing container with mandatory m0, m1 inside it: pruning is sound and both absent/present work.
        String optionalContainer = """
                Config ?
                  abstract M
                  m0 : M
                  m1 : M
                  abstract Op
                    machine -> M
                    v -> integer
                  a : Op
                    [ machine = m0 && v = 1 ]
                  b : Op
                    [ machine = m1 && v = 1 ]
                  [ all disj p; q : Op | p.machine = q.machine => p.v != q.v ]
                """;
        assertEquals(2, countInstances(optionalContainer, 10));
    }

    @Test public void conflictingFixedReferencesRemainUnsatWithValidCore() throws Exception {
        String source = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  v -> integer
                a : Op
                  [ machine = m0 ]
                  [ machine = m1 ]
                b : Op
                  [ machine = m1 ]
                [ all disj p; q : Op | p.machine = q.machine => p.v != q.v ]
                """;
        try (var b = backend(source)) {
            assertNull(b.nextInstance());
            var coreLines = b.unsatCore().stream().map(c -> c.span().line()).toList();
            assertTrue("expected line 8 in unsat core: " + b.unsatCore(), coreLines.contains(8));
            assertTrue("expected line 9 in unsat core: " + b.unsatCore(), coreLines.contains(9));
        }
    }

    @Test public void unsatCoresPreserveDependenciesForWeakeningAndStrengtheningPruning() throws Exception {
        // 1. Weakening (all + =>): same-machine collision must still blame both machine assignments and the all-constraint.
        String sameMachineUnsat = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  v -> integer
                a : Op
                  [ machine = m0 ]
                  [ v = 1 ]
                b : Op
                  [ machine = m0 ]
                  [ v = 1 ]
                c : Op
                  [ machine = m1 ]
                  [ v = 1 ]
                [ all disj p; q : Op | p.machine = q.machine => p.v != q.v ]
                """;
        try (var b = backend(sameMachineUnsat)) {
            assertNull(b.nextInstance());
            var coreLines = b.unsatCore().stream().map(ci -> ci.span().line()).toList();
            assertTrue("core should include a.machine=m0 (line 8): " + b.unsatCore(), coreLines.contains(8));
            assertTrue("core should include b.machine=m0 (line 11): " + b.unsatCore(), coreLines.contains(11));
            assertTrue("core should include quantified constraint (line 16): " + b.unsatCore(), coreLines.contains(16));
        }

        // 2. Strengthening (some + &&): distinct machines must still blame both machine assignments in unsatCore().
        String someDistinctUnsat = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  v -> integer
                a : Op
                  [ machine = m0 ]
                b : Op
                  [ machine = m1 ]
                [ some disj p; q : Op | p.machine = q.machine && p.v = q.v ]
                """;
        try (var b = backend(someDistinctUnsat)) {
            assertNull(b.nextInstance());
            var coreLines = b.unsatCore().stream().map(ci -> ci.span().line()).toList();
            assertTrue("core should include a.machine=m0 (line 8): " + b.unsatCore(), coreLines.contains(8));
            assertTrue("core should include b.machine=m1 (line 10): " + b.unsatCore(), coreLines.contains(10));
            assertTrue("core should include some constraint (line 11): " + b.unsatCore(), coreLines.contains(11));
        }

        // 3. Strengthening via negated all: !(all disj | p.machine = q.machine => p.v = q.v) when all machines distinct.
        String negatedAllUnsat = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  v -> integer
                a : Op
                  [ machine = m0 ]
                b : Op
                  [ machine = m1 ]
                [ !(all disj p; q : Op | p.machine = q.machine => p.v = q.v) ]
                """;
        try (var b = backend(negatedAllUnsat)) {
            assertNull(b.nextInstance());
            var coreLines = b.unsatCore().stream().map(ci -> ci.span().line()).toList();
            assertTrue("core should include a.machine=m0 (line 8): " + b.unsatCore(), coreLines.contains(8));
            assertTrue("core should include b.machine=m1 (line 10): " + b.unsatCore(), coreLines.contains(10));
            assertTrue("core should include negated all constraint (line 11): " + b.unsatCore(), coreLines.contains(11));
        }

        // 4. Strengthening via structural singleton targets must still report live reference target clauses.
        String structuralSomeUnsat = """
                abstract M
                m0 : M
                m1 : M
                abstract Op -> M
                  v -> integer
                a : Op -> m0
                b : Op -> m1
                [ some disj p; q : Op | p.dref = q.dref && p.v = q.v ]
                """;
        try (var b = backend(structuralSomeUnsat)) {
            assertNull(b.nextInstance());
            var descriptions = b.unsatCore().stream().map(Z3Backend.CoreItem::description).toList();
            assertTrue("core should include live reference target: " + b.unsatCore(),
                    descriptions.contains("live reference target"));
            assertTrue("core should include constraint: " + b.unsatCore(),
                    descriptions.contains("constraint"));
        }
    }

    @Test public void symmetricDetectionRespectsCountingStringConcatAndAsymmetry() throws Exception {
        // Counting quantifiers `one` and `lone` count ordered pairs: 2 equal items yield 2 pairs (a,b) and (b,a).
        String twoEqual = """
                abstract T
                  x -> integer
                a : T
                  [ x = 1 ]
                b : T
                  [ x = 1 ]
                """;
        unsat(twoEqual + "[ one disj p; q : T | p.x = q.x ]\n");
        unsat(twoEqual + "[ lone disj p; q : T | p.x = q.x ]\n");
        sat(twoEqual + "[ some disj p; q : T | p.x = q.x ]\n");
        sat(twoEqual + "[ all disj p; q : T | p.x = q.x ]\n");

        // String `+` is concatenation (NOT commutative!).
        String stringConcat = """
                abstract T
                  s -> string
                a : T
                  [ s = "a" ]
                b : T
                  [ s = "b" ]
                [ all disj p; q : T | p.s + q.s = "ab" ]
                """;
        unsat(stringConcat);

        // Numeric `+` IS commutative: 3 symmetric variables yield 1 triple instead of 6.
        String numericSum = """
                abstract T
                  x -> integer
                a : T
                  [ x = 1 ]
                b : T
                  [ x = 2 ]
                c : T
                  [ x = 3 ]
                [ all disj p; q; r : T | (p.x + q.x) + r.x = 6 ]
                """;
        assertEquals(1, countQuantifiedConjuncts(numericSum));
        sat(numericSum);

        // Asymmetric inequality must NOT be deduplicated.
        unsat("abstract T\n  x -> integer\na : T\nb : T\n[ all disj p; q : T | p.x < q.x ]\n");

        // Symmetric converse comparison `p.x <= q.x || p.x >= q.x` IS symmetric (halved from 6 to 3 pairs on 3 items).
        String converse = """
                abstract T
                  x -> integer
                a : T
                  [ x = 1 ]
                b : T
                  [ x = 2 ]
                c : T
                  [ x = 3 ]
                [ all disj p; q : T | p.x <= q.x || p.x >= q.x ]
                """;
        assertEquals(3, countQuantifiedConjuncts(converse));
        sat(converse);

        // Later declaration (in explicit multi-decl IR) referencing only the first variable breaks symmetry.
        String asymmetricLaterDecl = """
                //# OPTIONS --explicit --core
                abstract 0..* P 0..* {
                  0..* child -> int 1..1 {}
                }
                0..* a : P 1..1 { [this.child.dref = 1] }
                0..* b : P 1..1 { [this.child.dref = 2] }
                [all disj p; q : P, c : p.child | c.dref = 1]
                """;
        var parsed = ExplicitParser.parse(asymmetricLaterDecl);
        assertEquals(List.of(), parsed.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("P", 2L, "a", 1L, "b", 1L, "child", 2L), -128, 127, 16, 0)),
                ModelFiles.of("", asymmetricLaterDecl), Names.None))) {
            assertNull(b.nextInstance());
        }
    }

    @Test public void temporalSymmetricQuantifierPreservesSemantics() throws Exception {
        String temporal = """
                //# OPTIONS --tl=2
                abstract T
                  x -> integer
                  [ x >= 0 && x <= 1 ]
                a : T
                b : T
                [ always (all disj p; q : T | p.x != q.x) ]
                assert [ always (a.x != b.x) ]
                """;
        try (var b = backend(temporal)) {
            assertNotNull(b.nextTrace());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
        }
    }

    @Test public void assertionsBenefitFromAndMatchModelFixedReferences() throws Exception {
        String source = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  x -> integer
                a : Op
                  [ machine = m0 && x = 1 ]
                b : Op
                  [ machine = m1 && x = 1 ]
                c : Op
                  [ machine = m0 && x = 2 ]
                assert [ all disj p; q : Op | p.machine = q.machine => p.x != q.x ]
                assert [ all disj p; q : Op | p.machine = q.machine => p.x = q.x ]
                assert [ some disj p; q : Op | p.machine = q.machine && p.x != q.x ]
                assert [ no disj p; q : Op | p.machine = q.machine && p.x = q.x ]
                """;
        try (var b = backend(source)) {
            var statuses = b.checkAssertions().stream().map(Z3Backend.AssertionResult::status).toList();
            assertEquals(List.of(
                    Z3Backend.AssertionStatus.HOLDS,
                    Z3Backend.AssertionStatus.COUNTEREXAMPLE,
                    Z3Backend.AssertionStatus.HOLDS,
                    Z3Backend.AssertionStatus.HOLDS), statuses);
        }
    }

    @Test public void prunedAndUnprunedEncodingsHaveIdenticalTruthAcrossAllAssignments() {
        String prefix = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                  v -> integer
                  [ v >= 0 && v <= 1 ]
                a : Op ?
                  [ machine = m0 ]
                b : Op ?
                  [ machine = m1 ]
                c : Op ?
                  [ machine = m0 ]
                d : Op ?
                """;
        List<String> formulas = List.of(
                "[ all disj p; q : Op | p.machine = q.machine => p.v != q.v ]",
                "[ all disj p; q : Op | p.machine != q.machine || p.v != q.v ]",
                "[ some disj p; q : Op | p.machine = q.machine && p.v != q.v ]",
                "[ no disj p; q : Op | p.machine = q.machine && p.v = q.v ]",
                "[ lone disj p; q : Op | p.machine = q.machine && p.v = q.v ]",
                "[ one disj p; q : Op | p.machine = q.machine && p.v = q.v ]",
                "[ all p : Op | all q : Op | (p != q && p.machine = q.machine) => p.v != q.v ]");
        for (String formula : formulas) {
            ToIr.Result baseInput = ToIr.toIr(prefix);
            ToIr.Result fullInput = ToIr.toIr(prefix + formula + "\n");
            assertEquals(List.of(), baseInput.messages());
            assertEquals(List.of(), fullInput.messages());
            var lowering = new GuardedLowering();
            var baseModel = lowering.lower(baseInput);
            var fullModel = lowering.lower(fullInput);
            Ir.Constraint target = null;
            for (Ir.Element e : fullModel.elements()) if (e instanceof Ir.Constraint c) target = c;
            assertNotNull(target);
            try (var session = new SolverSession(Z3Options.DEFAULT)) {
                var ctx = session.context;
                var slots = new SlotAllocator(ctx, baseModel, baseInput.scopes().orElseThrow(), Z3Options.DEFAULT);
                var expressions = new ExpressionEncoder(ctx, slots,
                        new NumericEncoding(ctx, baseInput.scopes().orElseThrow().decimalDigits()), lowering);
                // Encode only the base model (structural + Op machine constraints), NOT `target`.
                new StructuralEncoder(session, slots, expressions).encode(baseModel, null, null);
                expressions.beginConstraint(target, slots.root);
                BoolExpr pruned = expressions.truth(expressions.evaluate(target.exp(),
                        new ExpressionEncoder.Environment(slots.root, Map.of())));
                BoolExpr unpruned = expressions.truth(expressions.evaluateWithoutFixedRefPruning(target.exp(),
                        new ExpressionEncoder.Environment(slots.root, Map.of())));
                assertEquals(formula, Status.UNSATISFIABLE, session.base().check(ctx.mkXor(pruned, unpruned)));
            }
        }
    }

    @Test public void subtypeParentsPreserveEmptyDoubleScalarDefinedness() throws Exception {
        String source = """
                0..* P -> int 1..1 { abstract 0..* Base 0..* {} }
                0..* Q -> double 1..1 { 0..* x : Base 0..1 {} }
                0..* a -> int 1..1 { [this.dref = 1] }
                [no x]
                assert [(a.dref = 2) => ((Base.parent.dref) < 1)]
                """;
        assertExplicitUndefined(source, Map.of("P", 1L, "Q", 1L, "Base", 1L, "x", 1L, "a", 1L));
    }

    @Test public void subtypeParentsPreserveDoubleToRealDefinedness() throws Exception {
        String source = """
                0..* P -> decimal 1..1 {
                  [this.dref = 1.0]
                  abstract 0..* Base 0..* {}
                  0..* a : Base 1..1 {}
                }
                0..* Q -> double 1..1 { 0..* b : Base 0..1 {} }
                [no b]
                assert [all x : Base | ((x.parent.dref = 2.0) => (1 = 0))]
                """;
        assertExplicitUndefined(source, Map.of("P", 1L, "Q", 1L, "Base", 2L, "a", 1L, "b", 1L));
    }

    private void assertExplicitUndefined(String source, Map<String, Long> scopes) throws Exception {
        var parsed = ExplicitParser.parse(source);
        assertEquals(List.of(), parsed.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(scopes, -128, 127, 16, 1)),
                ModelFiles.of("", source), Names.None))) {
            assertNotNull("the model must have an admissible instance", b.nextInstance());
        }
        try (var b = new Z3Backend(new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(scopes, -128, 127, 16, 1)),
                ModelFiles.of("", source), Names.None))) {
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, b.checkAssertions().getFirst().status());
        }
    }

    @Test public void parentGuardUnionDrefDefinednessAndDecimalProductOrderAreSound() throws Exception {
        // 1. `(some child.parent) => (a = m0)` must NOT extract a fixed ref for `a` because
        // `a.alive()` does not imply `child.alive()` (when `child` is absent, `a` is unconstrained).
        String parentGuard = """
                abstract M
                m0 : M
                m1 : M
                abstract Op -> M
                a : Op
                  child ?
                b : Op
                  [ b = m1 ]
                [ (some child.parent) => (a = m0) ]
                [ no child ]
                """;
        sat(parentGuard + "[ some disj p; q : Op | p.dref = q.dref ]\n");
        try (var b = backend(parentGuard + "assert [ all disj p; q : Op | p.dref = q.dref => 1 = 0 ]\n")) {
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, b.checkAssertions().getFirst().status());
        }

        String parentJoinGuard = """
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                a : Op
                  child ?
                b : Op
                  [ machine = m1 ]
                [ (some child.parent.machine) => (a.machine = m0) ]
                [ no child ]
                [ some disj p; q : Op | p.machine = q.machine ]
                """;
        sat(parentJoinGuard);

        // 2. Dereferencing a local whose union type includes a `double` reference must NOT bypass
        // `buildRefRelation`'s NaN/Infinity definedness guard even when the active slot has a fixed decimal.
        String doubleUnion = """
                //# OPTIONS --explicit --core
                0..* a -> decimal 1..1 {}
                0..* c -> double 1..1 {}
                [a.dref = 1.0]
                assert [all x : (a ++ (c ** a)) | ((x.dref = 2.0) => (1 = 1))]
                """;
        var parsedDouble = ExplicitParser.parse(doubleUnion);
        assertEquals(List.of(), parsedDouble.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsedDouble.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("a", 1L, "c", 1L), -128, 127, 16, 1)),
                ModelFiles.of("", doubleUnion), Names.None))) {
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, b.checkAssertions().getFirst().status());
        }

        // 3. Fixed-point decimal multiplication rounds per step and is not associative;
        // `product ((p.dref ++ c.dref) ++ q.dref)` is NOT symmetric in (p, q):
        // ((0.3 * 0.3) * 10.0) = 0.1 * 10.0 = 1.0, whereas ((10.0 * 0.3) * 0.3) = 3.0 * 0.3 = 0.9.
        String decimalProduct = """
                //# OPTIONS --explicit --core
                abstract 0..* N -> decimal 0..* {}
                0..* a : N 1..1 { [this.dref = 0.3] }
                0..* b : N 1..1 { [this.dref = 10.0] }
                0..* c : N 1..1 { [this.dref = 0.3] }
                [all disj p; q : N | (((p != c) && (q != c)) => ((product ((p.dref ++ c.dref) ++ q.dref)) = 1.0))]
                """;
        var parsedProd = ExplicitParser.parse(decimalProduct);
        assertEquals(List.of(), parsedProd.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsedProd.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("N", 3L, "a", 1L, "b", 1L, "c", 1L), -128, 127, 16, 1)),
                ModelFiles.of("", decimalProduct), Names.None))) {
            assertNull(b.nextInstance());
        }
    }

    @Test public void letBoundUnionInDecimalProductIsNotReordered() throws Exception {
        // 1 decimal digit: round(round(0.4 * 0.6) * 0.7) = 0.1 for (a, b),
        // but round(round(0.7 * 0.6) * 0.4) = 0.2 != 0.1 for (b, a).
        String letProductValues = """
                //# OPTIONS --explicit --core
                abstract 0..* N -> decimal 0..* {}
                0..* a : N 1..1 { [this.dref = 0.4] }
                0..* b : N 1..1 { [this.dref = 0.7] }
                0..* c : N 1..1 { [this.dref = 0.6] }
                [all disj u; v : N | (((u != c) && (v != c)) => (let z = ((u.dref ++ c.dref) ++ v.dref) in ((product z) = 0.1)))]
                """;
        var parsed = ExplicitParser.parse(letProductValues);
        assertEquals(List.of(), parsed.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("N", 3L, "a", 1L, "b", 1L, "c", 1L), -128, 127, 16, 1)),
                ModelFiles.of("", letProductValues), Names.None))) {
            assertNull(b.nextInstance());
        }

        // Prefix + 2-way union inside product_values: round(round(0.3 * 0.3) * 10.0) = 1.0,
        // but round(round(0.3 * 10.0) * 0.3) = 0.9.
        String prefixedUnion = """
                //# OPTIONS --explicit --core
                abstract 0..* N -> decimal 0..* {}
                0..* a : N 1..1 { [this.dref = 0.3] }
                0..* b : N 1..1 { [this.dref = 10.0] }
                0..* c : N 1..1 { [this.dref = 0.3] }
                [all disj u; v : N | (((u != c) && (v != c)) => ((product (c.dref ++ (u.dref ++ v.dref))) = 1.0))]
                """;
        var parsedPrefixed = ExplicitParser.parse(prefixedUnion);
        assertEquals(List.of(), parsedPrefixed.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsedPrefixed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("N", 3L, "a", 1L, "b", 1L, "c", 1L), -128, 127, 16, 1)),
                ModelFiles.of("", prefixedUnion), Names.None))) {
            assertNull(b.nextInstance());
        }

        // Object union folded with decimal product promoted to real via a real peer:
        // ((0.3 * 0.3) * 1.0r) * 10.0 = 1.0, whereas ((10.0 * 0.3) * 1.0r) * 0.3 = 0.9.
        String decimalRealProduct = """
                //# OPTIONS --explicit --core
                abstract 0..* N -> decimal 0..* {}
                0..* a : N 1..1 { [this.dref = 0.3] }
                0..* b : N 1..1 { [this.dref = 10.0] }
                0..* c : N 1..1 { [this.dref = 0.3] }
                0..* r -> real 1..1 { [this.dref = 1.0] }
                [all disj u; v : N | (((u != c) && (v != c)) => ((product (((u ++ c) ++ r) ++ v).dref) = 1.0))]
                """;
        var parsedReal = ExplicitParser.parse(decimalRealProduct);
        assertEquals(List.of(), parsedReal.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsedReal.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("N", 3L, "a", 1L, "b", 1L, "c", 1L, "r", 1L), -128, 127, 16, 1)),
                ModelFiles.of("", decimalRealProduct), Names.None))) {
            assertNull(b.nextInstance());
        }
    }

    @Test public void mixedIntegerDecimalDoubleUnionAndIntersectionAreNotReassociated() throws Exception {
        // 2^53 + 1 = 9007199254740993 rounds to 2^53 = 9007199254740992 when combined with double first,
        // but converts to exact real when combined after decimal+double promotion.
        String mixedUnion = """
                abstract A
                  i -> integer
                a : A
                  [ i = 9007199254740993 ]
                b : A
                  [ i = 1 ]
                d -> double
                  [ d = 0.0e0 ]
                dec -> decimal
                  [ dec = 0.0 ]
                [ all disj u; v : A | 9007199254740992 in (((u.i ++ d) ++ dec) ++ v.i) ]
                """;
        unsat(mixedUnion);

        // Same non-associativity for intersection (**):
        // (a.i ** d) rounds 2^53+1 to 2^53 matching d, dec, and b.i (nonempty);
        // (b.i ** d) ** dec ** a.i compares exact real 2^53 with 2^53+1 (empty).
        String mixedInter = """
                abstract A
                  i -> integer
                a : A
                  [ i = 9007199254740993 ]
                b : A
                  [ i = 9007199254740992 ]
                d -> double
                  [ d = 9007199254740992.0e0 ]
                dec -> decimal
                  [ dec = 9007199254740992.0 ]
                [ all disj u; v : A | some (((u.i.dref ** d.dref) ** dec.dref) ** v.i.dref) ]
                """;
        unsat(mixedInter);
    }

    @Test public void unsatCoresRetainMultiplicitiesForMandatorySingletonSimplifications() throws Exception {
        // 1. Mandatory parent/child contradiction: must report lower bounds of `a` (line 1) and `b` (line 2) plus constraint (line 3).
        String parentChild = """
                a
                    b
                [ (a.b.parent != a) && (1 = 1) ]
                """;
        try (var b = backend(parentChild)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            var lines = core.stream().map(ci -> ci.span().line()).toList();
            assertTrue("core should include `a` lower bound (line 1): " + core, lines.contains(1));
            assertTrue("core should include `b` lower bound (line 2): " + core, lines.contains(2));
            assertTrue("core should include constraint (line 3): " + core, lines.contains(3));
        }

        // 2. Distinct mandatory singletons from ordinary Clafer source (via common abstract parent type)
        // and explicit IR: without lower bounds, absent m0 and m1 satisfy `empty = empty`.
        String distinctMandatorySource = """
                abstract M
                    child
                m0 : M
                m1 : M
                [ (m0.child.parent = m1.child.parent) && (1 = 1) ]
                """;
        try (var b = backend(distinctMandatorySource)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            var lines = core.stream().map(ci -> ci.span().line()).toList();
            assertTrue("core should include a multiplicity lower bound (line 2, 3, or 4): " + core,
                    lines.contains(2) || lines.contains(3) || lines.contains(4));
            assertTrue("core should include constraint (line 5): " + core, lines.contains(5));
        }

        String distinctMandatoryExplicit = """
                //# OPTIONS --explicit --core
                abstract 0..* M 0..* {}
                0..* m0 : M 1..1 {}
                0..* m1 : M 1..1 {}
                [(m0 = m1) && (1 = 1)]
                """;
        var parsedDistinct = ExplicitParser.parse(distinctMandatoryExplicit);
        assertEquals(List.of(), parsedDistinct.diagnostics());
        try (var b = new Z3Backend(new ToIr.Result(parsedDistinct.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("M", 2L, "m0", 1L, "m1", 1L), -128, 127, 16, 0)),
                ModelFiles.of("", distinctMandatoryExplicit), Names.None))) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            var descriptions = core.stream().map(Z3Backend.CoreItem::description).toList();
            assertTrue("core should include multiplicity lower bound: " + core,
                    descriptions.contains("multiplicity lower bound"));
            assertTrue("core should include constraint: " + core,
                    descriptions.contains("constraint"));
        }

        // 3. Quantified mandatory child contradiction: `x` is directly alive, `x.b` relies on `b`'s multiplicity lower bound.
        String quantifiedChild = """
                a
                    b
                [ all x : a | (x.b.parent != x) && (1 = 1) ]
                """;
        try (var b = backend(quantifiedChild)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            var lines = core.stream().map(ci -> ci.span().line()).toList();
            assertTrue("core should include `b` lower bound (line 2): " + core, lines.contains(2));
            assertTrue("core should include constraint (line 3): " + core, lines.contains(3));
        }
    }

    @Test public void nonUnaryLocalShadowingDoesNotFallThroughToDeclarations() {
        String prefix = """
                //# OPTIONS --explicit --core
                abstract 0..* M 0..* {}
                0..* m0 : M 1..1 {}
                0..* m1 : M 1..1 {}
                abstract 0..* Op 0..* {
                  0..* machine -> M 1..1 {}
                }
                0..* a : Op 1..1 { [this.machine.dref = m0] }
                0..* b : Op 1..1 { [this.machine.dref = m1] }
                0..* d -> int 1..1 {}
                """;
        Scopes scopes = new Scopes(Map.of("M", 2L, "m0", 1L, "m1", 1L, "Op", 2L, "machine", 2L, "a", 1L, "b", 1L, "d", 1L),
                -128, 127, 16, 0);

        // Arity-2 `let` local named `d` shadows clafer `d -> int`: dead branch `d.dref = 1` must throw UnsupportedModel.
        String letShadow = prefix
                + "[all disj p; q : Op | let d = (dref(d)) in (((p.machine.dref) = (q.machine.dref)) => ((d.dref) = 1))]\n";
        var parsedLet = ExplicitParser.parse(letShadow);
        assertEquals(List.of(), parsedLet.diagnostics());
        assertThrows(UnsupportedModel.class, () -> {
            try (var b = new Z3Backend(new ToIr.Result(parsedLet.model(), List.of(), List.of(),
                    Optional.of(scopes), ModelFiles.of("", letShadow), Names.None))) {
                b.nextInstance();
            }
        });

        // Arity-2 quantifier local named `d` shadows clafer `d -> int`: dead branch `d.dref = 1` must throw UnsupportedModel.
        String quantShadow = prefix
                + "[all disj p; q : Op | all d : (dref(d)) | (((p.machine.dref) = (q.machine.dref)) => ((d.dref) = 1))]\n";
        var parsedQuant = ExplicitParser.parse(quantShadow);
        assertEquals(List.of(), parsedQuant.diagnostics());
        assertThrows(UnsupportedModel.class, () -> {
            try (var b = new Z3Backend(new ToIr.Result(parsedQuant.model(), List.of(), List.of(),
                    Optional.of(scopes), ModelFiles.of("", quantShadow), Names.None))) {
                b.nextInstance();
            }
        });

        // Arity-2 `let` local named `root` shadows `root`: dead branch `root.dref = 1` must throw UnsupportedModel.
        String rootShadow = prefix
                + "[all disj p; q : Op | let root = (dref(d)) in (((p.machine.dref) = (q.machine.dref)) => ((root.dref) = 1))]\n";
        var parsedRoot = ExplicitParser.parse(rootShadow);
        assertEquals(List.of(), parsedRoot.diagnostics());
        assertThrows(UnsupportedModel.class, () -> {
            try (var b = new Z3Backend(new ToIr.Result(parsedRoot.model(), List.of(), List.of(),
                    Optional.of(scopes), ModelFiles.of("", rootShadow), Names.None))) {
                b.nextInstance();
            }
        });
    }

    @Test public void lazyCoreFallbackRetainsFiniteSetDefinitions() throws Exception {
        // Combines a satisfiable constraint that triggers non-weakening constant-ref pruning
        // (enabling SolverSession's lazy unpruned core solver) with an unsatisfiable finite-domain
        // set intersection lowered via FiniteSetEncoding auxiliary definitions (`in!`/`both!`).
        String source = """
                abstract P
                p0 : P
                p1 : P
                abstract Group
                  members -> P 2..2
                g0 : Group
                g1 : Group
                [ no (g0.members ** g1.members) ]
                abstract M
                m0 : M
                m1 : M
                abstract Op
                  machine -> M
                op0 : Op
                  [ machine = m0 ]
                op1 : Op
                  [ machine = m1 ]
                flag ?
                [ ((op0.machine = op1.machine) && (1 = 1)) || (some flag) ]
                """;
        try (var b = backend(source)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            assertFalse("lazy core fallback must retain FiniteSetEncoding definitions: " + core, core.isEmpty());
            var lines = core.stream().map(ci -> ci.span().line()).toList();
            assertTrue("core should include the unsatisfiable intersection constraint (line 8): " + core,
                    lines.contains(8));
        }
    }

    @Test public void staticPruningAndFiniteSetIntersectionsComposeAcrossImplications() throws Exception {
        // Exercises evaluateBinary combining PR #220 static constant-ref pruning with PR #222
        // FiniteSetEncoding cardinality comparisons and quantified intersections in mixed polarity.
        String base = """
                abstract P
                p0 : P
                p1 : P
                p2 : P
                abstract M
                m0 : M
                m1 : M
                abstract Group
                  machine -> M
                  members -> P 2..2
                g0 : Group
                  [ machine = m0 ]
                g1 : Group
                  [ machine = m1 ]
                g2 : Group
                  [ machine = m0 ]
                """;
        // g0 and g2 share m0, so #(g0.members ** g2.members) <= 1 is enforced; g0 vs g1 is pruned.
        sat(base + "[ all disj a; b : Group | a.machine = b.machine => #(a.members ** b.members) <= 1 ]\n");
        // Requiring disjointness among two 2-element subsets of a 3-element domain is UNSAT.
        unsat(base + "[ all disj a; b : Group | a.machine = b.machine => no (a.members ** b.members) ]\n");
        // Negated cardinality comparison flips outer polarity while intersection operands stay MIXED.
        sat(base + "[ !(no (g0.members ** g2.members)) ]\n");
        unsat(base + "[ !(#(g0.members ** g2.members) >= 1) ]\n");
    }
}
