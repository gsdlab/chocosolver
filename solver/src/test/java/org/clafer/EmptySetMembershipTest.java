package org.clafer;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.assertion.Assertion;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.ToAst;
import static org.clafer.ast.Asts.IntType;
import static org.clafer.ast.Asts.Mandatory;
import static org.clafer.ast.Asts.Optional;
import static org.clafer.ast.Asts.constant;
import static org.clafer.ast.Asts.diff;
import static org.clafer.ast.Asts.equal;
import static org.clafer.ast.Asts.greaterThanEqual;
import static org.clafer.ast.Asts.implies;
import static org.clafer.ast.Asts.in;
import static org.clafer.ast.Asts.joinRef;
import static org.clafer.ast.Asts.lessThanEqual;
import static org.clafer.ast.Asts.newModel;
import static org.clafer.ast.Asts.none;
import static org.clafer.ast.Asts.notEqual;
import static org.clafer.ast.Asts.notIn;
import static org.clafer.ast.Asts.some;
import org.clafer.compiler.ClaferAsserter;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferSolver;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

/**
 * Regression tests for Choco-solver's {@code in} / {@code not in} compilation when the
 * left-hand side can be empty and the right-hand side is a mandatory singleton
 * value (https://github.com/gsdlab/chocosolver/issues/229).
 *
 * <p>Per Clafer's set-inclusion semantics ({@code S in T} iff {@code S ⊆ T},
 * {@code S not in T} iff {@code ¬(S ⊆ T)}), {@code ∅ ⊆ {v}} holds and
 * {@code ¬(∅ ⊆ {v})} fails.
 */
public class EmptySetMembershipTest {

    private static final int DEFAULT_SCOPE = 3;
    private static final int INSTANCE_LIMIT = 32;
    private static final Repl.Io QUIET = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private static ToIr.Result parse(String source) {
        ToIr.Result ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        return ir;
    }

    private static ClaferSolver compileChoco(String source) {
        ToIr.Result ir = parse(source);
        ToAst.Result built = ToAst.toAst(ir.model());
        assertEquals(built.diagnostics().toString(), List.of(), built.diagnostics());
        Scope scope = Scope.defaultScope(DEFAULT_SCOPE).toScope();
        if (ir.scopes().isPresent()) {
            scope = ScopeFile.parse(ir.scopes().get().scopeFile(), "test.cfr-scope")
                    .applyTo(scope, built.model());
        }
        return ClaferCompiler.compile(built.model(), scope);
    }

    private static List<InstanceModel> chocoInstances(String source) {
        ClaferSolver solver = compileChoco(source);
        List<InstanceModel> instances = new ArrayList<>();
        while (solver.find()) {
            instances.add(solver.instance());
            assertTrue("Exceeded instance limit for:\n" + source, instances.size() <= INSTANCE_LIMIT);
        }
        return instances;
    }

    private static int z3InstanceCount(String source) throws Exception {
        ToIr.Result ir = parse(source);
        try (Z3Backend backend = new Z3Backend(ir)) {
            int count = 0;
            while (backend.nextInstance() != null) {
                count++;
                assertTrue("Exceeded Z3 instance limit for:\n" + source, count <= INSTANCE_LIMIT);
            }
            return count;
        }
    }

    private static int alloyInstanceCount(String source) throws Exception {
        ToIr.Result ir = parse(source);
        AlloyBackend backend = new AlloyBackend(() -> ir, "test.cfr", new AlloyBackend.Options(4, true, false));
        try {
            backend.prepare();
            Set<String> unique = new HashSet<>();
            int count = 0;
            for (var shown = backend.next(QUIET); shown != null; shown = backend.next(QUIET)) {
                assertTrue(shown.solution() instanceof Solution.Instance);
                String json = JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo);
                assertTrue("Duplicate Alloy instance: " + json, unique.add(json));
                count++;
                assertTrue("Exceeded Alloy instance limit for:\n" + source, count <= INSTANCE_LIMIT);
            }
            return count;
        } finally {
            backend.quit();
        }
    }

    private static void assertBackendCounts(String label, String source, int expected, boolean checkAlloy)
            throws Exception {
        assertEquals(label + " (Choco-solver)", expected, chocoInstances(source).size());
        assertEquals(label + " (Z3)", expected, z3InstanceCount(source));
        if (checkAlloy) {
            assertEquals(label + " (Alloy)", expected, alloyInstanceCount(source));
        }
    }

    private static Set<String> abSummary(List<InstanceModel> instances) {
        Set<String> summary = new HashSet<>();
        for (InstanceModel instance : instances) {
            List<String> aVals = new ArrayList<>();
            List<String> bVals = new ArrayList<>();
            for (InstanceClafer top : instance.getTopClafers()) {
                String name = top.getType().getName();
                if (name.endsWith("a")) {
                    aVals.add(String.valueOf(top.getRef()));
                } else if (name.endsWith("b")) {
                    bVals.add(String.valueOf(top.getRef()));
                }
            }
            aVals.sort(Comparator.naturalOrder());
            bVals.sort(Comparator.naturalOrder());
            assertTrue("Duplicate (a, b) summary", summary.add("a=" + aVals + ",b=" + bVals));
        }
        return summary;
    }

    private static Set<String> abfSummary(List<InstanceModel> instances) {
        Set<String> summary = new HashSet<>();
        for (InstanceModel instance : instances) {
            List<String> aVals = new ArrayList<>();
            List<String> bVals = new ArrayList<>();
            boolean hasF = false;
            for (InstanceClafer top : instance.getTopClafers()) {
                String name = top.getType().getName();
                if (name.endsWith("a")) {
                    aVals.add(String.valueOf(top.getRef()));
                } else if (name.endsWith("b")) {
                    bVals.add(String.valueOf(top.getRef()));
                } else if (name.endsWith("f")) {
                    hasF = true;
                }
            }
            aVals.sort(Comparator.naturalOrder());
            bVals.sort(Comparator.naturalOrder());
            assertTrue("Duplicate (a, b, f) summary",
                    summary.add("a=" + aVals + ",b=" + bVals + ",f=" + hasF));
        }
        return summary;
    }

    @Test(timeout = 60000)
    public void testIssue229TableAcrossBackends() throws Exception {
        String header = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                b -> integer ?
                    [ this >= 0 && this <= 1 ]
                """;

        // Row 1: [ no b ], [ b.dref in a.dref ] -> 2 instances (a=0, a=1)
        String row1 = header + "[ no b ]\n[ b.dref in a.dref ]\n";
        assertEquals(Set.of("a=[0],b=[]", "a=[1],b=[]"), abSummary(chocoInstances(row1)));
        assertBackendCounts("row1: no b, b.dref in a.dref", row1, 2, true);

        // Row 2: [ b.dref in a.dref ] -> 4 instances (b absent or b = a, for a in {0, 1})
        String row2 = header + "[ b.dref in a.dref ]\n";
        assertEquals(
                Set.of("a=[0],b=[]", "a=[1],b=[]", "a=[0],b=[0]", "a=[1],b=[1]"),
                abSummary(chocoInstances(row2)));
        assertBackendCounts("row2: b.dref in a.dref", row2, 4, true);

        // Row 3: [ no b ], [ b.dref not in a.dref ] -> 0 instances (∅ ⊆ {a} holds)
        String row3 = header + "[ no b ]\n[ b.dref not in a.dref ]\n";
        assertBackendCounts("row3: no b, b.dref not in a.dref", row3, 0, true);

        // Row 4: [ (0 -- 0) in a.dref ] -> 2 instances
        String row4 = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                [ (0 -- 0) in a.dref ]
                """;
        assertEquals(Set.of("a=[0],b=[]", "a=[1],b=[]"), abSummary(chocoInstances(row4)));
        assertBackendCounts("row4: (0 -- 0) in a.dref", row4, 2, true);

        // Row 5: [ no b ], [ b.dref in (a.dref ++ 5) ] -> 2 instances
        String row5 = header + "[ no b ]\n[ b.dref in (a.dref ++ 5) ]\n";
        assertBackendCounts("row5: no b, b.dref in (a.dref ++ 5)", row5, 2, true);

        // Duals: [ b.dref not in a.dref ] (2 instances: b present and != a) and [ (0 -- 0) not in a.dref ] (0)
        String optNotIn = header + "[ b.dref not in a.dref ]\n";
        assertEquals(Set.of("a=[0],b=[1]", "a=[1],b=[0]"), abSummary(chocoInstances(optNotIn)));
        assertBackendCounts("opt b not in a", optNotIn, 2, true);

        String emptyDiffNotIn = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                [ (0 -- 0) not in a.dref ]
                """;
        assertBackendCounts("(0 -- 0) not in a.dref", emptyDiffNotIn, 0, true);
    }

    @Test(timeout = 60000)
    public void testMultiValuedSetAndBagMembership() throws Exception {
        String setZeroToTwo = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                b -> integer 0..2
                    [ this >= 0 && this <= 1 ]
                """;
        assertBackendCounts("0..2 set in mandatory", setZeroToTwo + "[ b.dref in a.dref ]\n", 4, true);
        assertBackendCounts("0..2 set not in mandatory", setZeroToTwo + "[ b.dref not in a.dref ]\n", 4, true);

        String setExactlyTwo = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                b -> integer 2
                    [ this >= 0 && this <= 1 ]
                """;
        assertBackendCounts("exact 2 set in mandatory", setExactlyTwo + "[ b.dref in a.dref ]\n", 0, true);
        assertBackendCounts("exact 2 set not in mandatory", setExactlyTwo + "[ b.dref not in a.dref ]\n", 2, true);

        String bagZeroToTwo = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                b ->> integer 0..2
                    [ this >= 0 && this <= 1 ]
                """;
        assertBackendCounts("0..2 bag in mandatory", bagZeroToTwo + "[ b.dref in a.dref ]\n", 6, true);
        assertBackendCounts("0..2 bag not in mandatory", bagZeroToTwo + "[ b.dref not in a.dref ]\n", 6, true);
    }

    @Test(timeout = 60000)
    public void testDecimalClaferAndStringEmptySetMembership() throws Exception {
        String decimalHeader = """
                a -> decimal
                    [ this = 0.0 || this = 1.0 ]
                b -> decimal ?
                    [ this = 0.0 || this = 1.0 ]
                """;
        List<InstanceModel> decNoBIn = chocoInstances(decimalHeader + "[ no b ]\n[ b.dref in a.dref ]\n");
        Set<BigDecimal> aDecimals = new HashSet<>();
        for (InstanceModel instance : decNoBIn) {
            for (InstanceClafer top : instance.getTopClafers()) {
                if (top.getType().getName().endsWith("a")) {
                    aDecimals.add((BigDecimal) top.getRef());
                }
            }
        }
        assertEquals(Set.of(new BigDecimal("0.0"), new BigDecimal("1.0")), aDecimals);
        assertBackendCounts("decimal no b in", decimalHeader + "[ no b ]\n[ b.dref in a.dref ]\n", 2, false);
        assertBackendCounts("decimal no b not in", decimalHeader + "[ no b ]\n[ b.dref not in a.dref ]\n", 0, false);
        assertBackendCounts("decimal opt b in", decimalHeader + "[ b.dref in a.dref ]\n", 4, false);
        assertBackendCounts("decimal opt b not in", decimalHeader + "[ b.dref not in a.dref ]\n", 2, false);

        String claferRefHeader = """
                abstract T
                t1 : T
                t2 : T
                a -> T
                b -> T ?
                """;
        assertBackendCounts("clafer ref no b in", claferRefHeader + "[ no b ]\n[ b.dref in a.dref ]\n", 2, true);
        assertBackendCounts("clafer ref no b not in", claferRefHeader + "[ no b ]\n[ b.dref not in a.dref ]\n", 0, true);
        assertBackendCounts("clafer ref opt b in", claferRefHeader + "[ b.dref in a.dref ]\n", 4, true);
        assertBackendCounts("clafer ref opt b not in", claferRefHeader + "[ b.dref not in a.dref ]\n", 2, true);

        String stringHeader = """
                a -> string = "hi"
                b -> string ?
                """;
        assertBackendCounts("string no b in", stringHeader + "[ no b ]\n[ b.dref in a.dref ]\n", 1, true);
        assertBackendCounts("string no b not in", stringHeader + "[ no b ]\n[ b.dref not in a.dref ]\n", 0, true);
    }

    @Test(timeout = 60000)
    public void testReifiedNegatedConditionalAndConstantRhs() throws Exception {
        String header = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                b -> integer ?
                    [ this >= 0 && this <= 1 ]
                """;

        // Reified biconditional with empty b
        assertBackendCounts("reified in true", header + "f ?\n[ f <=> (b.dref in a.dref) ]\n[ no b ]\n[ f ]\n", 2, true);
        assertBackendCounts("reified in false", header + "f ?\n[ f <=> (b.dref in a.dref) ]\n[ no b ]\n[ no f ]\n", 0, true);
        assertBackendCounts("reified not in true", header + "f ?\n[ f <=> (b.dref not in a.dref) ]\n[ no b ]\n[ f ]\n", 0, true);
        assertBackendCounts("reified not in false", header + "f ?\n[ f <=> (b.dref not in a.dref) ]\n[ no b ]\n[ no f ]\n", 2, true);

        // Non-constant reified biconditional (without [ no b ], exercising runtime ReificationConstraint / PropOpposite)
        String freeReifiedIn = header + "f ?\n[ f <=> (b.dref in a.dref) ]\n";
        assertEquals(
                Set.of(
                        "a=[0],b=[],f=true", "a=[1],b=[],f=true",
                        "a=[0],b=[0],f=true", "a=[1],b=[1],f=true",
                        "a=[0],b=[1],f=false", "a=[1],b=[0],f=false"),
                abfSummary(chocoInstances(freeReifiedIn)));
        assertBackendCounts("free reified in", freeReifiedIn, 6, true);
        assertBackendCounts("free reified in (f)", freeReifiedIn + "[ f ]\n", 4, true);
        assertBackendCounts("free reified in (no f)", freeReifiedIn + "[ no f ]\n", 2, true);

        String freeReifiedNotIn = header + "f ?\n[ f <=> (b.dref not in a.dref) ]\n";
        assertEquals(
                Set.of(
                        "a=[0],b=[],f=false", "a=[1],b=[],f=false",
                        "a=[0],b=[0],f=false", "a=[1],b=[1],f=false",
                        "a=[0],b=[1],f=true", "a=[1],b=[0],f=true"),
                abfSummary(chocoInstances(freeReifiedNotIn)));
        assertBackendCounts("free reified not in", freeReifiedNotIn, 6, true);
        assertBackendCounts("free reified not in (f)", freeReifiedNotIn + "[ f ]\n", 2, true);
        assertBackendCounts("free reified not in (no f)", freeReifiedNotIn + "[ no f ]\n", 4, true);

        // Negated membership expressions
        assertBackendCounts("!(b.dref in a.dref)", header + "[ !(b.dref in a.dref) ]\n", 2, true);
        assertBackendCounts("!(b.dref not in a.dref)", header + "[ !(b.dref not in a.dref) ]\n", 4, true);

        // Conditional context (constraint nested in an optional clafer), both fixed-empty and non-constant
        assertBackendCounts("optional context in (no b)", header + "[ no b ]\nC ?\n    [ b.dref in a.dref ]\n", 4, true);
        assertBackendCounts("optional context not in (no b)", header + "[ no b ]\nC ?\n    [ b.dref not in a.dref ]\n", 2, true);
        assertBackendCounts("optional context in (free b)", header + "C ?\n    [ b.dref in a.dref ]\n", 10, true);
        assertBackendCounts("optional context not in (free b)", header + "C ?\n    [ b.dref not in a.dref ]\n", 8, true);

        // Constant RHS with disjoint or identical optional LHS value
        String disjointConst = """
                a -> integer = 0
                b -> integer ?
                    [ this = 1 ]
                """;
        assertEquals(Set.of("a=[0],b=[]"), abSummary(chocoInstances(disjointConst + "[ b.dref in a.dref ]\n")));
        assertBackendCounts("disjoint const in", disjointConst + "[ b.dref in a.dref ]\n", 1, true);
        assertEquals(Set.of("a=[0],b=[1]"), abSummary(chocoInstances(disjointConst + "[ b.dref not in a.dref ]\n")));
        assertBackendCounts("disjoint const not in", disjointConst + "[ b.dref not in a.dref ]\n", 1, true);

        String sameConst = """
                a -> integer = 0
                b -> integer ?
                    [ this = 0 ]
                """;
        assertEquals(Set.of("a=[0],b=[]", "a=[0],b=[0]"), abSummary(chocoInstances(sameConst + "[ b.dref in a.dref ]\n")));
        assertBackendCounts("same const in", sameConst + "[ b.dref in a.dref ]\n", 2, true);
        assertBackendCounts("same const not in", sameConst + "[ b.dref not in a.dref ]\n", 0, true);

        // Computed empty/non-empty set expressions on LHS
        String computedLhs = """
                a -> integer
                    [ this >= 0 && this <= 1 ]
                b -> integer ?
                    [ this >= 0 && this <= 1 ]
                flag ?
                """;
        assertBackendCounts("(b.dref -- a.dref) in a.dref",
                computedLhs + "[ (b.dref -- a.dref) in a.dref ]\n", 8, true);
        assertBackendCounts("(if flag then b.dref else a.dref) in a.dref",
                computedLhs + "[ (if flag then b.dref else a.dref) in a.dref ]\n", 10, true);
    }

    @Test(timeout = 60000)
    public void testAssertionsWithEmptySetMembership() {
        AstModel model = newModel();
        AstConcreteClafer a = model.addChild("a").withCard(Mandatory).refTo(IntType);
        AstConcreteClafer b = model.addChild("b").withCard(Optional).refTo(IntType);
        model.addConstraint(greaterThanEqual(joinRef(a), constant(0)));
        model.addConstraint(lessThanEqual(joinRef(a), constant(1)));
        model.addConstraint(none(b));

        Assertion emptyInA = new Assertion(in(joinRef(b), joinRef(a)));
        Assertion emptyNotInA = new Assertion(notIn(joinRef(b), joinRef(a)));
        Assertion diffInA = new Assertion(in(diff(constant(0), constant(0)), joinRef(a)));
        Assertion diffNotInA = new Assertion(notIn(diff(constant(0), constant(0)), joinRef(a)));

        ClaferAsserter passing = ClaferCompiler.compile(model, Scope.defaultScope(3), emptyInA, diffInA);
        assertFalse("Empty set must always be a subset of a mandatory singleton", passing.find());

        ClaferAsserter failingNotIn = ClaferCompiler.compile(model, Scope.defaultScope(3), emptyNotInA);
        assertTrue("Empty set 'not in' a mandatory singleton must fail", failingNotIn.find());
        assertEquals(Arrays.asList(emptyNotInA), Arrays.asList(failingNotIn.failedAssertions()));

        ClaferAsserter failingDiffNotIn = ClaferCompiler.compile(model, Scope.defaultScope(3), diffNotInA);
        assertTrue("(0 -- 0) 'not in' a mandatory singleton must fail", failingDiffNotIn.find());
        assertEquals(Arrays.asList(diffNotInA), Arrays.asList(failingDiffNotIn.failedAssertions()));
    }

    @Test(timeout = 60000)
    public void testAssertionsWithOptionalSetMembership() {
        // When b is optional and constrained to equal a whenever present, `b.dref in a.dref` must hold
        // for both absent b (∅ ⊆ {a}) and present b ({a} ⊆ {a}).
        AstModel eqModel = newModel();
        AstConcreteClafer eqA = eqModel.addChild("a").withCard(Mandatory).refTo(IntType);
        AstConcreteClafer eqB = eqModel.addChild("b").withCard(Optional).refTo(IntType);
        eqModel.addConstraint(greaterThanEqual(joinRef(eqA), constant(0)));
        eqModel.addConstraint(lessThanEqual(joinRef(eqA), constant(1)));
        eqModel.addConstraint(implies(some(eqB), equal(joinRef(eqB), joinRef(eqA))));

        Assertion eqIn = new Assertion(in(joinRef(eqB), joinRef(eqA)));
        ClaferAsserter passingEq = ClaferCompiler.compile(eqModel, Scope.defaultScope(3), eqIn);
        assertFalse("`b.dref in a.dref` must hold when optional b is either absent or equals a", passingEq.find());

        // When b is optional and constrained to differ from a whenever present, `b.dref not in a.dref`
        // must still fail on the absent-b instances (since ∅ ⊆ {a}).
        AstModel neqModel = newModel();
        AstConcreteClafer neqA = neqModel.addChild("a").withCard(Mandatory).refTo(IntType);
        AstConcreteClafer neqB = neqModel.addChild("b").withCard(Optional).refTo(IntType);
        neqModel.addConstraint(greaterThanEqual(joinRef(neqA), constant(0)));
        neqModel.addConstraint(lessThanEqual(joinRef(neqA), constant(1)));
        neqModel.addConstraint(implies(some(neqB), notEqual(joinRef(neqB), joinRef(neqA))));

        Assertion neqNotIn = new Assertion(notIn(joinRef(neqB), joinRef(neqA)));
        ClaferAsserter failingNeq = ClaferCompiler.compile(neqModel, Scope.defaultScope(3), neqNotIn);
        assertTrue("`b.dref not in a.dref` must fail when optional b can be absent", failingNeq.find());
        assertEquals(Arrays.asList(neqNotIn), Arrays.asList(failingNeq.failedAssertions()));
        InstanceModel neqCe = failingNeq.instance();
        assertEquals("Counterexample must have absent b", 0, neqCe.getTopClafers(neqB).length);
        assertTrue(Set.of(0, 1).contains(neqCe.getTopClafer(neqA).getRef()));
        assertFalse(failingNeq.find());

        // When b is unconstrained in [0..1], a counterexample to `b.dref in a.dref` must have
        // present b != a (never absent b).
        AstModel freeModel = newModel();
        AstConcreteClafer freeA = freeModel.addChild("a").withCard(Mandatory).refTo(IntType);
        AstConcreteClafer freeB = freeModel.addChild("b").withCard(Optional).refTo(IntType);
        freeModel.addConstraint(greaterThanEqual(joinRef(freeA), constant(0)));
        freeModel.addConstraint(lessThanEqual(joinRef(freeA), constant(1)));
        freeModel.addConstraint(implies(some(freeB), greaterThanEqual(joinRef(freeB), constant(0))));
        freeModel.addConstraint(implies(some(freeB), lessThanEqual(joinRef(freeB), constant(1))));

        Assertion freeIn = new Assertion(in(joinRef(freeB), joinRef(freeA)));
        ClaferAsserter failingFree = ClaferCompiler.compile(freeModel, Scope.defaultScope(3), freeIn);
        assertTrue("`b.dref in a.dref` must fail when present b can differ from a", failingFree.find());
        assertEquals(Arrays.asList(freeIn), Arrays.asList(failingFree.failedAssertions()));
        InstanceModel freeCe = failingFree.instance();
        InstanceClafer[] bs = freeCe.getTopClafers(freeB);
        assertEquals("Counterexample to `in` must have present b", 1, bs.length);
        assertFalse("Counterexample must have b != a", bs[0].getRef().equals(freeCe.getTopClafer(freeA).getRef()));
        assertFalse(failingFree.find());
    }
}
