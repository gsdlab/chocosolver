package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import org.chocosolver.solver.Model;
import org.clafer.ast.ToAst;
import org.clafer.common.IntegerRangeException;
import org.clafer.common.UnsatisfiableException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.domain.Domains;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.ir.IrBoolExpr;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrSetExpr;
import org.clafer.ir.IrStringExpr;
import org.clafer.ir.IrUtil;
import org.clafer.ir.Irs;
import org.clafer.ir.compiler.IrCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #324: Choco-solver must not crash with ArrayIndexOutOfBoundsException
 * in SetElementDeducer, ElementDeducer, or Irs.element / Irs.div when an index expression
 * (such as a parent-group division on an optional descendant) has out-of-bounds values.
 */
public class SetElementBoundsRegressionTest {

    private static int countChoco(String source, ClaferOption option) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope, option);
        int count = 0;
        while (solver.find()) {
            count++;
        }
        return count;
    }

    private static int countZ3(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var options = new Z3Options(
                Map.of(),
                BigInteger.valueOf(-16),
                BigInteger.valueOf(15),
                0,
                0,
                10000,
                false,
                false,
                256,
                1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, options)) {
            int count = 0;
            while (z3.next(quiet) != null) {
                count++;
            }
            return count;
        }
    }

    @Test
    public void issue324QuantifierOverParentsSiblingsMatchesZ3() throws Exception {
        String[] models = {
            """
            a
                b 2
                    c ?
                        [ all q : a.b | some q.c || no q.c ]
            """,
            """
            a
                b 2
                    c ?
                        [ all q : this.parent.parent.b | some q.c || no q.c ]
            """,
            """
            a
                b 2
                    c ?
                        [ all q : this.parent.parent.b | some q.c ]
            """,
            """
            a 2
                b 2
                    c ?
                        [ all q : this.parent.parent.b | some q.c ]
            """,
            """
            a
                x -> integer
                [ x >= 0 && x <= 2 ]
                b 2
                    c ?
                        [ all q : a.b | this.parent.parent.x = 1 ]
            """,
            """
            a
                s -> string
                [ s = "hi" || s = "lo" ]
                b 2
                    c ?
                        [ all q : a.b | this.parent.parent.s = "hi" ]
            """
        };
        for (String model : models) {
            int z3Count = countZ3(model);
            assertEquals("Default Choco-solver count mismatch for:\n" + model, z3Count, countChoco(model, ClaferOption.Default));
            int basicCount = countChoco(model, ClaferOption.Basic);
            assertTrue("Basic Choco-solver should preserve satisfiability for:\n" + model,
                    (z3Count > 0) == (basicCount > 0) && basicCount >= z3Count);
        }

        // Verify exact c-instance count sets on the primary #324 models so a regression
        // cannot swap {0, 2} for {1, 2}.
        assertEquals(Set.of(0, 1, 2), chocoCCounts("""
                a
                    b 2
                        c ?
                            [ all q : a.b | some q.c || no q.c ]
                """));
        assertEquals(Set.of(0, 1, 2), chocoCCounts("""
                a
                    b 2
                        c ?
                            [ all q : this.parent.parent.b | some q.c || no q.c ]
                """));
        assertEquals(Set.of(0, 2), chocoCCounts("""
                a
                    b 2
                        c ?
                            [ all q : this.parent.parent.b | some q.c ]
                """));
    }

    private static Set<Integer> chocoCCounts(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope, ClaferOption.Default);
        Set<Integer> counts = new TreeSet<>();
        while (solver.find()) {
            int cCount = 0;
            for (InstanceClafer top : solver.instance().getTopClafers()) {
                cCount += countClafersNamedC(top);
            }
            counts.add(cCount);
        }
        return counts;
    }

    private static int countClafersNamedC(InstanceClafer clafer) {
        String name = clafer.getType().getName();
        int count = ("c".equals(name) || name.endsWith("_c")) ? 1 : 0;
        for (InstanceClafer child : clafer.getChildren()) {
            count += countClafersNamedC(child);
        }
        return count;
    }

    @Test
    public void irDivComputesExactQuotientBounds() {
        IrIntVar parent = Irs.boundInt("p", 0, 2);
        IrIntExpr q = Irs.div(parent, 2);
        assertEquals(Domains.boundDomain(0, 1), q.getDomain());

        // Constant quotient with provably non-zero divisor folds cleanly.
        IrIntExpr qConst = Irs.div(Irs.boundInt("p1", 0, 1), 2);
        assertEquals(Irs.Zero, qConst);

        // Negative divisor flips sign properly.
        IrIntExpr qNeg = Irs.div(Irs.boundInt("p2", 0, 5), -2);
        assertEquals(Domains.boundDomain(-2, 0), qNeg.getDomain());

        // Divisor spanning zero with hole at 0 keeps both sign intervals tight.
        IrIntExpr qMixed = Irs.div(Irs.boundInt("p3", -10, 10), Irs.domainInt("d", Domains.enumDomain(-2, 0, 2)));
        assertEquals(Domains.boundDomain(-5, 5), qMixed.getDomain());

        // Constant zero divisor is unsatisfiable.
        assertThrows(UnsatisfiableException.class, () -> Irs.div(parent, Irs.Zero));

        // Integer.MIN_VALUE / -1 overflows 32-bit int and raises IntegerRangeException.
        assertThrows(IntegerRangeException.class,
                () -> Irs.div(Irs.constant(Integer.MIN_VALUE), Irs.constant(-1)));
        assertThrows(IntegerRangeException.class,
                () -> Irs.div(Irs.boundInt("minv", Integer.MIN_VALUE, 0), Irs.boundInt("neg1", -1, -1)));
    }

    @Test
    public void irElementHandlesOutOfBoundsIndicesSoundly() {
        // Out-of-bounds index with single valid constant slot must still constrain index into bounds.
        IrIntVar idx = Irs.boundInt("idx", -2, 2);
        IrIntExpr singleInt = Irs.element(new IrIntExpr[]{Irs.constant(7)}, idx);
        assertFalse("Must not drop in-bounds constraint when index has OOB values", singleInt.isConstant());
        IrModule m1 = new IrModule();
        m1.addConstraint(Irs.equal(singleInt, Irs.constant(7)));
        Model choco1 = new Model();
        var map1 = IrCompiler.compile(m1, choco1);
        int sols1 = 0;
        while (choco1.getSolver().solve()) {
            assertEquals(0, map1.getValue(idx));
            sols1++;
        }
        assertEquals(1, sols1);

        // Boolean index into length-1 int/set/string arrays must constrain index to 0 rather than crashing on index 1.
        IrBoolVar bInt = Irs.bool("bInt");
        IrIntExpr singleBoolInt = Irs.element(new IrIntExpr[]{Irs.constant(7)}, bInt);
        assertEquals(1, countSolutions(singleBoolInt, Irs.equal(singleBoolInt, Irs.constant(7)), bInt));

        IrBoolVar b = Irs.bool("b");
        IrSetExpr singleSet = Irs.element(Irs.array(new IrSetExpr[]{Irs.constant(new int[]{1})}), b);
        IrModule m2 = new IrModule();
        m2.addConstraint(Irs.equal(singleSet, Irs.constant(new int[]{1})));
        Model choco2 = new Model();
        var map2 = IrCompiler.compile(m2, choco2);
        int sols2 = 0;
        while (choco2.getSolver().solve()) {
            assertFalse(map2.getValue(b));
            sols2++;
        }
        assertEquals(1, sols2);

        IrBoolVar bStr = Irs.bool("bStr");
        IrStringExpr singleBoolStr = Irs.element(new IrStringExpr[]{Irs.constant("a")}, bStr);
        assertFalse(singleBoolStr.isConstant());
        assertSame(singleBoolStr, IrUtil.asConstant(singleBoolStr));
        assertFalse(Irs.length(singleBoolStr).isConstant());
        IrModule m2s = new IrModule();
        m2s.addConstraint(Irs.equal(Irs.add(Irs.length(singleBoolStr), 1), 2));
        Model choco2s = new Model();
        var map2s = IrCompiler.compile(m2s, choco2s);
        int sols2s = 0;
        while (choco2s.getSolver().solve()) {
            assertFalse(map2s.getValue(bStr));
            sols2s++;
        }
        assertEquals(1, sols2s);

        // String element with negative/high out-of-bounds index values compiles and constrains index.
        IrIntVar sIdx = Irs.boundInt("sIdx", -2, 3);
        IrStringExpr strElem = Irs.element(new IrStringExpr[]{Irs.constant("a"), Irs.constant("b")}, sIdx);
        IrModule m3 = new IrModule();
        m3.addConstraint(Irs.equal(strElem, Irs.constant("b")));
        Model choco3 = new Model();
        var map3 = IrCompiler.compile(m3, choco3);
        int sols3 = 0;
        while (choco3.getSolver().solve()) {
            assertEquals(1, map3.getValue(sIdx));
            sols3++;
        }
        assertEquals(1, sols3);

        // Single-slot string element with OOB index must preserve in-bounds constraint through IrLength & IrAdd.
        IrIntVar strIdx = Irs.boundInt("strIdx", -2, 2);
        IrStringExpr singleStr = Irs.element(new IrStringExpr[]{Irs.constant("a")}, strIdx);
        assertFalse(singleStr.isConstant());
        assertSame(singleStr, IrUtil.asConstant(singleStr));
        assertFalse(Irs.length(singleStr).isConstant());
        IrModule mStrLen = new IrModule();
        mStrLen.addConstraint(Irs.equal(Irs.add(Irs.length(singleStr), 1), 2));
        Model chocoStrLen = new Model();
        var mapStrLen = IrCompiler.compile(mStrLen, chocoStrLen);
        int solsStrLen = 0;
        while (chocoStrLen.getSolver().solve()) {
            assertEquals(0, mapStrLen.getValue(strIdx));
            solsStrLen++;
        }
        assertEquals(1, solsStrLen);

        // Purely out-of-bounds indices throw UnsatisfiableException instead of ArrayIndexOutOfBoundsException.
        IrIntVar oobNeg = Irs.boundInt("oobNeg", -3, -1);
        IrIntVar oobHigh = Irs.boundInt("oobHigh", 2, 4);
        assertThrows(UnsatisfiableException.class,
                () -> Irs.element(new IrIntExpr[]{Irs.constant(1), Irs.constant(2)}, oobNeg));
        assertThrows(UnsatisfiableException.class,
                () -> Irs.element(new IrIntExpr[]{Irs.constant(1), Irs.constant(2)}, oobHigh));
        assertThrows(UnsatisfiableException.class,
                () -> Irs.element(Irs.array(new IrSetExpr[]{Irs.EmptySet}), oobNeg));
        assertThrows(UnsatisfiableException.class,
                () -> Irs.element(new IrStringExpr[]{Irs.constant("a")}, oobNeg));
    }

    private static int countSolutions(IrIntExpr expr, IrBoolExpr constraint, IrBoolVar var) {
        IrModule m = new IrModule();
        m.addConstraint(constraint);
        Model choco = new Model();
        var map = IrCompiler.compile(m, choco);
        int sols = 0;
        while (choco.getSolver().solve()) {
            assertFalse(map.getValue(var));
            sols++;
        }
        return sols;
    }

    @Test
    public void nestedPartialExpressionsAndDomainSimplificationsPreserveSideConditions() {
        IrIntVar d = Irs.boundInt("d", -1, 1);
        IrIntVar idx = Irs.boundInt("idx", -2, 2);

        // Nested partial expressions must not fold away inner zero-divisor / OOB-index constraints.
        assertFalse(Irs.element(new IrIntExpr[]{Irs.constant(7)}, Irs.div(0, d)).isConstant());
        assertFalse(Irs.element(new IrIntExpr[]{Irs.constant(99)},
                Irs.element(new IrIntExpr[]{Irs.Zero}, idx)).isConstant());
        assertFalse(Irs.div(Irs.div(0, d), 2).isConstant());
        assertFalse(Irs.div(0, Irs.element(new IrIntExpr[]{Irs.One}, idx)).isConstant());
        assertFalse(Irs.div(Irs.element(new IrIntExpr[]{Irs.constant(7)}, idx), 10).isConstant());
        IrSetExpr singleSet = Irs.element(Irs.array(new IrSetExpr[]{Irs.constant(new int[]{1})}), idx);
        assertFalse(Irs.card(Irs.union(singleSet, Irs.constant(new int[]{2}))).isConstant());

        // Domain-based simplifications must not fold partial expressions to True.
        IrIntExpr singleInt = Irs.element(new IrIntExpr[]{Irs.constant(7)}, idx);
        IrBoolExpr[] mustConstrainIdxToZero = {
            Irs.lessThanEqual(singleInt, 7),
            Irs.greaterThanEqual(singleInt, 7),
            Irs.lessThan(singleInt, 8),
            Irs.notEqual(singleInt, 8),
            Irs.equal(singleInt, singleInt),
            Irs.member(Irs.One, singleSet),
            Irs.notMember(Irs.constant(2), singleSet),
            Irs.subsetEq(singleSet, Irs.constant(new int[]{1, 2})),
            Irs.boolChannel(new IrBoolExpr[]{Irs.False, Irs.True}, singleSet),
            Irs.lessThanEqual(Irs.card(singleSet), 1)
        };
        for (IrBoolExpr c : mustConstrainIdxToZero) {
            assertNotEquals("Should not fold to True: " + c, Irs.True, c);
            IrModule m = new IrModule();
            m.addVariable(idx);
            m.addConstraint(c);
            Model choco = new Model();
            var map = IrCompiler.compile(m, choco);
            int sols = 0;
            while (choco.getSolver().solve()) {
                assertEquals("Constraint " + c + " must keep idx == 0", 0, map.getValue(idx));
                sols++;
            }
            assertEquals("Expected single in-bounds solution for " + c, 1, sols);
        }

        IrBoolExpr[] mustConstrainDNonZero = {
            Irs.lessThanEqual(Irs.div(0, d), 0),
            Irs.notEqual(Irs.div(0, d), 1)
        };
        for (IrBoolExpr c : mustConstrainDNonZero) {
            assertNotEquals("Should not fold to True: " + c, Irs.True, c);
            IrModule m = new IrModule();
            m.addVariable(d);
            m.addConstraint(c);
            Model choco = new Model();
            var map = IrCompiler.compile(m, choco);
            int sols = 0;
            while (choco.getSolver().solve()) {
                assertNotEquals("Constraint " + c + " must exclude d == 0", 0, map.getValue(d));
                sols++;
            }
            assertEquals("Expected 2 non-zero solutions for " + c, 2, sols);
        }
    }

    @Test
    public void fbbtAndIrRewriterMatchUnoptimizedCompilerOnDisjunctionsWithPartialBranches() {
        // Reproducer A (both operand orders): c => idx == -1, c => b, b || [10,20,30][idx] == 20.
        for (boolean reverse : new boolean[]{false, true}) {
            IrBoolVar c = Irs.bool("c");
            IrBoolVar b = Irs.bool("b");
            IrIntVar idx = Irs.boundInt("idx", -1, 2);
            IrBoolExpr elemEq = Irs.equal(
                    Irs.element(new IrIntExpr[]{Irs.constant(10), Irs.constant(20), Irs.constant(30)}, idx),
                    20);
            IrModule m = new IrModule();
            m.addVariable(c);
            m.addVariable(b);
            m.addVariable(idx);
            m.addConstraint(Irs.implies(c, Irs.equal(idx, -1)));
            m.addConstraint(Irs.implies(c, b));
            m.addConstraint(reverse ? Irs.or(elemEq, b) : Irs.or(b, elemEq));
            assertEquals("IrElement disjunction mismatch (reverse=" + reverse + ")",
                    countIrSolutions(m, false), countIrSolutions(m, true));
            assertEquals(6, countIrSolutions(m, true));
        }

        // Reproducer B (both operand orders): c => d == 0, c => b, b || 10 / d == 5.
        for (boolean reverse : new boolean[]{false, true}) {
            IrBoolVar c = Irs.bool("c");
            IrBoolVar b = Irs.bool("b");
            IrIntVar d = Irs.boundInt("d", 0, 3);
            IrBoolExpr divEq = Irs.equal(Irs.div(10, d), 5);
            IrModule m = new IrModule();
            m.addVariable(c);
            m.addVariable(b);
            m.addVariable(d);
            m.addConstraint(Irs.implies(c, Irs.equal(d, 0)));
            m.addConstraint(Irs.implies(c, b));
            m.addConstraint(reverse ? Irs.or(divEq, b) : Irs.or(b, divEq));
            assertEquals("IrDiv disjunction mismatch (reverse=" + reverse + ")",
                    countIrSolutions(m, false), countIrSolutions(m, true));
            assertEquals(6, countIrSolutions(m, true));
        }

        // Reproducer C: b => idx == -1, b || [{0,1}, {2,3}][idx] == {0,1}.
        IrBoolVar b = Irs.bool("b");
        IrIntVar idx = Irs.boundInt("idx", -1, 1);
        IrSetExpr setElem = Irs.element(
                Irs.array(new IrSetExpr[]{Irs.constant(new int[]{0, 1}), Irs.constant(new int[]{2, 3})}),
                idx);
        IrModule mc = new IrModule();
        mc.addVariable(b);
        mc.addVariable(idx);
        mc.addConstraint(Irs.implies(b, Irs.equal(idx, -1)));
        mc.addConstraint(Irs.or(b, Irs.equal(setElem, Irs.constant(new int[]{0, 1}))));
        assertEquals(countIrSolutions(mc, false), countIrSolutions(mc, true));
        assertEquals(2, countIrSolutions(mc, true));

        // IfThenElse with dead partial branch when condition narrows to true.
        IrBoolVar cond = Irs.bool("cond");
        IrIntVar idxIte = Irs.boundInt("idxIte", -1, 1);
        IrModule mIte = new IrModule();
        mIte.addVariable(cond);
        mIte.addVariable(idxIte);
        mIte.addConstraint(Irs.implies(cond, Irs.equal(idxIte, -1)));
        mIte.addConstraint(Irs.ifThenElse(cond, Irs.True,
                Irs.equal(Irs.element(new IrIntExpr[]{Irs.constant(10), Irs.constant(20)}, idxIte), 10)));
        assertEquals(countIrSolutions(mIte, false), countIrSolutions(mIte, true));
        assertEquals(2, countIrSolutions(mIte, true));
    }

    @Test
    public void zeroScaledPartialMulPrefixSuffixAndSharedDagWorkSoundly() throws Exception {
        // Real .cfr regression: 0 * (6 / x) <= 0 and (6 / x) * 0 <= 0 must not NPE in IrCompiler.visit(IrMul).
        String[] zeroMulModels = {
            "x -> integer\n[ x >= -1 && x <= 1 ]\na ?\n    [ 0 * (6 / x) <= 0 ]\n",
            "x -> integer\n[ x >= -1 && x <= 1 ]\na ?\n    [ (6 / x) * 0 <= 0 ]\n",
            "x -> integer\n[ x >= -1 && x <= 1 ]\na ?\n    [ 0 * (6 / x) < 1 ]\n"
        };
        for (String model : zeroMulModels) {
            assertEquals("Zero-scaled division mismatch for:\n" + model,
                    countZ3(model), countChoco(model, ClaferOption.Default));
        }

        // IR-level: 0 * partial and partial * 0 must keep side-conditions even when reified or inside IrAdd.
        IrIntVar idx = Irs.boundInt("idx", -2, 2);
        IrIntExpr singleInt = Irs.element(new IrIntExpr[]{Irs.constant(7)}, idx);
        var range = Domains.boundDomain(-16, 15);
        IrBoolExpr[] zeroMulConstraints = {
            Irs.equal(Irs.mul(Irs.Zero, singleInt, range), 0),
            Irs.equal(Irs.mul(singleInt, Irs.Zero, range), 0),
            Irs.equal(Irs.add(Irs.mul(Irs.Zero, singleInt, range), 1), 1),
            Irs.lessThanEqual(Irs.mul(Irs.Zero, singleInt, range), 0)
        };
        for (IrBoolExpr c : zeroMulConstraints) {
            IrModule m = new IrModule();
            m.addVariable(idx);
            m.addConstraint(c);
            Model choco = new Model();
            var map = IrCompiler.compile(m, choco);
            int sols = 0;
            while (choco.getSolver().solve()) {
                assertEquals("Constraint " + c + " must keep idx == 0", 0, map.getValue(idx));
                sols++;
            }
            assertEquals("Expected single solution for " + c, 1, sols);
        }

        // Prefix/suffix with empty partial string element must keep idx == 0.
        IrStringExpr emptyStrElem = Irs.element(new IrStringExpr[]{Irs.EmptyString}, idx);
        for (IrBoolExpr c : new IrBoolExpr[]{
            Irs.prefix(emptyStrElem, Irs.constant("abc")),
            Irs.suffix(emptyStrElem, Irs.constant("abc"))
        }) {
            assertNotEquals(Irs.True, c);
            IrModule m = new IrModule();
            m.addVariable(idx);
            m.addConstraint(c);
            Model choco = new Model();
            var map = IrCompiler.compile(m, choco);
            int sols = 0;
            while (choco.getSolver().solve()) {
                assertEquals(0, map.getValue(idx));
                sols++;
            }
            assertEquals(1, sols);
        }

        // Deep shared DAG (30 levels -> 2^30 paths without memoization) must resolve in linear time.
        IrIntExpr dag = Irs.boundInt("leaf", 0, 1);
        for (int i = 0; i < 30; i++) {
            IrBoolVar flag = Irs.bool("f" + i);
            dag = Irs.ternary(flag, Irs.add(dag, 1), Irs.add(dag, 2));
        }
        assertTrue(IrUtil.isAlwaysDefined(dag));
        assertTrue(IrUtil.isAlwaysDefined(dag));
    }

    private static int countIrSolutions(IrModule module, boolean optimize) {
        Model choco = new Model();
        if (optimize) {
            IrCompiler.compile(module, choco, true);
        } else {
            IrCompiler.compileOptimized(module, choco, false);
        }
        int sols = 0;
        while (choco.getSolver().solve()) {
            sols++;
        }
        return sols;
    }
}
