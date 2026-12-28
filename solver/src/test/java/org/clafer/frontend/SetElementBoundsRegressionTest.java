package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.List;
import java.util.Map;
import org.chocosolver.solver.Model;
import org.clafer.ast.ToAst;
import org.clafer.common.IntegerRangeException;
import org.clafer.common.UnsatisfiableException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.domain.Domains;
import org.clafer.ig.Repl;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrSetExpr;
import org.clafer.ir.IrStringExpr;
import org.clafer.ir.Irs;
import org.clafer.ir.compiler.IrCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #324: Choco must not crash with ArrayIndexOutOfBoundsException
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
            assertEquals("Default Choco count mismatch for:\n" + model, z3Count, countChoco(model, ClaferOption.Default));
            int basicCount = countChoco(model, ClaferOption.Basic);
            assertTrue("Basic Choco should preserve satisfiability for:\n" + model,
                    (z3Count > 0) == (basicCount > 0) && basicCount >= z3Count);
        }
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

        // Boolean index into a length-1 array must constrain index to 0 rather than crashing on index 1.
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
}
