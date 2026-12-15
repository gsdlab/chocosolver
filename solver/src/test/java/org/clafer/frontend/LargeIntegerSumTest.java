package org.clafer.frontend;

import java.util.Collections;
import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.common.IntegerRangeException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferSolver;
import org.clafer.ir.Irs;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

/** Regression cases for #81, including the scope at which the old bounds wrapped. */
public class LargeIntegerSumTest {
    private static ClaferSolver compile(String source, int maxint) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                .intLow(-maxint - 1).intHigh(maxint);
        return ClaferCompiler.compile(ast.model(), scope);
    }

    private static String repeated(int terms, boolean negative, String comparison) {
        return "x -> integer\n[ x in " + (negative ? "(-2), (-1)" : "1, 2") + " ]\n[ "
                + String.join(" + ", Collections.nCopies(terms, "x.dref")) + comparison + " ]\n";
    }

    @Test(timeout = 60000) public void wideScopeDoesNotEraseSmallValidSolutions() throws Exception {
        for (int maxint : new int[]{1000000, 100000000}) {
            for (int terms : new int[]{8, 10, 11, 12, 16, 20, 21}) {
                for (boolean negative : new boolean[]{false, true}) {
                    String source = repeated(terms, negative, negative ? " <= 0" : " >= 0");
                    assertEquals(source + " maxint=" + maxint, 2, compile(source, maxint).allInstances().length);
                    String impossible = repeated(terms, negative, negative ? " >= 0" : " <= 0");
                    assertFalse(impossible, compile(impossible, maxint).find());
                }
            }
        }
    }

    @Test(timeout = 60000) public void aggregateSumStillFindsInstancesAndRejectsContradictions() throws Exception {
        String declarations = "A 12\n  v -> integer\n[ all a : A | a.v in 1, 2 ]\n";
        var solver = compile(declarations + "[ sum A.v >= 0 ]\n", 100000000);
        for (int i = 0; i < 5; i++) assertTrue(solver.find());
        assertFalse(compile(declarations + "[ sum A.v < 0 ]\n", 100000000).find());
    }

    @Test public void unrepresentableInitialBoundsAreErrorsRatherThanSolverAnswers() throws Exception {
        for (int terms : new int[]{22, 32}) {
            String source = repeated(terms, false, " >= 0");
            assertEquals(2, compile(source, 1000000).allInstances().length);
            var error = assertThrows(IntegerRangeException.class, () -> compile(source, 100000000));
            assertTrue(error.getMessage(), error.getMessage().contains("integer addition"));
            assertTrue(error.getMessage(), error.getMessage().contains("--backend z3"));
        }
        assertThrows(IntegerRangeException.class, () -> compile(repeated(12, false, " >= 0"), 1000000000));
    }

    @Test public void foldedConstantsCannotWrapIntoAValidLookingSum() {
        assertThrows(IntegerRangeException.class,
                () -> Irs.add(Irs.constant(1500000000), Irs.constant(1500000000)));
        assertThrows(IntegerRangeException.class,
                () -> Irs.add(Irs.constant(-1500000000), Irs.constant(-1500000000)));
        assertEquals(1500000000, Irs.add(Irs.constant(1500000000), Irs.constant(1500000000),
                Irs.constant(-1500000000)).getLowBound());
    }
}
