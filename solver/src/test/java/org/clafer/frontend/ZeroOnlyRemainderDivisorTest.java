package org.clafer.frontend;

import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

public class ZeroOnlyRemainderDivisorTest {

    @Test
    public void zeroOnlyPartialDivisorsAreUnsatisfiable() throws Exception {
        check("""
                y -> integer
                [ y >= -1 && y <= 2 ]
                [ 5 % (0 / y) != -1 ]
                """, false);
        check("""
                y -> integer
                z -> integer
                [ y >= -1 && y <= 2 ]
                [ z % ((0 / y) / 2) = 0 ]
                """, false);
    }

    @Test
    public void absentOwnersAndEmptyQuantifiersRemainValid() throws Exception {
        check("""
                a ?
                  y -> integer
                  [ y >= -1 && y <= 2 ]
                  [ 5 % (0 / y) != -1 ]
                """, true);
        check("""
                a ?
                  y -> integer
                  [ y >= -1 && y <= 2 ]
                [ all q : a | 5 % (0 / q.y) != -1 ]
                """, true);
    }

    private static void check(String source, boolean expectedEmptyInstance) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "remainder.cfr-scope")
                .applyTo(Scope.defaultScope(2).intLow(-8).intHigh(8).toScope(), ast.model());
        for (var option : List.of(ClaferOption.Default, ClaferOption.Default.basicOptimizations())) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            assertEquals(source + "\n" + option, expectedEmptyInstance, solver.find());
            if (expectedEmptyInstance) {
                assertEquals(0, solver.instance().getTopClafers().length);
                assertFalse(solver.find());
            }
        }
    }
}
