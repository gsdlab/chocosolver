package org.clafer.frontend;

import java.util.HashSet;
import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.compiler.*;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.chocosolver.solver.search.limits.NodeCounter;
import static org.junit.Assert.*;
import org.junit.Test;

public class DisjunctiveSchedulingTest {
    private static ClaferSolver compile(String guard, int high, ClaferOption options) {
        String source = (guard.isEmpty() ? "" : "enabled ?\n")
                + "a -> integer\nb -> integer\nc -> integer\n"
                + "[ a >= 0 && a <= " + high + " && b >= 0 && b <= " + high + " && c >= 0 && c <= " + high + " ]\n"
                + "[ " + guard + "(a + 2 <= b || b + 2 <= a) ]\n"
                + "[ " + guard + "(a + 2 <= c || c + 2 <= a) ]\n"
                + "[ " + guard + "(b + 2 <= c || c + 2 <= b) ]\n";
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(2).intLow(0).intHigh(high).toScope(), ast.model());
        return ClaferCompiler.compile(ast.model(), scope, options);
    }

    private static int count(ClaferSolver solver) {
        var seen = new HashSet<String>();
        while (solver.find()) {
            assertTrue("duplicate instance after restart", seen.add(solver.instance().toString()));
            assertTrue("unbounded enumeration", seen.size() <= 240);
        }
        return seen.size();
    }

    @Test public void learningEnumeratesEveryScheduleOnceAcrossRestarts() {
        var solver = compile("", 5, ClaferOption.Default);
        var internal = solver.getInternalSolver();
        assertTrue(internal.isLCG());
        // Exercise enumeration after restarts even on this small model.
        internal.setLubyRestart(2, new NodeCounter(internal, 2), 100);
        assertEquals(24, count(solver));
        assertTrue(internal.getRestartCount() > 0);
    }

    @Test public void insufficientHorizonIsUnsatisfiable() {
        assertFalse(compile("", 3, ClaferOption.Default).find());
    }

    @Test public void guardedOrdersDoNotEnableUnconditionalScheduling() {
        var solver = compile("enabled => ", 5, ClaferOption.Default);
        assertFalse(solver.getInternalSolver().isLCG());
        assertEquals(240, count(solver));
    }

    @Test public void explicitSearchPreferencesRetainTheirSearch() {
        var solver = compile("", 5, ClaferOption.Default.setStrategy(ClaferSearchStrategy.PreferLargerInstances));
        assertFalse(solver.getInternalSolver().isLCG());
        assertEquals(24, count(solver));
    }
}
