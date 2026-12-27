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
    private static ClaferSolver compileSource(String source, int low, int high, ClaferOption options) {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(2).intLow(low).intHigh(high).toScope(), ast.model());
        return ClaferCompiler.compile(ast.model(), scope, options);
    }

    private static ClaferSolver compile(String guard, int high, ClaferOption options) {
        String source = (guard.isEmpty() ? "" : "enabled ?\n")
                + "a -> integer\nb -> integer\nc -> integer\n"
                + "[ a >= 0 && a <= " + high + " && b >= 0 && b <= " + high + " && c >= 0 && c <= " + high + " ]\n"
                + "[ " + guard + "(a + 2 <= b || b + 2 <= a) ]\n"
                + "[ " + guard + "(a + 2 <= c || c + 2 <= a) ]\n"
                + "[ " + guard + "(b + 2 <= c || c + 2 <= b) ]\n";
        return compileSource(source, 0, high, options);
    }

    private static int count(ClaferSolver solver, int limit) {
        var seen = new HashSet<String>();
        int total = 0;
        while (solver.find()) {
            total++;
            assertTrue("duplicate instance after restart", seen.add(solver.instance().toString()));
            assertTrue("unbounded enumeration", total <= limit);
        }
        assertEquals(seen.size(), total);
        return total;
    }

    @Test public void learningEnumeratesEveryScheduleOnceAcrossRestarts() {
        var solver = compile("", 5, ClaferOption.Default);
        var internal = solver.getInternalSolver();
        assertTrue(internal.isLCG());
        // Exercise enumeration after restarts even on this small model.
        internal.setLubyRestart(2, new NodeCounter(internal, 2), 100);
        assertEquals(24, count(solver, 240));
        assertTrue(internal.getRestartCount() > 0);
    }

    @Test public void learningEnumeratesFourTaskCliqueOnceAcrossForcedRestarts() {
        String source = """
                a -> integer
                b -> integer
                c -> integer
                d -> integer
                [ a >= 0 && a + 2 <= 9 && b >= 0 && b + 2 <= 9 && c >= 0 && c + 2 <= 9 && d >= 0 && d + 2 <= 9 ]
                [ a + 2 <= b || b + 2 <= a ]
                [ a + 2 <= c || c + 2 <= a ]
                [ a + 2 <= d || d + 2 <= a ]
                [ b + 2 <= c || c + 2 <= b ]
                [ b + 2 <= d || d + 2 <= b ]
                [ c + 2 <= d || d + 2 <= c ]
                """;
        var solver = compileSource(source, 0, 9, ClaferOption.Default);
        var internal = solver.getInternalSolver();
        assertTrue(internal.isLCG());
        internal.setLubyRestart(2, new NodeCounter(internal, 2), 100);
        assertEquals(120, count(solver, 500));
        assertTrue(internal.getRestartCount() > 0);
    }

    @Test public void learningEnumeratesCliqueWithDisequalitiesWithoutDuplicates() {
        String source = """
                t0 -> integer
                [ t0 >= 0 && t0 + 1 <= 8 ]
                t1 -> integer
                [ t1 >= 0 && t1 + 1 <= 8 ]
                t2 -> integer
                [ t2 >= 0 && t2 + 2 <= 8 ]
                t3 -> integer
                [ t3 >= 0 && t3 + 1 <= 8 ]
                t4 -> integer
                [ t4 >= 0 && t4 + 2 <= 8 ]
                [ t0 + 1 <= t1 || t1 + 1 <= t0 ]
                [ t0 + 1 <= t2 || t2 + 2 <= t0 ]
                [ t0 + 1 <= t3 || t3 + 1 <= t0 ]
                [ t0 + 1 <= t4 || t4 + 2 <= t0 ]
                [ t1 + 1 <= t2 || t2 + 2 <= t1 ]
                [ t1 + 1 <= t3 || t3 + 1 <= t1 ]
                [ t1 + 1 <= t4 || t4 + 2 <= t1 ]
                [ t2 + 2 <= t3 || t3 + 1 <= t2 ]
                [ t2 + 2 <= t4 || t4 + 2 <= t2 ]
                [ t3 + 1 <= t4 || t4 + 2 <= t3 ]
                [ t3 != t4 + 4 ]
                [ t1 != t0 + 7 ]
                [ t0 != t3 + 5 ]
                [ t4 != t0 + 6 ]
                [ t2 != t1 + -5 ]
                [ t2 != t0 + -8 ]
                [ t0 != t4 + 4 ]
                [ t1 != t3 + -8 ]
                [ t4 != t1 + 6 ]
                [ t3 != t1 + 3 ]
                [ t1 != t4 + 6 ]
                [ t2 != t0 + 5 ]
                [ t4 != t0 + -3 ]
                [ t2 != t0 + 2 ]
                [ t4 != t3 + 8 ]
                """;
        var solver = compileSource(source, 0, 11, ClaferOption.Default);
        assertTrue(solver.getInternalSolver().isLCG());
        assertEquals(314, count(solver, 1000));
    }

    @Test public void insufficientHorizonIsUnsatisfiable() {
        assertFalse(compile("", 3, ClaferOption.Default).find());
    }

    @Test public void guardedOrdersDoNotEnableUnconditionalScheduling() {
        var solver = compile("enabled => ", 5, ClaferOption.Default);
        assertFalse(solver.getInternalSolver().isLCG());
        assertEquals(240, count(solver, 240));
    }

    @Test public void explicitSearchPreferencesRetainTheirSearch() {
        var solver = compile("", 5, ClaferOption.Default.setStrategy(ClaferSearchStrategy.PreferLargerInstances));
        assertFalse(solver.getInternalSolver().isLCG());
        assertEquals(24, count(solver, 240));
    }
}
