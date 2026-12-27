package org.clafer.ir.compiler;

import java.util.HashSet;
import java.util.Set;
import java.util.Arrays;
import org.chocosolver.solver.Model;
import org.clafer.ir.*;
import org.clafer.ir.analysis.DisjunctiveScheduling;
import static org.clafer.ir.Irs.*;
import static org.junit.Assert.*;
import org.junit.Test;

public class DisjunctiveSchedulingTest {
    private static IrBoolExpr pair(IrIntVar a, int da, IrIntVar b, int db) {
        return or(lessThanEqual(add(a, constant(da)), b), lessThanEqual(add(b, constant(db)), a));
    }

    private static IrModule clique(IrIntVar[] starts, int[] durations) {
        var module = new IrModule().addVariables(starts);
        for (int i = 0; i < starts.length; i++) for (int j = i + 1; j < starts.length; j++)
            module.addConstraint(pair(starts[i], durations[i], starts[j], durations[j]));
        return module;
    }

    @Test public void completeSolutionSetsMatchNonOverlapWithNegativeStarts() {
        for (boolean optimized : new boolean[]{false, true}) {
            IrIntVar[] starts = {boundInt("a", -2, 4), boundInt("b", -2, 4), boundInt("c", -2, 4)};
            int[] durations = {2, 1, 3};
            var module = clique(starts, durations);
            assertEquals(1, DisjunctiveScheduling.find(module).size());
            var model = new Model();
            var map = IrCompiler.compile(module, model, optimized);
            assertTrue(Arrays.stream(model.getCstrs()).anyMatch(c -> c.getName().equals("CUMULATIVE")));
            Set<String> actual = new HashSet<>();
            while (model.getSolver().solve()) {
                int[] values = Arrays.stream(starts).mapToInt(map::getValue).toArray();
                assertTrue("duplicate solution", actual.add(Arrays.toString(values)));
            }
            Set<String> expected = new HashSet<>();
            for (int a = -2; a <= 4; a++) for (int b = -2; b <= 4; b++) for (int c = -2; c <= 4; c++) {
                int[] v = {a, b, c}; boolean valid = true;
                for (int i = 0; i < 3; i++) for (int j = i + 1; j < 3; j++)
                    valid &= v[i] + durations[i] <= v[j] || v[j] + durations[j] <= v[i];
                if (valid) expected.add(Arrays.toString(v));
            }
            assertEquals(expected, actual);
        }
    }

    @Test public void incompleteGraphsDoNotBecomeCliques() {
        var a = boundInt("a", 0, 10); var b = boundInt("b", 0, 10); var c = boundInt("c", 0, 10);
        var module = new IrModule().addConstraints(pair(a, 2, b, 2), pair(b, 2, c, 2));
        assertTrue(DisjunctiveScheduling.find(module).isEmpty());
    }

    @Test public void guardedReifiedAndNonpositiveDurationsAreNotSchedulingCliques() {
        IrIntVar[] starts = {boundInt("a", 0, 10), boundInt("b", 0, 10), boundInt("c", 0, 10)};
        var guarded = new IrModule(); var reified = new IrModule(); var largerOr = new IrModule();
        var gate = bool("gate");
        for (var c : clique(starts, new int[]{2, 2, 2}).getConstraints()) {
            guarded.addConstraint(implies(gate, c));
            reified.addConstraint(ifOnlyIf(gate, c));
            largerOr.addConstraint(or(gate, c));
        }
        assertTrue(DisjunctiveScheduling.find(guarded).isEmpty());
        assertTrue(DisjunctiveScheduling.find(reified).isEmpty());
        assertTrue(DisjunctiveScheduling.find(largerOr).isEmpty());
        assertTrue(DisjunctiveScheduling.find(clique(starts, new int[]{0, 0, 0})).isEmpty());
        assertTrue(DisjunctiveScheduling.find(clique(starts, new int[]{-1, -1, -1})).isEmpty());
    }

    @Test public void duplicateReversedEdgesDoNotDuplicateResources() {
        IrIntVar[] starts = {boundInt("a", 0, 10), boundInt("b", 0, 10), boundInt("c", 0, 10)};
        var module = clique(starts, new int[]{2, 2, 2});
        module.addConstraints(pair(starts[1], 2, starts[0], 2), pair(starts[2], 2, starts[0], 2));
        assertEquals(1, DisjunctiveScheduling.find(module).size());
    }
}
