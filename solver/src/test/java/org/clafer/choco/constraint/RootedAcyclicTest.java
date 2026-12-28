package org.clafer.choco.constraint;

import java.util.Set;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.IntVar;
import static org.clafer.choco.constraint.ConstraintQuickTest.$;
import org.clafer.choco.constraint.ConstraintQuickTest.Check;
import org.clafer.choco.constraint.ConstraintQuickTest.Input;
import org.clafer.graph.GraphUtil;
import org.clafer.graph.KeyGraph;
import org.clafer.test.NonEmpty;
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Test;
import org.junit.runner.RunWith;

/**
 * Exhaustive and randomized constraint tests for {@link Constraints#acyclic(IntVar[], boolean)}
 * with absent-node semantics ({@code allowAbsent = true}, #333).
 */
@RunWith(ConstraintQuickTest.class)
public class RootedAcyclicTest {

    @Input(solutions = 29)
    public Object testRootedAcyclic3(Model model) {
        // sum_{k=0..3} C(3,k) * (3 - k + 1)^(max(0, 3 - k - 1)) = 16 + 9 + 3 + 1 = 29
        return $(model.intVarArray("edges", 3, 0, 4));
    }

    @Input(solutions = 212)
    public Object testRootedAcyclic4(Model model) {
        // 1*125 + 4*16 + 6*3 + 4*1 + 1*1 = 212
        return $(model.intVarArray("edges", 4, 0, 5));
    }

    @Input(solutions = 1)
    public Object testNoSinkForcesAllAbsent(Model model) {
        // No node can take sink (3); every node must be absent (4).
        return $(new IntVar[]{
            model.intVar("e0", new int[]{1, 2, 4}),
            model.intVar("e1", new int[]{0, 2, 4}),
            model.intVar("e2", new int[]{0, 1, 4})
        });
    }

    @Input(solutions = 0)
    public Object testNoSinkWithMandatoryLiveIsUnsat(Model model) {
        return $(new IntVar[]{
            model.intVar("e0", new int[]{1, 2}),
            model.intVar("e1", new int[]{0, 2, 4}),
            model.intVar("e2", new int[]{0, 1, 4})
        });
    }

    @Check
    public void check(int[] edges) {
        int n = edges.length;
        int sink = n;
        int absent = n + 1;
        KeyGraph<Integer> graph = new KeyGraph<>();
        for (int i = 0; i < n; i++) {
            int to = edges[i];
            assertNotEquals("Cycle of length 1", i, to);
            assertTrue(to >= 0 && to <= absent);
            if (to < n) {
                assertNotEquals("Live edge cannot target an absent node", absent, edges[to]);
                graph.addEdge(i, to);
            } else if (to == sink) {
                graph.addEdge(i, sink);
            }
        }
        for (Set<Integer> component : GraphUtil.computeStronglyConnectedComponents(graph)) {
            assertTrue("Cycle of length > 1", component.size() == 1);
        }
    }

    @Test(timeout = 60000)
    public Constraint setup(@NonEmpty IntVar[] edges) {
        return Constraints.acyclic(edges, true);
    }
}
