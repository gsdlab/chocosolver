package org.clafer.alloy.solve;

import edu.mit.csail.sdg.alloy4.A4Reporter;
import edu.mit.csail.sdg.ast.Sig;
import edu.mit.csail.sdg.parser.CompUtil;
import edu.mit.csail.sdg.translator.A4Options;
import edu.mit.csail.sdg.translator.A4TupleSet;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge.SymmetryMetadata;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import kodkod.engine.satlab.SATFactory;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloySymmetryScopeTest {
    private Set<List<Integer>> instances(String model, boolean symmetry) throws Exception {
        var world = CompUtil.parseEverything_fromString(A4Reporter.NOP, model);
        var options = new A4Options();
        options.solver = SATFactory.get("sat4j");
        var solution = AlloySymmetryBridge.execute(A4Reporter.NOP, world.getAllReachableSigs(),
                world.getAllCommands().get(0), options,
                symmetry ? new SymmetryMetadata(Map.of()) : null, List.of());
        Set<List<Integer>> counts = new HashSet<>();
        int enumerated = 0;
        while (solution.satisfiable()) {
            var sizes = new ArrayList<Integer>();
            for (Sig sig : world.getAllReachableSigs()) {
                if (!sig.builtin) sizes.add(((A4TupleSet) solution.eval(sig)).size());
            }
            counts.add(sizes);
            assertTrue("Unexpectedly many instances", ++enumerated <= 200);
            solution = solution.next();
        }
        return counts;
    }

    @Test(timeout = 60000) public void inheritedScopesPreserveAllCardinalityChoices() throws Exception {
        String hierarchy = "abstract sig Parent {}\nsig A, B extends Parent {}\n";
        for (String model : List.of(
                hierarchy + "run {} for 3 but 2 Parent",
                hierarchy + "run {} for 1 but 4 Parent",
                hierarchy + "run {} for 1 but 4 Parent, 2 A",
                hierarchy + "run {} for 1 but exactly 4 Parent",
                hierarchy + "run {}",
                "abstract sig Parent {}\nabstract sig Middle extends Parent {}\n"
                        + "sig A, B extends Middle {}\nsig C extends Parent {}\n"
                        + "run {} for 1 but 6 Parent, 4 Middle, 2 C")) {
            Set<List<Integer>> expected = instances(model, false);
            assertFalse(model, expected.isEmpty());
            assertEquals(model, expected, instances(model, true));
        }
    }

    @Test(timeout = 60000) public void sessionDoesNotLoseWitnessBeyondTheGlobalScope() throws Exception {
        AlloySession session = new AlloySession(SATFactory.get("sat4j"));
        session.load("""
                abstract sig Parent {}
                sig A, B extends Parent {}
                run { #A = 4 and no B } for 3 but 6 Parent, 5 Int
                """, new SymmetryMetadata(Map.of()));
        session.resolve();
        assertTrue(session.next().isPresent());
        assertTrue(session.next().isEmpty());
    }
}
