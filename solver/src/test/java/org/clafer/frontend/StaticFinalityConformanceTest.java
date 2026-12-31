package org.clafer.frontend;

import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.alloy.solve.AlloySession;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/** Observable finality and lifetime boundaries, independently solved by Alloy and Z3. */
public class StaticFinalityConformanceTest {
    private static void feasible(String source, boolean expected) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(source, List.of(), input.messages());
        var alloy = new AlloySession();
        alloy.load(AlloyGenerator.generate(input.model(), input.scopes().orElseThrow().clafers(), 4, false, false));
        alloy.resolve();
        assertEquals("Alloy: " + source, expected, alloy.next().isPresent());
        try (var z3 = new Z3Backend(input, Z3Options.DEFAULT.withTraceLength(4))) {
            assertEquals("Z3: " + source, expected, z3.nextTrace() != null);
        }
    }

    @Test(timeout = 60000) public void staticPresenceAndReferencesStayFixed() throws Exception {
        feasible("final feature ?\n[ no feature ]\n", true);
        feasible("final feature ?\n[ initially (some feature && X (no feature)) ]\n", false);
        feasible("final q -> integer ?\n[ no q ]\n", true);
        feasible("final q -> integer ?\n[ initially (q = 0 && X (q = 1)) ]\n", false);
        feasible("Target 2\nfinal chosen -> Target\n"
                + "[ initially (let old = chosen.dref in X (chosen.dref != old)) ]\n", false);
    }

    @Test(timeout = 60000) public void dynamicParentCanResetFinalChildren() throws Exception {
        String declarations = "container ?\n  final child ?\n";
        feasible(declarations + "[ initially (some container.child && X (some container && no container.child)) ]\n", false);
        feasible(declarations + "[ initially (some container.child && X (no container && X (some container && no container.child))) ]\n", true);
    }

    @Test(timeout = 60000) public void mixedInheritedReferencesPreservePerLifetimeStability() throws Exception {
        String declarations = "abstract finalref Ref -> integer\nfinal fixed : Ref\nchanging : Ref ?\n";
        feasible(declarations + "[ initially (fixed = 0 && X (fixed = 1)) ]\n", false);
        feasible(declarations + "[ initially (changing = 0 && X (changing = 1)) ]\n", false);
        feasible(declarations + "[ initially (changing = 0 && X (no changing && X (changing = 1 && X (no changing)))) ]\n", true);
        feasible("abstract Ref -> integer\nfinal fixed : Ref\nchanging : Ref ?\n"
                + "[ initially (fixed = 0 && X (fixed = 1)) ]\n", false);
    }

    @Test(timeout = 60000) public void finaltargetAndUserPastConstraintsRemainEffective() throws Exception {
        feasible("Target\nfinaltarget r -> Target ?\n[ initially (no r && X (some r)) ]\n", false);
        feasible("final feature ?\n[ previous (some feature) ]\n", false);
    }
}
