package org.clafer.alloy.solve;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.List;
import kodkod.engine.satlab.SATFactory;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloyStaticFinalityTest {
    private final Repl.Io quiet = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private Solution.Trace trace(String source) throws Exception {
        var ir = ToIr.toIr("//# OPTIONS --trace-length=3\n" + source);
        assertEquals(List.of(), ir.messages());
        // Check the base translation without Clafer's symmetry metadata as well.
        var plain = new AlloySession(SATFactory.get("sat4j"));
        plain.load(AlloyGenerator.generate(ir.model(), ir.scopes().orElseThrow().clafers(),
                3, true, false));
        plain.resolve();
        assertTrue("Base Alloy translation must be satisfiable", plain.next().isPresent());

        var backend = new AlloyBackend(() -> ir, "finality.cfr",
                new AlloyBackend.Options(4, true, false), new AlloySession(SATFactory.get("sat4j")));
        try {
            backend.prepare();
            var shown = backend.next(quiet);
            assertNotNull("Symmetry breaking must preserve the trace", shown);
            assertTrue(shown.solution() instanceof Solution.Trace);
            return (Solution.Trace) shown.solution();
        } finally {
            backend.quit();
        }
    }

    @Test(timeout = 60000) public void finalAbstractChildrenCanDieWithTheirConcreteOwner() throws Exception {
        for (String middle : List.of("", "abstract Mid : Box\n")) {
            var trace = trace("abstract final Box\n  final p ?\n" + middle
                    + "Owner ?\n  A : " + (middle.isEmpty() ? "Box" : "Mid") + " ?\n"
                    + "[ initially (some Owner && some Owner.A && some Owner.A.p) ]\n"
                    + "[ X (no Owner) ]\n");
            var owner = trace.states().getFirst().topLevel().getFirst();
            assertEquals(1, owner.children().size());
            assertEquals(1, owner.children().getFirst().children().size());
            assertTrue(trace.states().get(1).topLevel().isEmpty());
        }
    }

    @Test(timeout = 60000) public void finalReferencesCanDisappearWithTheirOwners() throws Exception {
        for (String declarations : List.of("abstract final Box -> integer\n",
                "abstract final Box\n  final p -> integer ?\n")) {
            var trace = trace(declarations + "Owner ?\n  A : Box ?\n"
                    + "[ initially (some Owner.A && Owner.A" + (declarations.contains("p ->") ? ".p" : "")
                    + " = 1) ]\n[ X (no Owner) ]\n");
            assertFalse(trace.states().getFirst().topLevel().isEmpty());
            assertTrue(trace.states().get(1).topLevel().isEmpty());
        }
    }

    @Test(timeout = 60000) public void staticAndMutableInstancesCanShareAnAbstractFinalType() throws Exception {
        var trace = trace("abstract final Box\n  final p ?\nfinal Fixed\n  A : Box\n"
                + "Owner ?\n  B : Box ?\n"
                + "[ initially (some Fixed.A.p && some Owner.B.p) ]\n[ X (no Owner) ]\n");
        assertEquals(2, trace.states().getFirst().topLevel().size());
        var remaining = trace.states().get(1).topLevel();
        assertEquals(1, remaining.size());
        assertEquals(1, remaining.getFirst().children().getFirst().children().size());
    }

    @Test(timeout = 60000) public void finalChildrenRemainStableWhileTheirParentLives() throws Exception {
        var ir = ToIr.toIr("abstract final Box\n  final p ?\nOwner ?\n  A : Box ?\n"
                + "[ initially (some Owner.A.p) ]\n[ X (some Owner.A && no Owner.A.p) ]\n");
        assertEquals(List.of(), ir.messages());
        var backend = new AlloyBackend(() -> ir, "finality.cfr",
                new AlloyBackend.Options(4, true, false, 3), new AlloySession(SATFactory.get("sat4j")));
        try {
            backend.prepare();
            assertNull("Finality must still apply within a parent's lifetime", backend.next(quiet));
        } finally {
            backend.quit();
        }
    }
}
