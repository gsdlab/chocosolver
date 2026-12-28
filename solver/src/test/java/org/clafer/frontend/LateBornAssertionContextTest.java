package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/** Initially observes the assertion owner's birth, including after state zero. */
public class LateBornAssertionContextTest {

    @Test
    public void falseAssertionsHaveCounterexamplesAtTheOwnersBirth() throws Exception {
        for (String child : List.of("c", "this_", "this__")) {
            check(model(child, "initially no this." + child), child, false);
        }
        for (String binder : List.of("q", "this_", "this__")) {
            check(model("c", "initially (all " + binder + " : this.c | "
                    + binder + ".parent != this)"), "c", false);
        }
        for (String body : List.of(
                "all this_ : this.c | all this__ : this.c | this__.parent != this",
                "let this_ = this in no this_.c",
                "(sum this_ : this.c where this_.parent = this | 1) = 0")) {
            check(model("c", "initially (" + body + ")"), "c", false);
        }
    }

    @Test
    public void validBirthPropertiesAndAbsentOwnersRemainValid() throws Exception {
        for (String binder : List.of("q", "this_", "this__")) {
            check(model("this_", "initially (all " + binder + " : this.this_ | "
                    + binder + ".parent = this)"), "this_", true);
        }
        check(model("c", "initially (let this_ = this in some this_.parent)"), "c", true);
        check(model("this_", "initially no this.this_") + "[ G no a ]\n", "this_", true);
    }

    @Test
    public void userQuantifiersAtTopLevelKeepTheRootContext() throws Exception {
        for (String binder : List.of("q", "this_", "this__", "this_1")) {
            check("a ?\n  b\n    c ?\n[ initially no a ]\nassert [ all " + binder
                    + " : a.b | initially no " + binder + ".c ]\n", "c", true);
        }
    }

    private static String model(String child, String property) {
        return "a ?\n  b\n    " + child + " ?\n    assert [ " + property + " ]\n[ initially no a ]\n";
    }

    private static Repl.Io quiet() {
        var out = new PrintStream(OutputStream.nullOutputStream());
        return new Repl.Io(null, out, out);
    }

    private static void check(String source, String child, boolean holds) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        assertEquals(1, input.model().assertions().size());
        var options = new Z3Options(Map.of(), BigInteger.valueOf(-16), BigInteger.valueOf(15),
                10000, 0, 10000, true, false, 256, 3);
        try (var backend = new Z3Backend(input, options)) {
            assertNotNull("The model must have a trace", backend.nextSolution());
            var results = backend.checkAssertions();
            assertEquals(1, results.size());
            assertEquals(source, holds ? Z3Backend.AssertionStatus.HOLDS
                    : Z3Backend.AssertionStatus.COUNTEREXAMPLE, results.getFirst().status());
            if (!holds) checkBirthCounterexample(results.getFirst().witness(), child);
        }
        var backend = new AlloyBackend(() -> input, "model.cfr", new AlloyBackend.Options(3, false, false));
        backend.start(quiet());
        assertNotNull("The model must have a trace", backend.next(quiet()));
        var witnesses = new ArrayList<Solution>();
        int status = backend.checkStatus(quiet(), null, shown -> witnesses.add(shown.solution()));
        assertEquals(source, holds ? 0 : 2, status);
        assertEquals(holds ? 0 : 1, witnesses.size());
        witnesses.forEach(witness -> checkBirthCounterexample(witness, child));
    }

    private static void checkBirthCounterexample(Solution witness, String childName) {
        assertTrue(witness instanceof Solution.Trace);
        var trace = (Solution.Trace) witness;
        var states = trace.states();
        assertTrue("The root is absent initially", states.getFirst().topLevel().isEmpty());
        assertTrue(trace.loopState() >= 0 && trace.loopState() < states.size());
        Set<ClaferModel.Id> previous = Set.of();
        boolean falsifiesAtBirth = false;
        // Include the lasso's closing edge, which can begin another lifetime.
        for (int step = 0; step <= states.size(); step++) {
            var state = states.get(step == states.size() ? trace.loopState() : step);
            assertTrue(state.topLevel().size() <= 1);
            var present = new HashSet<ClaferModel.Id>();
            for (var root : state.topLevel()) {
                assertEquals("a", root.uid());
                assertEquals(1, root.children().size());
                var owner = root.children().getFirst();
                assertEquals("b", owner.uid());
                assertNotNull(owner.identity());
                assertTrue(present.add(owner.identity()));
                assertTrue(owner.children().size() <= 1);
                for (var child : owner.children()) {
                    assertEquals(childName, child.uid());
                    assertTrue(child.children().isEmpty());
                }
                falsifiesAtBirth |= !previous.contains(owner.identity()) && !owner.children().isEmpty();
            }
            previous = present;
        }
        assertTrue("A counterexample needs an owner born with its child already present", falsifiesAtBirth);
    }
}
