package org.clafer.z3;

import java.util.ArrayList;
import java.util.List;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Solution;
import org.clafer.ig.ClaferModel.Clafer;
import org.junit.Test;
import static org.junit.Assert.*;

/** Regression for #299: visible grids and temporal identity traces are different quotients. */
public class SharedAbstractTraceTest {
    private static final String PHASE = "//# OPTIONS --tl=2\nxor phase\n  initial start --> goal\n  goal --> goal\n";
    private static final String SHARED = "abstract Row\n  c[2] ?\nfinal r[2] : Row\n";
    private static final String INLINE = "final r[2]\n  c[2] ?\n";
    private static final String RULES = "[ phase.start => #r[*].c[*] = 1 ]\n"
            + "[ phase.goal => r[0].c[0] && no r[0].c[1] && no r[1].c[0] && no r[1].c[1] ]\n";

    private static List<Solution.Trace> traces(String declarations, String extra) throws Exception {
        var input = ToIr.toIr(PHASE + declarations + RULES + extra);
        assertEquals(List.of(), input.messages());
        List<Solution.Trace> traces = new ArrayList<>();
        try (var backend = new Z3Backend(input)) {
            Solution.Trace trace;
            while ((trace = backend.nextTrace()) != null) {
                traces.add(trace);
                assertTrue("Unexpected unbounded enumeration", traces.size() <= 10);
            }
        }
        return traces;
    }

    private static Clafer cell(Solution.Trace trace, int tick, String row, String cell) {
        return trace.states().get(tick).topLevel().stream().filter(c -> c.uid().equals(row))
                .flatMap(c -> c.children().stream()).filter(c -> c.uid().equals(cell)).findFirst().orElse(null);
    }

    @Test public void fifthTraceReplacesAnIdentityUnderTheSameParent() throws Exception {
        var traces = traces(SHARED, "");
        assertEquals(5, traces.size());
        int preserved = 0, replaced = 0;
        for (var trace : traces) {
            var before = cell(trace, 0, "r_0", "c_0");
            var after = cell(trace, 1, "r_0", "c_0");
            assertNotNull(after);
            if (before != null) {
                if (before.id().equals(after.id())) preserved++;
                else replaced++;
            }
            var otherParent = cell(trace, 0, "r_1", "c_0");
            if (otherParent != null) assertNotEquals("Identities cannot migrate between parents",
                    otherParent.id(), after.id());
        }
        assertEquals(1, preserved);
        assertEquals(1, replaced);
    }

    @Test public void inlineScopesAndExplicitStabilityBothGiveFourTraces() throws Exception {
        assertEquals(4, traces(INLINE, "").size());
        assertEquals(4, traces(SHARED,
                "[ initially (all old : r[0].c[0] | X (some r[0].c[0] => r[0].c[0] = old)) ]\n").size());
    }
}
