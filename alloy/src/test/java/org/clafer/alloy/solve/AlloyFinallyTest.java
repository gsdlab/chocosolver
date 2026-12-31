package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #339: Alloy {@code finally} must evaluate at the actual
 * final live state of its context (including when parent and child die together
 * and across the closing edge of a lasso) for both hard constraints and assertions.
 */
public class AlloyFinallyTest {

    private record CheckRun(int status, String output, List<Solution> witnesses) {
    }

    private static List<Solution> enumerate(String source, int traceLength, int limit) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
        var options = new AlloyBackend.Options(4, false, false, traceLength);
        var backend = new AlloyBackend(() -> ir, "finally.cfr", options);
        List<Solution> solutions = new ArrayList<>();
        try {
            backend.prepare();
            while (solutions.size() < limit) {
                var shown = backend.next(io);
                if (shown == null) break;
                solutions.add(shown.solution());
            }
            return solutions;
        } finally {
            backend.quit();
        }
    }

    private static CheckRun checkAssertions(String source, int traceLength) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
        var options = new AlloyBackend.Options(4, false, false, traceLength);
        var backend = new AlloyBackend(() -> ir, "finally.cfr", options);
        List<Solution> witnesses = new ArrayList<>();
        try {
            backend.prepare();
            int status = backend.checkStatus(io, null, shown -> witnesses.add(shown.solution()));
            return new CheckRun(status, out.toString(StandardCharsets.UTF_8), witnesses);
        } finally {
            backend.quit();
        }
    }

    private static String shortName(String uid) {
        int idx = uid.indexOf('_');
        return idx >= 0 ? uid.substring(idx + 1) : uid;
    }

    private static boolean hasClafer(ClaferModel state, String name) {
        return state.traverse().stream().anyMatch(c -> name.equals(c.localName()) || name.equals(shortName(c.uid())));
    }

    @Test(timeout = 60000)
    public void issue339ParentAndChildDyingTogetherHardConstraintAndAssertion() throws Exception {
        // Exact #339 hard-constraint reproducer: a, b, c alive at state 0, then a (and b) die forever.
        String hardUnsat = """
                a ?
                  b
                    c ?
                    [ finally no this.c ]
                [ initially some a.b.c ]
                [ X (G no a) ]
                """;
        assertEquals("Expected UNSAT when parent a and child b die together while c is present",
                List.of(), enumerate(hardUnsat, 3, 2));

        // Positive hard-constraint control: finally some this.c holds when c is present at death.
        String hardSat = """
                a ?
                  b
                    c ?
                    [ finally some this.c ]
                [ initially some a.b.c ]
                [ X (G no a) ]
                """;
        List<Solution> satSolutions = enumerate(hardSat, 3, 2);
        assertFalse("Expected SAT for positive control finally some this.c", satSolutions.isEmpty());

        // Exact #339 assertion reproducer: Alloy must return the forced trace as a counterexample.
        String assertFail = """
                a ?
                  b
                    c ?
                    assert [ finally no this.c ]
                [ initially some a.b.c ]
                [ X (G no a) ]
                """;
        CheckRun fail = checkAssertions(assertFail, 3);
        assertEquals(fail.output(), 2, fail.status());
        assertEquals(1, fail.witnesses().size());
        Solution.Trace trace = (Solution.Trace) fail.witnesses().getFirst();
        assertTrue("Expected a, b, c alive in state 0",
                hasClafer(trace.states().get(0), "a")
                        && hasClafer(trace.states().get(0), "b")
                        && hasClafer(trace.states().get(0), "c"));
        assertFalse("Expected a absent after state 0",
                hasClafer(trace.states().get(1), "a"));

        // Positive assertion control: assert [ finally some this.c ] holds.
        String assertHold = """
                a ?
                  b
                    c ?
                    assert [ finally some this.c ]
                [ initially some a.b.c ]
                [ X (G no a) ]
                """;
        CheckRun hold = checkAssertions(assertHold, 3);
        assertEquals(hold.output(), 0, hold.status());
        assertEquals(List.of(), hold.witnesses());
    }

    @Test(timeout = 60000)
    public void lifetimeEndAcrossLassoClosingEdgeIsEnforced() throws Exception {
        // Trace length 2: state 0 has no a, state 1 has a/b/c, and X (X (no a)) forces the lasso
        // closing edge 1 -> 0 so a and b die across the loop transition while c is present.
        String lassoHardUnsat = """
                a ?
                  b
                    c ?
                    [ finally no this.c ]
                [ initially no a ]
                [ initially X (some a.b.c) ]
                [ initially X (X (no a)) ]
                """;
        assertEquals("Expected UNSAT when b dies across lasso closing edge 1 -> 0 with c present",
                List.of(), enumerate(lassoHardUnsat, 2, 2));

        // Same model as assertion: must produce a 2-state counterexample looping back to state 0.
        String lassoAssertFail = """
                a ?
                  b
                    c ?
                    assert [ finally no this.c ]
                [ initially no a ]
                [ initially X (some a.b.c) ]
                [ initially X (X (no a)) ]
                """;
        CheckRun fail = checkAssertions(lassoAssertFail, 2);
        assertEquals(fail.output(), 2, fail.status());
        assertEquals(1, fail.witnesses().size());
        Solution.Trace trace = (Solution.Trace) fail.witnesses().getFirst();
        assertEquals(2, trace.states().size());
        assertEquals(0, trace.loopState());
        assertFalse(hasClafer(trace.states().get(0), "a"));
        assertTrue(hasClafer(trace.states().get(1), "c"));

        // Control where a/b/c stay alive in the self-loop 1 -> 1: b never dies, so finally is vacuous.
        String lassoNoDeath = """
                a ?
                  b
                    c ?
                    assert [ finally no this.c ]
                [ initially no a ]
                [ initially X (G (some a.b.c)) ]
                """;
        CheckRun hold = checkAssertions(lassoNoDeath, 2);
        assertEquals(hold.output(), 0, hold.status());
    }

    @Test(timeout = 60000)
    public void childDyingAloneNegatedFinallyCountingBarrierAndNestedInitially() throws Exception {
        // Child b dies while parent a stays alive.
        String childDiesAlone = """
                a
                  b ?
                    c ?
                    assert [ finally no this.c ]
                [ initially some a.b.c ]
                [ X (G no a.b) ]
                """;
        CheckRun childFail = checkAssertions(childDiesAlone, 3);
        assertEquals(childFail.output(), 2, childFail.status());

        // Signed negation !(finally some this.c) is equivalent to finally no this.c.
        String negatedHard = """
                a ?
                  b
                    c ?
                    [ !(finally some this.c) ]
                [ initially some a.b.c ]
                [ X (G no a) ]
                """;
        assertEquals(List.of(), enumerate(negatedHard, 3, 2));

        // Classical counting barrier: one d : D | !(finally (no root)) has a counterexample
        // because root never dies so finally (no root) is true and !(finally (no root)) is false.
        String countingBarrier = """
                D
                assert [ one d : D | !(finally (no root)) ]
                """;
        CheckRun barrier = checkAssertions(countingBarrier, 2);
        assertEquals(barrier.output(), 2, barrier.status());

        // Nested assert [ initially some this.c ] must fire when b is born at t = 1 (not only t = 0).
        String nestedInitially = """
                a ?
                  b
                    c ?
                    assert [ initially some this.c ]
                [ initially no a ]
                [ initially X (some a.b && no a.b.c) ]
                [ initially X (X (G no a)) ]
                """;
        CheckRun initFail = checkAssertions(nestedInitially, 3);
        assertEquals(initFail.output(), 2, initFail.status());

        // G (initially ...) inside a nested assertion while absent exercises the `some thisAlive` guard in appearsNow.
        String nestedGInitiallyWhileAbsent = """
                a ?
                  b
                    c ?
                    assert [ G (initially some this.c) ]
                [ initially no a ]
                [ initially X (some a.b && some a.b.c) ]
                [ initially X (X (G no a)) ]
                """;
        CheckRun initHold = checkAssertions(nestedGInitiallyWhileAbsent, 3);
        assertEquals(initHold.output(), 0, initHold.status());
    }

    @Test(timeout = 60000)
    public void classicalBarriersWithLetAndFilteredAggregatesPreserveAnchorSemantics() throws Exception {
        // Blocking cases from review: let inside one, value if-then-else, and FilteredAggregate
        // must evaluate retained anchors classically (not via signed pushNegations).
        assertEquals(List.of(), enumerate("""
                D
                [ one d : D | let p = (!(finally (no root))) in p ]
                """, 2, 2));

        assertEquals(List.of(), enumerate("""
                D
                c ?
                [ no c ]
                [ one d : D | let p = ((finally (some c)) => (some c)) in p ]
                """, 2, 2));

        assertEquals(List.of(), enumerate("""
                D
                [ one d : D | let p = (!(finally (no root))) in (X p) ]
                """, 2, 2));

        assertEquals(List.of(), enumerate("""
                n -> integer
                [ n = (if (let p = (!(finally (no root))) in p) then 1 else 2) ]
                [ n = 1 ]
                """, 2, 2));

        assertEquals(List.of(), enumerate("""
                A
                  n -> integer
                [ A.n = 1 ]
                [ (sum a : A where (let p = (!(finally (no root))) in p) | a.n) = 1 ]
                """, 2, 2));

        // FilteredAggregate definedness guard must remain active when a retained anchor filter holds classically.
        assertEquals(List.of(), enumerate("""
                A
                  n -> integer
                [ A.n = 0 ]
                [ (sum a : A where (finally (no root)) | 1 / a.n) = -1 ]
                """, 2, 2));

        // Nested assertion `initially` at t = 1 inside classical barriers with let / filtered aggregate.
        CheckRun nestedOneLet = checkAssertions("""
                D
                a
                  b
                    assert [ previous (some this) => (one d : D | let p = (!(initially (some this))) in p) ]
                """, 2);
        assertEquals(nestedOneLet.output(), 2, nestedOneLet.status());

        CheckRun nestedIteLet = checkAssertions("""
                a
                  b
                    n -> integer
                    assert [ previous (some this) => (this.n = (if (let p = (!(initially (some this))) in p) then 1 else 2)) ]
                [ a.b.n = 1 ]
                """, 2);
        assertEquals(nestedIteLet.output(), 2, nestedIteLet.status());

        CheckRun nestedFilterDef = checkAssertions("""
                A
                  n -> integer
                  assert [ previous (some this) => ((sum a : A where (initially (no this)) | 1 / a.n) = -1) ]
                [ A.n = 0 ]
                """, 2);
        assertEquals(nestedFilterDef.output(), 2, nestedFilterDef.status());

        // Parent+child co-death inside one and value if-then-else must evaluate finally classically.
        assertEquals(List.of(), enumerate("""
                D
                a ?
                  b
                    c ?
                    [ one d : D | finally no this.c ]
                [ initially some a.b.c ]
                [ X (G no a) ]
                """, 3, 2));

        assertEquals(List.of(), enumerate("""
                a ?
                  b
                    c ?
                    n -> integer
                    [ this.n = (if (finally no this.c) then 1 else 2) ]
                    [ this.n = 1 ]
                [ initially some a.b.c ]
                [ X (G no a) ]
                """, 3, 2));

        // FilteredAggregate domain with let over retained anchor must also stay classical.
        assertEquals(List.of(), enumerate("""
                A
                  n -> integer
                [ A.n = 1 ]
                [ (sum a : (let p = (!(finally (no root))) in (if p then A else (A -- A))) where (1 = 1) | a.n) = 1 ]
                """, 2, 2));

        // AlloyLet.defined over one/lone and value if-then-else must preserve classical raw mode
        // so let p = !(finally (no root)) stays false and does not spuriously demand 1 / a.n definedness.
        assertFalse(enumerate("""
                D
                A
                  n -> integer
                [ A.n = 0 ]
                [ one d : D | let p = (!(finally (no root))) in ((sum a : A where p | 1 / a.n) = 0) ]
                """, 2, 2).isEmpty());

        assertFalse(enumerate("""
                A
                  n -> integer
                [ A.n = 0 ]
                m -> integer
                [ m = (if (let p = (!(finally (no root))) in ((sum a : A where p | 1 / a.n) = 0)) then 1 else 2) ]
                [ m = 1 ]
                """, 2, 2).isEmpty());
    }

    @Test(timeout = 60000)
    public void multipleLifetimesCheckEachDeath() throws Exception {
        // Birth at t=0 (c present), death at t=1 (so t=0 is a death state!), rebirth at t=2 (c absent), stay alive.
        String firstDeathFails = """
                a ?
                  b
                    c ?
                    assert [ finally no this.c ]
                [ initially some a.b.c ]
                [ initially X (no a) ]
                [ initially X (X (G (some a.b && no a.b.c))) ]
                """;
        CheckRun fail = checkAssertions(firstDeathFails, 3);
        assertEquals(fail.output(), 2, fail.status());

        // Positive control: first death has no c, second lifetime never dies.
        String firstDeathHolds = """
                a ?
                  b
                    c ?
                    assert [ finally no this.c ]
                [ initially (some a.b && no a.b.c) ]
                [ initially X (no a) ]
                [ initially X (X (G (some a.b.c))) ]
                """;
        CheckRun hold = checkAssertions(firstDeathHolds, 3);
        assertEquals(hold.output(), 0, hold.status());
    }
}
