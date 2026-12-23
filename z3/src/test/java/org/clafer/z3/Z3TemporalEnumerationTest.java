package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.ToIr;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.clafer.z3.Z3Options.TemporalObjectivePolicy.*;

public class Z3TemporalEnumerationTest {
    private Z3Backend backend(String source, int length, Map<String, Long> scopes,
                              Z3Options.TemporalObjectivePolicy policy) throws Exception {
        return new Z3Backend(ToIr.toIr(source), new Z3Options(scopes, null, null, 10000, 0, 10000,
                true, false, 256, length, policy, 10000));
    }
    private int count(String source, int length, Map<String, Long> scopes) throws Exception {
        try (var b = backend(source, length, scopes, REJECT)) {
            int count = 0;
            while (b.nextTrace() != null) assertTrue(++count < 100);
            return count;
        }
    }
    @Test public void constantAndPeriodicWordsDoNotRepeatForOtherLoopChoices() throws Exception {
        for (int length : List.of(1, 3, 5)) assertEquals(1, count("A\n[ G some A ]\n", length, Map.of()));
        assertEquals(2, count("A ?\n[ G ((some A) <=> X no A) ]\n", 4, Map.of()));
        assertEquals(1, count("A ?\n[ initially (some A && X no A && X X G some A) ]\n", 4, Map.of()));
    }
    @Test public void identityRenamingIsSharedAcrossStates() throws Exception {
        // Constant identity, one replacement followed by permanence, and alternating identities.
        assertEquals(3, count("A\n[ G some A ]\n", 2, Map.of("A", 2L)));
        assertEquals(3, count("final A 2\n  final B ?\n[ G some A ]\n", 3, Map.of()));
    }
    @Test public void paretoTiesUseTheSameBehaviorEquality() throws Exception {
        for (var policy : List.of(INITIAL, WORST)) {
            String source = "final A 2\n  final B ?\n[ G some A ]\n<< minimize #A >>\n";
            try (var b = backend(source, 3, Map.of(), policy)) {
                var batch = b.nextParetoBatch(); assertNotNull(batch);
                int count = 0;
                while (batch.nextTrace() != null) assertTrue(++count <= 3);
                assertEquals(3, count); assertNull(b.nextParetoBatch());
            }
        }
    }
    @Test public void sharedAbstractTemporalLanesAvoidRedundantSiblingSwaps() throws Exception {
        // Two concrete subclafers inheriting 8 optional bits from a shared abstract parent:
        // each bit has global scope 2, giving 2 candidate sibling slots per lane.
        // Without first-appearance sibling ordering, proving uniqueness exhausts 2^16 swaps.
        StringBuilder sb = new StringBuilder();
        sb.append("xor tick\n  initial t0 --> t1\n  t1 --> t2\n  t2 --> t2\n");
        sb.append("abstract final Lane\n");
        for (int k = 0; k < 8; k++) sb.append("  b").append(k).append(" ?\n");
        for (int k = 0; k < 8; k++) sb.append("  [ tick.t0 => ((X b").append(k).append(") <=> !b").append(k).append(") ]\n");
        for (int k = 0; k < 8; k++) sb.append("  [ tick.t1 => ((X b").append(k).append(") <=> b").append(k).append(") ]\n");
        for (int k = 0; k < 8; k++) sb.append("  [ tick.t2 => ((X b").append(k).append(") <=> b").append(k).append(") ]\n");
        sb.append("final L0 : Lane\n");
        for (int k = 0; k < 8; k++) sb.append("  [ tick.t0 => ").append(k % 2 == 0 ? "b" : "!b").append(k).append(" ]\n");
        sb.append("final L1 : Lane\n");
        for (int k = 0; k < 8; k++) sb.append("  [ tick.t0 => ").append(k % 2 == 1 ? "b" : "!b").append(k).append(" ]\n");
        assertEquals(1, count(sb.toString(), 3, Map.of()));
    }
    @Test public void siblingSlotOrderPreservesIdentityReplacementAndForks() throws Exception {
        // An optional 0..1 clafer with scope 2 that appears at t=0, disappears at t=1,
        // and reappears at t=2 admits two distinct identity behaviors:
        // (1) same identity reused at t=2, and (2) fresh identity created at t=2.
        String source = "xor tick\n  initial t0 --> t1\n  t1 --> t2\n  t2 --> t2\n"
                + "A ?\n"
                + "[ tick.t0 => some A ]\n"
                + "[ tick.t1 => no A ]\n"
                + "[ tick.t2 => some A ]\n";
        assertEquals(2, count(source, 3, Map.of("A", 2L)));
        // Forking at state 2 from the first trace must still reach the other identity choice.
        try (var b = backend(source, 3, Map.of("A", 2L), REJECT)) {
            assertNotNull(b.nextTrace());
            assertNotNull(b.forkTrace(2));
            assertNull(b.forkTrace(2));
        }
    }
}
