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
}
