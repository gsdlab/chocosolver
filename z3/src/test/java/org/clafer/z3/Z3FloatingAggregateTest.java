package org.clafer.z3;

import java.util.List;
import java.util.Map;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.ToIr;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;
import static org.clafer.z3.Z3Options.TemporalObjectivePolicy.REJECT;

/** Binary64 semantics checks, independent of hosted-runner performance. */
@RunWith(Parameterized.class)
public class Z3FloatingAggregateTest {
    @Parameterized.Parameter public String name;
    @Parameterized.Parameter(1) public String source;

    @Parameterized.Parameters(name = "{0}") public static List<Object[]> cases() {
        return List.of(
                // In source order this sum is 1; in ascending numeric order it is 0.
                new Object[]{"sorted rounded sum", "a -> double = -1.0e16\nb -> double = 1.0e16\nc -> double = 1.0e0\n"
                        + "[ sum (a ++ b ++ c) = 0.0e0 && sum (c ++ b ++ a) = 0.0e0 ]\n"},
                new Object[]{"bag multiplicity", "x ->> double 2 = 3.0e0\n[ sum x = 6.0e0 && product x = 9.0e0 ]\n"
                        + "[ sum (x ++ x) = 12.0e0 && product (x ++ x) = 81.0e0 ]\n"},
                new Object[]{"empty identities", "x -> double ?\n[ no x && sum x = 0.0e0 && product x = 1.0e0 ]\n"},
                new Object[]{"integer promotion", "a -> double = 0.5e0\nb -> integer = 2\n[ sum (a ++ b) = 2.5e0 ]\n"},
                new Object[]{"literal collections", "[ sum (1.0e0 ++ 2.0e0) = 3.0e0 && product (2.0e0 ++ 3.0e0) = 6.0e0 ]\n"},
                new Object[]{"repeated literals", "[ sum (1.0e0 ++ 1.0e0) = 2.0e0 ]\n"},
                new Object[]{"set intersection", "a -> double = 2.0e0\nb -> double = 2.0e0\n[ sum (a.dref ** b.dref) = 2.0e0 ]\n"},
                // Active NaN propagates; inactive slots do not contribute their arbitrary value.
                new Object[]{"active NaN and inactive slots", "x -> double\ny -> double ?\n[ x != x && no y && sum (x ++ y) != sum x ]\n"},
                new Object[]{"negative zero", "x -> double = 0.0e0\ny -> double = -0.0e0\n[ 1.0e0 / product (x ++ y) < 0.0e0 ]\n"},
                new Object[]{"opposite infinities", "x -> double = -1.0e0 / 0.0e0\ny -> double = 1.0e0 / 0.0e0\n"
                        + "[ sum (x ++ y) != sum (x ++ y) ]\n"});
    }

    @Test(timeout = 120000) public void aggregatesFollowBinary64Semantics() throws Exception {
        var input = ToIr.toIr(ModelFiles.of("test.cfr", source), ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        // Symbolic binary64 multiplication can exceed ten seconds on hosted macOS.
        // Keep a bounded check without turning a semantics test into a speed test.
        var options = new Z3Options(Map.of(), null, null, 60000, 0, 10000,
                true, false, 256, 0, REJECT, 10000);
        try (var backend = new Z3Backend(input, options)) {
            // UNKNOWN and timeout still fail the test; only a decoded model passes.
            assertNotNull(name + "\n" + source, backend.nextInstance());
        }
    }
}
