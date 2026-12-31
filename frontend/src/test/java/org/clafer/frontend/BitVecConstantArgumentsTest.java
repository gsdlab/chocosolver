package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class BitVecConstantArgumentsTest {
    @Test public void arithmeticArgumentsHaveTheSameIrAsLiterals() {
        for (String expression : List.of("8 + 7", "3 * 5", "31 / 2", "31 % 16", "17 - 2",
                "-(-15)", "18 + (-7 / 2)", "16 + (-7 % 2)", "18 - (7 / 2)",
                "(9223372036854775808 + 15) - 9223372036854775808")) {
            assertSameIr("extract(w, 15, 8)", "extract(w, " + expression + ", 2 * 4)");
        }
        for (String op : List.of("zext", "sext")) {
            assertSameIr(op + "(w, 64)", op + "(w, 8 * (9 - 1))");
            assertSameIr(op + "(w, 32)", op + "(w, 16 + 16)");
        }
    }

    @Test public void expandedLoopArgumentsAreConstants() {
        String source = """
                w -> bv32 = 0x12345678
                for i in 0..3
                    [ extract(w, i * 8 + 7, i * 8) != 0 ]
                """;
        String printed = explicit(source);
        for (int i = 0; i < 4; i++) {
            assertTrue(printed, printed.contains(
                    "extract(w.dref, " + (i * 8 + 7) + ", " + (i * 8) + ")"));
        }
    }

    @Test public void invalidConstantsHavePositionedDiagnostics() {
        for (String[] example : new String[][] {
            {"extract(w, 16 * 2, 0)", "out of bounds"},
            {"extract(w, 7, 2 * 4)", "out of bounds"},
            {"extract(w, 7, 1 - 2)", "out of bounds"},
            {"zext(w, 8 * 2)", "target width"},
            {"sext(w, 65536 + 1)", "target width"},
            {"extract(w, 1 / 0, 0)", "constant integer expression"},
            {"zext(w, 64 % (2 - 2))", "constant integer expression"},
            {"sext(w, n + 32)", "constant integer expression"},
            {"extract(w, bv8(7), 0)", "constant integer expression"}
        }) {
            var result = ToIr.toIr("w -> bv32\nn -> integer\n[ " + example[0] + " = 0 ]\n");
            assertFalse(example[0], result.diagnostics().isEmpty());
            var diagnostic = result.diagnostics().getFirst();
            assertEquals(diagnostic.toString(), 3, diagnostic.span().line());
            assertTrue(diagnostic.toString(), diagnostic.message().contains(example[1]));
            assertFalse(diagnostic.toString(), diagnostic.message().contains("[Bug]"));
        }
    }

    private static void assertSameIr(String literal, String arithmetic) {
        assertEquals(arithmetic, explicit("w -> bv32\n[ " + literal + " = 0 ]\n"),
                explicit("w -> bv32\n[ " + arithmetic + " = 0 ]\n"));
    }

    private static String explicit(String source) {
        var result = ToIr.toIr(source);
        assertEquals(source, List.of(), result.messages());
        return ExplicitPrinter.print(result.model(), false);
    }
}
