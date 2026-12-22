package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

/** Regressions adapted from Sigil-Logic/clafer commits a13f1a4 and 08cf2c5. */
public class ReferenceTargetTest {
    private static String explicit(String source) {
        ToIr.Result result = ToIr.toIr(source);
        assertEquals(List.of(), result.messages());
        return ExplicitPrinter.print(result.model());
    }

    @Test public void closedArithmeticHasLiteralSemantics() {
        for (String[] pair : new String[][] {
            {"1 - 2", "-1"}, {"(-7) / 2", "-3"}, {"(-7) % 2", "-1"},
            {"(1 - 2) * (-(2 + 1))", "3"}, {"-(-1)", "1"},
            {"(9223372036854775807 + 1) - 9223372036854775807", "1"}
        }) {
            assertEquals(explicit("x -> (" + pair[1] + ")"),
                    explicit("x -> (" + pair[0] + ")"));
        }
    }

    @Test public void nestedTargetsRetainTheirValues() {
        assertEquals(explicit("x -> 1 ++ 6"), explicit("x -> (-(-1)) ++ (2 * 3)"));
        assertTrue(explicit("x -> (-1) ++ 1").contains("this.dref = -1"));
        assertTrue(explicit("x -> (-1.5) ++ 2.5").contains("-1.5"));
        assertTrue(explicit("x ->> (-1) ++ (2 * 3)").contains("->> int"));
    }

    @Test public void invalidArithmeticHasPositionedDiagnostics() {
        for (String target : List.of("1 / 0", "1 % 0", "y + 1", "1.5 + 1.5", "-(1 ++ 2)")) {
            var result = ToIr.toIr("y -> integer\nx -> (" + target + ")\n");
            assertFalse(target, result.diagnostics().isEmpty());
            for (Diagnostic diagnostic : result.diagnostics()) {
                assertEquals(2, diagnostic.span().line());
                assertTrue(diagnostic.toString(), diagnostic.span().column() >= 7);
                assertFalse(diagnostic.toString(), diagnostic.toString().contains("[Bug]"));
            }
        }
    }
}
