package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class ContextualResolutionScalingTest {

    @Test(timeout = 15000)
    public void nestedConditionalsAndCapturedLetsScale() {
        for (boolean captured : new boolean[]{false, true}) {
            for (int depth : new int[]{8, 24, 48}) {
                var inferred = ToIr.toIr(conditionalSource(depth, captured, false));
                var explicit = ToIr.toIr(conditionalSource(depth, captured, true));
                assertEquals(List.of(), inferred.messages());
                assertEquals(List.of(), explicit.messages());
                assertEquals(ExplicitPrinter.print(explicit.model(), false),
                        ExplicitPrinter.print(inferred.model(), false));
            }
        }
    }

    @Test(timeout = 15000)
    public void invalidNestedCastsStillProduceDiagnosticsPromptly() {
        for (boolean captured : new boolean[]{false, true}) {
            for (int depth : new int[]{8, 12, 24}) {
                String expression = "(n ^ 1)";
                for (int i = 0; i < depth; i++) {
                    expression = captured
                            ? "(x ^ (let v" + i + " = x in bv8(toUInt(" + expression + "))))"
                            : "(x ^ bv8(toUInt(" + expression + ")))";
                }
                String source = "x -> bv8\nn -> integer\n[ x = " + expression + " ]\n";
                var result = ToIr.toIr(source);
                assertFalse(result.messages().toString(), result.messages().isEmpty());
                int invalid = source.indexOf("n ^ 1");
                int column = invalid - source.lastIndexOf('\n', invalid);
                assertTrue(result.messages().toString(), result.messages().stream()
                        .anyMatch(m -> m.startsWith("3:" + column + ": Function '^' cannot be performed on")));
            }
        }
    }

    private static String conditionalSource(int depth, boolean captured, boolean typed) {
        String expression = "1";
        for (int i = 0; i < depth; i++) {
            String variable = captured ? "v" + i : "x";
            // Only the conditional needs grouping: redundant parentheses around the xor
            // add parser stack frames at every level without changing the resolver's tree.
            expression = "(if " + variable + " = " + expression + " then "
                    + (typed ? "bv8(1)" : "1") + " else " + (typed ? "bv8(2)" : "2") + ") ^ 1";
            if (captured) expression = "(let " + variable + " = x in " + expression + ")";
        }
        return "x -> bv8\n[ x = " + expression + " ]\n";
    }
}
