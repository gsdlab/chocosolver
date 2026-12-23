package org.clafer.frontend;

import java.util.List;
import java.util.stream.IntStream;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

public class CardinalityResolutionTest {

    private static List<String> errors(String source) {
        return ToIr.toIr(source).diagnostics().stream().map(Diagnostic::toString).toList();
    }

    @Test(timeout = 5000)
    public void sumsOfCardinalitiesDoNotMultiplyPresenceAlternatives() {
        List<String> names = IntStream.range(0, 32).mapToObj(i -> "f" + i).toList();
        String declarations = String.join("\n", names.stream().map(n -> n + " ?").toList());
        String counts = String.join(" + ", names.stream().map(n -> "#" + n).toList());
        assertEquals(List.of(), errors(declarations + "\n[ " + counts + " = 1 ]\n"));
    }

    @Test
    public void cardinalityRetainsSetsNumbersReferencesAndRoot() {
        for (String source : List.of(
                "a ?\n[ #a <= 1 ]\n",
                "a -> integer ?\n[ #a <= 1 ]\n",
                "a -> integer 2\n[ #a = 2 ]\n",
                "[ #(1 ++ 2) = 2 ]\n",
                "[ #noclafer = 0 ]\n",
                "[ #root = 1 ]\n")) {
            assertEquals(source, List.of(), errors(source));
        }
    }

    @Test
    public void explicitBooleanIsNotACardinalityOperand() {
        List<String> diagnostics = errors("a ?\n[ #(some a) = 1 ]\n");
        assertEquals(1, diagnostics.size());
        assertTrue(diagnostics.getFirst(), diagnostics.getFirst().contains("TBoolean"));
    }
}
