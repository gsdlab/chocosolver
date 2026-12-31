package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

/** Regressions adapted from Sigil-Logic/clafer commits a13f1a4 and 08cf2c5. */
public class ReferenceTargetTest {
    @Test public void setTargetsKeepReferenceInstances() {
        for (String primitive : List.of("integer", "bv8")) {
            String declarations = "abstract A -> " + primitive + "\nw : A\nv : A\n";
            for (String target : List.of("A -- v", "w ** w", "(A -- v) ** (w ++ v)",
                    "(w ++ v) -- v", "(A -- v) ++ (w ** w)")) {
                String printed = explicit(declarations + "r -> " + target + " ?\n");
                assertTrue(printed, printed.contains("this.dref in"));
                assertFalse(printed, printed.contains("A.dref"));
                assertFalse(printed, printed.contains("w.dref"));
                assertFalse(printed, printed.contains("v.dref"));
            }
        }
    }

    @Test public void constraintCoercionsArePreserved() {
        String declarations = "abstract A -> integer\nw : A\nv : A\n";
        String constraint = explicit(declarations + "[ some (w -- v) ]\n");
        assertTrue(constraint, constraint.contains("w.dref -- v.dref"));
    }

    @Test public void disjointObjectTargetsDoNotFallBackToReferencedValues() {
        for (String referencedType : List.of("integer", "bv8", "B")) {
            String declarations = "abstract B\nabstract A -> " + referencedType + "\nw : A\nv : A\n";
            for (String target : List.of("w ** v", "w -- v", "(w ** v) ++ w")) {
                var result = ToIr.toIr(declarations + "r -> " + target + " ?\n");
                assertEquals(target, 1, result.diagnostics().size());
                var diagnostic = result.diagnostics().getFirst();
                assertEquals(5, diagnostic.span().line());
                assertTrue(diagnostic.toString(), diagnostic.toString().contains(
                        "object types in a reference target must be compatible without dereferencing"));
            }
        }
    }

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

    /**
     * The frozen compiler put alive_ functions in reference field bounds (#271).
     * Keep the raw capture and compare all other output exactly; backend tests
     * independently check the exact target membership in static and temporal models.
     */
    static String correctedAlloyReference(String text) {
        for (String[] target : new String[][] {
            {"nonZero", "Int - 0", "Int"},
            {"onlyAlice", "alive_Alice & alive_Person", "Alice"},
            {"exceptElla", "alive_Person - alive_Ella", "Person"}
        }) {
            String name = target[0];
            String cardinality = "always (this in alive_" + name + " implies (one this.@" + name + "_ref))";
            text = text.replace(name + "_ref : set " + target[1], name + "_ref : set " + target[2])
                    .replace(cardinality, cardinality + "\n  always (this in alive_" + name
                            + " implies (this.@" + name + "_ref in (" + target[1] + ")))");
        }
        return text;
    }
}
