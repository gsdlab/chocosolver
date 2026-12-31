package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3IntegerQuantifierTest {
    private Z3Backend backend(String source, int length) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, new Z3Options(Map.of(), null, null, 15000, 0, 10000, true, false, 256, length));
    }

    private void sat(String source, int length, boolean expected) throws Exception {
        try (var b = backend(source, length)) { assertEquals(source, expected, b.nextSolution() != null); }
    }

    @Test public void singletonEqualityAndConjunctionGuardsCaptureTheInteger() throws Exception {
        for (int length : new int[]{0, 2}) {
            sat("x -> integer = 3\n[ all v : integer | x = v => v = 3 ]\n", length, true);
            sat("x -> integer = 3\n[ all v : integer | v = x => v = 4 ]\n", length, false);
            sat("x -> integer = 3\n[ all v : integer | (x = v && v < 3) => v = 4 ]\n", length, true);
            sat("x -> integer = 3\n[ all v : integer | (v < 4 && (v = x && v > 0)) => v = 4 ]\n", length, false);
            sat("x -> integer = 3\n[ !(all v : integer | x = v => v = 4) ]\n", length, true);
        }
    }

    @Test public void emptyAndMultipleValuesRemainVacuousInBothSigns() throws Exception {
        for (int length : new int[]{0, 2}) {
            for (String model : List.of("x -> integer ?\n[ no x ]\n", "x -> integer 2\n[ x = 1 ++ 2 ]\n")) {
                sat(model + "[ all v : integer | x = v => 1 = 0 ]\n", length, true);
                sat(model + "[ !(all v : integer | x = v => 1 = 0) ]\n", length, false);
            }
            sat("x ->> integer 2\n[ x = 3 ]\n[ all v : integer | x = v => v + v = 6 ]\n", length, true);
            sat("x ->> integer 2\n[ x = 3 ]\n[ all v : integer | x = v => v = 4 ]\n", length, false);
        }
    }

    @Test public void arithmeticEqualityCapturesTheCoercedValue() throws Exception {
        sat("x -> integer ?\n[ no x ]\n[ all v : integer | x + 0 = v => v = 0 ]\n", 0, true);
        sat("x -> integer ?\n[ no x ]\n[ all v : integer | x + 0 = v => v = 1 ]\n", 0, false);
        sat("x -> integer 2\n[ x = 1 ++ 2 ]\n[ all v : integer | x + 0 = v => v = 3 ]\n", 0, true);
    }

    @Test public void temporalCaptureUsesTheBindingStateAndPreservesCancellation() throws Exception {
        String model = "x -> integer\n[ initially (x = 1 && X (x = 2)) ]\n";
        sat(model + "[ initially (all v : integer | x = v => X (x = v + 1)) ]\n", 2, true);
        sat(model + "[ initially (all v : integer | x = v => X (x = v)) ]\n", 2, false);
        String death = "P ?\n  C ?\n    x -> integer\n"
                + "    [ all v : integer | x = v => X (1 = 0) ]\n"
                + "[ initially (some P.C && X no P) ]\n[ X G no P ]\n";
        sat(death, 2, true);
    }

    @Test public void issueCounterWorksForBoundedCheckingAndInduction() throws Exception {
        String counter = "final Counter\n  x -> integer := 0\n"
                + "  [ all v : integer | x = v => X (x = (if v < 2 then v + 1 else 0)) ]\n"
                + "  assert [ G (x >= 0 && x <= 2) ]\n";
        try (var b = backend(counter, 3)) {
            assertNotNull(b.nextTrace());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
            var result = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(result.toString(), Z3Backend.InductionStatus.PROVED, result.status());
        }
    }

    @Test public void outerBindingsAndInheritedIntegerReferencesRetainTheirTypes() throws Exception {
        sat("abstract T -> integer\nx : T = 3\n"
                + "[ all head : x | all v : integer | head = v => v = 3 ]\n", 0, true);
        sat("x -> integer = 3\n[ let old = x.dref in all v : integer | old = v => v = 3 ]\n", 0, true);
        sat("x -> integer = 3\n[ let v = 4 in all v : integer | x = v => v = 3 ]\n", 0, true);
    }

    private void rejected(String source) throws Exception {
        try (var ignored = backend(source, 0)) { fail("Expected unsupported primitive quantifier: " + source); }
        catch (UnsupportedModel e) {
            assertTrue(e.getMessage(), e.getMessage().contains("quantification over primitive domain"));
            assertTrue(e.getMessage(), e.getMessage().contains("let v = <expr>.dref in"));
            assertTrue(e.getMessage(), e.getMessage().contains("defined for every value"));
            assertTrue(e.span().line() > 0);
            assertTrue(e.span().column() > 0);
        }
    }

    @Test public void strictDefinednessAndOccurrenceSensitiveBodiesFailClosed() throws Exception {
        rejected("x -> integer = 1\n[ all v : integer | x = v => 1 / v = 1 ]\n");
        rejected("x -> integer = 1\n[ all v : integer | (x = v && 1 / v = 1) => v = 1 ]\n");
        rejected("x -> integer ?\n[ no x ]\n[ all v : integer | x = v => 1 / 0 = 0 ]\n");
        rejected("x -> integer = 1\n[ all v : integer | 1 / 0 = v => v = 1 ]\n");
        rejected("x ->> integer 2\n[ x = 1 ]\n[ all v : integer | x = v => sum v = 1 ]\n");
        rejected("x -> integer = 1\n[ all v : integer | v + x = v => v = 1 ]\n");
    }

    @Test public void unsupportedPrimitiveQuantifiersHavePositionedAdvice() throws Exception {
        rejected("[ all v : integer | v = v ]\n");
        rejected("[ some v : integer | v = 1 ]\n");
        rejected("[ all v : real | v = v ]\n");
        rejected("[ all a; b : integer | a = b => a = b ]\n");
        rejected("P ?\n  [ all v : integer | v = v ]\n[ no P ]\n");
        rejected("assert [ all v : integer | v = v ]\n");
    }

    @Test public void filteredAggregateBindersShadowOuterLocals() throws Exception {
        // Inner filtered-aggregate binder m : VM (decimal) must shadow outer m : Host (integer)
        // so the integer quantifier does not inherit the outer integer type and unsoundly rewrite.
        rejected("""
                Host ->> integer 2 = 5
                VM ->> decimal 2 = 2.5
                [ all m : Host | (sum m : VM where (all v : integer | m = v => 1 = 0) | 1) = 2 ]
                """);
        // Conversely, shadowing an outer decimal binder with an integer-referenced domain works.
        sat("""
                Host ->> decimal 2 = 2.5
                VM ->> integer 2 = 5
                [ all m : Host | (sum m : VM where (all v : integer | m = v => v = 5) | 1) = 2 ]
                """, 0, true);
    }

    @Test public void sameNamedNestedClafersKeepDistinctIrUids() throws Exception {
        // ToIr disambiguates nested clafers into unique UIDs before IntegerQuantifiers runs.
        sat("""
                A
                  x -> integer = 3
                B
                  x -> decimal = 2.5
                [ all v : integer | A.x = v => v = 3 ]
                """, 0, true);
        rejected("""
                A
                  x -> integer = 3
                B
                  x -> decimal = 2.5
                [ all v : integer | B.x = v => v = 3 ]
                """);
        rejected("""
                B
                  x -> decimal = 2.5
                A
                  x -> integer = 3
                [ all v : integer | B.x = v => v = 3 ]
                """);
    }
}
