package org.clafer.z3;

import com.microsoft.z3.Context;
import java.util.*;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class SlotAllocatorTest {
    private Ir.Model model(String source) {
        var parsed = ExplicitParser.parse(source);
        assertEquals(parsed.diagnostics().toString(), List.of(), parsed.diagnostics());
        return parsed.model();
    }

    private Map<String, Integer> allocation(String source, Map<String, Long> bounds, boolean temporal, int limit) {
        try (var ctx = new Context()) {
            var slots = new SlotAllocator(ctx, model(source), new Scopes(bounds, -128, 127, 16, 0),
                    new Z3Options(Map.of(), null, null, 0, 0, limit, false, false), temporal, 0, null, Set.of());
            Map<String, Integer> sizes = new HashMap<>();
            slots.declarations.forEach((name, decl) -> sizes.put(name, slots.extent(decl).size()));
            return sizes;
        }
    }

    @Test public void setTargetsBoundSiblingsButBagTargetsDoNot() {
        String source = "0..* Target 2..2 {}\n0..* R -> Target 0..* {}\n";
        assertEquals(Map.of("Target", 2, "R", 2), allocation(source, Map.of("Target", 2L, "R", 100000L), false, 10));
        assertEquals(Map.of("Target", 2, "R", 6), allocation(source.replace("->", "->>"), Map.of("Target", 2L, "R", 6L), false, 10));
        for (String arrow : List.of("->", "->>"))
            assertEquals(Map.of("Target", 0, "R", 0), allocation(source.replace("->", arrow), Map.of("Target", 0L, "R", 100000L), false, 10));
    }

    @Test public void targetCapacityAppliesPerParentAndInheritedScopesStillApply() {
        String source = "0..* Target 2..2 {}\n0..* P 3..3 { 0..* R -> Target 0..* {} }\n";
        assertEquals(Map.of("Target", 2, "P", 3, "R", 6), allocation(source, Map.of("Target", 2L, "P", 3L, "R", 6L), false, 20));
        String inherited = "abstract 0..* T 0..* {}\n0..* A : T 0..* {}\n";
        assertEquals(Map.of("T", 2, "A", 2), allocation(inherited, Map.of("T", 2L, "A", 100000L), false, 10));
        String key = "0..* Target 1..1 {}\nabstract 0..* T -> Target 0..* {}\n0..* A : T 0..* {}\n";
        assertEquals(Map.of("Target", 1, "T", 1, "A", 1), allocation(key, Map.of("Target", 1L, "T", 6L, "A", 6L), false, 10));
    }

    @Test public void temporalIdentitiesAndExplicitAtomPositionsKeepTheirLayouts() {
        String source = "0..* Target 1..1 {}\n0..* R -> Target 0..1 {}\n";
        assertEquals(Map.of("Target", 1, "R", 2), allocation(source, Map.of("Target", 1L, "R", 2L), true, 10));
        String pinned = "0..* Target 1..1 {}\n0..* R -> Target 0..* {}\n[({[5]} :: R) in R]\n";
        assertEquals(Map.of("Target", 1, "R", 6), allocation(pinned, Map.of("Target", 1L, "R", 6L), false, 10));
    }

    @Test public void smallerDomainsDoNotRelaxRequiredCardinalities() throws Exception {
        try (var backend = new Z3Backend(ToIr.toIr("Target 2\nR -> Target 3\n"))) {
            assertNull(backend.nextInstance());
        }
        try (var backend = new Z3Backend(ToIr.toIr("Target 2\nP 3\n  R -> Target 2\n"))) {
            assertEquals(11, backend.nextInstance().model().traverse().size());
            assertNull(backend.nextInstance());
        }
    }

    @Test public void preflightReportsExactTotalAndLargestContributorsWithoutOverflow() {
        String source = "0..* P 0..* { 0..* C 0..* {} }\n";
        var error = assertThrows(IllegalArgumentException.class,
                () -> allocation(source, Map.of("P", 3L, "C", 4L), false, 10));
        assertTrue(error.getMessage(), error.getMessage().contains("needs 15 candidate slots"));
        assertTrue(error.getMessage(), error.getMessage().contains("C=12, P=3"));
        assertTrue(error.getMessage(), error.getMessage().contains("--z3-max-slots to at least 15"));
        error = assertThrows(IllegalArgumentException.class,
                () -> allocation(source, Map.of("P", Long.MAX_VALUE, "C", Long.MAX_VALUE), false, 10));
        var n = java.math.BigInteger.valueOf(Long.MAX_VALUE);
        assertTrue(error.getMessage(), error.getMessage().contains(n.multiply(n).add(n).toString()));
    }

    @Test public void recursiveContainmentRetainsTheIncrementalLimit() {
        String source = "abstract 0..* N 0..* { 0..* child : N 0..* {} }\n0..* n : N 1..1 {}\n";
        var error = assertThrows(IllegalArgumentException.class,
                () -> allocation(source, Map.of("N", 5L, "n", 1L, "child", 5L), false, 10));
        assertTrue(error.getMessage(), error.getMessage().contains("needs at least"));
    }

    @Test public void metadataRejectsDuplicateAndInvalidDeclarationNamesWithLineColumnSpan() {
        String dup = """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* m1 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 1..1 {}
                }
                """;
        var error = assertThrows(IllegalArgumentException.class,
                () -> new SlotAllocator.Metadata(ExplicitParser.parse(dup).model(),
                        new Scopes(Map.of("Dev", 1L, "Ops", 1L, "m1", 2L), -16, 15, 16, 0),
                        Z3Options.DEFAULT));
        assertEquals("6:8: A clafer named m1 is already declared", error.getMessage());

        var reserved = assertThrows(IllegalArgumentException.class,
                () -> new SlotAllocator.Metadata(ExplicitParser.parse("0..* root 0..1 {}\n").model(),
                        new Scopes(Map.of("root", 1L), -16, 15, 16, 0), Z3Options.DEFAULT));
        assertEquals("1:6: Reserved clafer name 'root'; choose another name", reserved.getMessage());
    }

}
