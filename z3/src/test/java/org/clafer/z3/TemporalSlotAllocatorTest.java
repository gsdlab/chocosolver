package org.clafer.z3;

import com.microsoft.z3.Context;
import java.util.*;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class TemporalSlotAllocatorTest {
    private SlotAllocator allocate(Context ctx, String text, Map<String, Long> bounds, int limit,
            int state, SlotAllocator first) {
        var parsed = ExplicitParser.parse("//# OPTIONS --explicit --tl=3\n" + text);
        assertEquals(parsed.diagnostics().toString(), List.of(), parsed.diagnostics());
        Set<String> statics = new HashSet<>();
        TemporalEncoding.staticNames(parsed.model(), statics);
        Ir.Model core = ToCore.temporalCore(parsed.model(),
                span -> new Ir.Position("capacity.cfr", span.line(), span.column()), Set.of());
        return new SlotAllocator(ctx, core, new Scopes(bounds, -128, 127, 16, 0),
                new Z3Options(Map.of(), null, null, 0, 0, limit, false, false), true, state, first, statics);
    }

    private Map<String, Integer> allocation(String text, Map<String, Long> bounds, int limit) {
        try (var ctx = new Context()) {
            var slots = allocate(ctx, text, bounds, limit, 0, null);
            Map<String, Integer> sizes = new HashMap<>();
            slots.declarations.forEach((name, decl) -> sizes.put(name, slots.extent(decl).size()));
            return sizes;
        }
    }

    @Test public void intersectionUsesTheSameReducedLayoutInEveryFrameAndPreflight() {
        String model = """
                final 0..* Lane 5..5 {}
                abstract 0..* Vehicle 0..* {
                    final 0..* lane -> Lane 1..1 {}
                    1..1 phase 1..1 {
                        initial 0..* approaching 0..1 {}
                        0..* waiting 0..1 {}
                        0..* crossing 0..1 {}
                        0..* exited 0..1 {}
                    }
                }
                final 0..* cars : Vehicle 5..5 {}
                """;
        Map<String, Long> bounds = new HashMap<>();
        for (String name : List.of("Lane", "Vehicle", "lane", "phase", "approaching", "waiting", "crossing", "exited", "cars"))
            bounds.put(name, 5L);
        assertEquals(Map.of("Lane", 5, "Vehicle", 5, "cars", 5, "lane", 5, "phase", 5,
                "approaching", 5, "waiting", 25, "crossing", 25, "exited", 25), allocation(model, bounds, 100));
        var error = assertThrows(IllegalArgumentException.class, () -> allocation(model, bounds, 99));
        assertTrue(error.getMessage(), error.getMessage().contains("needs 100 candidate slots"));
        assertTrue(error.getMessage(), error.getMessage().contains("waiting=25, crossing=25, exited=25"));
        try (var ctx = new Context()) {
            var first = allocate(ctx, model, bounds, 100, 0, null);
            var second = allocate(ctx, model, bounds, 100, 1, first);
            assertEquals(first.slots.size(), second.slots.size());
            assertEquals(first.staticIds, second.staticIds);
            for (int i = 0; i < first.slots.size(); i++) {
                var a = first.slots.get(i);
                var b = second.slots.get(i);
                assertEquals(a.declaration().name(), b.declaration().name());
                assertEquals(a.parent().id(), b.parent().id());
                assertEquals(first.staticIds.contains(a.id()), a.alive().equals(b.alive()));
            }
        }
    }

    @Test public void staticCapacityDependsOnTheActualParentSubtype() {
        String model = """
                abstract 0..* P 0..* { final 0..* C 0..1 {} }
                final 0..* A : P 1..1 {}
                0..* B : P 1..1 {}
                """;
        Map<String, Long> bounds = Map.of("P", 3L, "A", 1L, "B", 2L, "C", 3L);
        assertEquals(Map.of("P", 3, "A", 1, "B", 2, "C", 7), allocation(model, bounds, 10));
        var error = assertThrows(IllegalArgumentException.class, () -> allocation(model, bounds, 9));
        assertTrue(error.getMessage(), error.getMessage().contains("needs 10 candidate slots"));
        assertTrue(error.getMessage(), error.getMessage().contains("C=7"));
    }

    @Test public void pigeonholeHandlesSlackAndLowerMultiplicitiesAboveOne() {
        String model = "final 0..* P 3..3 { 0..* C 2..2 {} }";
        assertEquals(Map.of("P", 3, "C", 12), allocation(model, Map.of("P", 3L, "C", 8L), 15));
        assertEquals(Map.of("P", 3, "C", 6), allocation(model, Map.of("P", 3L, "C", 6L), 9));
        // Insufficient scope is left to the structural constraints, without underflow.
        assertEquals(Map.of("P", 3, "C", 15), allocation(model, Map.of("P", 3L, "C", 5L), 18));
        assertEquals(Map.of("P", 3, "C", 24), allocation(model.replace("C 2..2", "C 0..1"),
                Map.of("P", 3L, "C", 8L), 27));
    }

    @Test public void initialAndAbstractSubtypeBoundsPropagateThroughNesting() {
        String model = """
                abstract 0..* Vehicle 0..* {
                    0..* phase 1..1 { initial 0..* start 0..1 { 0..* value 1..1 {} } }
                }
                abstract 0..* Car : Vehicle 0..* {}
                final 0..* cars : Car 2..2 {}
                final 0..* truck : Vehicle 1..1 {}
                """;
        assertEquals(Map.of("Vehicle", 3, "Car", 2, "cars", 2, "truck", 1, "phase", 3, "start", 3, "value", 3),
                allocation(model, Map.of("Vehicle", 3L, "Car", 2L, "cars", 2L, "truck", 1L,
                        "phase", 3L, "start", 3L, "value", 3L), 12));
    }

    @Test public void optionalParentsAndFinalChildrenAcrossLifetimesKeepIdentitySlack() {
        String model = "0..* P 0..1 { final 0..* C 1..1 {} }";
        assertEquals(Map.of("P", 3, "C", 9), allocation(model, Map.of("P", 3L, "C", 3L), 12));
        String initial = model.replace("0..* P", "initial 0..* P");
        assertEquals(Map.of("P", 3, "C", 9), allocation(initial, Map.of("P", 3L, "C", 3L), 12));
    }

    @Test public void explicitIdentityTablesKeepStaticAndPigeonholeLayouts() {
        String model = "final 0..* P 2..2 { final 0..* C 1..1 {} }\n[({[4]} :: C) in C]";
        assertEquals(Map.of("P", 2, "C", 6), allocation(model, Map.of("P", 2L, "C", 3L), 8));
    }

    @Test public void recursiveLowerBoundsTerminateAndLargeBoundsDoNotOverflow() {
        String recursive = "abstract 0..* N 0..* { 0..* child : N 2..2 {} }\n0..* n : N 1..1 {}";
        var error = assertThrows(IllegalArgumentException.class,
                () -> allocation(recursive, Map.of("N", 5L, "n", 1L, "child", 5L), 10));
        assertTrue(error.getMessage(), error.getMessage().contains("needs at least"));
        String huge = "final 0..* P 3..3 { 0..* C 2..2 {} }";
        error = assertThrows(IllegalArgumentException.class,
                () -> allocation(huge, Map.of("P", 3L, "C", Long.MAX_VALUE), 10));
        String total = java.math.BigInteger.valueOf(Long.MAX_VALUE).subtract(java.math.BigInteger.valueOf(4))
                .multiply(java.math.BigInteger.valueOf(3)).add(java.math.BigInteger.valueOf(3)).toString();
        assertTrue(error.getMessage(), error.getMessage().contains("needs " + total + " candidate slots"));
    }
}
