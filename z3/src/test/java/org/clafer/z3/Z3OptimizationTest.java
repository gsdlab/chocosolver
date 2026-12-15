package org.clafer.z3;

import java.math.*;
import java.util.*;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3OptimizationTest {
    private Z3Backend backend(String source) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        return new Z3Backend(ir);
    }
    private long integer(Value value) { return ((BigIntValue) value).value().longValueExact(); }

    @Test public void mixedDirectionsEnumerateOnlyFrontAndAllTies() throws Exception {
        try (var b = backend("x -> integer\ny -> integer\nA ?\n"
                + "[ x >= 0 && x <= 2 && y >= 0 && y <= x ]\n"
                + "<< minimize x >>\n<< maximize y >>\n")) {
            Set<List<Long>> front = new HashSet<>();
            Z3Backend.ParetoBatch batch;
            while ((batch = b.nextParetoBatch()) != null) {
                long x = integer(batch.values().get(0)), y = integer(batch.values().get(1));
                assertEquals(x, y);
                assertTrue(front.add(List.of(x, y)));
                int ties = 0;
                while (batch.nextInstance() != null) assertTrue(++ties <= 2);
                assertEquals(2, ties);
            }
            assertEquals(Set.of(List.of(0L, 0L), List.of(1L, 1L), List.of(2L, 2L)), front);
            assertNull(b.nextInstance());
        }
    }
    @Test public void guidedFrontsAndTiesDoNotLeakBatchRestrictions() throws Exception {
        try (var b = backend("x -> integer\nA ?\n[ x >= 0 && x <= 2 ]\n"
                + "<< minimize x * x >>\n<< maximize x * x >>\n")) {
            Set<Long> front = new HashSet<>();
            Z3Backend.ParetoBatch batch;
            while ((batch = b.nextParetoBatch()) != null) {
                long value = integer(batch.values().getFirst());
                assertEquals(value, integer(batch.values().getLast()));
                assertTrue(front.add(value));
                int ties = 0;
                while (batch.nextInstance() != null) assertTrue(++ties <= 2);
                assertEquals(2, ties);
            }
            assertEquals(Set.of(0L, 1L, 4L), front);
            assertNull(b.nextInstance());
        }
    }
    @Test public void scalarDecimalAndRationalOptimaAreExact() throws Exception {
        try (var b = backend("x -> decimal\ny -> real\n[ x >= 0.15 && x <= 0.20 && y * 3 >= 1 ]\n"
                + "<< minimize x >>\n<< minimize y >>\n")) {
            assertNotNull(b.nextInstance());
            assertEquals(new DecimalValue(new BigDecimal("0.15")), b.objectiveValues().get(0));
            assertEquals(new RationalValue(BigInteger.ONE, BigInteger.valueOf(3)), b.objectiveValues().get(1));
            assertNull(b.nextInstance());
        }
    }
    @Test public void nonlinearAndStringConstraintsUseGuidedSearch() throws Exception {
        try (var b = backend("x -> integer\ns -> string = \"ok\"\n[ x >= -4 && x <= 4 ]\n<< maximize x * x >>\n")) {
            int count = 0;
            while (b.nextInstance() != null) {
                assertEquals(16, integer(b.objectiveValues().getFirst()));
                assertTrue(++count <= 2);
            }
            assertEquals(2, count);
        }
        try (var b = backend("x -> real\n[ x * x = 2 && x >= 0 ]\n<< minimize x >>\n")) {
            assertNotNull(b.nextInstance());
            assertTrue(b.objectiveValues().getFirst() instanceof AlgebraicValue);
            assertNull(b.nextInstance());
        }
    }
    @Test public void objectiveDefinednessAndAssertionDomainStaySeparate() throws Exception {
        try (var b = backend("x -> integer\n[ x >= 0 && x <= 2 ]\n<< maximize 2 / x >>\nassert [ x != 0 ]\n")) {
            assertNotNull(b.nextInstance());
            assertEquals(2, integer(b.objectiveValues().getFirst()));
            assertNull(b.nextInstance());
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, b.checkAssertions().getFirst().status());
        }
        try (var b = backend("x -> integer = 0\n<< maximize 1 / x >>\nassert [ x = 0 ]\n")) {
            assertNull(b.nextInstance());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
        }
    }
    @Test public void skippedBatchesInvalidateOnlyTheirIterator() throws Exception {
        try (var b = backend("x -> integer\ny -> real\n[ x >= 0 && x <= 1 ]\n"
                + "<< minimize x >>\n<< maximize x >>\n")) {
            var first = b.nextParetoBatch();
            assertNotNull(first.nextInstance());
            var second = b.nextParetoBatch();
            assertNotNull(second.nextInstance());
            assertThrows(IllegalStateException.class, first::nextInstance);
            assertNull(b.nextParetoBatch());
        }
    }
    @Test public void skippingAnUnconsumedBatchDoesNotReturnItsWitnessInTheNextBatch() throws Exception {
        try (var b = backend("x -> integer\nA ?\n[ x >= 0 && x <= 1 ]\n"
                + "<< minimize x >>\n<< maximize x >>\n")) {
            var skipped = b.nextParetoBatch();
            var next = b.nextParetoBatch();
            assertNotEquals(skipped.values(), next.values());
            assertThrows(IllegalStateException.class, skipped::nextInstance);
            int count = 0;
            org.clafer.ig.Solution.Instance instance;
            while ((instance = next.nextInstance()) != null) {
                assertTrue(++count <= 2);
                var x = instance.model().traverse().stream().filter(c -> c.uid().equals("x")).findFirst().orElseThrow();
                assertEquals(next.values().getFirst(), x.value());
            }
            assertEquals(2, count);
            assertNull(b.nextParetoBatch());
        }
    }
    @Test public void unboundedOrUnattainedObjectivesNeverClaimOptimality() throws Exception {
        var options = new Z3Options(Map.of(), null, null, 100, 0, 10000, false, false, 8);
        for (String source : List.of("x -> integer\n<< maximize x >>\n",
                "x -> real\n[ x > 0 ]\n<< minimize x >>\n")) {
            try (var b = new Z3Backend(ToIr.toIr(source), options)) {
                assertThrows(Z3Backend.Inconclusive.class, b::nextInstance);
            }
        }
    }
    @Test public void unknownFromBothNativeAndGuidedSearchRemainsInconclusive() throws Exception {
        var options = new Z3Options(Map.of(), null, null, 0, 1, 10000, false, false);
        try (var b = new Z3Backend(ToIr.toIr("x -> integer\n[ x >= 0 && x <= 3 ]\n<< minimize x >>\n"), options)) {
            assertThrows(Z3Backend.Inconclusive.class, b::nextInstance);
        }
    }
    @Test public void floatingPointObjectivesAreRejectedBeforeSearch() {
        assertThrows(UnsupportedModel.class, () -> backend("x -> double\n<< minimize x >>\n"));
    }
}
