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
    @Test public void singleObjectiveFinishesOnlyAfterItsTiesOrAnExplicitSkip() throws Exception {
        for (String direction : List.of("minimize", "maximize")) {
            String source = "x -> integer\n[ x >= 0 && x <= 1 ]\nA ?\nB ?\n"
                    + "<< " + direction + " x >>\n";
            try (var b = backend(source)) {
                var batch = b.nextParetoBatch();
                assertEquals(direction.equals("minimize") ? 0 : 1, integer(batch.values().getFirst()));
                Set<Set<String>> ties = new HashSet<>();
                org.clafer.ig.Solution.Instance instance;
                while ((instance = batch.nextInstance()) != null) {
                    Set<String> present = new HashSet<>();
                    for (var object : instance.model().traverse())
                        if (object.uid().equals("A") || object.uid().equals("B")) present.add(object.uid());
                    assertTrue(ties.add(present));
                }
                assertEquals(Set.of(Set.of(), Set.of("A"), Set.of("B"), Set.of("A", "B")), ties);
                assertNull(b.nextParetoBatch());
                assertNull(b.nextInstance());
            }
            try (var b = backend(source)) {
                var skipped = b.nextParetoBatch();
                assertNull(b.nextParetoBatch());
                assertThrows(IllegalStateException.class, skipped::nextInstance);
                assertNull(b.nextInstance());
            }
        }
    }

    @Test public void boundedReferenceChoicesKeepEveryParetoVectorAndTie() throws Exception {
        String source = "abstract Item\n  cost -> integer\n"
                + "a : Item\n  [ cost = 1 ]\nb : Item\n  [ cost = 2 ]\nc : Item\n  [ cost = 3 ]\n"
                + "pick -> Item 2\nFlag ?\n"
                + "<< minimize sum pick.dref.cost >>\n<< maximize sum pick.dref.cost >>\n";
        var options = new Z3Options(Map.of(), null, null, 0, 0, 10000, true, false, 0);
        try (var b = new Z3Backend(ToIr.toIr(source), options)) {
            Map<Long, Set<Boolean>> flags = new HashMap<>();
            org.clafer.ig.Solution.Instance instance;
            while ((instance = b.nextInstance()) != null) {
                long cost = integer(b.objectiveValues().getFirst());
                assertEquals(cost, integer(b.objectiveValues().getLast()));
                Map<Id, String> types = new HashMap<>();
                instance.model().traverse().forEach(object -> types.put(object.id(), object.uid()));
                Set<String> selected = new HashSet<>();
                for (var object : instance.model().traverse()) if (object.uid().equals("pick")) {
                    assertTrue(selected.add(types.get(((AliasValue) object.value()).alias())));
                }
                assertEquals(2, selected.size());
                long expected = selected.stream().mapToLong(name -> switch (name) {
                    case "a" -> 1; case "b" -> 2; case "c" -> 3;
                    default -> throw new AssertionError(name);
                }).sum();
                assertEquals(expected, cost);
                boolean hasFlag = instance.model().traverse().stream().anyMatch(object -> object.uid().equals("Flag"));
                assertTrue(flags.computeIfAbsent(cost, ignored -> new HashSet<>()).add(hasFlag));
            }
            // The three pairs have costs 3, 4 and 5, each with two Flag choices.
            assertEquals(Map.of(3L, Set.of(false, true), 4L, Set.of(false, true),
                    5L, Set.of(false, true)), flags);
        }
    }

    @Test public void largeIntegerBoundsStillOptimizeWithoutGuidedImprovements() throws Exception {
        var options = new Z3Options(Map.of(), null, null, 0, 0, 10000, false, false, 0);
        for (String references : List.of("", "enum Target = a | b\nr -> Target\n[ r = a ]\n")) {
            try (var b = new Z3Backend(ToIr.toIr(references + "x -> integer\n"
                    + "[ x >= 0 && x <= 1000000000000 ]\n<< maximize x >>\n"), options)) {
                assertNotNull(b.nextInstance());
                assertEquals(1000000000000L, integer(b.objectiveValues().getFirst()));
                assertNull(b.nextInstance());
            }
        }
    }

    @Test public void linearConstantCoefficientsAndDivisorsUseNativeOptimize() throws Exception {
        var options = new Z3Options(Map.of(), null, null, 0, 0, 10000, false, false, 0);
        // 32-bit signed addition overflow with wrap * 2^32 (multiplied by constant)
        String addOverflow = """
                a -> integer
                b -> integer
                wrap -> integer
                out32 -> integer
                [ a >= 0 && a <= 2147483647 ]
                [ b >= 0 && b <= 2147483647 ]
                [ wrap >= -1 && wrap <= 1 ]
                [ out32 = a + b - wrap * 4294967296 ]
                [ out32 >= -2147483648 && out32 <= 2147483647 ]
                [ out32 != a + b ]
                << minimize a >>
                """;
        try (var b = new Z3Backend(ToIr.toIr(addOverflow), options)) {
            assertNotNull(b.nextInstance());
            assertEquals(1L, integer(b.objectiveValues().getFirst()));
            assertNull(b.nextInstance());
        }
        // Negative constant factor and constant integer division
        String negAndDiv = """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 1000000000 ]
                [ y >= 0 && y <= 1000000000 ]
                [ (-3) * x + y / 2 <= -1500000000 ]
                << minimize x >>
                """;
        try (var b = new Z3Backend(ToIr.toIr(negAndDiv), options)) {
            assertNotNull(b.nextInstance());
            assertEquals(500000000L, integer(b.objectiveValues().getFirst()));
        }
        // Decimal multiplication by a constant
        String decLinear = """
                x -> decimal
                [ x >= 0.00 && x <= 1000000.00 && x * 2.50 >= 250000.00 ]
                << minimize x >>
                """;
        try (var b = new Z3Backend(ToIr.toIr(decLinear), options)) {
            assertNotNull(b.nextInstance());
            assertEquals(new DecimalValue(new BigDecimal("100000.00")), b.objectiveValues().getFirst());
            assertNull(b.nextInstance());
        }
        // Compound constant factor and constant remainder
        String compoundAndMod = """
                x -> integer
                [ x >= 1000000 && x <= 2000000000 ]
                [ (1 + 2) * x >= 3000000000 && x % 2 = 1 ]
                << minimize x >>
                """;
        try (var b = new Z3Backend(ToIr.toIr(compoundAndMod), options)) {
            assertNotNull(b.nextInstance());
            assertEquals(1000000001L, integer(b.objectiveValues().getFirst()));
            assertNull(b.nextInstance());
        }
    }

    @Test public void floatingPointObjectivesAreRejectedBeforeSearch() {
        assertThrows(UnsupportedModel.class, () -> backend("x -> double\n<< minimize x >>\n"));
    }

    @Test public void timeoutReasonAndDefaultOptimizationTimeoutDiagnosticsAreExplicit() throws Exception {
        assertEquals(Z3Options.DEFAULT_OPTIMIZATION_TIMEOUT_MS, Z3Options.DEFAULT.effectiveOptimizationTimeoutMillis());
        var custom = new Z3Options(Map.of(), null, null, 2500, 0, 10000, false, false);
        assertEquals(2500, custom.effectiveOptimizationTimeoutMillis());

        // Timeout detection recognizes both "timeout" and Z3's "canceled"/"cancelled" when a timeout
        // is active without an rlimit, and never misattributes unlimited or rlimit cancellations.
        assertTrue(SolverSession.isTimeoutReason("timeout", 10000, 0));
        assertTrue(SolverSession.isTimeoutReason("timeout", 10000, 1));
        assertFalse(SolverSession.isTimeoutReason("timeout", 0, 0));
        assertTrue(SolverSession.isTimeoutReason("canceled", 10000, 0));
        assertTrue(SolverSession.isTimeoutReason("cancelled", 10000, 0));
        assertTrue(SolverSession.isTimeoutReason("sat.canceled", 10000, 0));
        assertFalse(SolverSession.isTimeoutReason("canceled", 0, 0));
        assertFalse(SolverSession.isTimeoutReason("canceled", 10000, 1));
        assertFalse(SolverSession.isTimeoutReason("sat.canceled", 10000, 1));
        assertFalse(SolverSession.isTimeoutReason("max. resource limit exceeded", 10000, 1));
        assertFalse(SolverSession.isTimeoutReason(null, 10000, 0));

        String defaultMsg = SolverSession.timeoutInconclusive("canceled", 10000, true, true).getMessage();
        assertTrue(defaultMsg, defaultMsg.contains("UNKNOWN: canceled"));
        assertTrue(defaultMsg, defaultMsg.contains("default optimization solver-check timeout=10000 ms"));
        assertTrue(defaultMsg, defaultMsg.contains("--timeout <ms>"));

        String explicitMsg = SolverSession.timeoutInconclusive("canceled", 2500, true, false).getMessage();
        assertTrue(explicitMsg, explicitMsg.contains("UNKNOWN: canceled"));
        assertTrue(explicitMsg, explicitMsg.contains("solver-check timeout=2500 ms"));
        assertFalse(explicitMsg, explicitMsg.contains("default optimization"));
        assertTrue(explicitMsg, explicitMsg.contains("--timeout"));

        // Live Z3 linear optimization timeout on a 0-1 subset-sum problem whose feasibility check
        // is trivial (all zeros) while native Optimize and incremental dominance checks hit
        // UNKNOWN: canceled and surface the active timeout and --timeout hint.
        int[] primes = {
            1009, 1013, 1019, 1021, 1031, 1033, 1039, 1049, 1051, 1061,
            1063, 1069, 1087, 1091, 1093, 1097, 1103, 1109, 1117, 1123,
            1129, 1151, 1153, 1163, 1171, 1181, 1187, 1193, 1201, 1213
        };
        StringBuilder hard = new StringBuilder();
        List<String> terms = new ArrayList<>();
        for (int i = 0; i < primes.length; i++) {
            hard.append("x").append(i).append(" -> integer\n[ x").append(i).append(" >= 0 && x").append(i).append(" <= 1 ]\n");
            terms.add(primes[i] + " * x" + i);
        }
        String sum = String.join(" + ", terms);
        hard.append("[ ").append(sum).append(" <= 16500 ]\n");
        hard.append("<< maximize ").append(sum).append(" >>\n");
        var ir = ToIr.toIr(hard.toString());
        assertEquals(ir.messages().toString(), List.of(), ir.messages());

        var tight = new Z3Options(Map.of(), null, null, 100, 0, 10000, false, false);
        try (var b = new Z3Backend(ir, tight)) {
            var error = assertThrows(Z3Backend.Inconclusive.class, b::nextInstance);
            assertTrue(error.getMessage(), error.getMessage().contains("UNKNOWN: canceled"));
            assertTrue(error.getMessage(), error.getMessage().contains("solver-check timeout=100 ms"));
            assertTrue(error.getMessage(), error.getMessage().contains("--timeout"));
        }

        // When native Optimize times out (or exits via another non-certifying path on slower hosts)
        // and guided search hits maxImprovementSteps, keep the uncertified-optimum hint and always
        // surface explicit native diagnostic context (never bare improvement-limit alone).
        var noGuided = new Z3Options(Map.of(), null, null, 100, 0, 10000, false, false, 0);
        try (var b = new Z3Backend(ir, noGuided)) {
            var error = assertThrows(Z3Backend.Inconclusive.class, b::nextInstance);
            assertTrue(error.getMessage(), error.getMessage().contains(
                    "Pareto improvement limit reached; no attained optimum was certified (the objective may be unbounded or have an unattained bound)"));
            boolean hasTimeout = error.getMessage().contains("native optimization earlier timed out");
            boolean hasFallback = error.getMessage().contains("native optimization returned ")
                    || error.getMessage().contains("native optimization failed with Z3Exception");
            assertTrue("Expected explicit native timeout or fallback status/reason/exception context: "
                    + error.getMessage(), hasTimeout || hasFallback);
            if (hasTimeout) {
                assertTrue(error.getMessage(), error.getMessage().contains("UNKNOWN:"));
                assertTrue(error.getMessage(), error.getMessage().contains("solver-check timeout=100 ms"));
                assertTrue(error.getMessage(), error.getMessage().contains("--timeout"));
            }
        }

        // Multiple unbounded linear objectives can time out in native Pareto Optimize before
        // guided search hits maxImprovementSteps; the unbounded-objective hint must always stay
        // visible (even when native Optimize also timed out and appended its timeout diagnostic).
        for (String multiUnbounded : List.of(
                "x -> integer\ny -> integer\n[ x >= 0 ]\n[ y >= 0 ]\n<< maximize x >>\n<< maximize y >>\n",
                "x -> integer\ny -> integer\n[ x + y >= 3 ]\n[ x >= y - 5 ]\n<< maximize x >>\n<< minimize y >>\n")) {
            var unboundedIr = ToIr.toIr(multiUnbounded);
            assertEquals(unboundedIr.messages().toString(), List.of(), unboundedIr.messages());
            var boundedWait = new Z3Options(Map.of(), null, null, 200, 0, 10000, false, false, 8);
            try (var b = new Z3Backend(unboundedIr, boundedWait)) {
                var error = assertThrows(Z3Backend.Inconclusive.class, b::nextInstance);
                assertTrue(error.getMessage(), error.getMessage().contains(
                        "Pareto improvement limit reached; no attained optimum was certified (the objective may be unbounded or have an unattained bound)"));
                if (error.getMessage().contains("native optimization earlier timed out")) {
                    assertTrue(error.getMessage(), error.getMessage().contains("solver-check timeout=200 ms"));
                    assertTrue(error.getMessage(), error.getMessage().contains("--timeout"));
                }
            }
        }
    }
}
