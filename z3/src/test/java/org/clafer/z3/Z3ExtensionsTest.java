package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel.BigIntValue;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.clafer.z3.Z3Options.TemporalObjectivePolicy.*;

public class Z3ExtensionsTest {
    private Z3Backend backend(String source, int length, Z3Options.TemporalObjectivePolicy policy) throws Exception {
        var input = ToIr.toIr(org.clafer.frontend.ModelFiles.of("test.cfr", source), ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, new Z3Options(Map.of(), null, null, 10000, 0, 10000,
                true, false, 256, length, policy, 10000));
    }
    private void sat(String source) throws Exception {
        try (var b = backend(source, 0, REJECT)) { assertNotNull(b.nextInstance()); }
    }
    private long objective(Z3Backend b, int index) {
        return ((BigIntValue) b.objectiveValues().get(index)).value().longValueExact();
    }
    @Test public void floatingAggregatesSortBeforeEachRoundedFold() throws Exception {
        // In source order this sum is 1; in ascending numeric order it is 0.
        sat("a -> double = -1.0e16\nb -> double = 1.0e16\nc -> double = 1.0e0\n"
                + "[ sum (a ++ b ++ c) = 0.0e0 && sum (c ++ b ++ a) = 0.0e0 ]\n");
        sat("x ->> double 2 = 3.0e0\n[ sum x = 6.0e0 && product x = 9.0e0 ]\n"
                + "[ sum (x ++ x) = 12.0e0 && product (x ++ x) = 81.0e0 ]\n");
        sat("x -> double ?\n[ no x && sum x = 0.0e0 && product x = 1.0e0 ]\n");
        sat("a -> double = 0.5e0\nb -> integer = 2\n[ sum (a ++ b) = 2.5e0 ]\n");
        sat("[ sum (1.0e0 ++ 2.0e0) = 3.0e0 && product (2.0e0 ++ 3.0e0) = 6.0e0 ]\n");
        sat("[ sum (1.0e0 ++ 1.0e0) = 2.0e0 ]\n");
        sat("a -> double = 2.0e0\nb -> double = 2.0e0\n[ sum (a.dref ** b.dref) = 2.0e0 ]\n");
        // Active NaN propagates; inactive slots do not contribute their arbitrary value.
        sat("x -> double\ny -> double ?\n[ x != x && no y && sum (x ++ y) != sum x ]\n");
        sat("x -> double = 0.0e0\ny -> double = -0.0e0\n[ 1.0e0 / product (x ++ y) < 0.0e0 ]\n");
        sat("x -> double = -1.0e0 / 0.0e0\ny -> double = 1.0e0 / 0.0e0\n"
                + "[ sum (x ++ y) != sum (x ++ y) ]\n");
    }
    @Test public void policiesChooseDifferentCertifiedOptima() throws Exception {
        String source = "x -> integer\n[ G (x >= 0 && x <= 10) ]\n"
                + "[ initially (let old = x.dref in X (x + old = 10)) ]\n<< minimize x >>\n";
        try (var b = backend(source, 2, INITIAL)) {
            assertNotNull(b.nextTrace()); assertEquals(0, objective(b, 0));
        }
        try (var b = backend(source, 2, WORST)) {
            assertNotNull(b.nextTrace()); assertEquals(5, objective(b, 0));
            while (b.nextTrace() != null) assertEquals(5, objective(b, 0));
        }
        try (var b = backend(source.replace("minimize", "maximize"), 2, INITIAL)) {
            assertNotNull(b.nextTrace()); assertEquals(10, objective(b, 0));
        }
        try (var b = backend(source.replace("minimize", "maximize"), 2, WORST)) {
            assertNotNull(b.nextTrace()); assertEquals(5, objective(b, 0));
        }
    }
    @Test public void worstCaseIncludesPrefixAndRepeatedPastVisits() throws Exception {
        try (var b = backend("A\n<< minimize if previous previous A then 9 else 1 >>\n", 1, WORST)) {
            assertNotNull(b.nextTrace()); assertEquals(9, objective(b, 0));
        }
        try (var b = backend("x -> integer\n[ initially x = 9 ]\n[ X G x = 1 ]\n<< minimize x >>\n", 2, WORST)) {
            assertNotNull(b.nextTrace()); assertEquals(9, objective(b, 0));
        }
    }
    @Test public void temporalObjectiveDefinednessDoesNotRestrictAssertionDomain() throws Exception {
        String source = "x -> integer\n[ initially (x = 1 && X x = 0) ]\n"
                + "<< minimize 1 / x >>\nassert [ G x != 0 ]\n";
        try (var b = backend(source, 2, INITIAL)) {
            assertNotNull(b.nextTrace()); assertEquals(1, objective(b, 0));
        }
        try (var b = backend(source, 2, WORST)) {
            assertNull(b.nextTrace());
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, b.checkAssertions().getFirst().status());
        }
    }
    @Test public void temporalBatchesBlockWholeTracesAndReoptimizeExploration() throws Exception {
        try (var b = backend("final A ?\nB ?\n[ G (1 = 1) ]\n<< minimize #A >>\n", 2, INITIAL)) {
            var batch = b.nextParetoBatch();
            assertThrows(IllegalStateException.class, batch::nextInstance);
            var first = batch.nextTrace(); assertNotNull(first);
            var fork = b.forkTrace(1); assertNotNull(fork);
            assertEquals(first.states().getFirst(), fork.states().getFirst());
            assertNotEquals(first.states().get(1), fork.states().get(1));
            assertThrows(IllegalStateException.class, batch::nextTrace);
        }
        try (var b = backend("final A ?\n[ G (1 = 1) ]\n<< minimize #A >>\n", 1, INITIAL)) {
            assertNotNull(b.nextTrace()); assertEquals(0, objective(b, 0));
            assertNotNull(b.nextConfigurationTrace()); assertEquals(1, objective(b, 0));
            assertNull(b.nextConfigurationTrace());
        }
    }
    @Test public void interruptedEncodingIsInconclusiveAndClearsItsBudget() throws Exception {
        var input = ToIr.toIr("A\n");
        Thread.currentThread().interrupt();
        try { assertThrows(Z3Backend.Inconclusive.class, () -> new Z3Backend(input)); }
        finally { Thread.interrupted(); }
        try (var b = new Z3Backend(input)) { assertNotNull(b.nextInstance()); }
    }
    @Test public void targetCapacityRespectsParentKeysAndLiveTargets() throws Exception {
        try (var b = backend("T 3\nx -> T 4\n", 0, REJECT)) { assertNull(b.nextInstance()); }
        // Sibling scopes may reuse a target under different parents.
        sat("T 2\nP 2\n  x -> T 2\n");
        // Bag references have no injectivity requirement.
        sat("T\nx ->> T 4\n");
        // A top-level abstract reference does not impose a cross-subtype key.
        sat("T\nabstract R -> T\na : R\nb : R\n");
        try (var b = backend("T 0..3\nx -> T 3\n[ #T = 2 ]\n", 0, REJECT)) { assertNull(b.nextInstance()); }
    }
}
