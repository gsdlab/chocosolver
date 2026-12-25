package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3TemporalTest {
    private Z3Backend backend(String source, int length, Map<String, Long> scopes) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, new Z3Options(scopes, null, null, 10000, 0, 10000, true, false, 256, length));
    }
    private void sat(String source, int length) throws Exception {
        try (var b = backend(source, length, Map.of())) { assertNotNull(b.nextTrace()); }
    }
    private void unsat(String source, int length) throws Exception {
        try (var b = backend(source, length, Map.of())) { assertNull(b.nextTrace()); }
    }
    @Test public void nestedPastDistinguishesRepeatedVisitsToOneState() throws Exception {
        sat("A\n[ G F previous previous A ]\n[ initially X X previous previous A ]\n", 1);
        unsat("A\n[ previous A ]\n", 1);
        try (var b = backend("A\nassert [ initially !(previous A) ]\nassert [ initially X previous A ]\n"
                + "assert [ initially X previous previous A ]\n", 1, Map.of())) {
            assertNotNull(b.nextTrace());
            assertEquals(List.of(Z3Backend.AssertionStatus.HOLDS, Z3Backend.AssertionStatus.HOLDS,
                    Z3Backend.AssertionStatus.COUNTEREXAMPLE), b.checkAssertions().stream().map(Z3Backend.AssertionResult::status).toList());
        }
    }
    @Test public void parentDeathCancelsBothSourcePolarities() throws Exception {
        sat("P ?\n  C ?\n    [ F (1 = 0) ]\n    [ !(F (1 = 0)) ]\n"
                + "[ initially some P.C ]\n[ initially X no P ]\n", 2);
        unsat("P\n  C\n    [ F (1 = 0) ]\n", 2);
        unsat("P ?\n  C ?\n    [ !(one x : C | F (1 = 0)) ]\n"
                + "[ initially some P.C ]\n[ initially X no P ]\n", 2);
    }
    @Test public void identitiesCanReplaceAndReappearWithinSimultaneousCardinality() throws Exception {
        String replace = "A ?\n[ initially some A ]\n[ initially (all old : A | X (some A && no (A ** old))) ]\n";
        try (var b = backend(replace, 2, Map.of("A", 2L))) {
            var trace = b.nextTrace();
            assertNotNull(trace);
            assertNotEquals(trace.states().get(0).topLevel().getFirst().id(), trace.states().get(1).topLevel().getFirst().id());
        }
        try (var b = backend(replace, 2, Map.of("A", 1L))) { assertNull(b.nextTrace()); }
        try (var b = backend("A ?\n[ initially some A ]\n[ G ((some A) <=> X (no A)) ]\n", 2, Map.of())) {
            var trace = b.nextTrace();
            assertEquals(0, trace.loopState());
            assertFalse(trace.states().get(0).topLevel().isEmpty());
            assertTrue(trace.states().get(1).topLevel().isEmpty());
        }
    }
    @Test public void pigeonholeCapacityPreservesReplacementExactlyWhenScopeHasSlack() throws Exception {
        String model = "final P 2\n  C\n"
                + "[ initially (some p : P | some old : p.C | X (some p.C && no (p.C ** old))) ]\n";
        try (var b = backend(model, 2, Map.of("P", 2L, "C", 3L))) { assertNotNull(b.nextTrace()); }
        try (var b = backend(model, 2, Map.of("P", 2L, "C", 2L))) { assertNull(b.nextTrace()); }
        try (var b = backend(model, 2, Map.of("P", 2L, "C", 1L))) { assertNull(b.nextTrace()); }
    }
    @Test public void finalChildCanUseANewIdentityAfterItsDynamicParentReappears() throws Exception {
        String model = "P ?\n  final C\n[ initially some P ]\n[ initially X no P ]\n"
                + "[ initially (some old : P.C | X X (some P.C && no (P.C ** old))) ]\n";
        try (var b = backend(model, 3, Map.of("P", 1L, "C", 2L))) { assertNotNull(b.nextTrace()); }
        try (var b = backend(model, 3, Map.of("P", 1L, "C", 1L))) { assertNull(b.nextTrace()); }
    }
    @Test public void laterParentsStillConsumeTheTraceWideChildScope() throws Exception {
        String model = "P 1..2\n  C\n[ initially #P = 2 ]\n"
                + "[ initially (all old : P | X no (P ** old)) ]\n";
        try (var b = backend(model, 2, Map.of("P", 3L, "C", 3L))) { assertNotNull(b.nextTrace()); }
        try (var b = backend(model, 2, Map.of("P", 3L, "C", 2L))) { assertNull(b.nextTrace()); }
    }
    @Test public void pastBeforeChildBirthAndParentGapReset() throws Exception {
        sat("P\n  alarm ?\n  C ?\n    [ once parent.alarm ]\n"
                + "[ initially (some P.alarm && no P.C) ]\n[ initially X (no P.alarm && some P.C) ]\n", 2);
        sat("P ?\n  alarm ?\n  C ?\n    [ !(once parent.alarm) ]\n"
                + "[ initially (some P.alarm && no P.C) ]\n[ initially X no P ]\n"
                + "[ initially X X (some P.C && no P.alarm) ]\n", 3);
    }
    @Test public void strictTemporalDomainsAndGuardedAnchors() throws Exception {
        String values = "x -> integer\n[ initially (x = 1 && X (x = 0)) ]\n";
        unsat(values + "[ F (1 / x = 1) ]\n", 2);
        sat(values + "[ initially (1 / x = 1) ]\n", 2);
        sat("x -> integer ? := 1 / 0\n[ G no x ]\n", 1);
        unsat("x -> integer := 1 / 0\n", 1);
        try (var b = backend(values + "assert [ (1 = 0) => 1 / x = 1 ]\n", 2, Map.of())) {
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, b.checkAssertions().getFirst().status());
            assertTrue(b.checkAssertions().getFirst().witness() instanceof Solution.Trace);
        }
    }
    @Test public void absentReferenceDoesNotAcquireAnArbitraryValue() throws Exception {
        sat("x -> integer ?\n  [ X (this.dref != 7) ]\n[ initially x = 7 ]\n[ initially X no x ]\n", 2);
        unsat("x -> integer ?\n  [ X (this.dref = 7) ]\n[ initially x = 7 ]\n[ initially X no x ]\n", 2);
        sat("x -> integer\n[ initially (x = 1 && X (x = 2)) ]\n"
                + "[ initially (all old : x.dref | X (old = 1)) ]\n"
                + "[ initially (all head : x | X (head.dref = 2)) ]\n", 2);
    }
    @Test public void realLargeIntegerDecimalAndStringTraces() throws Exception {
        sat("r -> real\n[ initially (r * 3 = 1 && X (r * 3 = 2)) ]\n", 2);
        sat("i -> integer\n[ initially (i = 4294967296 && X (i = 4294967297)) ]\n", 2);
        sat("d -> decimal\n[ initially (d = 0.15 && X (d = 0.20)) ]\n", 2);
        sat("s -> string\n[ initially (s = \"a\" && X (s = \"ab\")) ]\n", 2);
        sat("d -> double\n[ initially (d = 0.5e0 && X (d = 1.0e0 / 0.0e0)) ]\n", 2);
        unsat("d -> double\nr -> real\n[ G (d = 1.0e0 / 0.0e0 && r = d) ]\n", 1);
    }
    @Test public void nestedAssertionsRetainTheirAttachmentAndIgnoreEnumeration() throws Exception {
        try (var b = backend("P ?\n  C ?\n    assert [ F (1 = 0) ]\n"
                + "[ initially some P.C ]\n[ initially X no P ]\n[ X G no P ]\n", 2, Map.of())) {
            assertNotNull(b.nextTrace());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
        }
    }
    @Test public void finalConfigurationForkAndEnumeration() throws Exception {
        try (var b = backend("final A ?\nB ?\n[ G (1 = 1) ]\nassert [ some A ]\n", 2, Map.of())) {
            Solution.Trace first = b.nextTrace();
            Solution.Trace fork = b.forkTrace(1);
            assertNotNull(fork);
            assertEquals(first.states().get(0).toString(), fork.states().get(0).toString());
            assertNotEquals(first.states().get(1).toString(), fork.states().get(1).toString());
            Solution.Trace other = b.nextConfigurationTrace();
            assertNotNull(other);
            assertNotEquals(first.states().get(0).topLevel().stream().anyMatch(c -> c.uid().equals("A")),
                    other.states().get(0).topLevel().stream().anyMatch(c -> c.uid().equals("A")));
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, b.checkAssertions().getFirst().status());
        }
    }
    @Test public void finalReferenceAndFinalTargetHaveDifferentMeanings() throws Exception {
        String swap = "[ initially (some disj a; b : x | a.dref = 1 && b.dref = 2 && X (a.dref = 2 && b.dref = 1)) ]\n";
        try (var b = backend("finaltarget x ->> integer 2\n" + swap, 2, Map.of("x", 2L))) { assertNotNull(b.nextTrace()); }
        try (var b = backend("finalref x ->> integer 2\n" + swap, 2, Map.of("x", 2L))) { assertNull(b.nextTrace()); }
        sat("P ?\n  final x -> integer\n[ initially (P.x = 1 && X (no P && X (P.x = 2))) ]\n", 3);
        unsat("final P\n  final x -> integer\n[ initially (P.x = 1 && X (P.x = 2)) ]\n", 2);
    }
    @Test public void initializerKeepsParentContextAndTemporalLifetime() throws Exception {
        sat("P\n  y -> integer = 4\n  x -> integer := y + 1\n    y -> integer = 9\n"
                + "[ initially P.x = 5 ]\n", 1);
        try (var b = backend("Box ?\n  flag ?\n  x -> integer := if X (some flag) then 1 else 2\n"
                + "[ initially (some Box && X no Box) ]\nassert [ initially Box.x = 2 ]\n", 2, Map.of())) {
            assertNotNull(b.nextTrace());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
        }
        // Source implications in an initializer remain strict, even though the
        // declaration's own activation guard suppresses the entire inactive RHS.
        unsat("x -> integer := if (1 = 0 => 1 / 0 = 0) then 1 else 2\n", 1);
    }
    @Test public void temporalObjectivesAreRejectedAndUnknownRemainsInconclusive() throws Exception {
        var error = assertThrows(UnsupportedModel.class,
                () -> backend("x -> integer\n[ G x >= 0 ]\n<< minimize x >>\n", 1, Map.of()));
        assertTrue(error.getMessage(), error.getMessage().contains("temporal objectives"));
        var input = ToIr.toIr("A ?\n[ G F A ]\nassert [ G A ]\n");
        try (var b = new Z3Backend(input, new Z3Options(Map.of(), null, null, 0, 1, 10000, true, false, 256, 2))) {
            assertThrows(Z3Backend.Inconclusive.class, b::nextTrace);
            assertThrows(Z3Backend.Inconclusive.class, b::checkAssertions);
            assertThrows(Z3Backend.Inconclusive.class, b::unsatCore);
        }
    }
    @Test public void temporalUnsatCoresHaveSourceLocationsAndEnumerationLeavesBaseIntact() throws Exception {
        try (var b = backend("A\n[ F no A ]\n", 2, Map.of())) {
            assertNull(b.nextTrace());
            assertTrue(b.unsatCore().stream().anyMatch(item -> item.span().line() == 2));
        }
        try (var b = backend("final A\nassert [ previous A ]\n", 1, Map.of())) {
            assertNotNull(b.nextTrace()); assertNull(b.nextTrace());
            assertTrue(b.unsatCore().isEmpty());
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, b.checkAssertions().getFirst().status());
        }
    }

    @Test public void booleanStringConditionalsUseSignedTemporalConditions() throws Exception {
        String source = """
                //# OPTIONS --explicit --tl=2
                0..* P 0..1 {
                  0..* C 0..1 {
                    [if (F (1 = 0)) then prefix("a", "b") else suffix("a", "a")]
                  }
                }
                [initially (some (P.C))]
                [initially (X (no P))]
                """;
        var parsed = ExplicitParser.parse(source);
        assertEquals(parsed.diagnostics().toString(), List.of(), parsed.diagnostics());
        var input = new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("P", 1L, "C", 1L), -8, 7, 16, 2)), ModelFiles.of("", source), Names.None);
        try (var b = new Z3Backend(input)) { assertNotNull(b.nextTrace()); }
    }

}
