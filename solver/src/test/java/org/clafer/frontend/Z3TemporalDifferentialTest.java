package org.clafer.frontend;

import java.math.BigInteger;
import java.util.*;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.ig.Solution;
import org.clafer.z3.*;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.clafer.frontend.Z3TemporalConformanceTest.*;

public class Z3TemporalDifferentialTest {
    @Test public void transitiveFinalPreservesPresenceInAlloyAndZ3() throws Exception {
        String hierarchy = "abstract final Grand\nabstract Mid : Grand\nC : Mid ?\n";
        assertFeasible(hierarchy + "[ initially (some C) ]\n[ X (no C) ]\n", 2, false);
        assertFeasible(hierarchy + "[ initially (no C && X some C) ]\n", 2, false);
        assertFeasible(hierarchy + "[ G some C ]\n", 2, true);
        assertFeasible(hierarchy + "[ G no C ]\n", 2, true);
    }

    @Test public void transitiveInitialRequiresPresenceAtParentBirthInAlloyAndZ3() throws Exception {
        String hierarchy = "abstract initial Grand\nabstract Mid : Grand\nC : Mid ?\n";
        assertFeasible(hierarchy + "[ initially (no C) ]\n[ X (some C) ]\n", 2, false);
        // Initial does not imply final: a child may disappear and reappear later.
        assertFeasible(hierarchy + "[ initially (some C && X (no C && X some C)) ]\n", 3, true);
    }

    @Test public void transitiveModifiersFollowNestedParentLifetimeInAlloyAndZ3() throws Exception {
        String hierarchy = "P ?\n  C : Sub ?\n  abstract Sub : Mid\n"
                + "  abstract Mid : Grand\n  abstract initial final Grand\n";
        // The child is required at each parent birth, including a birth after time zero.
        assertFeasible(hierarchy + "[ initially (no P && X (some P && no P.C)) ]\n", 2, false);
        assertFeasible(hierarchy + "[ initially (no P && X (some P.C && X no P)) ]\n", 3, true);
        assertFeasible(hierarchy + "[ initially (some P.C && X (some P && no P.C)) ]\n", 2, false);
    }

    private static void assertFeasible(String source, int length, boolean expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), length);
        assertEquals("Alloy: " + source, expected, alloy(translation.code(), 4, length).next().isPresent());
        try (var z3 = new Z3Backend(input, new Z3Options(Map.of(), BigInteger.valueOf(-8), BigInteger.valueOf(7),
                10000, 0, 10000, true, false, 256, length))) {
            assertEquals("Z3: " + source, expected, z3.nextTrace() != null);
        }
    }

    @Test public void countingBarriersAgreeWithAlloyOnCancellationAndAnchors() throws Exception {
        String parent = "D\nP ?\n  C\n    assert [ %s ]\n"
                + "[ initially some P ]\n[ G (some P => X no P) ]\n";
        List<String> sources = List.of(
                "D\np ?\nassert [ previous (some root) => (one d : D | !(initially p)) ]\n",
                parent.formatted("one d : D | !(X (some root))"),
                parent.formatted("one d : D | ((X (some root)) xor (X (some root)))"),
                parent.replace("D\n", "D 2\n").formatted("lone d : D | !(X (some root))"));
        for (int i = 0; i < sources.size(); i++) {
            String source = sources.get(i);
            var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
            assertEquals(input.messages().toString(), List.of(), input.messages());
            var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
            var alloy = alloy(translation.code(), 4, 2);
            boolean counterexample = i != 3;
            assertEquals(source, counterexample, alloy.check(translation.assertions().getFirst().name()).isPresent());
            try (var z3 = new Z3Backend(input, new Z3Options(Map.of(), null, null, 15000, 0, 10000,
                    true, false, 256, 2))) {
                var bounded = z3.checkAssertions().getFirst();
                assertEquals(source, counterexample ? Z3Backend.AssertionStatus.COUNTEREXAMPLE
                        : Z3Backend.AssertionStatus.HOLDS, bounded.status());
                var unbounded = z3.checkAssertionsByKInduction(5).getFirst();
                assertEquals(source, counterexample ? Z3Backend.InductionStatus.COUNTEREXAMPLE
                        : Z3Backend.InductionStatus.PROVED, unbounded.status());
                if (counterexample) {
                    var witness = (Solution.Trace) unbounded.witness();
                    var checked = alloy(translation.code() + pin(input.model(), translation, witness), 4, 2);
                    assertTrue("Alloy must accept the certified counterexample", checked.check(
                            translation.assertions().getFirst().name()).isPresent());
                }
            }
        }
    }

    @Test public void traceValidatorRejectsWrongValueAndWrongLoop() throws Exception {
        var input = ToIr.toIr("x -> integer ?\n[ initially (x = 1 && X G no x) ]\n");
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
        try (var b = new Z3Backend(input, new Z3Options(Map.of(), BigInteger.valueOf(-8), BigInteger.valueOf(7),
                10000, 0, 10000, true, false, 256, 2))) {
            var trace = b.nextTrace(); assertNotNull(trace);
            assertTrue(alloy(translation.code() + pin(input.model(), translation, trace), 4, 2).next().isPresent());
            Clafer x = trace.states().getFirst().topLevel().getFirst();
            var badValue = new Solution.Trace(List.of(new ClaferModel(List.of(new Clafer(x.id(), x.uid(),
                    new BigIntValue(BigInteger.TWO), x.children()))), trace.states().get(1)), trace.loopState());
            assertFalse(alloy(translation.code() + pin(input.model(), translation, badValue), 4, 2).next().isPresent());
            var badLoop = new Solution.Trace(trace.states(), 0);
            assertFalse(alloy(translation.code() + pin(input.model(), translation, badLoop), 4, 2).next().isPresent());
        }
    }
    @Test public void strictUndefinednessDeliberatelyDiffersFromAlloyTotalizedDivision() throws Exception {
        var input = ToIr.toIr("A\nassert [ initially (1 / 0 = -1) ]\n");
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 1);
        assertTrue(alloy(translation.code(), 4, 1).check(translation.assertions().getFirst().name()).isEmpty());
        try (var b = new Z3Backend(input, new Z3Options(Map.of(), null, null, 10000, 0, 10000, true, false, 256, 1))) {
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, b.checkAssertions().getFirst().status());
        }
    }

    private static String word(Solution.Trace trace) {
        StringBuilder out = new StringBuilder();
        // These tests have bounds <= 3. This prefix exceeds both transient prefixes
        // plus the product of the possible periods, so equality decides infinite words.
        for (int t = 0; t < 32; t++) {
            int at = t < trace.states().size() ? t : trace.loopState()
                    + (t - trace.loopState()) % (trace.states().size() - trace.loopState());
            out.append(trace.states().get(at).topLevel().isEmpty() ? '0' : '1');
        }
        return out.toString();
    }
    @Test(timeout = 60000) public void completeBehaviorSetsAgreeWithAlloy() throws Exception {
        for (String source : List.of("A\n[ G some A ]\n", "A ?\n[ G (1 = 1) ]\n",
                "A ?\n[ G F A ]\n", "A ?\n[ G ((some A) <=> X no A) ]\n")) {
            var input = ToIr.toIr(source);
            for (int length : List.of(1, 2, 3)) {
                var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), length);
                var alloy = alloy(translation.code(), 4, length);
                var naming = new org.clafer.ig.Sugarer.Naming(Map.of(), java.util.function.UnaryOperator.identity(),
                        true, false, Map.of());
                Set<String> expected = new HashSet<>();
                Optional<String> xml;
                int raw = 0;
                while ((xml = alloy.next()).isPresent()) {
                    assertTrue(++raw < 100);
                    expected.add(word((Solution.Trace) org.clafer.alloy.solve.AlloyXml.toSolution(xml.get(), true, naming)));
                }
                Set<String> actual = new HashSet<>();
                try (var b = new Z3Backend(input, new Z3Options(Map.of(), null, null, 10000, 0, 10000,
                        true, false, 256, length))) {
                    Solution.Trace trace;
                    while ((trace = b.nextTrace()) != null) assertTrue("Duplicate behavior", actual.add(word(trace)));
                }
                assertEquals(source + " length " + length, expected, actual);
            }
        }
    }
}
