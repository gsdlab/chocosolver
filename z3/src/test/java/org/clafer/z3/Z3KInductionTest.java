package org.clafer.z3;

import java.io.*;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.clafer.z3.Z3Backend.FeasibilityResult;
import org.clafer.z3.Z3Backend.FeasibilityStatus;
import org.clafer.z3.Z3Backend.InductionResult;
import org.clafer.z3.Z3Backend.InductionStatus;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Tests for SMV-style unbounded k-induction over infinite traces in {@link Z3Backend},
 * exercising every contract and boundary formalized in {@code clafer-semantics}:
 * infinite-state non-lasso counters, {@code SimplePath} and absent-slot {@code ObsCongruence},
 * T1 {@code everAlive} scopes, declarative dead ends, fairness-dropped model liveness
 * (including {@code one x : A | F p(x)}), T2 parent cancellation, strict {@code Defined}
 * separation, certified lasso counterexamples, and multi-step {@code NoInitPath} impossibility.
 */
public class Z3KInductionTest {
    private Z3Backend backend(String source, Map<String, Long> scopes) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, new Z3Options(scopes, null, null, 15000, 0, 10000, true, false, 256, 2));
    }

    private Z3Backend backend(String source) throws Exception {
        return backend(source, Map.of());
    }

    @Test public void saturatedChildIdentitiesAreStableButSlackAllowsReplacement() throws Exception {
        String model = "final P 2\n  C\n"
                + "assert [ all p : P | all c : p.C | X (c in p.C) ]\n";
        try (var b = backend(model, Map.of("P", 2L, "C", 2L))) {
            var result = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(result.toString(), InductionStatus.PROVED, result.status());
            assertTrue(result.traceEstablished());
        }
        try (var b = backend(model, Map.of("P", 2L, "C", 3L))) {
            var result = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(result.toString(), InductionStatus.COUNTEREXAMPLE, result.status());
        }
    }

    private InductionResult plainCheck(String source, int assertionIndex, int maxDepth) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        GuardedLowering lowering = new GuardedLowering();
        Ir.Model lowered = lowering.lower(input, true);
        Map<String, Sugarer.ClaferInfo> names = new LinkedHashMap<>();
        for (var entry : JsonGenerator.infos(input.names().clafers()).entrySet()) {
            var info = entry.getValue();
            names.put(entry.getKey(), new Sugarer.ClaferInfo(info.ident(), info.superUid(), info.reference()));
        }
        Sugarer.Naming naming = new Sugarer.Naming(names, java.util.function.UnaryOperator.identity(), true, false, Map.of());
        KInductionChecker plain = new KInductionChecker(input, lowered, lowering, Z3Options.DEFAULT, null, null, naming, false);
        return plain.checkAssertion(lowered.assertions().get(assertionIndex), maxDepth, Math.max(5, maxDepth));
    }

    @Test public void provesInfiniteStateNonLassoIntegerAndRealInvariants() throws Exception {
        String counter = """
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ x >= 0 ]
                assert [ G (x >= 0) ]
                assert [ G (let old = x.dref in X (x >= old)) ]
                assert [ G (all old : x.dref | X (x > old)) ]
                """;
        try (var b = backend(counter)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(4, results.size());
            for (InductionResult r : results) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
                assertEquals(r.toString(), 1, r.depth());
            }
        }

        // Unbounded real counter (no finite lasso exists)
        String realCounter = """
                r -> real
                [ initially r = 0 ]
                [ G (let old = r.dref in X (r * 3 = old * 3 + 1)) ]
                assert [ G (r >= 0) ]
                """;
        try (var b = backend(realCounter)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertEquals(1, r.depth());
        }

        // Large >32-bit unbounded integer invariant
        String bigInt = """
                x -> integer
                [ initially x = 4294967296 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ G (x >= 4294967296) ]
                """;
        try (var b = backend(bigInt)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
        }
    }

    @Test public void nonLassoCounterViolationReportsUnconfirmedPrefixWithoutFalseLasso() throws Exception {
        String counter = """
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ x < 5 ]
                """;
        try (var b = backend(counter)) {
            InductionResult r = b.checkAssertionsByKInduction(10, 4).getFirst();
            assertEquals(r.toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, r.status());
            assertEquals(5, r.depth());
            assertNull(r.witness());
            assertEquals(6, r.prefixStates().size());
        }
    }

    @Test public void simplePathProvesUnreachableSelfLoopAtDepth2() throws Exception {
        String loopModel = """
                xor State
                    initOk
                    unreachableLoop
                    bad
                [ initially some State.initOk ]
                [ G (some State.initOk => X some State.initOk) ]
                [ G (some State.unreachableLoop => X (some State.unreachableLoop || some State.bad)) ]
                assert [ no State.bad ]
                """;
        // Strengthening (Houdini presence invariants) proves at k=1 immediately.
        try (var b = backend(loopModel)) {
            InductionResult r1 = b.checkAssertionsByKInduction(1).getFirst();
            assertEquals(r1.toString(), InductionStatus.PROVED, r1.status());
            assertEquals(1, r1.depth());
        }

        // Plain k-induction without Houdini/Spacer specifically fails at k=1 (unreachableLoop -> bad)
        // and proves at k=2 via SimplePath alone.
        InductionResult plain1 = plainCheck(loopModel, 0, 1);
        assertEquals(plain1.toString(), InductionStatus.INCONCLUSIVE, plain1.status());
        InductionResult plain2 = plainCheck(loopModel, 0, 5);
        assertEquals(plain2.toString(), InductionStatus.PROVED, plain2.status());
        assertEquals(2, plain2.depth());
    }

    @Test public void observationalCongruenceCanonicalizesAbsentIntegerReference() throws Exception {
        String slotRef = """
                S -> integer ?
                    assert [ this.dref = 0 ]
                [ initially (some S && S = 0) ]
                [ G (some S => X (some S && S = 0)) ]
                [ G (no S => X (no S || (some S && S = 1))) ]
                """;
        try (var b = backend(slotRef)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertEquals(2, r.depth());
        }
    }

    @Test public void t1EverAliveScopeDistinguishesReplacementFromReappearance() throws Exception {
        String replace = """
                A ?
                [ initially some A ]
                [ initially (all old : A | X (some A && no (A ** old))) ]
                assert [ 1 = 0 ]
                """;
        // With T1 scope A=1, replacing identity at t=1 violates trace-wide scope -> NoInitPath 1 -> VACUOUS.
        try (var b = backend(replace, Map.of("A", 1L))) {
            assertEquals(OptionalInt.of(1), b.proveNoInfiniteTrace(3));
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertTrue(r.detail(), r.detail().contains("NoInitPath"));
        }
        // With T1 scope A=2, replacement is valid -> infinite trace exists -> certified counterexample to false.
        try (var b = backend(replace, Map.of("A", 2L))) {
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(3));
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(r.toString(), InductionStatus.COUNTEREXAMPLE, r.status());
            assertNotNull(r.witness());
        }

        // Reappearance of the same identity satisfies scope A=1 forever.
        String reappear = """
                A ?
                [ initially some A ]
                [ G (some A <=> X no A) ]
                assert [ G (some A => X no A) ]
                assert [ G some A ]
                """;
        try (var b = backend(reappear, Map.of("A", 1L))) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }
    }

    @Test public void declarativeDeadEndIsEliminatedByLookaheadWithoutFalseCounterexample() throws Exception {
        String deadEnd = """
                xor S
                    a
                    b
                    c
                [ initially some S.a ]
                [ G (some S.a => X (some S.b || some S.c)) ]
                [ G (some S.b => X some S.b) ]
                [ G (some S.c => X (1 = 0)) ]
                assert [ no S.c ]
                """;
        try (var b = backend(deadEnd)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
        }
    }

    @Test public void fairnessDroppedModelLivenessSoundThroughOneQuantifierAndUntil() throws Exception {
        // 1. Model with strongUntil: safety consequence is proved; counterexample remains unconfirmed.
        String coffee = """
                xor M
                    idle
                    brewing
                    ready
                [ initially some M.idle ]
                [ G (some M.brewing => (some M.brewing U some M.ready)) ]
                assert [ G (some M.brewing => X (some M.brewing || some M.ready)) ]
                assert [ G (some M.brewing => (some M.brewing W some M.ready)) ]
                assert [ G no M.brewing ]
                """;
        try (var b = backend(coffee)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            // Full-LTL l2s certifies a genuine fair lasso counterexample satisfying `M.brewing U M.ready`.
            assertEquals(results.get(2).toString(), InductionStatus.COUNTEREXAMPLE, results.get(2).status());
            assertNotNull(results.get(2).witness());
        }

        // Plain safety checker (without l2s) still refuses to certify a lasso on a model with U.
        InductionResult plainFail = plainCheck(coffee, 2, 5);
        assertEquals(plainFail.toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, plainFail.status());
        assertNull(plainFail.witness());

        // Regression: `one x : A | F (some x.flag)` must preserve valid behaviors when fairness is dropped.
        // Blanket syntactic `F -> True` would make `one x : {a,b} | True` false and vacuously prove `assert [ false ]`.
        String oneEventually = """
                A 2
                    flag ?
                [ initially (one x : A | some x.flag) ]
                [ G (all x : A | some x.flag => X some x.flag) ]
                [ G (all x : A | no x.flag => X no x.flag) ]
                [ one x : A | F (some x.flag) ]
                assert [ some x : A | some x.flag ]
                assert [ 1 = 0 ]
                """;
        try (var b = backend(oneEventually, Map.of("A", 2L, "flag", 2L))) {
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(4));
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertNotEquals("Unsound syntactic relaxation would vacuously prove false",
                    InductionStatus.PROVED, results.get(1).status());
            // Full-LTL l2s certifies a fair lasso satisfying `one x : A | F (some x.flag)`.
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }
    }

    @Test public void t2ParentCancellationStrictDefinedAndLivenessBoundary() throws Exception {
        // Parent absence cancels both strict Defined and Truth of nested X assertion.
        String t2Cancel = """
                P ?
                    d -> integer = 1
                    C ?
                        assert [ X (1 / parent.d = 1) ]
                """;
        try (var b = backend(t2Cancel)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
        }

        // Strict definedness catches division by zero under a false ordinary implication and inside F.
        String strictDef = """
                x -> integer
                [ initially x = 1 ]
                [ G (X (x = 0)) ]
                assert [ (1 = 0) => 1 / x = 1 ]
                assert [ F (1 / x = 1) ]
                """;
        try (var b = backend(strictDef)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(results.get(0).toString(), InductionStatus.UNDEFINED, results.get(0).status());
            assertNotNull(results.get(0).witness());
            assertEquals(results.get(1).toString(), InductionStatus.UNDEFINED, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }

        // Finite-state liveness assertion (`assert [ F some A ]` on 2-state model):
        // plain safety k-induction reports INCONCLUSIVE, while finite-state l2s proves it.
        String livenessAssert = """
                A ?
                [ initially no A ]
                [ G (no A => X some A) ]
                assert [ F some A ]
                """;
        try (var b = backend(livenessAssert)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
        }
        InductionResult plainRes = plainCheck(livenessAssert, 0, 5);
        assertEquals(plainRes.toString(), InductionStatus.INCONCLUSIVE, plainRes.status());
        assertTrue(plainRes.detail(), plainRes.detail().contains("liveness"));
    }

    @Test public void multiStepScenarioImpossibilityProvedViaNoInitPath() throws Exception {
        String multiStep = """
                A ?
                B ?
                [ initially some A ]
                [ G (some A => X some B) ]
                [ G (some B => X (1 = 0)) ]
                assert [ 1 = 0 ]
                """;
        try (var b = backend(multiStep)) {
            // k=0 (init) and k=1 (A -> B) are BOTH satisfiable; contradiction arises at k=2!
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(0));
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(1));
            assertEquals(OptionalInt.of(2), b.proveNoInfiniteTrace(4));

            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(2, r.depth());
            assertTrue(r.detail(), r.detail().contains("NoInitPath"));
        }
    }

    @Test public void pastAndFinallySafetyAssertionsWorkUnboundedly() throws Exception {
        String model = """
                A ?
                    assert [ finally x = 0 ]
                x -> integer
                [ initially (some A && x = 1) ]
                [ G (some A && X no A => x = 0) ]
                [ G (no A => X no A) ]
                assert [ initially !(previous some A) ]
                assert [ G (no A => once some A) ]
                """;
        try (var b = backend(model)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(3, results.size());
            for (InductionResult r : results) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            }
        }
    }

    @Test public void guardedOneStepCapturesProveOverUnboundedIntegersAndReals() throws Exception {
        for (String type : List.of("integer", "real")) {
            String model = """
                    Ego
                        speed -> %s
                        mode
                            mrmActive ?
                    [ let old = Ego.speed.dref in X (Ego.speed = old - 1) ]
                    assert [ let s = Ego.speed.dref in
                        ((Ego.mode.mrmActive && s > 0) => X (Ego.speed < s)) ]
                    assert [ let s = Ego.speed.dref in
                        (if s > 0 then X (Ego.speed < s) else X (Ego.speed = s - 1)) ]
                    assert [ let s = Ego.speed.dref in
                        (s <= 0 || X (Ego.speed < s)) ]
                    assert [ let s = Ego.speed.dref in
                        !(s > 0 && X (Ego.speed >= s)) ]
                    assert [ let s = Ego.speed.dref in
                        (s = s && X (Ego.speed < s)) ]
                    assert [ let s = Ego.speed.dref in
                        ((s > 0 && X (Ego.speed < s)) <=> s > 0) ]
                    assert [ let s = Ego.speed.dref in
                        ((s > 0 && X (Ego.speed >= s)) xor X (Ego.speed < s)) ]
                    assert [ let s = Ego.speed.dref in
                        (if X (Ego.speed < s) then s = s else X (Ego.speed > s)) ]
                    assert [ let s = Ego.speed.dref in
                        !(if X (Ego.speed < s) then s != s else X (Ego.speed > s)) ]
                    assert [ let s = Ego.speed.dref in let expected = s - 1 in
                        ((s > 0 => X (Ego.speed = expected)) && X (Ego.speed < s)) ]
                    assert [ all s : Ego.speed.dref | s > 0 => X (Ego.speed < s) ]
                    assert [ all s : Ego.speed.dref | let expected = s - 1 in
                        (if s > 0 then X (Ego.speed = expected) else X (Ego.speed < s)) ]
                    assert [ all e : Ego | let s = e.speed.dref in
                        (e.mode.mrmActive && s > 0 => X (e.speed < s)) ]
                    assert [ let s = Ego.speed.dref in all v : s | let expected = v - 1 in
                        (v > 0 => X (Ego.speed = expected)) ]
                    assert [ let s = Ego.speed.dref in
                        (let s = s - 1 in (s < 0 => X (Ego.speed = s))) && X (Ego.speed < s) ]
                    assert [ let s = 1 in
                        (if X (Ego.speed < 0) then s = 1 else s = 1) ]
                    assert [ all e : Ego | (if X (e.speed < 0) then some e else some e) ]
                    assert [ all s : Ego.speed.dref | all captured : s |
                        (s > 0 => X (Ego.speed = captured - 1)) ]
                    """.formatted(type);
            try (var b = backend(model)) {
                List<InductionResult> results = b.checkAssertionsByKInduction(1);
                assertEquals(18, results.size());
                for (InductionResult r : results) {
                    assertEquals(type + ": " + r, InductionStatus.PROVED, r.status());
                    assertEquals(r.toString(), 1, r.depth());
                    assertFalse(r.detail(), r.detail().contains("l2s"));
                }
            }
        }
    }

    @Test public void guardedOneStepCapturesKeepStrictDefinedness() throws Exception {
        for (String assertion : List.of(
                "let old = x.dref in (old = 1 => X (1 / old = 0))",
                "let old = x.dref in (if old = 0 then X (x = 0) else X (1 / old = 0))",
                "let old = x.dref in (old = 0 || (let bad = 1 / old in X (x = bad)))",
                "all old : x.dref | old = 1 => X (1 / old = 0)",
                "all old : x.dref | (if old = 0 then X (x = 0) else X (1 / old = 0))")) {
            String model = "x -> integer\n[x = 0]\nassert [ " + assertion + " ]\n";
            InductionResult r = plainCheck(model, 0, 2);
            assertEquals(assertion + ": " + r, InductionStatus.UNDEFINED, r.status());
            assertNotNull(r.witness());
        }
    }

    @Test public void guardedOneStepCapturesUseSourceGuardsAndDomains() throws Exception {
        String model = """
                x -> integer
                [ initially x = 0 ]
                [ X (x = 1) ]
                assert [ let old = x.dref in (old = 0 => X (x = old)) ]
                assert [ all old : x.dref | old = 0 => X (x = old) ]
                assert [ let old = x.dref in (if old = 0 then X (x = old) else X (x = 1)) ]
                """;
        for (int i = 0; i < 3; i++) {
            InductionResult r = plainCheck(model, i, 2);
            assertEquals(r.toString(), InductionStatus.COUNTEREXAMPLE, r.status());
            assertNotNull(r.witness());
        }
    }

    @Test public void guardedOneStepCapturesCancelOnlyNextLeavesAtParentDeath() throws Exception {
        List<String> assertions = List.of(
                "old = 0 && X (1 / old = 1)",
                "old = 0 && !(X (1 / old = 1))",
                "if X (this = old) then old = 1 else old = 1",
                "!(if X (this = old) then old = 1 else old = 1)",
                "old = 1 && X (this = old)",
                "1 / old = 1 && X (this = old)",
                "let bad = 1 / old in (old = 1 => X (this = bad))");
        List<InductionStatus> statuses = List.of(
                InductionStatus.PROVED, InductionStatus.PROVED,
                InductionStatus.PROVED, InductionStatus.PROVED,
                InductionStatus.COUNTEREXAMPLE, InductionStatus.UNDEFINED, InductionStatus.UNDEFINED);
        for (int i = 0; i < assertions.size(); i++) {
            for (String binder : List.of("let old = this.dref in", "all old : this.dref |")) {
                String model = """
                        Parent ?
                            x -> integer
                                assert [ %s (%s) ]
                            [ x = 0 ]
                        [ initially some Parent ]
                        [ X no Parent ]
                        """.formatted(binder, assertions.get(i));
                InductionResult r = plainCheck(model, 0, 2);
                assertEquals(binder + " " + assertions.get(i) + ": " + r, statuses.get(i), r.status());
            }
        }
    }

    @Test public void oneStepRelationalAssertionCatchesInitialStepDefinednessFailure() throws Exception {
        // Division by zero occurs ONLY at t = 0 in the let RHS; t >= 1 has x = 1.
        String model = """
                x -> integer
                [ initially x = 0 ]
                [ G (X (x = 1)) ]
                assert [ G (let old = 1 / x in X (x >= 0)) ]
                """;
        try (var b = backend(model)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.UNDEFINED, r.status());
            assertEquals(0, r.depth());
            assertNotNull(r.witness());
        }
    }

    @Test public void finalModifiersInitializersAndSurfaceTransitionsWorkInKInduction() throws Exception {
        // Globally final reference, guarded undefined initializer on absent feature, and surface --> / -->>.
        String model = """
                final c -> integer
                absentRef -> integer ? := 1 / 0
                [ G no absentRef ]
                xor Phase
                    start
                    running
                    done
                [ initially some Phase.start ]
                [ some Phase.start --> some Phase.running ]
                [ some Phase.running -->> some Phase.done ]
                assert [ G (let old = c.dref in X (c = old)) ]
                assert [ G no absentRef ]
                assert [ G (some Phase.running => X (some Phase.running || some Phase.done)) ]
                """;
        try (var b = backend(model)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(3, results.size());
            for (InductionResult r : results) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            }
        }
    }

    @Test public void resourceExhaustionAndFreezeLtlReportInconclusiveNeverProved() throws Exception {
        // Resource limit exhaustion (Z3 UNKNOWN) must report INCONCLUSIVE.
        var input = ToIr.toIr("x -> integer\n[ initially x = 0 ]\n[ G (let old = x.dref in X (x = old + 1)) ]\nassert [ G (x >= 0) ]\n",
                ToIr.LetMode.CAPTURE);
        try (var b = new Z3Backend(input, new Z3Options(Map.of(), null, null, 0, 1, 10000, true, false, 256, 2))) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
        }

        // Unbounded primitive capture crossing G (freeze-LTL) cleanly reports INCONCLUSIVE.
        String freeze = """
                x -> integer
                [ initially (let x0 = x.dref in G (x >= x0)) ]
                assert [ G (x >= 0) ]
                """;
        try (var b = backend(freeze)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("unsupported"));
        }
    }

    @Test public void capturedPreviousPreservesObsCongruenceAndLassoSoundness() throws Exception {
        // History-dependent transition: valid infinite trace 3 -> 0 -> 1 -> 0 -> 2 -> 2 -> ...
        // Two visits to x=0 have different predecessors (3 vs 1) and successors (1 vs 2).
        // Simple-path pruning must preserve predecessor history and certify counterexample at step 4.
        String historyDependent = """
                x -> integer
                [ x = 0 || x = 1 || x = 2 || x = 3 ]
                [ initially x = 3 ]
                [ let now = x.dref in
                    (if now = 0
                     then (if previous (x = now + 3) then X (x = 1) else X (x = 2))
                     else X (x = (if now = 3 || now = 1 then 0 else 2))) ]
                assert [ x != 2 ]
                assert [ x >= 0 && x <= 3 ]
                """;
        try (var b = backend(historyDependent)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(results.get(0).toString(), InductionStatus.COUNTEREXAMPLE, results.get(0).status());
            assertEquals(4, results.get(0).depth());
            assertNotNull(results.get(0).witness());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
        }

        // Strictly decreasing x in {0, 1} has no infinite trace (NoInitPath 2).
        // Must not certify a constant loop; must report VACUOUS via NoInitPath 2.
        String strictlyDecreasing = """
                x -> integer
                [ x = 0 || x = 1 ]
                [ let now = x.dref in !(previous (x <= now)) ]
                assert [ 1 = 0 ]
                """;
        try (var b = backend(strictlyDecreasing)) {
            assertEquals(OptionalInt.of(2), b.proveNoInfiniteTrace(4));
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(2, r.depth());
            assertTrue(r.detail(), r.detail().contains("NoInitPath"));
        }

        // Positive captured-previous lasso: alternating 2 -> 0 -> 2 -> 0 -> ... satisfies x[t-1] != x[t].
        String alternating = """
                x -> integer
                [ x = 0 || x = 2 ]
                [ initially x = 2 ]
                [ let now = x.dref in !(previous (x = now)) ]
                assert [ x != 0 ]
                """;
        try (var b = backend(alternating)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.COUNTEREXAMPLE, r.status());
            assertEquals(1, r.depth());
            assertNotNull(r.witness());
            assertTrue("Alternating cycle needs at least 2 distinct cycle states", r.witness().states().size() >= 3);
        }
    }

    @Test public void capturedPastInsideXAssertionReturnsInconclusiveWithoutCrash() throws Exception {
        // Both `let` and `all` forms with non-state-local body under X must return INCONCLUSIVE cleanly.
        String letPastInX = """
                x -> integer
                assert [ let old = x.dref in X (previous (x = old)) ]
                """;
        try (var b = backend(letPastInX)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("state-local"));
        }

        String quantPastInX = """
                x -> integer
                assert [ all old : x.dref | X (previous (x = old)) ]
                """;
        try (var b = backend(quantPastInX)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("state-local"));
        }
    }

    @Test public void nestedValueLevelTemporalCapturesAndPolarityBarriersRemainSound() throws Exception {
        // Captured depth > 1 hidden inside a value-level conditional must be rejected as INCONCLUSIVE.
        String depth2Next = """
                x -> integer
                [ x = 0 || x = 1 || x = 2 ]
                [ initially x = 0 ]
                [ let now = x.dref in X (x = (if X (x = now) then 1 else 2)) ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(depth2Next)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("unsupported"));
        }

        String depth2Prev = """
                x -> integer
                [ x = 0 || x = 1 || x = 2 ]
                [ initially x = 0 ]
                [ let now = x.dref in previous (x = (if previous (x = now) then 1 else 2)) ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(depth2Prev)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("unsupported"));
        }

        // Value-level `if (G (x = 0)) then 1 else 0` uses G in both polarities (no fair infinite trace exists):
        // plain safety checking (fairness dropped) must not certify the unfair loop;
        // finite-state l2s enforces GF(v_G \/ x != 0) and detects vacuity (no fair infinite trace).
        String valueIfAlways = """
                x -> integer
                [ x = 0 || x = 1 ]
                [ x = (if G (x = 0) then 1 else 0) ]
                assert [ 1 = 0 ]
                """;
        InductionResult plainRes = plainCheck(valueIfAlways, 0, 4);
        assertEquals(plainRes.toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, plainRes.status());
        assertNull(plainRes.witness());
        try (var b = backend(valueIfAlways)) {
            InductionResult r = b.checkAssertionsByKInduction(4).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertTrue(r.detail(), r.detail().contains("no fair infinite trace"));
        }

        // Quantified past assertion over finite object domain shares deterministic past latches across frames.
        String quantOnce = """
                A 2
                  x -> integer
                [ all a : A | initially a.x = 0 ]
                [ all a : A | let old = a.x.dref in X (a.x = old + 1) ]
                assert [ all a : A | once (a.x = 0) ]
                """;
        try (var b = backend(quantOnce)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
        }
    }

    @Test public void simultaneousKInductionProvesMutuallyInductiveAndIsolatesFalseAssertions() throws Exception {
        // Neither `x >= 0` nor `y >= 0` is 1-inductive alone (`x' = y + 1`, `y' = x + 1`),
        // yet their conjunction is simultaneously 1-inductive. A false third assertion (`x < 5`)
        // must be cleanly peeled off by Houdini subset shrinking without poisoning the true pair.
        String mutualWithFalse = """
                x -> integer
                y -> integer
                [ initially x = 0 && y = 0 ]
                [ let ox = x.dref in let oy = y.dref in X (x = oy + 1 && y = ox + 1) ]
                assert [ x >= 0 ]
                assert [ y >= 0 ]
                assert [ x < 5 ]
                """;
        try (var b = backend(mutualWithFalse)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(3, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(1, results.get(0).depth());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("simultaneous"));
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertEquals(1, results.get(1).depth());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("simultaneous"));
            assertEquals(results.get(2).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, results.get(2).status());
            assertEquals(5, results.get(2).depth());
        }

        // False-dependency soundness check: once `x` hits 3 it stays at -1 forever (`x = 0,1,2,3,-1,-1,...`),
        // so `x >= 0` fails at step 4 and `y >= 0` fails at step 11 (`y = 0,0,1,3,6,5,4,3,2,1,0,-1`).
        // Neither may be proved at k=1 despite passing Base(1) and `y >= 0` being inductive under false `x >= 0`.
        String falseDep = """
                x -> integer
                y -> integer
                [ initially x = 0 && y = 0 ]
                [ let ox = x.dref in let oy = y.dref in
                    (if ox >= 0 && ox < 3 then X (x = ox + 1 && y = oy + ox)
                     else X (x = -1 && y = oy + ox)) ]
                assert [ x >= 0 ]
                assert [ y >= 0 ]
                """;
        try (var b = backend(falseDep)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(12);
            assertEquals(2, results.size());
            assertNotEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertNotEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertEquals(4, results.get(0).depth());
            assertEquals(11, results.get(1).depth());
        }

        // Cyclic reset accumulator (`x = 0,1,2,3,-1,0,1,2,3,-1,...`): `x >= 0` fails at step 4,
        // while `y >= 0` genuinely holds forever (net +5 per cycle) and is proved via Houdini (`x >= -1, x <= 3`) + k=2!
        String cyclicReset = """
                x -> integer
                y -> integer
                [ initially x = 0 && y = 0 ]
                [ let ox = x.dref in let oy = y.dref in
                    (if ox < 3 then X (x = ox + 1 && y = oy + ox)
                     else X (x = -1 && y = oy + ox)) ]
                assert [ x >= 0 ]
                assert [ y >= 0 ]
                """;
        try (var b = backend(cyclicReset)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, results.get(0).status());
            assertEquals(4, results.get(0).depth());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertEquals(2, results.get(1).depth());
        }
    }

    @Test public void houdiniSynthesizesUnaryAndPairwiseAuxiliaryInvariants() throws Exception {
        // Classic non-inductive accumulator: ONLY `assert [ y >= 0 ]` is given (no helper `x >= 0`).
        // Plain k-induction fails at every depth; Houdini synthesizes `x >= 0` and proves at k=1.
        String accumulator = """
                x -> integer
                y -> integer
                [ initially x = 0 && y = 0 ]
                [ let ox = x.dref in let oy = y.dref in X (x = ox + 1 && y = oy + ox) ]
                assert [ y >= 0 ]
                """;
        try (var b = backend(accumulator)) {
            InductionResult r = b.checkAssertionsByKInduction(4).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertEquals(1, r.depth());
            assertTrue(r.detail(), r.detail().contains("synthesized invariant"));
        }

        // Pairwise equality synthesis: `a = b` is needed to prove `c = 0` after `a >= 5`.
        // Plain k-induction fails for every k; Houdini discovers `a <= b` and `a >= b`.
        String pairwise = """
                a -> integer
                b -> integer
                c -> integer
                [ initially a = 0 && b = 0 && c = 0 ]
                [ let oa = a.dref in let ob = b.dref in let oc = c.dref in
                    (if oa < 5
                     then X (a = oa + 1 && b = ob + 1 && c = oc)
                     else X (a = oa + 1 && b = ob + 1 && c = oc + (oa - ob))) ]
                assert [ c = 0 ]
                """;
        try (var b = backend(pairwise)) {
            InductionResult r = b.checkAssertionsByKInduction(4).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertEquals(1, r.depth());
            assertTrue(r.detail(), r.detail().contains("synthesized invariant"));
        }

        // Real-valued accumulator strengthened via Houdini (`x >= 0.0`).
        String realAccum = """
                x -> real
                y -> real
                [ initially x = 0.0 && y = 0.0 ]
                [ let ox = x.dref in let oy = y.dref in X (x = ox + 1.0 && y = oy + ox) ]
                assert [ y >= 0.0 ]
                """;
        try (var b = backend(realAccum)) {
            InductionResult r = b.checkAssertionsByKInduction(4).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertEquals(1, r.depth());
        }
    }

    @Test public void spacerChcProvesNonTemplateLinearInvariantsAndRespectsSoundnessBoundaries() throws Exception {
        // Non-template linear invariant `y >= 2 * x` across an unbounded mode switch:
        // plain k-induction fails at every k and unit-coefficient Houdini templates cannot express
        // `y >= 2 * x`; Z3 Spacer CHC (IC3/PDR) synthesizes `y >= 2 * x` automatically.
        String modeSwitch = """
                x -> integer
                y -> integer
                mode -> integer
                [ initially x = 0 && y = 0 && mode = 0 ]
                [ let ox = x.dref in let oy = y.dref in let om = mode.dref in
                    (if om = 0
                     then (X (x = ox + 1 && y = oy + 2 && mode = 0) || X (x = ox && y = oy && mode = 1))
                     else X (x = ox - 1 && y = oy - 2 && mode = 1)) ]
                assert [ mode = 1 => y >= 2 * x ]
                """;
        try (var b = backend(modeSwitch)) {
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("Spacer CHC"));
        }

        // False tighter assertion on the same mode-switch model must NOT be proved.
        String modeSwitchFalse = """
                x -> integer
                y -> integer
                mode -> integer
                [ initially x = 0 && y = 0 && mode = 0 ]
                [ let ox = x.dref in let oy = y.dref in let om = mode.dref in
                    (if om = 0
                     then (X (x = ox + 1 && y = oy + 2 && mode = 0) || X (x = ox && y = oy && mode = 1))
                     else X (x = ox - 1 && y = oy - 2 && mode = 1)) ]
                assert [ mode = 1 => y >= 2 * x + 1 ]
                """;
        try (var b = backend(modeSwitchFalse)) {
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertNotEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertEquals(1, r.depth());
        }

        // Static parameter preserved across V0 -> V1 inside Spacer CHC.
        String staticParamSpacer = """
                final limit -> integer
                x -> integer
                y -> integer
                mode -> integer
                [ limit >= 0 ]
                [ initially x = limit && y = 2 * limit && mode = 0 ]
                [ let ox = x.dref in let oy = y.dref in let om = mode.dref in
                    (if om = 0
                     then (X (x = ox + 1 && y = oy + 2 && mode = 0) || X (x = ox && y = oy && mode = 1))
                     else X (x = ox - 1 && y = oy - 2 && mode = 1)) ]
                assert [ mode = 1 => y >= 2 * x ]
                """;
        try (var b = backend(staticParamSpacer)) {
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("Spacer CHC"));
        }

        // Adversarial Spacer soundness with captured `previous`:
        // Trace 3 -> 0 -> 1 -> 0 -> 2 violates `x != 2` at step 4; running with maxDepth=2 escalates directly
        // to Spacer, which must preserve the (hasPrev, prevSlots) Markov state and not falsely prove `x != 2`.
        String capturedPrevSpacer = """
                x -> integer
                [ x = 0 || x = 1 || x = 2 || x = 3 ]
                [ initially x = 3 ]
                [ let now = x.dref in
                    (if now = 0
                     then (if previous (x = now + 3) then X (x = 1) else X (x = 2))
                     else X (x = (if now = 3 || now = 1 then 0 else 2))) ]
                assert [ x != 2 ]
                assert [ x >= 0 && x <= 3 ]
                """;
        try (var b = backend(capturedPrevSpacer)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(2);
            assertEquals(results.get(0).toString(), InductionStatus.INCONCLUSIVE, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
        }

        // 1-step relational X assertion escalated to Spacer CHC (exercises Rule 3b).
        String oneStepSpacer = """
                x -> integer
                y -> integer
                mode -> integer
                [ initially x = 0 && y = 0 && mode = 0 ]
                [ let ox = x.dref in let oy = y.dref in let om = mode.dref in
                    (if om = 0
                     then (X (x = ox + 1 && y = oy + 2 && mode = 0) || X (x = ox && y = oy && mode = 1))
                     else X (x = ox - 1 && y = oy - 2 && mode = 1)) ]
                assert [ let om = mode.dref in X (om = 1 => y >= 2 * x) ]
                """;
        try (var b = backend(oneStepSpacer)) {
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("Spacer CHC"));
        }

        // Unsupported Spacer sort (string): gracefully skips Spacer on escalation and returns INCONCLUSIVE.
        String stringModel = """
                s -> string
                x -> integer
                [ initially s = "init" && x = 0 ]
                [ let ox = x.dref in let os = s.dref in
                    (if ox < 10 then X (x = ox + 1 && s = os) else X (x = ox + 1 && s = "done")) ]
                assert [ s = "init" ]
                """;
        try (var b = backend(stringModel)) {
            InductionResult r = b.checkAssertionsByKInduction(2).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
        }
    }

    private static String fairCycle(int length) {
        StringBuilder model = new StringBuilder("xor Phase\n");
        for (int i = 0; i < length; i++) model.append("    s").append(i).append('\n');
        model.append("[ initially some Phase.s0 ]\n");
        for (int i = 0; i < length; i++) {
            model.append("[ some Phase.s").append(i).append(" => X some Phase.s")
                    .append((i + 1) % length).append(" ]\n");
        }
        return model.append("[ some Phase.s0 -->> some Phase.s1 ]\n").toString();
    }

    private static void assertFairCycle(Solution.Trace trace, int length) {
        assertNotNull(trace);
        assertTrue(trace.states().size() >= length);
        assertTrue(trace.loopState() >= 0 && trace.loopState() < trace.states().size());
        for (int i = 0; i < trace.states().size(); i++) {
            var phase = trace.states().get(i).topLevel().stream()
                    .filter(c -> c.name().equals("Phase")).findFirst().orElseThrow();
            assertEquals(1, phase.children().size());
            assertEquals("s" + i % length, phase.children().getFirst().name());
        }
        // The closing edge must advance the same cycle, so it visits every fairness state.
        assertEquals(trace.states().size() % length, trace.loopState() % length);
    }

    @Test public void fairLassoCertificationCanExceedProofDepthInBothPhases() throws Exception {
        String model = fairCycle(8) + """
                assert [ no Phase.s0 ]
                assert [ 1 / #Phase.s1 = 0 ]
                """;
        var input = ToIr.toIr(model, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        try (var b = new Z3Backend(input, Z3Options.DEFAULT)) {
            List<InductionResult> shallow = b.checkAssertionsByKInduction(3, 3);
            assertEquals(shallow.get(0).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, shallow.get(0).status());
            assertEquals(shallow.get(1).toString(), InductionStatus.UNCONFIRMED_UNDEFINED, shallow.get(1).status());

            List<InductionResult> certified = b.checkAssertionsByKInduction(3, 10);
            assertEquals(certified.get(0).toString(), InductionStatus.COUNTEREXAMPLE, certified.get(0).status());
            assertEquals(certified.get(1).toString(), InductionStatus.UNDEFINED, certified.get(1).status());
            for (InductionResult result : certified) {
                assertFairCycle(result.witness(), 8);
                assertTrue(result.detail(), result.detail().contains("certified fair infinite lasso"));
                assertTrue(result.toString(), result.witness().states().size() > 3);
            }
        }
    }

    @Test public void traceLengthRaisesCertificationHorizonBeyondDefault() throws Exception {
        // A real-valued slot prevents finite-state l2s proofs; certification remains sound.
        var input = ToIr.toIr(fairCycle(12) + "r -> real\n[ r = 0.0 ]\nassert [ no Phase.s0 ]\n",
                ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        try (var b = new Z3Backend(input, Z3Options.DEFAULT.withKInductionDepth(3))) {
            InductionResult shallow = b.checkAssertionsByKInduction().getFirst();
            assertEquals(shallow.toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, shallow.status());
        }
        try (var b = new Z3Backend(input, Z3Options.DEFAULT.withKInductionDepth(3).withTraceLength(14))) {
            InductionResult configured = b.checkAssertionsByKInduction().getFirst();
            assertEquals(configured.toString(), InductionStatus.COUNTEREXAMPLE, configured.status());
            assertFairCycle(configured.witness(), 12);
            InductionResult explicitDepth = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(explicitDepth.toString(), InductionStatus.COUNTEREXAMPLE, explicitDepth.status());

            ByteArrayOutputStream bytes = new ByteArrayOutputStream();
            var io = new Repl.Io(new BufferedReader(new StringReader("ki 3\nquit\n")),
                    new PrintStream(bytes), new PrintStream(bytes));
            List<Solution> shown = new ArrayList<>();
            assertEquals(2, b.checkStatus(io, null, value -> shown.add(value.solution())));
            assertEquals(1, shown.size());
            assertFairCycle((Solution.Trace) shown.getFirst(), 12);
            assertTrue(bytes.toString(), bytes.toString().contains("certified infinite-trace counterexample"));
            bytes.reset();
            new Repl(b, io, false, Repl.View.TEXT).run();
            assertTrue(bytes.toString(), bytes.toString().contains("certified infinite-trace counterexample"));
        }
    }

    @Test public void finiteStateL2SProvesFullLtlAndFairnessDependentSafety() throws Exception {
        // 1. Cyclic finite state machine: G F green (PROVED), red => red U green (PROVED),
        //    and false F G red (certified fair lasso COUNTEREXAMPLE).
        String trafficLight = """
                xor Light
                    red
                    green
                    yellow
                [ initially some Light.red ]
                [ G (some Light.red => X some Light.green) ]
                [ G (some Light.green => X some Light.yellow) ]
                [ G (some Light.yellow => X some Light.red) ]
                assert [ G (F some Light.green) ]
                assert [ G (some Light.red => (some Light.red U some Light.green)) ]
                assert [ F (G some Light.red) ]
                """;
        try (var b = backend(trafficLight)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(3, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("l2s"));
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("l2s"));
            assertEquals(results.get(2).toString(), InductionStatus.COUNTEREXAMPLE, results.get(2).status());
            assertNotNull(results.get(2).witness());
        }

        // 2. Bounded modulo integer counter (provably finite via 1-inductive [0..3] box bound without --minint/--maxint).
        String modCounter = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in (if ox < 3 then X (x = ox + 1) else X (x = 0)) ]
                assert [ G (F (x = 3)) ]
                assert [ G (F (x = 4)) ]
                """;
        try (var b = backend(modCounter)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("l2s"));
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }

        // 3. Fairness-dependent safety proof: `trap` is absorbing so `GF Mode.b` forbids entering `trap`.
        String fairSafety = """
                xor Mode
                    a
                    b
                    trap
                [ initially some Mode.a ]
                [ G (some Mode.a => X (some Mode.b || some Mode.trap)) ]
                [ G (some Mode.b => X some Mode.a) ]
                [ G (some Mode.trap => X some Mode.trap) ]
                [ G (F some Mode.b) ]
                assert [ no Mode.trap ]
                """;
        try (var b = backend(fairSafety)) {
            InductionResult r = b.checkAssertionsByKInduction(8).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
        }

        // 4. Same model with `trap` returning to `a`: `a -> trap -> a -> b -> a` IS fair -> certified COUNTEREXAMPLE!
        String fairCounter = """
                xor Mode
                    a
                    b
                    trap
                [ initially some Mode.a ]
                [ G (some Mode.a => X (some Mode.b || some Mode.trap)) ]
                [ G (some Mode.b => X some Mode.a) ]
                [ G (some Mode.trap => X some Mode.a) ]
                [ G (F some Mode.b) ]
                assert [ no Mode.trap ]
                """;
        try (var b = backend(fairCounter)) {
            InductionResult r = b.checkAssertionsByKInduction(8).getFirst();
            assertEquals(r.toString(), InductionStatus.COUNTEREXAMPLE, r.status());
            assertNotNull(r.witness());
        }

        // 5. Captured-previous finite-state l2s soundness:
        //    Trace is uniquely `3 -> 0 -> 1 -> 0 -> 2 -> 2 -> ...`, so `F (x = 2)` is PROVED
        //    while `G (F (x = 1))` is refuted with a certified fair lasso.
        String capturedPrevL2s = """
                x -> integer
                [ x = 0 || x = 1 || x = 2 || x = 3 ]
                [ initially x = 3 ]
                [ let now = x.dref in
                    (if now = 0
                     then (if previous (x = now + 3) then X (x = 1) else X (x = 2))
                     else X (x = (if now = 3 || now = 1 then 0 else 2))) ]
                assert [ F (x = 2) ]
                assert [ G (F (x = 1)) ]
                """;
        try (var b = backend(capturedPrevL2s)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }

        // 6. Explicitly bounded integer options (minInt=0, maxInt=3) enable finite-state l2s directly.
        String boundedOptModel = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in X (x = (if ox < 3 then ox + 1 else 0)) ]
                assert [ G (F (x = 2)) ]
                """;
        var boundedInput = ToIr.toIr(boundedOptModel, ToIr.LetMode.CAPTURE);
        try (var b = new Z3Backend(boundedInput, new Z3Options(Map.of(), java.math.BigInteger.ZERO,
                java.math.BigInteger.valueOf(3), 15000, 0, 10000, true, false, 256, 2))) {
            InductionResult r = b.checkAssertionsByKInduction(8).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
        }

        // 7. T2 parent-lifetime cancellation on a nested liveness assertion:
        //    `assert [ F some D ]` is attached to `C` (whose parent is `P`), so if `P` vanishes at t+1,
        //    `F some D` is cancelled by T2 parent absence (`~parentPresent(C, t+1)`).
        String t2Liveness = """
                P ?
                    C ?
                        D ?
                        [ G (no D => X (some D || no P)) ]
                        assert [ F some D ]
                """;
        try (var b = backend(t2Liveness)) {
            InductionResult r = b.checkAssertionsByKInduction(8).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
        }
    }

    @Test public void infiniteStateL2SNeverFalselyProvesLivenessYetCertifiesFairLassos() throws Exception {
        // 1. Infinite-state l2s boundary (`l2s_unsound_on_infinite_state`):
        //    `x' = x + 1` has no bad lasso, yet `F (x < 0)` is false -> must return INCONCLUSIVE.
        String divergingInt = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in X (x = ox + 1) ]
                assert [ F (x < 0) ]
                """;
        try (var b = backend(divergingInt)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("finite-state"));
        }

        // 2. Bounded-interval dense `real` is still infinite-state (`1, 1/2, 1/4, ...` never hits 0.0):
        //    must return INCONCLUSIVE rather than PROVED.
        String denseReal = """
                x -> real
                [ x >= 0.0 && x <= 1.0 ]
                [ initially x = 1.0 ]
                [ let ox = x.dref in X (x = ox / 2.0) ]
                assert [ F (x = 0.0) ]
                """;
        try (var b = backend(denseReal)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("finite-state"));
        }

        // 3. Infinite-state model WITH a genuine fair lasso counterexample:
        //    `x' = x || x' = x + 1` stutters at `0 -> (0)^omega`, violating `F (x = 5)` -> CERTIFIED COUNTEREXAMPLE!
        String infiniteWithLasso = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in (X (x = ox) || X (x = ox + 1)) ]
                assert [ F (x = 5) ]
                """;
        try (var b = backend(infiniteWithLasso)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.COUNTEREXAMPLE, r.status());
            assertNotNull(r.witness());
        }
    }

    @Test public void nestedNextAroundCapturedNextPreservesLoopBoundaryConsistency() throws Exception {
        // Nested X around captured X (assertion truth):
        // `x = 0` holds everywhere, so `F (X (let old = x.dref in X (x = old)))` must be PROVED.
        String truthRepro = """
                x -> integer
                [ x = 0 ]
                assert [ F (X (let old = x.dref in X (x = old))) ]
                assert [ F (X (all old : x.dref | X (x = old))) ]
                assert [ F (X (x = (let old = x.dref in (if X (x = old) then 0 else 1)))) ]
                assert [ historically (let old = x.dref in X (x = old)) ]
                """;
        try (var b = backend(truthRepro)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(4, results.size());
            for (InductionResult r : results) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            }
        }

        // Nested X around captured X (assertion definedness):
        // Well-defined divisor `old + 1` must be PROVED, while division by `old` (= 0) certifies UNDEFINED.
        String defRepro = """
                x -> integer
                [ x = 0 ]
                assert [ F (X (let old = x.dref in X (1 / (old + 1) = 1))) ]
                assert [ F (X (let old = x.dref in X (1 / old = 1))) ]
                """;
        try (var b = backend(defRepro)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.UNDEFINED, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }

        // Unsatisfiable model with nested X around captured X (`NoInitPath 2`):
        // neither safety lasso certification nor l2s may certify a bogus trace; reports VACUOUS.
        String unsatModel = """
                x -> integer
                [ x = 0 ]
                [ X (let old = x.dref in X (x = old + 1)) ]
                assert [ 1 = 0 ]
                assert [ F (x = 1) ]
                """;
        try (var b = backend(unsatModel)) {
            assertEquals(OptionalInt.of(2), b.proveNoInfiniteTrace(4));
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.VACUOUS, results.get(0).status());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("NoInitPath"));
            assertEquals(results.get(1).toString(), InductionStatus.VACUOUS, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("NoInitPath"));
        }

        // Plain safety checker must likewise report VACUOUS rather than certifying a bogus trace.
        InductionResult plainUnsat = plainCheck(unsatModel, 0, 6);
        assertEquals(plainUnsat.toString(), InductionStatus.VACUOUS, plainUnsat.status());
        assertTrue(plainUnsat.detail(), plainUnsat.detail().contains("NoInitPath"));

        // `finalref` / `finaltarget` lower to quantifiers over symbolic object references
        // (`all y : x.dref | X (y in x.dref)`), which must compile as registered 1-step latches.
        String finalRefModel = """
                abstract Engine
                gas : Engine
                electric : Engine
                Car
                    finalref motor -> Engine
                    finaltarget backup -> Engine
                assert [ Car.motor = gas => G Car.motor = gas ]
                assert [ Car.backup = gas => G Car.backup = gas ]
                """;
        try (var b = backend(finalRefModel)) {
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(4));
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
        }
    }

    @Test public void nestedFinallyUnderAlwaysNextAndNegatedEventuallyPreservesDeathTransitionGuard() throws Exception {
        // Under G, X, or !F !, `finally` must fire only at actual death transitions (alive at t-1, dead at t),
        // not at every step after the context is already gone.
        String positive = """
                A
                  B ?
                    assert [ G (finally (some c)) ]
                    assert [ X (finally (some c)) ]
                    assert [ !(F !(finally (some c))) ]
                c ?
                [ some A.B => some c ]
                """;
        try (var b = backend(positive)) {
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(4));
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(3, results.size());
            for (InductionResult r : results) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            }
        }

        // Strict definedness of `G (finally ...)` when `c` is optional and present whenever `B` is alive.
        String positiveDef = """
                A
                  B ?
                    assert [ G (finally (c.dref = 1)) ]
                    assert [ X (finally (c.dref = 1)) ]
                c -> integer ?
                [ some A.B => (some c && c = 1) ]
                """;
        try (var b = backend(positiveDef)) {
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(4));
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(2, results.size());
            for (InductionResult r : results) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            }
        }

        // Negative control: `B` can be alive at step 1 without `c` and die at step 2 -> genuine counterexample.
        String negative = """
                A
                  B ?
                    assert [ G (finally (some c)) ]
                    assert [ X (finally (some c)) ]
                c ?
                [ initially (some A.B => some c) ]
                """;
        try (var b = backend(negative)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.COUNTEREXAMPLE, results.get(0).status());
            assertNotNull(results.get(0).witness());
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }
    }

    @Test public void unsatisfiableModelFairnessReportsVacuousNotProved() throws Exception {
        // Every finite prefix exists (`NoInitPath` never fires), yet `[ F some a ]` and `[ G no a ]`
        // admit no fair infinite trace -> assertions must be reported as VACUOUS, not PROVED.
        String unsatFair = """
                a ?
                [ F some a ]
                [ G no a ]
                assert [ 1 = 0 ]
                assert [ no a ]
                """;
        try (var b = backend(unsatFair)) {
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(4));
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.VACUOUS, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.VACUOUS, results.get(1).status());
        }
    }

    @Test public void monitorLatchesAreIncludedInSimplePathEquality() throws Exception {
        // Model alternates `0 -> 1 -> 0 -> 1 -> ...`.
        // Assertion `!(x = 1 && previous (x = 0 && once (x = 1)))` holds at t = 0, 1, 2 and fails at t = 3.
        // Every Step(2) path reaching the violation has x(0)=1, x(1)=0, x(2)=1 (repeating model state x=1
        // with distinct monitor latch values). Dropping monitor latches from SimplePath would falsely prove
        // the assertion at k=2; keeping them certifies the counterexample at step 3.
        String model = """
                x -> integer
                [ x = 0 || x = 1 ]
                [ initially x = 0 ]
                [ G (x = 0 => X (x = 1)) ]
                [ G (x = 1 => X (x = 0)) ]
                assert [ !(x = 1 && previous (x = 0 && once (x = 1))) ]
                """;
        InductionResult plain2 = plainCheck(model, 0, 2);
        assertEquals("Must not falsely prove at k=2 via model-only SimplePath",
                InductionStatus.INCONCLUSIVE, plain2.status());
        try (var b = backend(model)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.COUNTEREXAMPLE, r.status());
            assertEquals(3, r.depth());
            assertNotNull(r.witness());
        }
    }

    @Test(timeout = 20000) public void streamsProofBeforeLaterWorkAndKeepsFinalSourceOrder() throws Exception {
        String model = """
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ x < 2000 ]
                assert [ G (x >= 0) ]
                """;
        List<InductionResult> events = new ArrayList<>();
        try (var b = backend(model)) {
            List<InductionResult> results;
            try {
                results = b.checkAssertionsByKInduction(2000, 2, result -> {
                    events.add(result);
                    if (result.status() == InductionStatus.PROVED) Thread.currentThread().interrupt();
                });
            } finally {
                Thread.interrupted();
            }
            // Interrupt at the first proof, not after the slow first assertion has finished.
            assertEquals(InductionStatus.INCONCLUSIVE, results.get(0).status());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("interrupted"));
            assertEquals(InductionStatus.PROVED, results.get(1).status());
            assertEquals(1, results.get(1).depth());
            assertFalse(results.get(1).traceEstablished());
            assertEquals(List.of(results.get(1), results.get(0)), events);
        }
    }

    @Test(timeout = 20000) public void checkStatusFlushesEachProofBeforeContinuing() throws Exception {
        var input = ToIr.toIr("""
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ x < 2000 ]
                assert [ G (x >= 0) ]
                """, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        var bytes = new java.io.ByteArrayOutputStream() {
            @Override public void flush() {
                if (toString(java.nio.charset.StandardCharsets.UTF_8).contains("Assertion proved")) {
                    Thread.currentThread().interrupt();
                }
            }
        };
        // No automatic println flush: only the backend's explicit flush exposes the proof
        // and interrupts the next check. Otherwise the slow assertion would run to completion.
        var output = new java.io.PrintStream(new java.io.BufferedOutputStream(bytes, 65536), false,
                java.nio.charset.StandardCharsets.UTF_8);
        var io = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")), output, output);
        try (var b = new Z3Backend(input, Z3Options.DEFAULT.withKInductionDepth(2000))) {
            try {
                assertEquals(3, b.checkStatus(io, null, null));
                String text = bytes.toString(java.nio.charset.StandardCharsets.UTF_8);
                assertTrue(text, text.contains("Assertion proved"));
                assertTrue(text, text.contains("interrupted"));
            } finally {
                output.close();
                Thread.interrupted();
            }
        }
    }

    @Test public void streamedProofIsRefinedWhenFairModelEmptinessIsEstablished() throws Exception {
        String model = """
                a ?
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ some a || no a ]
                """;
        List<InductionResult> events = new ArrayList<>();
        try (var b = backend(model)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(3, 3, events::add);
            assertEquals(2, events.size());
            assertEquals(InductionStatus.PROVED, events.getFirst().status());
            assertFalse(events.getFirst().traceEstablished());
            assertEquals(InductionStatus.VACUOUS, events.getLast().status());
            assertFalse(events.getLast().traceEstablished());
            assertEquals(results, List.of(events.getLast()));
            assertEquals(results, b.checkAssertionsByKInduction(3, 3));
        }
    }

    @Test public void streamedProofIsRefinedWhenFairModelTraceIsCertified() throws Exception {
        // Length-3 fair lasso exceeds the upfront depth=1 probe when maxSuffixLength=0,
        // so the safety proof streams first as qualified and is refined once final feasibility certifies the trace.
        String model = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in (if old < 2 then X (x = old + 1) else X (x = 2)) ]
                [ initially (sometime x = 2) ]
                assert [ x >= 0 ]
                """;
        List<InductionResult> events = new ArrayList<>();
        try (var b = backend(model)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(4, 0, events::add);
            assertEquals(2, events.size());
            assertEquals(InductionStatus.PROVED, events.getFirst().status());
            assertFalse(events.getFirst().traceEstablished());
            assertEquals(InductionStatus.PROVED, events.getLast().status());
            assertTrue(events.getLast().traceEstablished());
            assertEquals(results, List.of(events.getLast()));
        }
    }

    @Test public void toggleModelStreamsEachProofOnceWithoutDuplicateUpdates() throws Exception {
        String model = """
                a ?
                [ G (some a => X no a) ]
                [ G (no a => X some a) ]
                assert [ G (some a || no a) ]
                assert [ G F (some a) ]
                assert [ G (some a => X no a) ]
                """;
        List<InductionResult> events = new ArrayList<>();
        try (var b = backend(model)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5, 5, events::add);
            assertEquals(3, results.size());
            assertEquals("Common satisfiable toggle model must emit one event per assertion", 3, events.size());
            for (InductionResult r : events) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
                assertTrue(r.toString(), r.traceEstablished());
            }
        }
    }

    @Test public void modelFileTraceLengthOptionRaisesCertificationHorizon() throws Exception {
        // Reproducer for #249 follow-up: //# OPTIONS --tl 14 in the model file must raise
        // fair-lasso certification depth even when --tl is not passed on the command line.
        String model = "//# OPTIONS --tl 14\n" + fairCycle(12)
                + "r -> real\n[ r = 0.0 ]\nassert [ no Phase.s0 ]\n";
        var input = ToIr.toIr(model, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        try (var b = new Z3Backend(input, Z3Options.DEFAULT.withKInductionDepth(3))) {
            InductionResult configured = b.checkAssertionsByKInduction().getFirst();
            assertEquals(configured.toString(), InductionStatus.COUNTEREXAMPLE, configured.status());
            assertFairCycle(configured.witness(), 12);
            InductionResult explicitDepth = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(explicitDepth.toString(), InductionStatus.COUNTEREXAMPLE, explicitDepth.status());
            assertFairCycle(explicitDepth.witness(), 12);
        }
    }

    @Test public void streamsCertifiedFailuresWithoutDuplicates() throws Exception {
        String model = """
                x -> integer
                [ initially x = 0 ]
                [ G (x = 0) ]
                assert [ X (x > 0) ]
                assert [ X (1 / x > 0) ]
                """;
        List<InductionResult> events = new ArrayList<>();
        try (var b = backend(model)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(3, 3, events::add);
            assertEquals(InductionStatus.COUNTEREXAMPLE, results.get(0).status());
            assertEquals(InductionStatus.UNDEFINED, results.get(1).status());
            assertEquals(List.of(results.get(1), results.get(0)), events);
            for (InductionResult result : events) {
                assertNotNull(result.witness());
                assertTrue(result.traceEstablished());
            }
        }
        events.clear();
        try (var b = backend("a ?\n[ initially some a ]\n")) {
            assertEquals(List.of(), b.checkAssertionsByKInduction(3, 3, events::add));
            assertEquals(List.of(), events);
        }
    }

    @Test public void encodingTimeoutPreservesAlreadyDecidedResults() throws Exception {
        // Assertion 0 is proved at k=1; assertion 1 requires unwinding up to depth 2000 and exceeds
        // the encoding budget. Assertion 0 must keep PROVED (with traceEstablished=false because
        // post-proof feasibility was skipped after budget exhaustion) rather than being wiped.
        String model = """
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ G (x >= 0) ]
                assert [ x < 2000 ]
                """;
        var input = ToIr.toIr(model, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        Z3Options opts = new Z3Options(Map.of(), null, null, 15000, 0, 10000, true, false, 256, 2)
                .withEncodingTimeoutMillis(1500);
        try (var b = new Z3Backend(input, opts)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(2000, 2);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertFalse(results.get(0).toString(), results.get(0).traceEstablished());
            assertEquals(results.get(1).toString(), InductionStatus.INCONCLUSIVE, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("encoding timeout"));
        }
    }

    @Test public void upfrontProbeDoesNotExhaustBudgetSmallerThanPerQueryTimeout() throws Exception {
        // Reproducer from PR #248 review (tmp_final_inherited_reference.cfr): short-lasso feasibility
        // at k=2 exceeds the 10s per-query timeout, while all 6 assertions prove quickly at k=1.
        // With an encoding budget smaller than one per-query timeout (8s < 10s), the time-capped
        // upfront probe must stop early so Stage A/B still prove every assertion.
        String model = """
                abstract Engine
                gas : Engine
                electric : Engine
                abstract Car
                    abstract engine -> Engine
                    xor gear
                        initial park --> drive
                        drive
                tesla : Car
                    final motor : engine
                leaf : Car
                    finalref motor2 : engine
                bolt : Car
                    finaltarget motor3 : engine
                mini : Car
                    motor4 : engine
                volt : Car
                    finalref finaltarget motor5 : engine
                prius : Car
                    finaltarget finalref motor6 -> Engine
                garage
                    spare : Engine
                corolla : Car
                    finalref motor7 -> garage.spare ++ gas

                assert [ tesla.motor = gas => G tesla.motor = gas ]
                assert [ leaf.motor2 = gas => G leaf.motor2 = gas ]
                assert [ bolt.motor3 = gas => G bolt.motor3 = gas ]
                assert [ volt.motor5 = gas => G volt.motor5 = gas ]
                assert [ prius.motor6 = gas => G prius.motor6 = gas ]
                assert [ corolla.motor7.dref = gas => G corolla.motor7.dref = gas ]
                """;
        var input = ToIr.toIr(model, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        Z3Options opts = new Z3Options(Map.of(), null, null, 10000, 0, 10000, true, false, 256, 2)
                .withEncodingTimeoutMillis(8000);
        try (var b = new Z3Backend(input, opts)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5, 10);
            assertEquals(6, results.size());
            for (InductionResult r : results) {
                assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            }
        }
    }

    @Test public void safetyNoInitPathReportsHorizonZeroAndListenerExceptionAborts() throws Exception {
        String emptyInit = """
                a ?
                [ no a ]
                [ some a ]
                assert [ G some a ]
                """;
        try (var b = backend(emptyInit)) {
            InductionResult r = b.checkAssertionsByKInduction(4, 4).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(0, r.depth());
            assertTrue(r.detail(), r.detail().contains("NoInitPath at horizon 0"));
        }

        String toggle = """
                a ?
                [ G (some a => X no a) ]
                [ G (no a => X some a) ]
                assert [ G (some a || no a) ]
                assert [ G F (some a) ]
                """;
        try (var b = backend(toggle)) {
            IllegalStateException boom = new IllegalStateException("stop listener");
            try {
                b.checkAssertionsByKInduction(5, 5, r -> { throw boom; });
                fail("Expected listener exception to abort checking");
            } catch (IllegalStateException expected) {
                assertSame(boom, expected);
            }
        }
    }

    @Test public void undecidedFairModelTraceExistenceWarnsWhileCertifiedLassoAndVacuousStayExact() throws Exception {
        // Issue #185 reproducer: `b` must occur and must never occur (no trace exists), while `x`
        // counts up so the model is not provably finite-state. Proof is sound, but trace existence
        // is undecided -> PROVED with traceEstablished=false (never unqualified non-vacuous PROVED).
        String vacuousInf = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(vacuousInf)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertFalse("Undecided emptiness must not claim an established model trace", r.traceEstablished());
        }

        // Same model with explicit integer bounds [0..10] is provably finite-state -> VACUOUS.
        var boundedInput = ToIr.toIr(vacuousInf, ToIr.LetMode.CAPTURE);
        assertEquals(boundedInput.messages().toString(), List.of(), boundedInput.messages());
        try (var b = new Z3Backend(boundedInput, new Z3Options(Map.of(), java.math.BigInteger.ZERO,
                java.math.BigInteger.valueOf(10), 15000, 0, 10000, true, false, 256, 2))) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertFalse(r.toString(), r.traceEstablished());
            assertTrue(r.detail(), r.detail().contains("no fair infinite trace"));
        }

        // Finite-state model without `x` is directly proved VACUOUS.
        String vacuousFinite = """
                a ?
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ some a || no a ]
                """;
        try (var b = backend(vacuousFinite)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertFalse(r.toString(), r.traceEstablished());
            assertTrue(r.detail(), r.detail().contains("no fair infinite trace"));
        }

        // Infinite-state fair model WITH a genuine fair lasso (stuttering at x=0 with b present):
        // certified fair lasso establishes non-vacuity even without finite-state bounds.
        String infiniteFairWithLasso = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in (X (x = old) || X (x = old + 1)) ]
                b ?
                [ initially (sometime b) ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(infiniteFairWithLasso)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue("Certified fair lasso should establish model trace existence", r.traceEstablished());
        }

        // Depth-limited feasibility on a 4-state fair cycle: at depth (1, 1) the 5-step lasso cannot
        // close so traceEstablished=false; at depth 6 the fair lasso is certified so traceEstablished=true.
        String fourCycleFair = """
                xor Phase
                    s0
                    s1
                    s2
                    s3
                [ initially some Phase.s0 ]
                [ G (some Phase.s0 => X some Phase.s1) ]
                [ G (some Phase.s1 => X some Phase.s2) ]
                [ G (some Phase.s2 => X some Phase.s3) ]
                [ G (some Phase.s3 => X some Phase.s0) ]
                [ G (F some Phase.s3) ]
                assert [ some Phase.s0 || some Phase.s1 || some Phase.s2 || some Phase.s3 ]
                """;
        try (var b = backend(fourCycleFair)) {
            InductionResult smallDepth = b.checkAssertionsByKInduction(1, 1).getFirst();
            assertEquals(smallDepth.toString(), InductionStatus.PROVED, smallDepth.status());
            assertFalse("Undecided feasibility within depth 1 must not claim established trace",
                    smallDepth.traceEstablished());

            InductionResult fullDepth = b.checkAssertionsByKInduction(6).getFirst();
            assertEquals(fullDepth.toString(), InductionStatus.PROVED, fullDepth.status());
            assertTrue("Certified fair lasso within depth 6 must establish trace",
                    fullDepth.traceEstablished());
        }

        // Finite-state fair empty model under tight solver timeout/rlimit must NEVER falsely claim
        // PROVED with traceEstablished=true (must be VACUOUS, INCONCLUSIVE, or PROVED with
        // traceEstablished=false), and with normal timeout is proved VACUOUS.
        String unreachableFair = """
                x -> integer
                [ initially x = 0 ]
                [ x >= 0 && x <= 10 ]
                [ let ox = x.dref in (if ox < 5 then X (x = ox + 1) else X (x = ox)) ]
                b ?
                [ some b <=> x = 8 ]
                [ initially (sometime b) ]
                assert [ x >= 0 ]
                """;
        var unreachInput = ToIr.toIr(unreachableFair, ToIr.LetMode.CAPTURE);
        assertEquals(unreachInput.messages().toString(), List.of(), unreachInput.messages());
        try (var b = new Z3Backend(unreachInput, new Z3Options(Map.of(), null, null, 1, 0, 10000, true, false, 256, 2))) {
            InductionResult tight = b.checkAssertionsByKInduction(10).getFirst();
            assertFalse("Empty model under tight timeout must never claim established trace: " + tight,
                    tight.traceEstablished());
        }
        try (var b = backend(unreachableFair)) {
            InductionResult normal = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(normal.toString(), InductionStatus.VACUOUS, normal.status());
            assertFalse(normal.toString(), normal.traceEstablished());
        }
    }

    @Test public void pureSafetyDelayedDeadEndCountdownAndCertifiedLassoDistinguished() throws Exception {
        // 1. Pure-safety delayed dead end (NoInitPath 3) with a 1-inductive assertion:
        //    previously reported PROVED at k=1; now detected as VACUOUS via NoInitPath.
        String delayedDeadEnd = """
                xor S
                    a
                    b
                    c
                [ initially some S.a ]
                [ G (some S.a => X some S.b) ]
                [ G (some S.b => X some S.c) ]
                [ G (some S.c => X (1 = 0)) ]
                assert [ some S.a || some S.b || some S.c ]
                """;
        try (var b = backend(delayedDeadEnd)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(3, r.depth());
            assertFalse(r.toString(), r.traceEstablished());
            assertTrue(r.detail(), r.detail().contains("NoInitPath"));
        }

        // 2. Bounded ascending counter (NoInitPath 6) with 1-inductive assertion `x >= 0`:
        //    previously reported PROVED at k=1; now detected as VACUOUS.
        String boundedDeadEnd = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                [ x <= 5 ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(boundedDeadEnd)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(6, r.depth());
            assertFalse(r.toString(), r.traceEstablished());
        }

        // 3. Well-founded infinite-state countdown (`x >= 0`, `x' = x - 1`): has NO infinite trace
        //    yet arbitrarily long finite prefixes -> PROVED with traceEstablished=false (warns user).
        String countdown = """
                x -> integer
                [ x >= 0 ]
                [ let old = x.dref in X (x = old - 1) ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(countdown)) {
            InductionResult r = b.checkAssertionsByKInduction(6).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertFalse("Countdown has no trace and must not claim traceEstablished", r.traceEstablished());
        }

        // 4. Pure-safety models WITH a certified lasso (both finite-state and infinite-state stuttering):
        //    PROVED with traceEstablished=true.
        String finiteWithLasso = """
                xor State
                    initOk
                    bad
                [ initially some State.initOk ]
                [ G (some State.initOk => X some State.initOk) ]
                assert [ no State.bad ]
                """;
        try (var b = backend(finiteWithLasso)) {
            InductionResult r = b.checkAssertionsByKInduction(1).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue("Certified model lasso must establish trace even when maxDepth=1", r.traceEstablished());
        }

        String infiniteStutter = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in (X (x = old) || X (x = old + 1)) ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(infiniteStutter)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.toString(), r.traceEstablished());
        }

        // 5. Multi-assertion batch consistency: if one assertion is proved at k=1 and another hits
        //    NoInitPath(3), both must report VACUOUS; if another certifies a counterexample, the
        //    proved assertion inherits traceEstablished=true.
        String multiVacuous = """
                xor S
                    a
                    b
                    c
                [ initially some S.a ]
                [ G (some S.a => X some S.b) ]
                [ G (some S.b => X some S.c) ]
                [ G (some S.c => X (1 = 0)) ]
                assert [ some S.a || some S.b || some S.c ]
                assert [ no S.c ]
                """;
        try (var b = backend(multiVacuous)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.VACUOUS, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.VACUOUS, results.get(1).status());
        }

        String multiCertified = """
                xor S
                    a
                    b
                [ initially some S.a ]
                [ G (some S.a => X some S.b) ]
                [ G (some S.b => X some S.b) ]
                assert [ some S.a || some S.b ]
                assert [ no S.b ]
                """;
        try (var b = backend(multiCertified)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertTrue(results.get(0).toString(), results.get(0).traceEstablished());
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertTrue(results.get(1).toString(), results.get(1).traceEstablished());
        }

        // 6. Finite-state pure-safety countdown whose NoInitPath (101) exceeds feasibilityDepth (10):
        //    falls back to finite-state l2s Spacer CHC and proves VACUOUS.
        String boundedCountdown = """
                x -> integer
                [ x >= 0 ]
                [ initially x = 100 ]
                [ let old = x.dref in X (x = old - 1) ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(boundedCountdown)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertFalse(r.toString(), r.traceEstablished());
            assertTrue(r.detail(), r.detail().contains("finite-state l2s"));
        }

        // 7. Batch and lone-assertion consistency (issue #215): model emptiness runs whenever no
        //    assertion already established emptiness or a certified trace — even when no assertion
        //    was proved — so every assertion's VACUOUS outcome is independent of sibling assertions.
        String batchDepthLimitedVacuous = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                [ x <= 5 ]
                assert [ x >= 0 ]
                assert [ x != 5 ]
                """;
        try (var b = backend(batchDepthLimitedVacuous)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(2);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.VACUOUS, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.VACUOUS, results.get(1).status());
        }

        // Same model with only `assert [ x != 5 ]` (nothing proved at depth 2): must still be VACUOUS.
        String loneDepthLimitedVacuous = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                [ x <= 5 ]
                assert [ x != 5 ]
                """;
        try (var b = backend(loneDepthLimitedVacuous)) {
            InductionResult r = b.checkAssertionsByKInduction(2).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(6, r.depth());
            assertFalse(r.toString(), r.traceEstablished());
            assertTrue(r.detail(), r.detail().contains("NoInitPath"));
        }

        // Lone `assert [ 1 = 0 ]` on bounded countdown (NoInitPath 101 > feasibilityDepth 10):
        // Spacer CHC fallback still proves VACUOUS even when nothing was proved.
        String loneCountdownFalse = """
                x -> integer
                [ x >= 0 ]
                [ initially x = 100 ]
                [ let old = x.dref in X (x = old - 1) ]
                assert [ 1 = 0 ]
                """;
        try (var b = backend(loneCountdownFalse)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertFalse(r.toString(), r.traceEstablished());
            assertTrue(r.detail(), r.detail().contains("finite-state l2s"));
        }

        String batchFairVacuousUnsupported = """
                x -> integer
                [ initially x = 0 ]
                [ x >= 0 && x <= 10 ]
                [ let ox = x.dref in (if ox < 5 then X (x = ox + 1) else X (x = ox)) ]
                b ?
                [ some b <=> x = 8 ]
                [ initially (sometime b) ]
                assert [ x >= 0 ]
                assert [ let x0 = x.dref in G (x >= x0) ]
                """;
        try (var b = backend(batchFairVacuousUnsupported)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.VACUOUS, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.VACUOUS, results.get(1).status());
        }

        // Same empty fair model with ONLY the unsupported assertion: must still be VACUOUS.
        String loneFairVacuousUnsupported = """
                x -> integer
                [ initially x = 0 ]
                [ x >= 0 && x <= 10 ]
                [ let ox = x.dref in (if ox < 5 then X (x = ox + 1) else X (x = ox)) ]
                b ?
                [ some b <=> x = 8 ]
                [ initially (sometime b) ]
                assert [ let x0 = x.dref in G (x >= x0) ]
                """;
        try (var b = backend(loneFairVacuousUnsupported)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertFalse(r.toString(), r.traceEstablished());
        }

        // Issue #215 reproducer (`counters.cfr`): `x` stops at 7 so `sometime (x = 8 && y = 8)` is
        // unsatisfiable. Both the two-assertion batch and lone `assert [ 1 = 0 ]` report VACUOUS,
        // and under a tight timeout the two assertions never split into VACUOUS + UNCONFIRMED_FAIL.
        String issue215Counters = """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 8 ]
                [ y >= 0 && y <= 8 ]
                [ initially x = 0 ]
                [ initially y = 0 ]
                [ let old = x.dref in X (x = old || (x = old + 1 && old < 7)) ]
                [ let old = y.dref in X (y = old || y = old + 1) ]
                [ initially (sometime (x = 8 && y = 8)) ]
                assert [ x >= 0 ]
                assert [ 1 = 0 ]
                """;
        try (var b = backend(issue215Counters)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(3);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.VACUOUS, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.VACUOUS, results.get(1).status());
        }
        var countersInput = ToIr.toIr(issue215Counters, ToIr.LetMode.CAPTURE);
        assertEquals(countersInput.messages().toString(), List.of(), countersInput.messages());
        for (int timeoutMs : new int[]{10, 20}) {
            try (var b = new Z3Backend(countersInput, new Z3Options(Map.of(), null, null,
                    timeoutMs, 0, 10000, true, false, 256, 2))) {
                List<InductionResult> results = b.checkAssertionsByKInduction(3);
                assertEquals(2, results.size());
                boolean anyVacuous = results.stream().anyMatch(r -> r.status() == InductionStatus.VACUOUS);
                if (anyVacuous) {
                    assertEquals(results.toString(), InductionStatus.VACUOUS, results.get(0).status());
                    assertEquals(results.toString(), InductionStatus.VACUOUS, results.get(1).status());
                }
                assertFalse(results.toString(), results.get(0).traceEstablished());
                assertFalse(results.toString(), results.get(1).traceEstablished());
            }
        }
        String issue215LoneFalse = """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 8 ]
                [ y >= 0 && y <= 8 ]
                [ initially x = 0 ]
                [ initially y = 0 ]
                [ let old = x.dref in X (x = old || (x = old + 1 && old < 7)) ]
                [ let old = y.dref in X (y = old || y = old + 1) ]
                [ initially (sometime (x = 8 && y = 8)) ]
                assert [ 1 = 0 ]
                """;
        try (var b = backend(issue215LoneFalse)) {
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertFalse(r.toString(), r.traceEstablished());
        }

        // 8. Pure-safety captured-previous feasibility: alternating cycle certifies a lasso
        //    (traceEstablished=true), whereas strictly decreasing x in {0, 1} detects NoInitPath(2).
        String capturedPrevLasso = """
                x -> integer
                [ x = 0 || x = 2 ]
                [ initially x = 2 ]
                [ let now = x.dref in !(previous (x = now)) ]
                assert [ x = 0 || x = 2 ]
                """;
        try (var b = backend(capturedPrevLasso)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.toString(), r.traceEstablished());
        }

        String capturedPrevEmpty = """
                x -> integer
                [ x = 0 || x = 1 ]
                [ let now = x.dref in !(previous (x <= now)) ]
                assert [ x = 0 || x = 1 ]
                """;
        try (var b = backend(capturedPrevEmpty)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(2, r.depth());
            assertFalse(r.toString(), r.traceEstablished());
            assertTrue(r.detail(), r.detail().contains("NoInitPath"));
        }
    }

    @Test public void nextLiftingProvesBooleanCombinationsOfNextAndPreservesT2AndDefinedness() throws Exception {
        // Exact repro from issue #186 plus Boolean, nested, mixed-past, and 1-step relational variants.
        String nextModel = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                assert [ X (x > 0) => X (x >= 0) ]
                assert [ X (x > 0 => x >= 0) ]
                assert [ X (x > 0) || X (x <= 0) ]
                assert [ !(X (x > 0) && X (x < 0)) ]
                assert [ X (x > 0) <=> X (x >= 1) ]
                assert [ X (X (x > 0)) => X (X (x >= 0)) ]
                assert [ x = 0 && X (x > 0) => X (x >= 0) ]
                assert [ let old = x.dref in (X (x > old) => X (x >= old)) ]
                assert [ all old : x.dref | X (x > old) => X (x >= old) ]
                assert [ G (X (x > 0) => X (x >= 0)) ]
                assert [ X (x > 0) => X (x > 5) ]
                """;
        try (var b = backend(nextModel)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(11, results.size());
            for (int i = 0; i < 10; i++) {
                assertEquals("assertion " + i + ": " + results.get(i), InductionStatus.PROVED, results.get(i).status());
            }
            assertEquals(results.get(10).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, results.get(10).status());
            assertEquals(1, results.get(10).depth());
        }

        // Finite-state false `X p => X q` certifies a counterexample at step 1.
        String finiteFalse = """
                count -> integer := 0
                  [ let old = this.dref in X (this.dref = (if old = 3 then 0 else old + 1)) ]
                assert [ X (count > 0) => X (count > 2) ]
                """;
        try (var b = backend(finiteFalse)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.COUNTEREXAMPLE, r.status());
            assertEquals(1, r.depth());
            assertNotNull(r.witness());
        }

        // Strict definedness of `X p => X q` is preserved (division by zero at t=1 is UNDEFINED).
        String undefinedNext = """
                x -> integer
                [ initially x = 0 ]
                [ G (X (x = 0)) ]
                assert [ X (x > 0) => X (1 / x > 0) ]
                """;
        try (var b = backend(undefinedNext)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.UNDEFINED, r.status());
            assertEquals(1, r.depth());
            assertNotNull(r.witness());
        }

        // T2 parent-lifetime cancellation soundness for `X p => X q` attached to a transient child:
        // when parent P can survive into t+1, `X (some P) => X (1 = 0)` MUST produce a counterexample;
        // when parent P always dies on the next step, it is cancelled by T2 and PROVED;
        // `X (no P) => X (1 = 0)` is always PROVED because parentPresent(C, t+1) implies `some P`.
        String t2Surviving = """
                P ?
                    C ?
                        assert [ X (some P) => X (1 = 0) ]
                        assert [ X (no P) => X (1 = 0) ]
                """;
        try (var b = backend(t2Surviving)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(results.get(0).toString(), InductionStatus.COUNTEREXAMPLE, results.get(0).status());
            assertNotNull(results.get(0).witness());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
        }

        String t2Vanishing = """
                P ?
                    C ?
                        assert [ X (some P) => X (1 = 0) ]
                [ G (some P => X no P) ]
                """;
        try (var b = backend(t2Vanishing)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
        }

        // Signed-NNF soundness for `if (initially ...) then X ... else X ...` (standalone, disjunctive,
        // and negated): `initially` cancels in both polarities away from birth, so `c` and `nc` are both
        // true when `!starts` rather than classical complements; k-induction must agree with bounded Z3.
        String anchoredConditional = """
                x -> integer := 0
                [ G (X (x = 2)) ]
                assert [ G (if (initially x = 1) then X (x = 1) else X (x = 2)) ]
                assert [ G (X (x = 9) || (if (initially x = 1) then X (x = 1) else X (x = 2))) ]
                assert [ G !(if (initially x = 1) then X (x = 2) else X (x = 1)) ]
                assert [ G (X (x = 9) || !(if (initially x = 1) then X (x = 2) else X (x = 1))) ]
                assert [ G (if (initially x = 0) then X (x = 1) else X (x = 2)) ]
                assert [ G !(if (initially x = 1) then X (x = 2) else X (x = 2)) ]
                """;
        try (var b = backend(anchoredConditional)) {
            List<Z3Backend.AssertionResult> bounded = b.checkAssertions();
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            assertEquals(6, bounded.size());
            assertEquals(6, ki.size());
            for (int i = 0; i < 4; i++) {
                assertEquals("bounded " + i, Z3Backend.AssertionStatus.HOLDS, bounded.get(i).status());
                assertEquals("ki " + i + ": " + ki.get(i), InductionStatus.PROVED, ki.get(i).status());
            }
            for (int i = 4; i < 6; i++) {
                assertEquals("bounded " + i, Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(i).status());
                assertEquals("ki " + i + ": " + ki.get(i), InductionStatus.COUNTEREXAMPLE, ki.get(i).status());
                assertNotNull(ki.get(i).witness());
            }
        }
    }

    @Test public void l2sFiniteStateCheckIsIndependentOfAssertionsAndSupportsPerSlotBounds() throws Exception {
        // Exact repro from issue #186: false `F (count = 7)` must not widen the model's finite-state box
        // and make true `F (count = 3)` inconclusive.
        String twoAssertions = """
                count -> integer := 0
                  [ let old = this.dref in X (this.dref = (if old = 3 then 0 else old + 1)) ]
                assert [ F (count = 3) ]
                assert [ F (count = 7) ]
                assert [ F (count = -50) ]
                """;
        try (var b = backend(twoAssertions)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(3, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("l2s"));
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
            assertEquals(results.get(2).toString(), InductionStatus.COUNTEREXAMPLE, results.get(2).status());
            assertNotNull(results.get(2).witness());
        }

        // Per-slot 1-inductive bounds: an unrelated bounded constant (`limit := 100`) in the model itself
        // does not prevent proving the model finite-state for `count` cycling in `0..3`.
        String multiSlotBounded = """
                count -> integer := 0
                  [ let old = this.dref in X (this.dref = (if old = 3 then 0 else old + 1)) ]
                limit -> integer := 100
                  [ let old = this.dref in X (this.dref = old) ]
                assert [ F (count = 3) ]
                assert [ F (count = 7) ]
                """;
        try (var b = backend(multiSlotBounded)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("l2s"));
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }

        // Soundness control: when another slot genuinely diverges (`tick' = tick + 1`), the model is
        // infinite-state and false `F (count = 7)` (which has no lasso because `tick` diverges) MUST
        // remain INCONCLUSIVE and never be falsely proved.
        String partiallyDiverging = """
                count -> integer := 0
                  [ let old = this.dref in X (this.dref = (if old = 3 then 0 else old + 1)) ]
                tick -> integer := 0
                  [ let old = this.dref in X (this.dref = old + 1) ]
                assert [ F (count = 7) ]
                """;
        try (var b = backend(partiallyDiverging)) {
            InductionResult r = b.checkAssertionsByKInduction(6).getFirst();
            assertEquals(r.toString(), InductionStatus.INCONCLUSIVE, r.status());
            assertTrue(r.detail(), r.detail().contains("finite-state"));
        }

        // Default k-induction per-check timeout is 10000 ms when timeoutMillis == 0, and honors explicit --timeout.
        assertEquals(10000, TemporalTester.effectiveTimeoutMillis(
                Z3Options.DEFAULT, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, 0));
        Z3Options custom = new Z3Options(Map.of(), null, null, 2500, 0, 10000, false, false);
        assertEquals(2500, TemporalTester.effectiveTimeoutMillis(
                custom, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, 0));

        String defaultTimeoutMsg = TemporalTester.timeoutInconclusive("canceled", 10000, true).getMessage();
        assertTrue(defaultTimeoutMsg, defaultTimeoutMsg.contains("UNKNOWN: canceled"));
        assertTrue(defaultTimeoutMsg, defaultTimeoutMsg.contains("default k-induction solver-check timeout=10000 ms"));
        assertTrue(defaultTimeoutMsg, defaultTimeoutMsg.contains("Pass --timeout <ms>"));

        String explicitTimeoutMsg = TemporalTester.timeoutInconclusive("canceled", 2500, false).getMessage();
        assertTrue(explicitTimeoutMsg, explicitTimeoutMsg.contains("UNKNOWN: canceled"));
        assertTrue(explicitTimeoutMsg, explicitTimeoutMsg.contains("solver-check timeout=2500 ms"));
        assertFalse(explicitTimeoutMsg, explicitTimeoutMsg.contains("default k-induction"));
        assertTrue(explicitTimeoutMsg, explicitTimeoutMsg.contains("Raise --timeout"));

        // Live incremental Z3 solver timeout in TemporalTester.checkSat recognizes UNKNOWN: canceled
        // for both default k-induction timeouts and explicit --timeout values.
        try (var ctx = new com.microsoft.z3.Context()) {
            int[] primes = {
                1009, 1013, 1019, 1021, 1031, 1033, 1039, 1049, 1051, 1061,
                1063, 1069, 1087, 1091, 1093, 1097, 1103, 1109, 1117, 1123,
                1129, 1151, 1153, 1163, 1171, 1181, 1187, 1193, 1201, 1213
            };
            var terms = new com.microsoft.z3.ArithExpr<?>[primes.length];
            var bounds = new com.microsoft.z3.BoolExpr[primes.length];
            for (int i = 0; i < primes.length; i++) {
                var x = ctx.mkIntConst("ki_p" + i);
                bounds[i] = ctx.mkAnd(ctx.mkGe(x, ctx.mkInt(0)), ctx.mkLe(x, ctx.mkInt(1)));
                terms[i] = ctx.mkMul(ctx.mkInt(primes[i]), x);
            }
            var sum = ctx.mkAdd(terms);

            var defaultSolver = TemporalTester.newSolver(ctx, Z3Options.DEFAULT, 20, 0);
            defaultSolver.add(bounds);
            defaultSolver.push();
            defaultSolver.add(ctx.mkEq(sum, ctx.mkInt(16500)));
            var defErr = assertThrows(Z3Backend.Inconclusive.class,
                    () -> TemporalTester.checkSat(defaultSolver, Z3Options.DEFAULT, 20, 0));
            assertTrue(defErr.getMessage(), defErr.getMessage().contains("UNKNOWN: canceled"));
            assertTrue(defErr.getMessage(), defErr.getMessage().contains("default k-induction solver-check timeout=20 ms"));
            assertTrue(defErr.getMessage(), defErr.getMessage().contains("Pass --timeout <ms>"));

            var explicitOpts = new Z3Options(Map.of(), null, null, 20, 0, 10000, false, false);
            var explicitSolver = TemporalTester.newSolver(ctx, explicitOpts);
            explicitSolver.add(bounds);
            explicitSolver.push();
            explicitSolver.add(ctx.mkEq(sum, ctx.mkInt(16500)));
            var expErr = assertThrows(Z3Backend.Inconclusive.class,
                    () -> TemporalTester.checkSat(explicitSolver, explicitOpts));
            assertTrue(expErr.getMessage(), expErr.getMessage().contains("UNKNOWN: canceled"));
            assertTrue(expErr.getMessage(), expErr.getMessage().contains("solver-check timeout=20 ms"));
            assertFalse(expErr.getMessage(), expErr.getMessage().contains("default k-induction"));
            assertTrue(expErr.getMessage(), expErr.getMessage().contains("Raise --timeout"));
        }
    }

    /** Bitvectors keep their multiplicity in let bindings too, with wrapping aggregates. */
    @Test public void frameConstantBitVectorLetsInSafetyAssertions() throws Exception {
        String source = """
                x -> bv8
                [ x = 0 || x = 1 ]
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = 1 - old)) ]
                assert [ let s = (bv8(1) ++ bv8(1)) in G (sum s = 2) ]
                assert [ let s = (bv8(1) ++ bv8(1)) in G (sum s = 1) ]
                assert [ let s = (bv8(0x10) ++ bv8(0x10)) in G (product s = 0) ]
                assert [ G (let s = (x.dref ++ x.dref) in X (sum s = 0)) ]
                assert [ G (let s = (x.dref ++ x.dref) in X (sum s != 1)) ]
                """;
        boolean[] holds = {true, false, true, false, true};
        try (var b = backend(source)) {
            var bounded = b.checkAssertions();
            var ki = b.checkAssertionsByKInduction(5);
            assertEquals(holds.length, ki.size());
            for (int i = 0; i < holds.length; i++) {
                assertEquals("bounded " + i, holds[i] ? Z3Backend.AssertionStatus.HOLDS
                        : Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(i).status());
                assertEquals("ki " + i + ": " + ki.get(i), holds[i] ? InductionStatus.PROVED
                        : InductionStatus.COUNTEREXAMPLE, ki.get(i).status());
            }
        }
    }

    @Test public void frameConstantLetPreservesOccurrencesAndShadowingInSafetyAssertions() throws Exception {
        // 1. Duplicate-value let union with sum & product (issue #226):
        //    both bounded Z3 and k-induction (including plain SafetyAssertionCompiler without l2s)
        //    must retain occurrencesOf(var) so `sum (1 ++ 1) = 2` and `product (2 ++ 2) = 4`.
        String finiteDup = """
                A ?
                assert [ let s = (1 ++ 1) in G (sum s = 2) ]
                assert [ let s = (1 ++ 1) in G (sum s = 1) ]
                assert [ let s = (2 ++ 2) in G (product s = 4) ]
                assert [ let s = (2 ++ 2) in G (product s = 2) ]
                assert [ let s = (1 ++ 1) in once (sum s = 2) ]
                assert [ let s = (1 ++ 1) in once (sum s = 1) ]
                assert [ let s = (1 ++ 1) in let t = s in G (sum t = 2) ]
                assert [ let s = (1 ++ 1) in let s = (s ++ 1) in G (sum s = 3) ]
                assert [ let s = (1 ++ 1) in let s = (s ++ 1) in G (sum s = 2) ]
                assert [ let s = (1.5 ++ 1.5) in G (sum s = 3.0) ]
                assert [ let s = (1.5 ++ 1.5) in G (sum s = 1.5) ]
                assert [ let s = (1.5e0 ++ 1.5e0) in G (sum s = 3.0e0) ]
                assert [ let s = (1.5e0 ++ 1.5e0) in G (sum s = 1.5e0) ]
                assert [ let s = (1 ++ 1) in let s = 5 in once (sum s = 5) ]
                assert [ let s = (1 ++ 1) in let s = 5 in once (sum s = 2) ]
                assert [ !(let s = (1 ++ 1) in once (sum s = 1)) ]
                assert [ !(let s = (1 ++ 1) in once (sum s = 2)) ]
                assert [ once (let s = (1 ++ 1) in once (sum s = 2)) ]
                """;
        try (var b = backend(finiteDup)) {
            List<Z3Backend.AssertionResult> bounded = b.checkAssertions();
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            boolean[] expectedTrue = {
                true, false, true, false, true, false, true, true, false,
                true, false, true, false,
                true, false, true, false, true
            };
            assertEquals(expectedTrue.length, bounded.size());
            assertEquals(expectedTrue.length, ki.size());
            for (int i = 0; i < expectedTrue.length; i++) {
                if (expectedTrue[i]) {
                    assertEquals("bounded " + i, Z3Backend.AssertionStatus.HOLDS, bounded.get(i).status());
                    assertEquals("ki " + i + ": " + ki.get(i), InductionStatus.PROVED, ki.get(i).status());
                    InductionResult plain = plainCheck(finiteDup, i, 3);
                    assertEquals("plain " + i + ": " + plain, InductionStatus.PROVED, plain.status());
                } else {
                    assertEquals("bounded " + i, Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(i).status());
                    assertEquals("ki " + i + ": " + ki.get(i), InductionStatus.COUNTEREXAMPLE, ki.get(i).status());
                    assertNotNull(ki.get(i).witness());
                    InductionResult plain = plainCheck(finiteDup, i, 3);
                    assertEquals("plain " + i + ": " + plain, InductionStatus.COUNTEREXAMPLE, plain.status());
                }
            }
        }

        // Same assertions on an infinite-state model (no finite-state l2s fallback possible):
        // SafetyAssertionCompiler's frame-constant fast path must prove/refute directly.
        String infiniteDup = """
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ let s = (1 ++ 1) in G (sum s = 2) ]
                assert [ let s = (1 ++ 1) in G (sum s = 1) ]
                assert [ let s = (2 ++ 2) in G (product s = 4) ]
                assert [ let s = (2 ++ 2) in G (product s = 2) ]
                """;
        try (var b = backend(infiniteDup)) {
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            assertEquals(4, ki.size());
            assertEquals(ki.get(0).toString(), InductionStatus.PROVED, ki.get(0).status());
            assertEquals(ki.get(1).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, ki.get(1).status());
            assertEquals(0, ki.get(1).depth());
            assertEquals(ki.get(2).toString(), InductionStatus.PROVED, ki.get(2).status());
            assertEquals(ki.get(3).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, ki.get(3).status());
            assertEquals(0, ki.get(3).depth());
        }

        // 2. Shadowing by inner let and by quantifiers (object fast path, 1-step path, and l2s):
        //    outer occurrencesOf("s") must be cleared and never leak into the inner scope.
        String shadowing = """
                A -> integer 1
                [ A.dref = 5 ]
                assert [ let s = (1 ++ 1) in let s = 5 in G (sum s = 5) ]
                assert [ let s = (1 ++ 1) in let s = 5 in G (sum s = 2) ]
                assert [ let s = (1 ++ 1) in (sum s = 2 && (let s = (some root) in G s)) ]
                assert [ let s = (1 ++ 1) in (sum s = 2 && (let s = root in G (some s))) ]
                assert [ let s = (1 ++ 1) in all s : A | G (sum s = 5) ]
                assert [ let s = (1 ++ 1) in all s : A | G (sum s = 2) ]
                assert [ let s = (1 ++ 1) in all s : A | G (sum s.dref = 5) ]
                assert [ let s = (1 ++ 1) in no s : A | F (sum s = 2) ]
                assert [ let s = (1 ++ 1) in no s : A | F (sum s = 5) ]
                assert [ let s = (1 ++ 1) in all s : (5 ++ 6) | X (sum s >= 5) ]
                assert [ let s = (1 ++ 1) in all s : (5 ++ 6) | X (sum s = 2) ]
                assert [ let s = (1 ++ 1) in all s : (5 ++ 6) | G (sum s >= 5) ]
                """;
        try (var b = backend(shadowing)) {
            List<Z3Backend.AssertionResult> bounded = b.checkAssertions();
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            boolean[] expectedTrue = { true, false, true, true, true, false, true, true, false, true, false, true };
            assertEquals(expectedTrue.length, bounded.size());
            assertEquals(expectedTrue.length, ki.size());
            for (int i = 0; i < expectedTrue.length; i++) {
                if (expectedTrue[i]) {
                    assertEquals("bounded " + i, Z3Backend.AssertionStatus.HOLDS, bounded.get(i).status());
                    assertEquals("ki " + i + ": " + ki.get(i), InductionStatus.PROVED, ki.get(i).status());
                } else {
                    assertEquals("bounded " + i, Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(i).status());
                    assertEquals("ki " + i + ": " + ki.get(i), InductionStatus.COUNTEREXAMPLE, ki.get(i).status());
                    assertNotNull(ki.get(i).witness());
                }
            }
            // Verify plain SafetyAssertionCompiler (no l2s) handles object-quantifier and inner-let shadowing directly.
            assertEquals(InductionStatus.PROVED, plainCheck(shadowing, 0, 3).status());
            assertEquals(InductionStatus.COUNTEREXAMPLE, plainCheck(shadowing, 1, 3).status());
            assertEquals(InductionStatus.PROVED, plainCheck(shadowing, 2, 3).status());
            assertEquals(InductionStatus.PROVED, plainCheck(shadowing, 3, 3).status());
            assertEquals(InductionStatus.PROVED, plainCheck(shadowing, 4, 3).status());
            assertEquals(InductionStatus.COUNTEREXAMPLE, plainCheck(shadowing, 5, 3).status());
            assertEquals(InductionStatus.PROVED, plainCheck(shadowing, 7, 3).status());
            assertEquals(InductionStatus.COUNTEREXAMPLE, plainCheck(shadowing, 8, 3).status());
            assertEquals(InductionStatus.PROVED, plainCheck(shadowing, 9, 3).status());
            assertEquals(InductionStatus.COUNTEREXAMPLE, plainCheck(shadowing, 10, 3).status());
        }

        // Shadowing an outer frame-constant occurrence-bearing let with a frame-dependent 1-step let.
        String shadowByDynamicLet = """
                x -> integer
                [ initially x = 5 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ let s = (1 ++ 1) in G (let s = x.dref in X (sum s >= 5)) ]
                assert [ let s = (1 ++ 1) in G (let s = x.dref in X (sum s = 2)) ]
                """;
        try (var b = backend(shadowByDynamicLet)) {
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            assertEquals(2, ki.size());
            assertEquals(ki.get(0).toString(), InductionStatus.PROVED, ki.get(0).status());
            assertEquals(ki.get(1).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, ki.get(1).status());
            assertEquals(1, ki.get(1).depth());
            assertEquals(InductionStatus.PROVED, plainCheck(shadowByDynamicLet, 0, 3).status());
            assertEquals(InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, plainCheck(shadowByDynamicLet, 1, 3).status());
        }

        // 3. D3 strict definedness preserved in definedMode for both body aggregates and let RHS.
        String bodyDefinedness = """
                A ?
                assert [ let s = (1 ++ 1) in G (1 / (sum s - 2) = 0) ]
                assert [ let s = (1 ++ 1) in G (1 / (sum s - 1) = 1) ]
                """;
        try (var b = backend(bodyDefinedness)) {
            List<Z3Backend.AssertionResult> bounded = b.checkAssertions();
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, bounded.get(0).status());
            assertEquals(ki.get(0).toString(), InductionStatus.UNDEFINED, ki.get(0).status());
            assertEquals(0, ki.get(0).depth());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, bounded.get(1).status());
            assertEquals(ki.get(1).toString(), InductionStatus.PROVED, ki.get(1).status());
        }

        String rhsUndefinedAt0 = """
                x -> integer
                [ initially x = 0 ]
                [ G (X (x = 1)) ]
                assert [ let s = (let d = 1 / x in (1 ++ 1)) in G (sum s = 2) ]
                assert [ G (let s = (1 ++ (1 / x)) in X (sum s >= 1)) ]
                """;
        try (var b = backend(rhsUndefinedAt0)) {
            List<Z3Backend.AssertionResult> bounded = b.checkAssertions();
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            for (int i = 0; i < 2; i++) {
                assertEquals("bounded " + i, Z3Backend.AssertionStatus.UNDEFINED, bounded.get(i).status());
                assertEquals("ki " + i + ": " + ki.get(i), InductionStatus.UNDEFINED, ki.get(i).status());
                assertEquals(0, ki.get(i).depth());
                assertNotNull(ki.get(i).witness());
            }
            assertEquals(InductionStatus.UNDEFINED, plainCheck(rhsUndefinedAt0, 0, 3).status());
            assertEquals(InductionStatus.UNDEFINED, plainCheck(rhsUndefinedAt0, 1, 3).status());
        }

        String rhsUndefinedAt1 = """
                x -> integer
                [ initially x = 1 ]
                [ G (X (x = 0)) ]
                assert [ let s = (let d = 1 / x in (1 ++ 1)) in G (sum s = 2) ]
                assert [ initially (let s = (let d = 1 / x in (1 ++ 1)) in G (sum s = 2)) ]
                assert [ initially (let s = (let d = 1 / x in (1 ++ 1)) in G (sum s = 1)) ]
                """;
        try (var b = backend(rhsUndefinedAt1)) {
            List<Z3Backend.AssertionResult> bounded = b.checkAssertions();
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, bounded.get(0).status());
            assertEquals(ki.get(0).toString(), InductionStatus.UNDEFINED, ki.get(0).status());
            assertEquals(1, ki.get(0).depth());
            assertNotNull(ki.get(0).witness());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, bounded.get(1).status());
            assertEquals(ki.get(1).toString(), InductionStatus.PROVED, ki.get(1).status());
            assertEquals(InductionStatus.PROVED, plainCheck(rhsUndefinedAt1, 1, 3).status());
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(2).status());
            assertEquals(ki.get(2).toString(), InductionStatus.COUNTEREXAMPLE, ki.get(2).status());
            assertEquals(0, ki.get(2).depth());
            assertEquals(InductionStatus.COUNTEREXAMPLE, plainCheck(rhsUndefinedAt1, 2, 3).status());
        }

        String rhsAlwaysDefined = """
                x -> integer
                [ initially x = 1 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ let s = (let d = 1 / x in (1 ++ 1)) in G (sum s = 2) ]
                """;
        try (var b = backend(rhsAlwaysDefined)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
        }

        // 4. Non-frame-constant let unions (including constant set value `{1}` with frame-dependent
        //    occurrences `1 ++ (if x = 0 then 1 else (1 ++ 1))`) must NOT take the frame-constant
        //    fast path: 1-step X assertions use the 1-step path, and unbounded G/once assertions
        //    report INCONCLUSIVE (freeze-LTL over captured occurrences).
        String nonConstantUnion = """
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ G (let s = (x.dref ++ 1) in X (sum s >= 1)) ]
                assert [ G (let s = (x.dref ++ 1) in X (sum s >= 2)) ]
                assert [ G (let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in X (sum s >= 2)) ]
                assert [ G (let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in X (sum s = 3)) ]
                assert [ G (let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in X (sum s = 2)) ]
                assert [ let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in G (sum s = 2) ]
                """;
        try (var b = backend(nonConstantUnion)) {
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            assertEquals(6, ki.size());
            assertEquals(ki.get(0).toString(), InductionStatus.PROVED, ki.get(0).status());
            assertEquals(ki.get(1).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, ki.get(1).status());
            assertEquals(1, ki.get(1).depth());
            assertEquals(ki.get(2).toString(), InductionStatus.PROVED, ki.get(2).status());
            assertEquals(ki.get(3).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, ki.get(3).status());
            assertEquals(1, ki.get(3).depth());
            assertEquals(ki.get(4).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, ki.get(4).status());
            assertEquals(2, ki.get(4).depth());
            assertEquals(ki.get(5).toString(), InductionStatus.INCONCLUSIVE, ki.get(5).status());
        }

        String finiteNonConstOcc = """
                x -> integer
                [ x = 0 || x = 1 ]
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = 1 - old)) ]
                assert [ let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in G (sum s = 2) ]
                assert [ G (let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in X (sum s = 2)) ]
                assert [ G (let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in X (sum s >= 2)) ]
                assert [ let s = (1 ++ (if x = 0 then 1 else (1 ++ 1))) in once (sum s = 2) ]
                """;
        try (var b = backend(finiteNonConstOcc)) {
            List<Z3Backend.AssertionResult> bounded = b.checkAssertions();
            List<InductionResult> ki = b.checkAssertionsByKInduction(5);
            // Constant set `{1}` with frame-dependent occurrences crossing G or once is freeze-LTL:
            // must NEVER enter the frame-constant fast path and falsely prove `sum s = 2`.
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(0).status());
            assertEquals(ki.get(0).toString(), InductionStatus.INCONCLUSIVE, ki.get(0).status());
            assertEquals(InductionStatus.INCONCLUSIVE, plainCheck(finiteNonConstOcc, 0, 3).status());
            // The 1-step X form takes the 1-step path and agrees with bounded Z3.
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(1).status());
            assertEquals(ki.get(1).toString(), InductionStatus.COUNTEREXAMPLE, ki.get(1).status());
            assertNotNull(ki.get(1).witness());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, bounded.get(2).status());
            assertEquals(ki.get(2).toString(), InductionStatus.PROVED, ki.get(2).status());
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(3).status());
            assertEquals(ki.get(3).toString(), InductionStatus.INCONCLUSIVE, ki.get(3).status());
            assertEquals(InductionStatus.INCONCLUSIVE, plainCheck(finiteNonConstOcc, 3, 3).status());
        }
    }

    private static final String ISSUE_276_BASE_MODEL = """
            x -> integer
            y -> integer
            a ?
                v -> integer
                    [ this >= 0 && this <= 2 ]
            [ x >= 0 && x <= 10 ]
            [ y >= 0 && y <= 10 ]
            [ initially (!(some a && a.v = 1)) ]
            [ G ((x = y.dref || y = 6) => X (y = 5)) ]
            [ G ((y = 9) => X ((some a && a.v = 1) || x = 3)) ]
            [ G ((y = 7) => X (no a && x = 1)) ]
            [ G (let o = x.dref in X (x = (if o = 10 then 0 else o + 1))) ]
            [ G F (x = y.dref) ]
            [ (y = 6) => F (y = 7) ]
            """;

    /** Child-JVM entry point for {@link #spacerGlobalGuidanceAvoidsNativeAssertionViolationAndCrash}. */
    public static final class SpacerSubprocessProbe {
        public static void main(String[] args) throws Exception {
            // 1. Deterministic rlimit cancellation in Spacer global subsumption/concretization:
            //    on unpatched Z3 5.3.3 this hits ASSERTION VIOLATION and SIGSEGV in model_evaluator::operator().
            var crashIr = ToIr.toIr(ISSUE_276_BASE_MODEL + "assert [ G F (x = 5) ]\n", ToIr.LetMode.CAPTURE);
            if (!crashIr.messages().isEmpty()) throw new IllegalStateException(crashIr.messages().toString());
            Z3Options rlimitOpts = new Z3Options(Map.of(), null, null, 15000, 5_000_000, 10000, false, false, 256, 10);
            try (var b = new Z3Backend(crashIr, rlimitOpts)) {
                List<InductionResult> res = b.checkAssertionsByKInduction(1);
                System.out.println("RLIMIT=" + res.getFirst().status() + " (" + res.getFirst().detail() + ")");
            }

            // 2. Timeout-bounded check verifying Spacer CHC proving still succeeds with spacer.global=true.
            //    Since #228 (L2S lemma forwarding) assertion 0 needs a ~4.5 s budget, so 10 s leaves ~2x headroom.
            var proofIr = ToIr.toIr(ISSUE_276_BASE_MODEL
                    + "assert [ F ((y = 1) => (y = 7)) ]\n"
                    + "assert [ G F (x = 5) ]\n", ToIr.LetMode.CAPTURE);
            if (!proofIr.messages().isEmpty()) throw new IllegalStateException(proofIr.messages().toString());
            Z3Options timeoutOpts = new Z3Options(Map.of(), null, null, 10000, 0, 10000, false, false, 256, 10);
            try (var b = new Z3Backend(proofIr, timeoutOpts)) {
                List<InductionResult> res = b.checkAssertionsByKInduction(1);
                for (int i = 0; i < res.size(); i++) {
                    System.out.println("RESULT[" + i + "]=" + res.get(i).status() + " (" + res.get(i).detail() + ")");
                }
            }
        }
    }

    @Test public void spacerGlobalGuidanceVersionGateMatchesUpstreamFixes() {
        assertTrue(SpacerChcChecker.isAffectedSpacerGlobalVersion(4, 14, 1));
        assertTrue(SpacerChcChecker.isAffectedSpacerGlobalVersion(5, 3, 3));
        assertTrue(SpacerChcChecker.isAffectedSpacerGlobalVersion(5, 4, 0));
        assertFalse(SpacerChcChecker.isAffectedSpacerGlobalVersion(5, 4, 1));
        assertFalse(SpacerChcChecker.isAffectedSpacerGlobalVersion(5, 5, 0));
        assertFalse(SpacerChcChecker.isAffectedSpacerGlobalVersion(6, 0, 0));
    }

    @Test(timeout = 60000) public void spacerGlobalGuidanceAvoidsNativeAssertionViolationAndCrash() throws Exception {
        String javaBin = java.nio.file.Path.of(
                System.getProperty("java.home"),
                "bin",
                System.getProperty("os.name").toLowerCase(Locale.ROOT).contains("win") ? "java.exe" : "java"
        ).toString();
        java.nio.file.Path workDir = java.nio.file.Files.createTempDirectory("clafer-spacer-probe");
        Process proc = null;
        String output;
        int exit;
        try {
            ProcessBuilder pb = new ProcessBuilder(
                    javaBin, "-cp", System.getProperty("java.class.path"), SpacerSubprocessProbe.class.getName());
            pb.directory(workDir.toFile());
            pb.redirectErrorStream(true);
            proc = pb.start();
            try (var in = proc.getInputStream()) {
                output = new String(in.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8);
            }
            exit = proc.waitFor();
        } finally {
            if (proc != null) proc.destroyForcibly();
            try (var entries = java.nio.file.Files.list(workDir)) {
                for (java.nio.file.Path p : entries.toList()) java.nio.file.Files.deleteIfExists(p);
            }
            java.nio.file.Files.deleteIfExists(workDir);
        }
        assertEquals("Subprocess crashed or failed:\n" + output, 0, exit);
        assertFalse("Native Z3 printed ASSERTION VIOLATION:\n" + output,
                output.contains("ASSERTION VIOLATION")
                        || output.contains("spacer_global_generalizer")
                        || output.contains("UNEXPECTED CODE WAS REACHED"));
        assertTrue("Expected rlimit probe to complete cleanly:\n" + output,
                output.contains("RLIMIT="));
        assertTrue("Expected assertion 0 to be proved by Spacer CHC:\n" + output,
                output.contains("RESULT[0]=PROVED"));
        assertTrue("Expected assertion 1 result line:\n" + output,
                output.contains("RESULT[1]="));
    }

    @Test public void kInductionAndNoInfiniteTraceSkipEagerBoundedEncoding() throws Exception {
        String source = """
                A ?
                x -> integer := 0
                [ G (let old = x.dref in X (x = old + 1 || x = old)) ]
                assert [ G (x >= 0) ]
                assert [ G some A ]
                """;
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        Z3Options opts = Z3Options.DEFAULT.withKInductionDepth(10);

        try (var b = new Z3Backend(input, opts)) {
            assertTrue(b.isDynamic());
            assertFalse("Temporal Z3Backend should not eagerly allocate bounded TemporalEncoding/SolverSession",
                    b.hasBoundedSession());
            assertTrue(b.scopes().containsKey("A"));
            assertTrue(b.scopes().containsKey("x"));
            assertFalse(b.hasObjectives());
            assertTrue(b.needsEnumerationLimit());
            assertNotNull(b.jsonInfo("x"));
            assertEquals("x", b.names().apply("x"));

            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(3));
            assertFalse(b.hasBoundedSession());

            List<InductionResult> results = b.checkAssertionsByKInduction();
            assertEquals(2, results.size());
            assertEquals(InductionStatus.PROVED, results.get(0).status());
            assertEquals(InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
            assertFalse("checkAssertionsByKInduction must not materialize bounded TemporalEncoding",
                    b.hasBoundedSession());

            var outBytes = new java.io.ByteArrayOutputStream();
            var io = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")),
                    new java.io.PrintStream(outBytes), new java.io.PrintStream(outBytes));
            int status = b.checkStatus(io, null, shown -> {
                String json = JsonGenerator.solutionJSON(shown.solution(), b::jsonInfo);
                assertTrue(json, json.contains("\"states\""));
            });
            assertEquals(2, status);
            assertFalse("checkStatus in k-induction mode must not materialize bounded TemporalEncoding",
                    b.hasBoundedSession());

            // Calling a bounded method lazily materializes TemporalEncoding and SolverSession.
            Solution.Trace trace = b.nextTrace();
            assertNotNull(trace);
            assertTrue(b.hasBoundedSession());

            // Bounded assertion checking uses the materialized bounded encoding.
            var bounded = b.checkAssertions();
            assertEquals(2, bounded.size());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, bounded.get(0).status());
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, bounded.get(1).status());
        }

        // Closing a lazy temporal backend (without ever materializing bounded encoding) marks it closed.
        Z3Backend closedLazy = new Z3Backend(input, opts);
        assertFalse(closedLazy.hasBoundedSession());
        closedLazy.close();
        assertFalse(closedLazy.hasBoundedSession());
        assertThrows(IllegalStateException.class, closedLazy::checkAssertionsByKInduction);
        assertThrows(IllegalStateException.class, () -> closedLazy.proveNoInfiniteTrace(2));
        assertThrows(IllegalStateException.class, closedLazy::nextTrace);
        assertThrows(IllegalStateException.class, closedLazy::checkAssertions);
        assertThrows(IllegalStateException.class, closedLazy::unsatCore);
        assertThrows(IllegalStateException.class, closedLazy::scopes);
        assertThrows(IllegalStateException.class, closedLazy::needsEnumerationLimit);
        assertThrows(IllegalStateException.class, closedLazy::hasObjectives);
        assertThrows(IllegalStateException.class, closedLazy::objectiveValues);
        assertThrows(IllegalStateException.class, closedLazy::nextParetoBatch);
        var dummyIo = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")),
                new java.io.PrintStream(new java.io.ByteArrayOutputStream()),
                new java.io.PrintStream(new java.io.ByteArrayOutputStream()));
        assertThrows(IllegalStateException.class, () -> closedLazy.command(dummyIo, "r", List.of("r"), null));
    }

    @Test public void replKInductionAndReloadKeepTemporalEncodingLazyUntilBoundedQuery() throws Exception {
        var dynamicSource = new java.util.concurrent.atomic.AtomicBoolean(true);
        Z3Backend.Loader loader = () -> ToIr.toIr(dynamicSource.get()
                ? "A ?\n[ initially some A ]\n[ G (some A => X some A) ]\nassert [ G some A ]\n"
                : "A\nassert [ some A ]\n", ToIr.LetMode.CAPTURE);

        try (var b = new Z3Backend(loader, "model.cfr", Z3Options.DEFAULT)) {
            assertTrue(b.isDynamic());
            assertFalse(b.hasBoundedSession());

            var bytes = new java.io.ByteArrayOutputStream();
            var io = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")),
                    new java.io.PrintStream(bytes), new java.io.PrintStream(bytes));
            var ctx = new Repl.Context();

            assertTrue(b.command(io, "scope", List.of("scope"), ctx));
            assertTrue(b.command(io, "scope A 2", List.of("scope", "A", "2"), ctx));
            assertEquals(Long.valueOf(2L), b.scopes().get("A"));
            assertTrue(b.command(io, "tl 4", List.of("tl", "4"), ctx));
            assertTrue(b.command(io, "ki 5", List.of("ki", "5"), ctx));
            assertTrue(b.command(io, "r", List.of("r"), ctx));
            assertFalse("REPL scope/tl/ki/reload commands should not materialize bounded encoding",
                    b.hasBoundedSession());
            assertTrue(bytes.toString(), bytes.toString().contains("Assertion proved for all infinite traces"));

            // Bounded REPL command materializes the bounded session.
            assertTrue(b.command(io, "unsatCore", List.of("unsatCore"), ctx));
            assertTrue(b.hasBoundedSession());

            // Reloading releases the materialized bounded session and returns to lazy mode.
            assertTrue(b.command(io, "tl 2", List.of("tl", "2"), ctx));
            assertFalse(b.hasBoundedSession());
        }

        // Reloading between dynamic and static models (with traceLength == 0) transitions cleanly.
        dynamicSource.set(true);
        try (var b = new Z3Backend(loader, "model.cfr", Z3Options.DEFAULT)) {
            var bytes = new java.io.ByteArrayOutputStream();
            var io = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")),
                    new java.io.PrintStream(bytes), new java.io.PrintStream(bytes));
            var ctx = new Repl.Context();
            assertTrue(b.isDynamic());
            assertFalse(b.hasBoundedSession());

            dynamicSource.set(false);
            assertTrue(b.command(io, "r", List.of("r"), ctx));
            assertFalse(b.isDynamic());
            assertTrue(b.hasBoundedSession());
            assertNotNull(b.nextInstance());

            dynamicSource.set(true);
            assertTrue(b.command(io, "r", List.of("r"), ctx));
            assertTrue(b.isDynamic());
            assertFalse(b.hasBoundedSession());
            assertEquals(InductionStatus.PROVED, b.checkAssertionsByKInduction(3).getFirst().status());
            assertFalse(b.hasBoundedSession());
        }
    }

    @Test public void lazyTemporalMetadataMatchesMaterializedBehaviorAndValidations() throws Exception {
        // 1. needsEnumerationLimit parity between lazy metadata and materialized slots, including
        //    all primitive kinds, inherited primitive refs, abstract super with scope 0, and recursive containment.
        record Case(String source, Z3Options opts, boolean expected) {}
        Z3Options boundedInts = new Z3Options(Map.of(), java.math.BigInteger.ZERO, java.math.BigInteger.TEN,
                10000, 0, 10000, false, false, 256, 2);
        List<Case> cases = List.of(
                new Case("A ?\n[ G (some A || no A) ]\n", Z3Options.DEFAULT, false),
                new Case("x -> integer\n[ G (x >= 0) ]\n", Z3Options.DEFAULT, true),
                new Case("x -> integer\n[ G (x >= 0) ]\n", boundedInts, false),
                new Case("x -> decimal\n[ G (x >= 0.0) ]\n", boundedInts, true),
                new Case("x -> real\n[ G (x >= 0) ]\n", boundedInts, true),
                new Case("x -> double\n[ G (x >= 0.0e0) ]\n", boundedInts, true),
                new Case("x -> string\n[ G (x = \"a\") ]\n", boundedInts, true),
                new Case("P ?\n  x -> integer\n[ G no P ]\n",
                        Z3Options.DEFAULT.withScopes(Map.of("P", 0L)).withTraceLength(2), false),
                new Case("abstract T\n  x -> integer\nB : T\n[ G (B.x >= 0) ]\n",
                        Z3Options.DEFAULT.withTraceLength(2), true),
                new Case("abstract T -> integer\nB : T\n[ G (B >= 0) ]\n",
                        Z3Options.DEFAULT.withTraceLength(2), true),
                new Case("abstract T -> integer\nB : T\n[ G (B >= 0) ]\n",
                        Z3Options.DEFAULT.withScopes(Map.of("T", 0L, "B", 1L)).withTraceLength(2), true),
                new Case("//# OPTIONS --keep-unused\nabstract T\n  x -> integer\nA\n[ G some A ]\n",
                        Z3Options.DEFAULT.withTraceLength(2), false),
                new Case("abstract N\n  child : N ?\n  x -> integer\nn : N\n[ G (n.x >= 0) ]\n",
                        Z3Options.DEFAULT.withTraceLength(2), true)
        );
        for (Case c : cases) {
            var ir = ToIr.toIr(c.source(), ToIr.LetMode.CAPTURE);
            assertEquals(ir.messages().toString(), List.of(), ir.messages());
            try (var b = new Z3Backend(ir, c.opts())) {
                assertTrue(b.isDynamic());
                assertFalse(b.hasBoundedSession());
                boolean lazyAnswer = b.needsEnumerationLimit();
                assertEquals(c.source(), c.expected(), lazyAnswer);
                assertFalse(b.hasBoundedSession());
                // needsEnumerationLimit() must also stay consistent on an interrupted thread (no EncodingBudget throw).
                Thread.currentThread().interrupt();
                try {
                    assertEquals(c.source(), lazyAnswer, b.needsEnumerationLimit());
                } finally {
                    Thread.interrupted();
                }
                b.nextTrace();
                assertTrue(b.hasBoundedSession());
                assertEquals(c.source(), lazyAnswer, b.needsEnumerationLimit());
            }
        }

        // 2. Direct lazy materialization as the first call on a fresh temporal backend via
        //    checkAssertions(), non-k-induction checkStatus(), and definednessDiagnostics().
        var checkIr = ToIr.toIr("A ?\n[ G some A ]\nassert [ G some A ]\n", ToIr.LetMode.CAPTURE);
        try (var b = new Z3Backend(checkIr, Z3Options.DEFAULT.withTraceLength(2))) {
            assertFalse(b.hasBoundedSession());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
            assertTrue(b.hasBoundedSession());
        }
        try (var b = new Z3Backend(checkIr, Z3Options.DEFAULT.withTraceLength(2))) {
            assertFalse(b.hasBoundedSession());
            var bytes = new java.io.ByteArrayOutputStream();
            var io = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")),
                    new java.io.PrintStream(bytes), new java.io.PrintStream(bytes));
            assertEquals(0, b.checkStatus(io, null, shown -> {}));
            assertTrue(b.hasBoundedSession());
        }
        var undefIr = ToIr.toIr("x -> integer = 0\n[ G (1 / x = 1) ]\n", ToIr.LetMode.CAPTURE);
        try (var b = new Z3Backend(undefIr, Z3Options.DEFAULT.withTraceLength(1))) {
            assertFalse(b.hasBoundedSession());
            assertEquals(List.of(), b.definednessDiagnostics());
            assertTrue(b.hasBoundedSession());
            assertFalse(b.unsatCore().isEmpty());
        }

        // 3. forkTrace() and nextConfigurationTrace() fail preconditions without materializing a bounded session.
        try (var b = new Z3Backend(checkIr, Z3Options.DEFAULT.withTraceLength(2))) {
            assertFalse(b.hasBoundedSession());
            var rangeErr = assertThrows(IllegalArgumentException.class, () -> b.forkTrace(2));
            assertTrue(rangeErr.getMessage(), rangeErr.getMessage().contains("outside the trace"));
            assertFalse(b.hasBoundedSession());
            var stateErr = assertThrows(IllegalStateException.class, () -> b.forkTrace(0));
            assertTrue(stateErr.getMessage(), stateErr.getMessage().contains("Generate a trace before forking"));
            assertFalse(b.hasBoundedSession());
            var cfgErr = assertThrows(IllegalStateException.class, b::nextConfigurationTrace);
            assertTrue(cfgErr.getMessage(), cfgErr.getMessage().contains("Generate a trace before requesting"));
            assertFalse(b.hasBoundedSession());
        }

        // 4. Eager constructor validations remain intact for temporal models:
        //    acyclic maxSlots, recursive containment maxSlots (and REPL scope rollback),
        //    tl > 1000, temporal history expansion > 10000, negative decimal scale,
        //    and unsupported temporal objective scalar kind outside k-induction.
        var bigModel = ToIr.toIr("P 3\n  C 4\n[ G some P ]\n", ToIr.LetMode.CAPTURE);
        var slotErr = assertThrows(IllegalArgumentException.class,
                () -> new Z3Backend(bigModel, new Z3Options(Map.of(), null, null, 0, 0, 10, false, false, 256, 2)));
        assertTrue(slotErr.getMessage(), slotErr.getMessage().contains("needs 15 candidate slots"));

        var recursiveBig = ToIr.toIr("""
                abstract N
                  child : N ?
                n : N
                P 3
                  C 4
                [ G some n ]
                """, ToIr.LetMode.CAPTURE);
        var recErr = assertThrows(IllegalArgumentException.class,
                () -> new Z3Backend(recursiveBig, new Z3Options(Map.of(), null, null, 0, 0, 10, false, false, 256, 2)));
        assertTrue(recErr.getMessage(), recErr.getMessage().contains("needs at least"));

        var recursiveOnly = ToIr.toIr("abstract N\n  child : N ?\nn : N\n[ G some n ]\n", ToIr.LetMode.CAPTURE);
        try (var b = new Z3Backend(recursiveOnly, new Z3Options(Map.of(), null, null, 0, 0, 10, false, false, 256, 2))) {
            assertNotNull(b.nextTrace());
            assertTrue(b.hasBoundedSession());
            var bytes = new java.io.ByteArrayOutputStream();
            var io = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")),
                    new java.io.PrintStream(bytes), new java.io.PrintStream(bytes));
            var ctx = new Repl.Context();
            // Failed REPL scope reload on recursive containment rolls back options and preserves materialized session.
            assertThrows(IllegalArgumentException.class,
                    () -> b.command(io, "scope child 5", List.of("scope", "child", "5"), ctx));
            assertEquals(Long.valueOf(1L), b.scopes().get("child"));
            assertTrue(b.hasBoundedSession());
            // Failed REPL tl reload (>1000) also rolls back options and preserves materialized session.
            assertThrows(UnsupportedModel.class,
                    () -> b.command(io, "tl 1001", List.of("tl", "1001"), ctx));
            assertTrue(b.hasBoundedSession());
        }

        var tooLong = ToIr.toIr("A\n[ G some A ]\n", ToIr.LetMode.CAPTURE);
        var tlErr = assertThrows(UnsupportedModel.class,
                () -> new Z3Backend(tooLong, Z3Options.DEFAULT.withTraceLength(1001)));
        assertTrue(tlErr.getMessage(), tlErr.getMessage().contains("trace lengths above 1000"));

        // Temporal history expansion > 10000 fails eagerly outside k-induction (and rolls back REPL tl),
        // while k-induction mode does not construct bounded TemporalFormula so it remains unaffected.
        String deepPast = "A\n[ initially (" + "previous ".repeat(11) + "some A || some A) ]\n";
        var deepPastIr = ToIr.toIr(deepPast, ToIr.LetMode.CAPTURE);
        var histErr = assertThrows(IllegalArgumentException.class,
                () -> new Z3Backend(deepPastIr, Z3Options.DEFAULT.withTraceLength(950)));
        assertTrue(histErr.getMessage(), histErr.getMessage().contains("Temporal history expansion exceeds 10000"));
        try (var b = new Z3Backend(deepPastIr, Z3Options.DEFAULT.withTraceLength(950).withKInductionDepth(2))) {
            assertTrue(b.isDynamic());
            assertFalse(b.hasBoundedSession());
        }

        // Negative decimal scale fails eagerly on temporal models.
        var badScaleIr = new ToIr.Result(tooLong.model(), tooLong.diagnostics(), tooLong.errors(),
                Optional.of(new Scopes(tooLong.scopes().orElseThrow().clafers(), -128, 127, 16, -1)),
                tooLong.files(), tooLong.names());
        assertThrows(IllegalArgumentException.class, () -> new Z3Backend(badScaleIr, Z3Options.DEFAULT.withTraceLength(2)));

        // Unsupported double objective with INITIAL policy fails eagerly outside k-induction (matching static).
        var doubleOptIr = ToIr.toIr("x -> double\n[ G (x >= 0.0e0) ]\n<< minimize x >>\n", ToIr.LetMode.CAPTURE);
        var optOpts = new Z3Options(Map.of(), null, null, 10000, 0, 10000, true, false, 256, 2,
                Z3Options.TemporalObjectivePolicy.INITIAL, 10000);
        assertThrows(UnsupportedModel.class, () -> new Z3Backend(doubleOptIr, optOpts));

        // 5. Failed lazy ensureBounded (e.g., interrupted thread) does not leak a session or corrupt the backend.
        var simple = ToIr.toIr("A\n[ G some A ]\nassert [ G some A ]\n", ToIr.LetMode.CAPTURE);
        try (var b = new Z3Backend(simple, Z3Options.DEFAULT.withTraceLength(2))) {
            assertFalse(b.hasBoundedSession());
            Thread.currentThread().interrupt();
            try {
                assertThrows(Z3Backend.Inconclusive.class, b::nextTrace);
            } finally {
                Thread.interrupted();
            }
            assertFalse("Failed ensureBounded must leave no leaked SolverSession", b.hasBoundedSession());
            assertEquals(InductionStatus.PROVED, b.checkAssertionsByKInduction(3).getFirst().status());
            assertFalse(b.hasBoundedSession());
            assertNotNull(b.nextTrace());
            assertTrue(b.hasBoundedSession());
        }

        // 6. Temporal Pareto optimization stays lazy when kInductionDepth > 0, materializes on demand,
        //    and invalidates active ParetoBatch instances across reload back into lazy mode.
        var optIr = ToIr.toIr("x -> integer\n[ G (x >= 1 && x <= 3) ]\n<< minimize x >>\nassert [ G (x >= 1) ]\n",
                ToIr.LetMode.CAPTURE);
        try (var b = new Z3Backend(optIr, optOpts.withKInductionDepth(5))) {
            assertTrue(b.isDynamic());
            assertTrue(b.hasObjectives());
            assertEquals(List.of(), b.objectiveValues());
            assertFalse(b.hasBoundedSession());
            assertEquals(InductionStatus.PROVED, b.checkAssertionsByKInduction().getFirst().status());
            assertFalse(b.hasBoundedSession());
            var batch = b.nextParetoBatch();
            assertNotNull(batch);
            assertTrue(b.hasBoundedSession());
            assertNotNull(batch.nextTrace());

            var bytes = new java.io.ByteArrayOutputStream();
            var io = new Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")),
                    new java.io.PrintStream(bytes), new java.io.PrintStream(bytes));
            assertTrue(b.command(io, "r", List.of("r"), new Repl.Context()));
            assertFalse(b.hasBoundedSession());
            assertThrows(IllegalStateException.class, batch::nextTrace);
        }
    }

    @Test public void directModelFeasibilityCoversSafetyFairInfiniteAndWitnesses() throws Exception {
        // 1. Contradictory at t=0 -> NO_RUN at horizon 0.
        try (var b = backend("A ?\n[ initially (1 = 0) ]\n")) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.NO_RUN, r.status());
            assertEquals(0, r.depth());
            assertNull(r.witness());
            assertTrue(r.detail(), r.detail().contains("NoInitPath at horizon 0"));
            assertEquals(OptionalInt.of(0), b.proveNoInfiniteTrace(5));
        }

        // 2. Pure-safety delayed dead end -> NO_RUN via NoInitPath(6) when maxDepth >= 6,
        //    and via finite-state l2s Spacer CHC even when maxDepth < 6.
        String boundedDeadEnd = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                [ x <= 5 ]
                """;
        try (var b = backend(boundedDeadEnd)) {
            FeasibilityResult full = b.checkModelFeasibility(10);
            assertEquals(full.toString(), FeasibilityStatus.NO_RUN, full.status());
            assertEquals(6, full.depth());
            assertNull(full.witness());
            assertTrue(full.detail(), full.detail().contains("NoInitPath at horizon 6"));

            FeasibilityResult shortDepth = b.checkModelFeasibility(3);
            assertEquals(shortDepth.toString(), FeasibilityStatus.NO_RUN, shortDepth.status());
            assertNull(shortDepth.witness());
            assertTrue(shortDepth.detail(), shortDepth.detail().contains("finite-state l2s"));
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(3));
        }

        // 3. Pure-safety finite-state countdown beyond maxDepth -> NO_RUN via Spacer CHC,
        //    contrasting with proveNoInfiniteTrace which only checks NoInitPath(0..maxDepth).
        String boundedCountdown = """
                x -> integer
                [ x >= 0 ]
                [ initially x = 100 ]
                [ let old = x.dref in X (x = old - 1) ]
                """;
        try (var b = backend(boundedCountdown)) {
            assertEquals(OptionalInt.empty(), b.proveNoInfiniteTrace(5));
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.NO_RUN, r.status());
            assertNull(r.witness());
            assertTrue(r.detail(), r.detail().contains("finite-state l2s"));
        }

        // 4. Pure-safety HAS_RUN decodes a valid certified lasso witness (finite cycle,
        //    infinite-state stuttering, and captured-previous alternating cycle).
        String twoCycle = """
                xor Phase
                    s0
                    s1
                [ initially some Phase.s0 ]
                [ G (some Phase.s0 => X some Phase.s1) ]
                [ G (some Phase.s1 => X some Phase.s0) ]
                """;
        try (var b = backend(twoCycle)) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.HAS_RUN, r.status());
            assertNotNull(r.toString(), r.witness());
            // `initially` carries a `starts` latch (true only at t=0), so the shortest
            // observationally congruent lasso is s0 -> (s1 -> s0)^w (3 states, loopState=1).
            assertEquals(3, r.witness().states().size());
            assertEquals(1, r.witness().loopState());
            assertTrue(r.witness().states().get(0).toString(), r.witness().states().get(0).toString().contains("s0"));
            assertTrue(r.witness().states().get(1).toString(), r.witness().states().get(1).toString().contains("s1"));
            assertTrue(r.witness().states().get(2).toString(), r.witness().states().get(2).toString().contains("s0"));
        }

        String infiniteStutter = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in (X (x = old) || X (x = old + 1)) ]
                """;
        try (var b = backend(infiniteStutter)) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.HAS_RUN, r.status());
            assertNotNull(r.toString(), r.witness());
            assertTrue(r.witness().loopState() >= 0 && r.witness().loopState() < r.witness().states().size());
        }

        String capturedPrevLasso = """
                x -> integer
                [ x = 0 || x = 2 ]
                [ initially x = 2 ]
                [ let now = x.dref in !(previous (x = now)) ]
                """;
        try (var b = backend(capturedPrevLasso)) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.HAS_RUN, r.status());
            assertNotNull(r.toString(), r.witness());
            assertTrue("Alternating captured-previous cycle needs at least 3 states",
                    r.witness().states().size() >= 3);
            assertTrue("Captured-previous cycle cannot loop back to t=0 (hasPrev=false)",
                    r.witness().loopState() >= 1 && r.witness().loopState() < r.witness().states().size());
        }

        // 5. Infinite-state soundness boundary (counter_l2s_emptiness_unsound_infinite):
        //    diverging counter and well-founded countdown must return UNKNOWN, never NO_RUN or HAS_RUN.
        String divergingCounter = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                """;
        try (var b = backend(divergingCounter)) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.UNKNOWN, r.status());
            assertNull(r.witness());
            assertTrue(r.detail(), r.detail().contains("finite-state"));
        }

        String unboundedCountdown = """
                x -> integer
                [ x >= 0 ]
                [ let old = x.dref in X (x = old - 1) ]
                """;
        try (var b = backend(unboundedCountdown)) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.UNKNOWN, r.status());
            assertNull(r.witness());
        }

        // 6. Fair models: infinite-state feasible lasso (l2sSystem_emptiness_certifies_hasFairRun),
        //    depth-limited fair cycle, finite-state empty fair model (#215 counters), and infinite-state
        //    empty fair model (UNKNOWN unbounded, NO_RUN when explicitly bounded).
        String infiniteFairLasso = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in (X (x = old) || X (x = old + 1)) ]
                b ?
                [ initially (sometime b) ]
                """;
        try (var b = backend(infiniteFairLasso)) {
            FeasibilityResult r = b.checkModelFeasibility(6);
            assertEquals(r.toString(), FeasibilityStatus.HAS_RUN, r.status());
            assertNotNull(r.toString(), r.witness());
            assertTrue(r.witness().states().toString(),
                    r.witness().states().stream().anyMatch(s -> s.toString().contains("b")));
        }

        String fourCycleFair = """
                xor Phase
                    s0
                    s1
                    s2
                    s3
                [ initially some Phase.s0 ]
                [ G (some Phase.s0 => X some Phase.s1) ]
                [ G (some Phase.s1 => X some Phase.s2) ]
                [ G (some Phase.s2 => X some Phase.s3) ]
                [ G (some Phase.s3 => X some Phase.s0) ]
                [ G (F some Phase.s3) ]
                """;
        try (var b = backend(fourCycleFair)) {
            FeasibilityResult tooShort = b.checkModelFeasibility(1);
            assertEquals(tooShort.toString(), FeasibilityStatus.UNKNOWN, tooShort.status());
            assertNull(tooShort.witness());

            FeasibilityResult pairShort = b.checkModelFeasibility(1, 1);
            assertEquals(pairShort.toString(), FeasibilityStatus.UNKNOWN, pairShort.status());

            FeasibilityResult pairFull = b.checkModelFeasibility(1, 6);
            assertEquals(pairFull.toString(), FeasibilityStatus.HAS_RUN, pairFull.status());
            assertNotNull(pairFull.toString(), pairFull.witness());
        }

        String countersNoAsserts = """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 8 ]
                [ y >= 0 && y <= 8 ]
                [ initially x = 0 ]
                [ initially y = 0 ]
                [ let old = x.dref in X (x = old || (x = old + 1 && old < 7)) ]
                [ let old = y.dref in X (y = old || y = old + 1) ]
                [ initially (sometime (x = 8 && y = 8)) ]
                """;
        try (var b = backend(countersNoAsserts)) {
            FeasibilityResult r = b.checkModelFeasibility(3);
            assertEquals(r.toString(), FeasibilityStatus.NO_RUN, r.status());
            assertNull(r.witness());
            assertTrue(r.detail(), r.detail().contains("no fair infinite trace"));
        }

        String unboundedFairEmpty = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                b ?
                [ initially (sometime b) ]
                [ no b ]
                """;
        try (var b = backend(unboundedFairEmpty)) {
            FeasibilityResult r = b.checkModelFeasibility(6);
            assertEquals(r.toString(), FeasibilityStatus.UNKNOWN, r.status());
            assertNull(r.witness());
            assertTrue(r.detail(), r.detail().contains("finite-state"));
        }
        var boundedFairInput = ToIr.toIr(unboundedFairEmpty, ToIr.LetMode.CAPTURE);
        assertEquals(boundedFairInput.messages().toString(), List.of(), boundedFairInput.messages());
        try (var b = new Z3Backend(boundedFairInput, new Z3Options(Map.of(),
                java.math.BigInteger.ZERO, java.math.BigInteger.TEN, 15000, 0, 10000, true, false, 256, 2))) {
            FeasibilityResult r = b.checkModelFeasibility(6);
            assertEquals(r.toString(), FeasibilityStatus.NO_RUN, r.status());
            assertNull(r.witness());
            assertTrue(r.detail(), r.detail().contains("no fair infinite trace"));
        }

        // 7. Model feasibility never compiles or checks assertions — even failing, undefined,
        //    unsupported freeze-LTL, out-of-range-literal, or deeply past-nested assertions
        //    that would exceed TemporalEncoding's bounded history expansion limit (10000).
        StringBuilder deepPrevBuilder = new StringBuilder();
        for (int i = 0; i < 105; i++) deepPrevBuilder.append("previous ");
        deepPrevBuilder.append("(x = 0)");
        String deepPrev = deepPrevBuilder.toString();
        String feasibleWithHardAssertions = """
                //# OPTIONS --tl=100
                x -> integer
                [ initially x = 0 ]
                [ G (X (x = 0)) ]
                assert [ 1 = 0 ]
                assert [ 1 / 0 = 0 ]
                assert [ let x0 = x.dref in G (x >= x0) ]
                assert [ F (x = 999999) ]
                assert [ """ + deepPrev + " ]\n";
        var hardFeasibleInput = ToIr.toIr(feasibleWithHardAssertions, ToIr.LetMode.CAPTURE);
        assertEquals(hardFeasibleInput.messages().toString(), List.of(), hardFeasibleInput.messages());
        // Lazy TemporalEncoding must NOT compile bounded frames or assertions during checkModelFeasibility;
        // triggering bounded checkAssertions afterwards proves TemporalEncoding rejects the 105-deep past assertion.
        try (var b = new Z3Backend(hardFeasibleInput)) {
            FeasibilityResult r = b.checkModelFeasibility();
            assertEquals(r.toString(), FeasibilityStatus.HAS_RUN, r.status());
            assertNotNull(r.toString(), r.witness());
            var boundedErr = assertThrows(IllegalArgumentException.class, b::checkAssertions);
            assertTrue(boundedErr.getMessage(), boundedErr.getMessage().contains("Temporal history expansion exceeds 10000"));
        }

        String emptyWithHardAssertions = "//# OPTIONS --tl=100\n" + countersNoAsserts
                + "assert [ 1 = 0 ]\n"
                + "assert [ 1 / 0 = 0 ]\n"
                + "assert [ let x0 = x.dref in G (x >= x0) ]\n"
                + "assert [ F (x = 999999) ]\n"
                + "assert [ " + deepPrev + " ]\n";
        var hardEmptyInput = ToIr.toIr(emptyWithHardAssertions, ToIr.LetMode.CAPTURE);
        assertEquals(hardEmptyInput.messages().toString(), List.of(), hardEmptyInput.messages());
        try (var b = new Z3Backend(hardEmptyInput, Z3Options.DEFAULT.withKInductionDepth(3))) {
            FeasibilityResult r = b.checkModelFeasibility();
            assertEquals(r.toString(), FeasibilityStatus.NO_RUN, r.status());
            assertNull(r.witness());
            assertTrue(r.detail(), r.detail().contains("no fair infinite trace"));
            var boundedErr = assertThrows(IllegalArgumentException.class, b::checkAssertions);
            assertTrue(boundedErr.getMessage(), boundedErr.getMessage().contains("Temporal history expansion exceeds 10000"));
        }

        // 8. Tight solver timeout on an empty fair model must NEVER return HAS_RUN.
        var tightInput = ToIr.toIr(countersNoAsserts, ToIr.LetMode.CAPTURE);
        assertEquals(tightInput.messages().toString(), List.of(), tightInput.messages());
        try (var b = new Z3Backend(tightInput, new Z3Options(Map.of(), null, null, 1, 0, 10000, true, false, 256, 2))) {
            FeasibilityResult r = b.checkModelFeasibility(10);
            assertNotEquals("Empty model under tight timeout must never claim HAS_RUN: " + r,
                    FeasibilityStatus.HAS_RUN, r.status());
        }

        // 9. Static models and invalid depths are cleanly rejected.
        var staticInput = ToIr.toIr("A\n", ToIr.LetMode.CAPTURE);
        assertEquals(staticInput.messages().toString(), List.of(), staticInput.messages());
        try (var b = new Z3Backend(staticInput)) {
            var err = assertThrows(IllegalStateException.class, () -> b.checkModelFeasibility(5));
            assertTrue(err.getMessage(), err.getMessage().contains("temporal model"));
        }
        try (var b = backend(twoCycle)) {
            assertThrows(IllegalArgumentException.class, () -> b.checkModelFeasibility(0));
            assertThrows(IllegalArgumentException.class, () -> b.checkModelFeasibility(0, 5));
            assertThrows(IllegalArgumentException.class, () -> b.checkModelFeasibility(5, -1));
        }

        // 10. Lazy TemporalEncoding transition: calling bounded temporal operations AFTER
        //     checkModelFeasibility() materializes TemporalEncoding cleanly on demand, and
        //     models with --tl > 1000 succeed under checkModelFeasibility() while rejecting bounded nextTrace().
        String boundedAfterFeas = """
                final A ?
                B ?
                [ G (some B || no B) ]
                assert [ some A || no A ]
                """;
        var boundedAfterInput = ToIr.toIr(boundedAfterFeas, ToIr.LetMode.CAPTURE);
        assertEquals(boundedAfterInput.messages().toString(), List.of(), boundedAfterInput.messages());
        try (var b = new Z3Backend(boundedAfterInput, new Z3Options(Map.of(), null, null,
                15000, 0, 10000, true, false, 256, 2))) {
            FeasibilityResult f = b.checkModelFeasibility(5);
            assertEquals(f.toString(), FeasibilityStatus.HAS_RUN, f.status());
            assertNotNull(f.witness());
            Solution.Trace first = b.nextTrace();
            assertNotNull(first);
            assertNotNull(b.forkTrace(1));
            assertNotNull(b.nextConfigurationTrace());
            assertTrue(b.unsatCore().isEmpty());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
        }

        String temporalObjAfterFeas = """
                x -> integer
                [ G (x >= 0 && x <= 3) ]
                << minimize x >>
                """;
        var objInput = ToIr.toIr(temporalObjAfterFeas, ToIr.LetMode.CAPTURE);
        assertEquals(objInput.messages().toString(), List.of(), objInput.messages());
        try (var b = new Z3Backend(objInput, new Z3Options(Map.of(), null, null, 15000, 0, 10000,
                true, false, 256, 2, Z3Options.TemporalObjectivePolicy.INITIAL, 0))) {
            assertTrue(b.hasObjectives());
            assertEquals(FeasibilityStatus.HAS_RUN, b.checkModelFeasibility(5).status());
            var batch = b.nextParetoBatch();
            assertNotNull(batch);
            assertNotNull(batch.nextTrace());
        }

        String largeTl = "//# OPTIONS --tl=2000\nA\n[ G some A ]\n";
        var largeTlInput = ToIr.toIr(largeTl, ToIr.LetMode.CAPTURE);
        assertEquals(largeTlInput.messages().toString(), List.of(), largeTlInput.messages());
        try (var b = new Z3Backend(largeTlInput)) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.HAS_RUN, r.status());
            assertNotNull(r.witness());
            var tlErr = assertThrows(UnsupportedModel.class, b::nextTrace);
            assertTrue(tlErr.getMessage(), tlErr.getMessage().contains("trace lengths above 1000"));
        }

        // 11. Fair model with unsupported depth-2 capture returns UNKNOWN preserving depth >= 1.
        String fairUnsupported = """
                x -> integer
                [ x = 0 || x = 1 || x = 2 ]
                [ initially x = 0 ]
                [ F (x = 1) ]
                [ let now = x.dref in X (x = (if X (x = now) then 1 else 2)) ]
                """;
        try (var b = backend(fairUnsupported)) {
            FeasibilityResult r = b.checkModelFeasibility(5);
            assertEquals(r.toString(), FeasibilityStatus.UNKNOWN, r.status());
            assertTrue("Expected depth >= 1 on horizon-1 unsupported construct, got " + r, r.depth() >= 1);
            assertTrue(r.detail(), r.detail().contains("unsupported"));
        }
    }
}
