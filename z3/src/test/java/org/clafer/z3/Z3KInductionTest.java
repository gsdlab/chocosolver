package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.*;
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
        // Phase 2 strengthening (Houdini presence invariants) proves at k=1 immediately.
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
        // With T1 scope A=1, replacing identity at t=1 violates trace-wide scope -> NoInitPath 1.
        try (var b = backend(replace, Map.of("A", 1L))) {
            assertEquals(OptionalInt.of(1), b.proveNoInfiniteTrace(3));
            InductionResult r = b.checkAssertionsByKInduction(3).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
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
            // Phase 3 l2s certifies a genuine fair lasso counterexample satisfying `M.brewing U M.ready`!
            assertEquals(results.get(2).toString(), InductionStatus.COUNTEREXAMPLE, results.get(2).status());
            assertNotNull(results.get(2).witness());
        }

        // Plain Phase 1 safety checker (without l2s) still refuses to certify a lasso on a model with U.
        InductionResult plainFail = plainCheck(coffee, 2, 5);
        assertEquals(plainFail.toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, plainFail.status());
        assertNull(plainFail.witness());

        // 2. Regression for P1 #3: `one x : A | F (some x.flag)` must NOT remove valid behaviors!
        //    Blanket syntactic `F -> True` would make `one x : {a,b} | True` false and falsely prove `assert [ false ]`.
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
            assertNotEquals("Unsound syntactic relaxation would vacuously prove false!",
                    InductionStatus.PROVED, results.get(1).status());
            // Phase 3 l2s certifies a genuine fair lasso satisfying `one x : A | F (some x.flag)`.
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
        // plain safety k-induction reports INCONCLUSIVE, while Phase 3 finite-state l2s PROVES it!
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
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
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
        // Review P1 regression 1A: valid infinite trace 3 -> 0 -> 1 -> 0 -> 2 -> 2 -> ...
        // Two visits to x=0 have different predecessors (3 vs 1) and successors (1 vs 2).
        // Must NOT falsely prove `x != 2` via simple-path pruning; must certify counterexample at step 4.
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

        // Review P1 regression 1B: strictly decreasing x in {0, 1} has NO infinite trace (NoInitPath 2).
        // Must NOT certify a constant loop; must prove `1 = 0` via NoInitPath 2.
        String strictlyDecreasing = """
                x -> integer
                [ x = 0 || x = 1 ]
                [ let now = x.dref in !(previous (x <= now)) ]
                assert [ 1 = 0 ]
                """;
        try (var b = backend(strictlyDecreasing)) {
            assertEquals(OptionalInt.of(2), b.proveNoInfiniteTrace(4));
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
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
        // Review P2 regressions: both `let` and `all` forms must return INCONCLUSIVE, never NPE.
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
        // Phase 1 (fairness dropped) must NEVER certify the unfair loop (UNCONFIRMED_COUNTEREXAMPLE);
        // Phase 3 finite-state l2s enforces GF(v_G \/ x != 0) and PROVES `1 = 0` vacuously!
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
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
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
        // Repro 1A violates `x != 2` at step 4; running with maxDepth=2 escalates directly to Spacer,
        // which MUST respect the (hasPrev, prevSlots) Markov state and NOT falsely prove `x != 2`.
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
        // 1. Phase 0 `l2s_unsound_on_infinite_state` regression:
        //    `x' = x + 1` has NO bad lasso, yet `F (x < 0)` is FALSE -> MUST return INCONCLUSIVE, NEVER PROVED!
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

        // 2. Bounded-interval dense `real` is STILL infinite-state (`1, 1/2, 1/4, ...` never hits 0.0):
        //    MUST return INCONCLUSIVE, NEVER PROVED!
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
        // Review Phase 3 P1 regression #1 (assertion truth):
        // `x = 0` holds everywhere, so `F (X (let old = x.dref in X (x = old)))` MUST be PROVED,
        // never falsely refuted by a bogus single-state loop consuming an unconstrained terminal Boolean.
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

        // Review Phase 3 P1 regression #2 (assertion definedness):
        // Well-defined divisor `old + 1` inside nested `X (let ... X ...)` MUST be PROVED (never false UNDEFINED),
        // while genuine division by `old` (= 0) MUST still certify UNDEFINED.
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

        // Review Phase 3 P1 regression #3 (unsatisfiable model constraint):
        // `x = 0` with `[ X (let old = x.dref in X (x = old + 1)) ]` has NO infinite trace (`NoInitPath 2`):
        // neither Phase 1 `tryCertifyLasso` nor Phase 3 `L2SChecker` may certify a bogus trace.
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
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertTrue(results.get(0).detail(), results.get(0).detail().contains("NoInitPath"));
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("NoInitPath"));
        }

        // Plain Phase 1 safety checker must likewise refuse to certify a bogus trace on the unsatisfiable model.
        InductionResult plainUnsat = plainCheck(unsatModel, 0, 6);
        assertEquals(plainUnsat.toString(), InductionStatus.PROVED, plainUnsat.status());
        assertTrue(plainUnsat.detail(), plainUnsat.detail().contains("NoInitPath"));

        // Corpus regression: `finalref` / `finaltarget` lower to quantifiers over symbolic object
        // references (`all y : x.dref | X (y in x.dref)`), which must compile as registered 1-step latches.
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
}
