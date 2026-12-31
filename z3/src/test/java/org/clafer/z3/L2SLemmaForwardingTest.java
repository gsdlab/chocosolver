package org.clafer.z3;

import java.math.BigInteger;
import java.util.*;
import java.util.concurrent.atomic.AtomicInteger;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.clafer.z3.CandidateInvariantSynthesizer.LemmaTemplate;
import org.clafer.z3.Z3Backend.InductionResult;
import org.clafer.z3.Z3Backend.InductionStatus;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Tests for verified invariant/lemma forwarding in {@link L2SChecker}
 * ({@code l2sSystemStrengthened} + {@code FairObsCongruence} contract from
 * {@code clafer-semantics} {@code TransitionSystem} / {@code ModelVerification}):
 * <ul>
 *   <li>Retention and {@code cur}/{@code saved} forwarding of 1-inductive per-slot and global
 *       numeric bounds from {@link L2SChecker#isProvablyFiniteState()},</li>
 *   <li>Observable-state-invariant {@link LemmaTemplate} instantiation on both {@code cur} and
 *       frozen {@code saved} snapshots (including lazy Houdini synthesis on pure-liveness models),</li>
 *   <li>Forwarding of verified purely state-local safety assertions ({@code provedDefined} and
 *       {@code provedTruth}) onto both {@code cur} and {@code saved}, while skipping stateful
 *       past/edge monitors,</li>
 *   <li>Soundness / counterexample preservation under dead-slot {@code FairObsCongruence}
 *       (optional integer and object slots dying and rebirthing, deep lassos reaching Spacer,
 *       valid safety + invalid liveness batches, and infinite-state {@code NO_RUN} gating).</li>
 * </ul>
 */
public class L2SLemmaForwardingTest {
    private static final class Prepared {
        final ToIr.Result input;
        final Ir.Model core;
        final GuardedLowering lowering;
        final Sugarer.Naming naming;

        Prepared(ToIr.Result input, Ir.Model core, GuardedLowering lowering, Sugarer.Naming naming) {
            this.input = input;
            this.core = core;
            this.lowering = lowering;
            this.naming = naming;
        }
    }

    private Prepared prepare(String source) {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        GuardedLowering lowering = new GuardedLowering();
        Ir.Model core = lowering.lower(input, true);
        Map<String, Sugarer.ClaferInfo> names = new LinkedHashMap<>();
        for (var entry : JsonGenerator.infos(input.names().clafers()).entrySet()) {
            var info = entry.getValue();
            names.put(entry.getKey(), new Sugarer.ClaferInfo(info.ident(), info.superUid(), info.reference()));
        }
        Sugarer.Naming naming = new Sugarer.Naming(names, java.util.function.UnaryOperator.identity(),
                true, false, Map.of());
        return new Prepared(input, core, lowering, naming);
    }

    private Z3Backend backend(String source) throws Exception {
        return backend(source, Map.of());
    }

    private Z3Backend backend(String source, Map<String, Long> scopes) throws Exception {
        return backend(source, scopes, null, null);
    }

    private Z3Backend backend(String source, Map<String, Long> scopes, BigInteger minInt, BigInteger maxInt) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, new Z3Options(scopes, minInt, maxInt, 15000, 0, 10000, true, false, 256, 2));
    }

    @Test public void retainsPerSlotAndGlobalBoundsAndProvesPureLivenessWithHoudini() throws Exception {
        // 1. Per-slot 1-inductive bounds: `limit := 100` breaks the global box [0..100] on `count`,
        //    so verifyPerSlotBounds discovers tight bounds [0, 4] for `count` and [100, 100] for `limit`.
        //    Both bounds must be retained (never discarded) and forwarded onto `cur` and `saved`.
        String multiSlotPureLiveness = """
                count -> integer := 0
                  [ let old = this.dref in X (this.dref = (if old = 4 then 0 else old + 1)) ]
                limit -> integer := 100
                  [ let old = this.dref in X (this.dref = old) ]
                assert [ G (F (count = 4)) ]
                """;
        Prepared p = prepare(multiSlotPureLiveness);
        AtomicInteger houdiniSyntheses = new AtomicInteger();
        List<LemmaTemplate> cached = new ArrayList<>();
        boolean[] ran = {false};
        L2SChecker.StrengtheningProvider spyProvider = new L2SChecker.StrengtheningProvider() {
            @Override public List<LemmaTemplate> currentHoudiniLemmas() { return cached; }
            @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() {
                if (!ran[0]) {
                    ran[0] = true;
                    houdiniSyntheses.incrementAndGet();
                    cached.addAll(new CandidateInvariantSynthesizer(
                            p.input, p.core, p.lowering, Z3Options.DEFAULT, null, null).synthesize());
                }
                return cached;
            }
            @Override public boolean houdiniHasRun() { return ran[0]; }
            @Override public List<Ir.Assertion> provedDefined() { return List.of(); }
            @Override public List<Ir.Assertion> provedTruth() { return List.of(); }
        };
        L2SChecker l2s = new L2SChecker(p.input, p.core, p.lowering, Z3Options.DEFAULT, null, null, p.naming, spyProvider);
        assertTrue("Multi-slot bounded model should be provably finite-state", l2s.isProvablyFiniteState());
        List<L2SChecker.SlotBound> bounds = l2s.provedSlotBounds();
        assertEquals("Expected tight per-slot bounds for both count and limit: " + bounds, 2, bounds.size());
        assertTrue("Expected count bound [0..4] in " + bounds,
                bounds.stream().anyMatch(b -> BigInteger.ZERO.equals(b.lower())
                        && BigInteger.valueOf(4).equals(b.upper()) && !b.explicitOnCur()));
        assertTrue("Expected limit bound [100..100] in " + bounds,
                bounds.stream().anyMatch(b -> BigInteger.valueOf(100).equals(b.lower())
                        && BigInteger.valueOf(100).equals(b.upper()) && !b.explicitOnCur()));

        L2SChecker.Result lr = l2s.check(p.core.assertions().getFirst(), false, 10);
        assertEquals(lr.toString(), L2SChecker.Outcome.PROVED, lr.outcome());
        assertEquals("Pure-liveness model should synthesize Houdini lemmas lazily once", 1, houdiniSyntheses.get());

        // End-to-end check through Z3Backend on the pure-liveness model.
        try (var b = backend(multiSlotPureLiveness)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
            assertTrue("Certified model lasso should establish trace existence", r.traceEstablished());
        }

        // 2. Decimal pure-liveness model also retains and forwards scaled per-slot bounds.
        String decimalPureLiveness = """
                step -> decimal := 0.0
                  [ let old = this.dref in
                      X (this.dref = (if old = 0.0 then 0.5 else if old = 0.5 then 1.0 else 0.0)) ]
                assert [ G (F (step = 1.0)) ]
                """;
        Prepared decPrep = prepare(decimalPureLiveness);
        L2SChecker decL2s = new L2SChecker(decPrep.input, decPrep.core, decPrep.lowering,
                Z3Options.DEFAULT, null, null, decPrep.naming);
        assertTrue(decL2s.isProvablyFiniteState());
        assertEquals(1, decL2s.provedSlotBounds().size());
        try (var b = backend(decimalPureLiveness)) {
            InductionResult r = b.checkAssertionsByKInduction(10).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
        }
    }

    @Test public void houdiniAndStateLocalAssertionForwardingStrengthenCurAndSavedInL2S() throws Exception {
        // 1. Pure-liveness `savedOkTS` / `strengthenTS` (Lean L2SStrengtheningExamples):
        //    reachable self-loop ok0 -> ok0 plus an unreachable 4-state trap cycle u0->u1->u2->u3->u0.
        //    Without Houdini, l2s SimplePath Step(1..5) fail on the unreachable 4-cycle and must
        //    escalate to Spacer at k=5; WITH lazy Houdini synthesis on this pure-liveness model,
        //    `!u0..u3` are forwarded onto BOTH `cur` and `saved`, closing l2s k-induction directly
        //    before Spacer even runs!
        String pureLivenessSavedOk = """
                xor Mode
                    ok0
                    u0
                    u1
                    u2
                    u3
                [ initially some Mode.ok0 ]
                [ G (some Mode.ok0 => X some Mode.ok0) ]
                [ G (some Mode.u0 => X some Mode.u1) ]
                [ G (some Mode.u1 => X some Mode.u2) ]
                [ G (some Mode.u2 => X some Mode.u3) ]
                [ G (some Mode.u3 => X some Mode.u0) ]
                assert [ F some Mode.ok0 ]
                """;
        Prepared pPure = prepare(pureLivenessSavedOk);
        L2SChecker unguidedPure = new L2SChecker(pPure.input, pPure.core, pPure.lowering,
                Z3Options.DEFAULT, null, null, pPure.naming);
        L2SChecker.Result unguidedRes = unguidedPure.check(pPure.core.assertions().getFirst(), false, 5);
        assertEquals(unguidedRes.toString(), L2SChecker.Outcome.PROVED, unguidedRes.outcome());
        assertTrue("Without Houdini, unreachable 4-cycle forces Spacer escalation at k=5: "
                + unguidedRes, unguidedRes.detail().contains("Spacer"));

        assertFalse("Without Houdini, unreachable 4-cycle prevents l2s Step(3)",
                unguidedPure.tryStep(pPure.core.assertions().getFirst(), false, 3));
        List<LemmaTemplate> pureHoudini = new CandidateInvariantSynthesizer(
                pPure.input, pPure.core, pPure.lowering, Z3Options.DEFAULT, null, null).synthesize();
        L2SChecker guidedPure = new L2SChecker(pPure.input, pPure.core, pPure.lowering,
                Z3Options.DEFAULT, null, null, pPure.naming, new L2SChecker.StrengtheningProvider() {
                    @Override public List<LemmaTemplate> currentHoudiniLemmas() { return pureHoudini; }
                    @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return pureHoudini; }
                    @Override public boolean houdiniHasRun() { return true; }
                    @Override public List<Ir.Assertion> provedDefined() { return List.of(); }
                    @Override public List<Ir.Assertion> provedTruth() { return List.of(); }
                });
        assertTrue("Forwarding Houdini lemmas onto cur & saved closes l2s Step(3)",
                guidedPure.tryStep(pPure.core.assertions().getFirst(), false, 3));

        try (var b = backend(pureLivenessSavedOk)) {
            InductionResult r = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
        }

        // 1b. Direct differential witness for proved state-local safety assertion forwarding
        //     (`x + y = 6` outside Houdini's unary/pairwise templates):
        //     reachable states oscillate `(2,4) <-> (4,2)` so Houdini can only discover `[2..4]`
        //     bounds (neither `x <= y` nor `x >= y` holds). An unreachable 4-cycle inside
        //     `[2..4] x [2..4]` where `x + y != 6` survives Houdini and prevents l2s k-induction
        //     without `provedTruth`, whereas forwarding `assert [ x + y = 6 ]` onto BOTH `cur`
        //     and `saved` eliminates the trap cycle and closes l2s k-induction before Spacer!
        String linearSavedOk = """
                x -> integer
                y -> integer
                [ x >= 2 && x <= 4 ]
                [ y >= 2 && y <= 4 ]
                [ initially (x = 2 && y = 4) ]
                [ let ox = x.dref in let oy = y.dref in
                    if ox + oy = 6 then X (x = oy && y = ox)
                    else if ox = 2 && oy = 2 then X (x = 2 && y = 3)
                    else if ox = 2 && oy = 3 then X (x = 3 && y = 4)
                    else if ox = 3 && oy = 4 then X (x = 4 && y = 4)
                    else X (x = 2 && y = 2) ]
                assert [ x + y = 6 ]
                assert [ F (x + y = 6) ]
                """;
        Prepared pLin = prepare(linearSavedOk);
        List<LemmaTemplate> linHoudini = new CandidateInvariantSynthesizer(
                pLin.input, pLin.core, pLin.lowering, Z3Options.DEFAULT, null, null).synthesize();
        L2SChecker.StrengtheningProvider houdiniOnly = new L2SChecker.StrengtheningProvider() {
            @Override public List<LemmaTemplate> currentHoudiniLemmas() { return linHoudini; }
            @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return linHoudini; }
            @Override public boolean houdiniHasRun() { return true; }
            @Override public List<Ir.Assertion> provedDefined() { return List.of(); }
            @Override public List<Ir.Assertion> provedTruth() { return List.of(); }
        };
        L2SChecker houdiniOnlyL2s = new L2SChecker(pLin.input, pLin.core, pLin.lowering,
                Z3Options.DEFAULT, null, null, pLin.naming, houdiniOnly);
        L2SChecker.Result houdiniOnlyRes = houdiniOnlyL2s.check(pLin.core.assertions().get(1), false, 5);
        assertEquals(houdiniOnlyRes.toString(), L2SChecker.Outcome.PROVED, houdiniOnlyRes.outcome());
        assertTrue("With Houdini alone (no proved `x + y = 6`), unreachable 4-cycle inside [2..4]^2 forces Spacer: "
                + houdiniOnlyRes, houdiniOnlyRes.detail().contains("Spacer"));

        assertFalse("With Houdini alone (no proved `x + y = 6`), unreachable 4-cycle prevents l2s Step(5)",
                houdiniOnlyL2s.tryStep(pLin.core.assertions().get(1), false, 5));
        L2SChecker truthForwardL2s = new L2SChecker(pLin.input, pLin.core, pLin.lowering,
                Z3Options.DEFAULT, null, null, pLin.naming, new L2SChecker.StrengtheningProvider() {
                    @Override public List<LemmaTemplate> currentHoudiniLemmas() { return linHoudini; }
                    @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return linHoudini; }
                    @Override public boolean houdiniHasRun() { return true; }
                    @Override public List<Ir.Assertion> provedDefined() { return List.of(); }
                    @Override public List<Ir.Assertion> provedTruth() { return List.of(pLin.core.assertions().get(0)); }
                });
        assertTrue("Forwarding proved state-local `x + y = 6` onto cur & saved closes l2s Step(5)",
                truthForwardL2s.tryStep(pLin.core.assertions().get(1), false, 5));

        try (var b = backend(linearSavedOk)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(5);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("l2s"));
        }

        // 1c. Two-state fair cycle `strengthenTS` (`ok0 <-> ok1` + unreachable trap) pure-liveness `G F`:
        String pureLivenessCycle = """
                xor Mode
                    ok0
                    ok1
                    unreachableBad
                [ initially some Mode.ok0 ]
                [ G (some Mode.ok0 => X some Mode.ok1) ]
                [ G (some Mode.ok1 => X some Mode.ok0) ]
                [ G (some Mode.unreachableBad => X some Mode.unreachableBad) ]
                assert [ G (F some Mode.ok1) ]
                """;
        try (var b = backend(pureLivenessCycle)) {
            InductionResult r = b.checkAssertionsByKInduction(4).getFirst();
            assertEquals(r.toString(), InductionStatus.PROVED, r.status());
            assertTrue(r.detail(), r.detail().contains("l2s"));
        }

        // 2. Proved state-local relational invariant `x + y = 6` (not representable by unary/pairwise
        //    Houdini templates) eliminates unreachable trap self-loops where `x + y != 6` on both
        //    `cur` and `saved`, enabling Spacer CHC l2s proof of a 7-step liveness cycle (`goal`-style).
        String coupledInvariantLiveness = """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 6 ]
                [ y >= 0 && y <= 6 ]
                [ initially (x = 0 && y = 6) ]
                [ let ox = x.dref in let oy = y.dref in
                    if ox + oy = 6 then
                        (if ox = 6 then X (x = 0 && y = 6) else X (x = ox + 1 && y = oy - 1))
                    else
                        X (x = ox && y = oy) ]
                assert [ x + y = 6 ]
                assert [ G (F (x = 6 && y = 0)) ]
                """;
        try (var b = backend(coupledInvariantLiveness)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("Spacer"));
        }

        // 3. Direct L2SChecker test: stateful past/1-step-edge proved assertions are cleanly skipped
        //    while purely state-local assertions (`G (x + y = 6)` and `x >= 0`) are forwarded safely.
        String mixedSafetyAndLiveness = """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 4 ]
                [ y >= 0 && y <= 4 ]
                [ initially (x = 0 && y = 4) ]
                [ let ox = x.dref in let oy = y.dref in
                    if ox + oy = 4 then
                        (if ox = 4 then X (x = 0 && y = 4) else X (x = ox + 1 && y = oy - 1))
                    else
                        X (x = ox && y = oy) ]
                assert [ G (x + y = 4) ]
                assert [ G (let old = x.dref in X (x = 0 || x = old + 1)) ]
                assert [ G (x > 0 => once (x = 0)) ]
                assert [ G (F (x = 4 && y = 0)) ]
                """;
        try (var b = backend(mixedSafetyAndLiveness)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(4, results.size());
            for (int i = 0; i < 4; i++) {
                assertEquals("assertion " + i + ": " + results.get(i),
                        InductionStatus.PROVED, results.get(i).status());
            }
            assertTrue(results.get(3).detail(), results.get(3).detail().contains("l2s"));
        }
    }

    @Test public void fairObsCongruencePreservesCounterexamplesWithDyingAndRebirthingOptionalSlots() throws Exception {
        // 1. Optional integer slot `x -> integer ?` whose live values lie in [2..3] (excluding 0!),
        //    while dead `saveRef` is canonicalized to 0 in L2SProduct.
        //    `x` dies (`no x`) and can either rebirth (`x = 2` -> `x = 3` -> `no x`) or stay dead.
        //    If any forwarded bound, Houdini lemma, or proved safety assertion constrained `x.ref`
        //    when `!x.alive` (violating FairObsCongruence), loops through `no x` would become UNSAT
        //    and falsely prove the invalid liveness assertions!
        String optionalIntRebirth = """
                x -> integer ?
                    assert [ this.dref >= 2 && this.dref <= 3 ]
                [ initially (some x && x = 2) ]
                [ G (some x && x = 2 => X (some x && x = 3)) ]
                [ G (some x && x = 3 => X no x) ]
                [ G (no x => X (no x || (some x && x = 2))) ]
                assert [ all v : x | v.dref >= 2 && v.dref <= 3 ]
                assert [ G (F some x) ]
                assert [ F (some x && x = 4) ]
                """;
        try (var b = backend(optionalIntRebirth, Map.of("x", 1L))) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(4, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            // Both invalid liveness assertions MUST yield certified fair lasso COUNTEREXAMPLEs.
            assertEquals("Staying dead forever violates G F some x: " + results.get(2),
                    InductionStatus.COUNTEREXAMPLE, results.get(2).status());
            assertNotNull(results.get(2).witness());
            assertEquals("x never reaches 4: " + results.get(3),
                    InductionStatus.COUNTEREXAMPLE, results.get(3).status());
            assertNotNull(results.get(3).witness());
        }

        // 2. Deep invalid liveness lasso (length >= 8 > PRE_SPACER_K_CAP=6) with optional integer
        //    slot `x` that is dead at loop entry and alive with values in [5..11] elsewhere:
        //    forces BOTH Step(1..6) AND Spacer CHC to run with forwarded SlotBounds, Houdini lemmas,
        //    and proved safety assertion BEFORE Base(8) certifies the counterexample!
        String deepOptionalIntCounterexample = """
                phase -> integer := 0
                  [ let old = this.dref in X (this.dref = (if old = 7 then 0 else old + 1)) ]
                x -> integer ?
                [ phase = 0 <=> no x ]
                [ phase > 0 => (some x && x = phase + 4) ]
                assert [ all v : x | v.dref >= 5 && v.dref <= 11 ]
                assert [ F (some x && x = 12) ]
                """;
        try (var b = backend(deepOptionalIntCounterexample, Map.of("x", 1L))) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals("Deep 8-cycle with dead optional slot at loop entry must not be falsely proved: " + results.get(1),
                    InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }

        // 3. Optional OBJECT reference slot dying and rebirthing: `saveRef` canonicalizes to 0
        //    when dead (which is never a valid positive slot ID of `Node`), exercising the
        //    live-guarded `OBJECT` target-extent invariant on `saved`.
        String optionalObjectRefRebirth = """
                final Node 2
                ptr -> Node ?
                [ initially some ptr ]
                [ G (some ptr => X no ptr) ]
                [ G (no ptr => X (no ptr || some ptr)) ]
                assert [ G (F some ptr) ]
                """;
        try (var b = backend(optionalObjectRefRebirth, Map.of("Node", 2L, "ptr", 1L))) {
            InductionResult r = b.checkAssertionsByKInduction(8).getFirst();
            assertEquals("Staying absent forever violates G F some ptr: " + r,
                    InductionStatus.COUNTEREXAMPLE, r.status());
            assertNotNull(r.witness());
        }

        // 4. Mutually exclusive optional integer slots exercising pairwise Houdini templates
        //    `(alive(a) && alive(b)) => a <= b` and `a >= b` (vacuously 1-inductive because `a`
        //    and `b` are never live simultaneously): dead-slot references must never trigger conflict.
        String mutuallyExclusiveOptionalInts = """
                a -> integer ?
                b -> integer ?
                [ initially (some a && a = 5 && no b) ]
                [ G (some a => X (no a && some b && b = 1)) ]
                [ G (some b => X (no b && some a && a = 5)) ]
                assert [ all x : a | x.dref = 5 ]
                assert [ F (some a && some b) ]
                """;
        try (var b = backend(mutuallyExclusiveOptionalInts, Map.of("a", 1L, "b", 1L))) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }
    }

    @Test public void validSafetyAssertionForwardingPreservesInvalidLivenessCounterexample() throws Exception {
        // Model with a strong proved state-local safety assertion (`x + y = 8`) AND an invalid
        // liveness assertion whose minimal fair lasso has length 8 (> PRE_SPACER_K_CAP=6), so
        // Step(1..6) and Spacer CHC BOTH run with `x + y = 8` forwarded onto `cur` and `saved`
        // before Base(8) certifies the counterexample.
        String validSafetyInvalidLiveness = """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 8 ]
                [ y >= 0 && y <= 8 ]
                [ initially (x = 0 && y = 8) ]
                [ let ox = x.dref in let oy = y.dref in
                    if ox = 7 then X (x = 0 && y = 8) else X (x = ox + 1 && y = oy - 1) ]
                assert [ x + y = 8 ]
                assert [ F (x = 8 && y = 0) ]
                """;
        try (var b = backend(validSafetyInvalidLiveness)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(10);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals("Forwarding proved safety invariant must still find deep liveness counterexample: " + results.get(1),
                    InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
            assertTrue(results.get(0).traceEstablished());
            assertTrue(results.get(1).traceEstablished());
        }
    }

    @Test public void capturedPreviousModelForwardsInvariantsSoundlyForBothProofAndCounterexample() throws Exception {
        String capturedPrev = """
                x -> integer
                [ x = 0 || x = 1 || x = 2 ]
                [ initially x = 0 ]
                [ let now = x.dref in !(previous (x = now)) ]
                assert [ x >= 0 && x <= 2 ]
                assert [ G (F (x = 1 || x = 2)) ]
                assert [ G (F (x = 2)) ]
                """;
        try (var b = backend(capturedPrev)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(3, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("l2s"));
            // 0 <-> 1 alternates forever without ever visiting 2.
            assertEquals(results.get(2).toString(), InductionStatus.COUNTEREXAMPLE, results.get(2).status());
            assertNotNull(results.get(2).witness());
        }
    }

    @Test public void infiniteStateNoRunRemainsStrictlyGatedOnProvablyFiniteState() throws Exception {
        // 1. Unbounded ascending counter with a proved safety invariant and an invalid liveness
        //    assertion: must NOT claim VACUOUS/NO_RUN or falsely PROVED.
        String unboundedCounter = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                assert [ x >= 0 ]
                assert [ F (x < 0) ]
                """;
        Prepared p = prepare(unboundedCounter);
        L2SChecker l2s = new L2SChecker(p.input, p.core, p.lowering, Z3Options.DEFAULT, null, null, p.naming);
        assertFalse("Unbounded counter must not be classified finite-state", l2s.isProvablyFiniteState());
        assertTrue("Infinite-state model must not retain finite-state bounds", l2s.provedSlotBounds().isEmpty());
        assertFalse("tryProveNoModelRunBySpacer must stay gated on finite-state", l2s.tryProveNoModelRunBySpacer());

        try (var b = backend(unboundedCounter)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertFalse("Unbounded counter has no lasso so traceEstablished must be false",
                    results.get(0).traceEstablished());
            assertEquals(results.get(1).toString(), InductionStatus.INCONCLUSIVE, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("finite-state"));
        }

        // 2. Infinite-state fair-unsatisfiable model with a proved safety assertion:
        //    even with forwarded `x >= 0`, `NO_RUN` remains gated on `isProvablyFiniteState()`,
        //    reporting PROVED (traceEstablished=false), never VACUOUS.
        String infiniteFairEmpty = """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ x >= 0 ]
                """;
        try (var b = backend(infiniteFairEmpty)) {
            InductionResult r = b.checkAssertionsByKInduction(6).getFirst();
            assertEquals("Infinite-state NO_RUN must remain gated on isProvablyFiniteState(): " + r,
                    InductionStatus.PROVED, r.status());
            assertFalse(r.toString(), r.traceEstablished());
        }
    }

    @Test public void stageBL2SProvedAssertionAndProvedDefinedForwardIntoL2S() throws Exception {
        // 1. Fairness-dependent state-local safety assertion proved in Stage B l2s
        //    (`KInductionChecker` adds Stage B l2s PROVED assertions to `provedTruth`,
        //    matching `fairInvariant_of_finite_l2s`):
        //    Unfair transitions allow jumping from (2,4) into a trap 4-cycle where x + y != 6,
        //    so unfair Stage B runPhase cannot prove `x + y = 6`; model fairness `G F (x = 2 && y = 4)`
        //    rules out the trap, so Stage B l2s proves `x + y = 6` and chains it into subsequent
        //    l2s assertions without over-constraining genuine counterexamples.
        String fairDependentSafety = """
                x -> integer
                y -> integer
                [ x >= 2 && x <= 4 ]
                [ y >= 2 && y <= 4 ]
                [ initially (x = 2 && y = 4) ]
                [ let ox = x.dref in let oy = y.dref in
                    if ox + oy = 6 then (X (x = oy && y = ox) || X (x = 2 && y = 2))
                    else if ox = 2 && oy = 2 then X (x = 2 && y = 3)
                    else if ox = 2 && oy = 3 then X (x = 3 && y = 4)
                    else if ox = 3 && oy = 4 then X (x = 4 && y = 4)
                    else X (x = 2 && y = 2) ]
                [ G (F (x = 2 && y = 4)) ]
                assert [ x + y = 6 ]
                assert [ G (F (x = 4 && y = 2)) ]
                assert [ F (x = 3 && y = 3) ]
                """;
        try (var b = backend(fairDependentSafety)) {
            List<InductionResult> results = b.checkAssertionsByKInduction(6);
            assertEquals(3, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertTrue("Fairness-dependent safety assertion must prove via Stage B l2s: " + results.get(0),
                    results.get(0).detail().contains("l2s"));
            assertEquals(results.get(1).toString(), InductionStatus.PROVED, results.get(1).status());
            assertTrue(results.get(1).detail(), results.get(1).detail().contains("l2s"));
            assertEquals("Chained Stage B l2s truth must still preserve invalid liveness counterexample: " + results.get(2),
                    InductionStatus.COUNTEREXAMPLE, results.get(2).status());
            assertNotNull(results.get(2).witness());
            assertTrue(results.get(0).traceEstablished());
        }

        // 2. Differential witness for Stage A `provedDefined` forwarding (`d != 0` from integer
        //    division `4 / d != 0`): reachable states oscillate `(d=-1, x=2) <-> (d=1, x=4)` so
        //    Houdini unary/pairwise templates cannot exclude `d = 0` (since `d` visits both -1 and 1).
        //    An unreachable 4-cycle at `d = 0` forces Spacer with Houdini alone, whereas forwarding
        //    `provedDefined` (`d != 0`) onto `cur` and `saved` closes l2s k-induction before Spacer.
        String provedDefinedModel = """
                d -> integer
                x -> integer
                [ d >= -1 && d <= 1 ]
                [ x >= 2 && x <= 5 ]
                [ initially (d = -1 && x = 2) ]
                [ let od = d.dref in let ox = x.dref in
                    if od != 0 then X (d = -od && x = (if ox = 2 then 4 else 2))
                    else if ox = 2 then X (d = 0 && x = 3)
                    else if ox = 3 then X (d = 0 && x = 4)
                    else if ox = 4 then X (d = 0 && x = 5)
                    else X (d = 0 && x = 2) ]
                assert [ 4 / d != 0 ]
                assert [ F (d != 0) ]
                """;
        Prepared pDef = prepare(provedDefinedModel);
        List<LemmaTemplate> defHoudini = new CandidateInvariantSynthesizer(
                pDef.input, pDef.core, pDef.lowering, Z3Options.DEFAULT, null, null).synthesize();
        L2SChecker.StrengtheningProvider houdiniOnly = new L2SChecker.StrengtheningProvider() {
            @Override public List<LemmaTemplate> currentHoudiniLemmas() { return defHoudini; }
            @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return defHoudini; }
            @Override public boolean houdiniHasRun() { return true; }
            @Override public List<Ir.Assertion> provedDefined() { return List.of(); }
            @Override public List<Ir.Assertion> provedTruth() { return List.of(); }
        };
        L2SChecker houdiniOnlyL2s = new L2SChecker(pDef.input, pDef.core, pDef.lowering,
                Z3Options.DEFAULT, null, null, pDef.naming, houdiniOnly);
        L2SChecker.Result houdiniOnlyRes = houdiniOnlyL2s.check(pDef.core.assertions().get(1), false, 5);
        assertEquals(houdiniOnlyRes.toString(), L2SChecker.Outcome.PROVED, houdiniOnlyRes.outcome());
        assertTrue("With Houdini alone (no provedDefined `d != 0`), unreachable d=0 4-cycle forces Spacer: "
                + houdiniOnlyRes, houdiniOnlyRes.detail().contains("Spacer"));

        L2SChecker.StrengtheningProvider withProvedDef = new L2SChecker.StrengtheningProvider() {
            @Override public List<LemmaTemplate> currentHoudiniLemmas() { return defHoudini; }
            @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return defHoudini; }
            @Override public boolean houdiniHasRun() { return true; }
            @Override public List<Ir.Assertion> provedDefined() { return List.of(pDef.core.assertions().get(0)); }
            @Override public List<Ir.Assertion> provedTruth() { return List.of(); }
        };
        L2SChecker defForwardL2s = new L2SChecker(pDef.input, pDef.core, pDef.lowering,
                Z3Options.DEFAULT, null, null, pDef.naming, withProvedDef);
        assertFalse("With Houdini alone (no provedDefined `d != 0`), unreachable 4-cycle prevents l2s Step(5)",
                houdiniOnlyL2s.tryStep(pDef.core.assertions().get(1), false, 5));
        assertTrue("Forwarding provedDefined (`d != 0`) onto cur & saved closes l2s Step(5)",
                defForwardL2s.tryStep(pDef.core.assertions().get(1), false, 5));
        L2SChecker.Result defForwardRes = defForwardL2s.check(pDef.core.assertions().get(1), false, 5);
        assertEquals(defForwardRes.toString(), L2SChecker.Outcome.PROVED, defForwardRes.outcome());
        assertTrue(defForwardRes.detail(), defForwardRes.detail().contains("l2s"));
    }

    @Test public void explicitMinMaxBoundsAndStaticObjectRefToDynamicTargetPreserveSoundness() throws Exception {
        // 1. Explicit `--minint 2 --maxint 4` (`explicitOnCur == true`, excluding dead-slot default 0!)
        //    with a dying/rebirthing optional integer slot and captured `previous`:
        //    bounds must be retained with `explicitOnCur == true` and live-guarded on `cur`, `saved`,
        //    `prev0`, and `savePrev` so loops through `no x` are never spuriously pruned.
        String explicitOptCapturedPrev = """
                x -> integer ?
                [ initially (some x && x = 2) ]
                [ G (some x && x = 2 => X (some x && x = 3)) ]
                [ G (some x && x = 3 => X no x) ]
                [ G (no x => X (no x || (some x && x = 2))) ]
                [ some x => (let now = x.dref in !(previous (some x && x = now))) ]
                assert [ G (F (no x || (some x && x >= 2))) ]
                assert [ G (F some x) ]
                """;
        Prepared pExp = prepare(explicitOptCapturedPrev);
        Z3Options expOpts = new Z3Options(Map.of("x", 1L), BigInteger.valueOf(2), BigInteger.valueOf(4),
                15000, 0, 10000, true, false, 256, 2);
        L2SChecker expL2s = new L2SChecker(pExp.input, pExp.core, pExp.lowering, expOpts,
                BigInteger.valueOf(2), BigInteger.valueOf(4), pExp.naming);
        assertTrue(expL2s.isProvablyFiniteState());
        List<L2SChecker.SlotBound> expBounds = expL2s.provedSlotBounds();
        assertEquals("Expected single explicit SlotBound [2..4]: " + expBounds, 1, expBounds.size());
        assertEquals(BigInteger.valueOf(2), expBounds.getFirst().lower());
        assertEquals(BigInteger.valueOf(4), expBounds.getFirst().upper());
        assertTrue("Explicit --minint/--maxint bound should set explicitOnCur=true",
                expBounds.getFirst().explicitOnCur());

        try (var b = backend(explicitOptCapturedPrev, Map.of("x", 1L), BigInteger.valueOf(2), BigInteger.valueOf(4))) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals("Dead optional slot with --minint 2 --maxint 4 must preserve counterexample: " + results.get(1),
                    InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }

        // 2. Static (`final`) OBJECT reference pointing to a dynamic target type:
        //    `saved` / `savePrev` live target-extent strengthening must also constrain static refs
        //    targeting dynamic extents without breaking counterexample certification.
        String staticRefToDynamicTarget = """
                Node 0..2
                final ptr -> Node ?
                [ initially (some ptr && some Node) ]
                assert [ G (F some Node) ]
                assert [ G (F (#Node = 2)) ]
                """;
        try (var b = backend(staticRefToDynamicTarget, Map.of("Node", 2L, "ptr", 1L))) {
            List<InductionResult> results = b.checkAssertionsByKInduction(8);
            assertEquals(2, results.size());
            assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
            assertEquals("Only one Node needs to stay live for ptr: " + results.get(1),
                    InductionStatus.COUNTEREXAMPLE, results.get(1).status());
            assertNotNull(results.get(1).witness());
        }
    }

    @Test public void fairModelFeasibilityProbeResumesWithoutRepeatingBaseOrTimeout() throws Exception {
        // 1. 6-state fair cycle: upfront probe checks Base(0..4) cleanly (5 queries), then full
        //    checkModelFeasibility(5, 10) resumes at k=5 and certifies at step 7 without repeating 0..4.
        StringBuilder cycle = new StringBuilder("xor Phase\n");
        for (int i = 0; i < 6; i++) cycle.append("    s").append(i).append('\n');
        cycle.append("[ initially some Phase.s0 ]\n");
        for (int i = 0; i < 6; i++) {
            cycle.append("[ some Phase.s").append(i).append(" => X some Phase.s").append((i + 1) % 6).append(" ]\n");
        }
        cycle.append("[ some Phase.s0 -->> some Phase.s1 ]\nassert [ some Phase.s0 || no Phase.s0 ]\n");
        Prepared pCycle = prepare(cycle.toString());
        L2SChecker l2sCycle = new L2SChecker(pCycle.input, pCycle.core, pCycle.lowering,
                Z3Options.DEFAULT, null, null, pCycle.naming);
        Z3Backend.FeasibilityResult probeCycle = l2sCycle.checkModelFeasibilityBounded(4);
        assertEquals(probeCycle.toString(), Z3Backend.FeasibilityStatus.UNKNOWN, probeCycle.status());
        assertEquals(4, l2sCycle.modelBaseCheckedThrough());
        assertFalse(l2sCycle.modelBaseTimedOutAtFullTimeout());
        assertEquals(5, l2sCycle.modelBaseQueryCount());

        Z3Backend.FeasibilityResult fullCycle = l2sCycle.checkModelFeasibility(5, 10);
        assertEquals(fullCycle.toString(), Z3Backend.FeasibilityStatus.HAS_RUN, fullCycle.status());
        int closeStep = fullCycle.depth() + 1;
        assertEquals("Resumed fair feasibility must only query Base(5.." + closeStep + ")",
                closeStep + 1, l2sCycle.modelBaseQueryCount());

        // 2. Fair-vacuous model: probe checks Base(0..3), full check proves NO_RUN via Step(1)
        //    with zero repeated Base queries.
        String fairVacuous = """
                a ?
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ some a || no a ]
                """;
        Prepared pVac = prepare(fairVacuous);
        L2SChecker l2sVac = new L2SChecker(pVac.input, pVac.core, pVac.lowering,
                Z3Options.DEFAULT, null, null, pVac.naming);
        Z3Backend.FeasibilityResult probeVac = l2sVac.checkModelFeasibilityBounded(3);
        assertEquals(probeVac.toString(), Z3Backend.FeasibilityStatus.UNKNOWN, probeVac.status());
        assertEquals(3, l2sVac.modelBaseCheckedThrough());
        assertEquals(4, l2sVac.modelBaseQueryCount());

        Z3Backend.FeasibilityResult fullVac = l2sVac.checkModelFeasibility(3, 3);
        assertEquals(fullVac.toString(), Z3Backend.FeasibilityStatus.NO_RUN, fullVac.status());
        assertEquals("Fair vacuity proof must reuse probe Base(0..3) without re-running Base",
                4, l2sVac.modelBaseQueryCount());

        // 3. Fair model whose Base(k) hits the full per-query timeout during the upfront probe:
        //    checkModelFeasibility must not repeat the timed-out Base query.
        String hardFair = """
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
                [ F some mini.gear.drive ]
                assert [ tesla.motor = gas => G tesla.motor = gas ]
                """;
        Prepared pHard = prepare(hardFair);
        // Pin a tiny per-query timeout and deterministic Z3 rlimit so Base(k) reliably hits the
        // full per-query limit even with tighter slot capacities (avoiding wall-clock flakiness).
        Z3Options shortFullTimeout = new Z3Options(Map.of(), null, null, 10, 1, 10000, true, false, 256, 2);
        L2SChecker l2sHard = new L2SChecker(pHard.input, pHard.core, pHard.lowering,
                shortFullTimeout, null, null, pHard.naming);
        Z3Backend.FeasibilityResult probeHard = l2sHard.checkModelFeasibilityBounded(4);
        assertEquals(probeHard.toString(), Z3Backend.FeasibilityStatus.UNKNOWN, probeHard.status());
        assertTrue("Expected upfront fair probe to hit full per-query timeout", l2sHard.modelBaseTimedOutAtFullTimeout());
        int queriesAfterTimeout = l2sHard.modelBaseQueryCount();

        Z3Backend.FeasibilityResult fullHard = l2sHard.checkModelFeasibility(5, 10);
        assertEquals(fullHard.toString(), Z3Backend.FeasibilityStatus.UNKNOWN, fullHard.status());
        assertEquals("Resumed fair feasibility must not re-run Base after a full per-query timeout",
                queriesAfterTimeout, l2sHard.modelBaseQueryCount());
    }
}
