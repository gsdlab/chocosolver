package org.clafer.z3;

import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Sugarer;
import org.clafer.z3.Z3Backend.InductionResult;
import org.clafer.z3.Z3Backend.InductionStatus;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Focused regression, scheduling, and soundness tests for issue #218:
 * feasibility-first ordering, emptiness deduplication, {@code l2s} Base-before-Spacer search
 * with capped {@code Step(k)}, and safety pre-Spacer {@code Step(k)} capping.
 */
public class Z3KInductionSchedulingTest {

    private record Fixture(ToIr.Result input, Ir.Model lowered, GuardedLowering lowering,
            Sugarer.Naming naming, Z3Options options) {}

    private static Fixture compile(String source, Z3Options options) {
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
        return new Fixture(input, lowered, lowering, naming, options);
    }

    private static Fixture compile(String source) {
        return compile(source, new Z3Options(Map.of(), null, null, 15000, 0, 10000, true, false, 256, 2));
    }

    private static KInductionChecker newChecker(Fixture f, BigInteger low, BigInteger high) {
        return new KInductionChecker(f.input(), f.lowered(), f.lowering(), f.options(), low, high, f.naming());
    }

    private static L2SChecker newL2s(Fixture f, BigInteger low, BigInteger high) {
        return new L2SChecker(f.input(), f.lowered(), f.lowering(), f.options(), low, high, f.naming());
    }

    @Test public void l2sBaseRunsBeforeStepAndSpacerForDeepFairLassos() {
        // 9-state fair cycle (`s0 -> ... -> s8 -> s0` with `GF s8`): shortest fair lasso has
        // length 9 (> previous PRE_SPACER_K_CAP = 6). Base(1..9) must certify both feasibility
        // and the false liveness/safety counterexample without invoking Step or Spacer.
        String nineCycleFair = """
                xor Phase
                    s0
                    s1
                    s2
                    s3
                    s4
                    s5
                    s6
                    s7
                    s8
                [ initially some Phase.s0 ]
                [ G (some Phase.s0 => X some Phase.s1) ]
                [ G (some Phase.s1 => X some Phase.s2) ]
                [ G (some Phase.s2 => X some Phase.s3) ]
                [ G (some Phase.s3 => X some Phase.s4) ]
                [ G (some Phase.s4 => X some Phase.s5) ]
                [ G (some Phase.s5 => X some Phase.s6) ]
                [ G (some Phase.s6 => X some Phase.s7) ]
                [ G (some Phase.s7 => X some Phase.s8) ]
                [ G (some Phase.s8 => X some Phase.s0) ]
                [ G (F some Phase.s8) ]
                assert [ some Phase.s0 || some Phase.s1 || some Phase.s2 || some Phase.s3
                         || some Phase.s4 || some Phase.s5 || some Phase.s6 || some Phase.s7 || some Phase.s8 ]
                assert [ no Phase.s7 ]
                assert [ G (F (some Phase.s0 && some Phase.s8)) ]
                """;
        Fixture f = compile(nineCycleFair);

        // 1. Direct L2SChecker feasibility finds the length-9 fair lasso in Base without Step or Spacer.
        L2SChecker directL2s = newL2s(f, null, null);
        Z3Backend.FeasibilityResult feas = directL2s.checkModelFeasibility(12);
        assertEquals(feas.toString(), Z3Backend.FeasibilityStatus.HAS_RUN, feas.status());
        assertNotNull(feas.witness());
        assertEquals("Base-before-Spacer must not invoke l2s Step before finding length-9 lasso",
                0, directL2s.stepCalls());
        assertEquals("Base-before-Spacer must not invoke l2s Spacer before finding length-9 lasso",
                0, directL2s.spacerCalls());

        // 2. End-to-end KInductionChecker proves safety, certifies both counterexamples, and never calls Spacer/Step.
        KInductionChecker checker = newChecker(f, null, null);
        List<InductionResult> results = checker.checkAssertions(f.lowered().assertions(), 12, 12);
        assertEquals(3, results.size());
        assertEquals(results.get(0).toString(), InductionStatus.PROVED, results.get(0).status());
        assertTrue(results.get(0).toString(), results.get(0).traceEstablished());
        assertEquals(results.get(1).toString(), InductionStatus.COUNTEREXAMPLE, results.get(1).status());
        assertNotNull(results.get(1).witness());
        assertEquals(results.get(2).toString(), InductionStatus.COUNTEREXAMPLE, results.get(2).status());
        assertNotNull(results.get(2).witness());

        KInductionChecker.Stats stats = checker.lastStats();
        assertEquals("Deep fair lassos must not trigger l2s Step", 0, stats.l2sStepCalls());
        assertEquals("Deep fair lassos must not trigger l2s Spacer", 0, stats.l2sSpacerCalls());
    }

    @Test public void emptyFairModelDeduplicatesEmptinessAcrossFalseAndLivenessAssertions() {
        // Empty finite-state fair model (NoInitPath never fires, `x` stops at 7 while fairness
        // requires `x = 8 && y = 8`) with safety, `1 = 0`, init-contradicted, and liveness assertions.
        // Model emptiness must be proved ONCE via l2s Spacer before any individual assertion enters l2s.
        String emptyFair = """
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
                assert [ x = 5 ]
                assert [ G (F (x = 7)) ]
                assert [ F (y = 8) ]
                """;
        Fixture f = compile(emptyFair);
        KInductionChecker checker = newChecker(f, null, null);
        List<InductionResult> results = checker.checkAssertions(f.lowered().assertions(), 4, 6);
        assertEquals(5, results.size());
        for (int i = 0; i < results.size(); i++) {
            assertEquals("assertion " + i + ": " + results.get(i),
                    InductionStatus.VACUOUS, results.get(i).status());
            assertFalse(results.get(i).toString(), results.get(i).traceEstablished());
        }

        KInductionChecker.Stats stats = checker.lastStats();
        assertEquals("Empty fair model must prove emptiness in a single Spacer call", 1, stats.l2sSpacerCalls());
        assertEquals("Per-assertion l2s escalation must be short-circuited once emptiness is proved",
                0, stats.l2sAssertionChecks());
        assertTrue("l2s Step calls must stay within PRE_SPACER_STEP_CAP: " + stats.l2sStepCalls(),
                stats.l2sStepCalls() <= L2SChecker.PRE_SPACER_STEP_CAP);
    }

    @Test public void emptinessDeduplicationHandlesTightTimeoutDirectL2sAndNestedOptionalControl() {
        // 1. Even when emptiness Spacer times out under a tight budget, `assert [ 1 = 0 ]` must NOT
        //    trigger a second redundant Spacer emptiness query.
        String emptyFair = """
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
        // 1. Even when emptiness Spacer hits its resource limit or timeout, `assert [ 1 = 0 ]` must NOT
        //    trigger a second redundant Spacer emptiness query or re-enter per-assertion l2s.
        Z3Options rlimitOpts = new Z3Options(Map.of(), null, null, 15000, 15000, 10000, true, false, 256, 2);
        Fixture rlimitFix = compile(emptyFair, rlimitOpts);
        KInductionChecker rlimitChecker = newChecker(rlimitFix, null, null);
        InductionResult rlimitRes = rlimitChecker.checkAssertions(rlimitFix.lowered().assertions(), 3, 4).getFirst();
        assertFalse(rlimitRes.toString(), rlimitRes.traceEstablished());
        assertEquals("Exactly one emptiness Spacer call must run for assert [ 1 = 0 ]: " + rlimitChecker.lastStats(),
                1, rlimitChecker.lastStats().l2sSpacerCalls());
        assertEquals("alwaysViolatedAtInit assertion must not re-enter per-assertion l2s after full feasibility",
                0, rlimitChecker.lastStats().l2sAssertionChecks());

        Z3Options tightOpts = new Z3Options(Map.of(), null, null, 1, 0, 10000, true, false, 256, 2);
        Fixture tightFix = compile(emptyFair, tightOpts);
        KInductionChecker tightChecker = newChecker(tightFix, null, null);
        InductionResult tightRes = tightChecker.checkAssertions(tightFix.lowered().assertions(), 3, 4).getFirst();
        assertFalse(tightRes.toString(), tightRes.traceEstablished());
        assertTrue("At most one emptiness Spacer call must run under 1ms timeout: " + tightChecker.lastStats(),
                tightChecker.lastStats().l2sSpacerCalls() <= 1);

        // 2. Direct L2SChecker.check(assert [ 1 = 0 ]) on an empty model returns VACUOUS_NO_RUN (not PROVED)
        //    and caches emptiness so a subsequent checkModelFeasibility does not call Spacer again.
        Fixture normalFix = compile(emptyFair);
        L2SChecker directEmpty = newL2s(normalFix, null, null);
        L2SChecker.Result lr = directEmpty.check(normalFix.lowered().assertions().getFirst(), false, 4);
        assertEquals(lr.toString(), L2SChecker.Outcome.VACUOUS_NO_RUN, lr.outcome());
        Z3Backend.FeasibilityResult cachedFeas = directEmpty.checkModelFeasibility(4);
        assertEquals(cachedFeas.toString(), Z3Backend.FeasibilityStatus.NO_RUN, cachedFeas.status());
        assertEquals("Emptiness must be solved once across assert [ 1 = 0 ] and checkModelFeasibility",
                1, directEmpty.spacerCalls());

        // 3. Direct L2SChecker.check on `assert [ 1 = 0 ]` and `assert [ 1 / 0 = 1 ]` on a satisfiable
        //    fair model certifies with zero Spacer calls and distinct counterexample vs undefinedness labels.
        String satFair = """
                a ?
                [ G (F some a) ]
                assert [ 1 = 0 ]
                assert [ 1 / 0 = 1 ]
                """;
        Fixture satFix = compile(satFair);
        L2SChecker directSat = newL2s(satFix, null, null);
        L2SChecker.Result satLr = directSat.check(satFix.lowered().assertions().get(0), false, 5);
        assertEquals(satLr.toString(), L2SChecker.Outcome.CERTIFIED_FAIL, satLr.outcome());
        assertNotNull(satLr.certifiedTrace());
        assertTrue(satLr.detail(), satLr.detail().contains("counterexample"));
        L2SChecker.Result satDefLr = directSat.check(satFix.lowered().assertions().get(1), true, 5);
        assertEquals(satDefLr.toString(), L2SChecker.Outcome.CERTIFIED_FAIL, satDefLr.outcome());
        assertNotNull(satDefLr.certifiedTrace());
        assertTrue(satDefLr.detail(), satDefLr.detail().contains("undefined"));
        assertEquals(0, directSat.spacerCalls());

        // 4. Soundness control: nested `assert [ 1 = 0 ]` under an OPTIONAL clafer `A ?` is NOT model
        //    emptiness (holds vacuously whenever `A` stays absent); under a MANDATORY clafer `M`, it is
        //    always violated at init and certifies a counterexample directly.
        String nestedControl = """
                a ?
                [ G (F some a) ]
                A ?
                    assert [ 1 = 0 ]
                [ G no A ]
                M
                    assert [ 1 = 0 ]
                """;
        Fixture nestedFix = compile(nestedControl);
        KInductionChecker nestedChecker = newChecker(nestedFix, null, null);
        List<InductionResult> nestedRes = nestedChecker.checkAssertions(nestedFix.lowered().assertions(), 5, 5);
        assertEquals(2, nestedRes.size());
        assertEquals("Optional absent A with assert [ 1 = 0 ] must be PROVED, not emptiness-refuted",
                InductionStatus.PROVED, nestedRes.get(0).status());
        assertTrue(nestedRes.get(0).toString(), nestedRes.get(0).traceEstablished());
        assertEquals("Mandatory M with assert [ 1 = 0 ] must certify COUNTEREXAMPLE",
                InductionStatus.COUNTEREXAMPLE, nestedRes.get(1).status());
        assertNotNull(nestedRes.get(1).witness());
        assertEquals(0, nestedRes.get(1).depth());
        assertEquals(0, nestedChecker.lastStats().l2sSpacerCalls());
    }

    @Test public void l2sStepIsCappedBeforeSpacerYetFallsBackWhenSpacerUnsupported() {
        // 1. Valid liveness assertion on a 6-state modulo counter at maxDepth = 12:
        //    upfront bounded feasibility finds the length-6 cycle in Base (0 Spacer calls),
        //    and the liveness assertion caps l2s Step at PRE_SPACER_STEP_CAP (2) before Spacer proves it.
        String modSix = """
                count -> integer
                [ initially count = 0 ]
                [ let old = count.dref in X (count = (if old < 5 then old + 1 else 0)) ]
                assert [ G (F (count = 5)) ]
                """;
        Fixture f = compile(modSix);
        KInductionChecker checker = newChecker(f, null, null);
        InductionResult r = checker.checkAssertions(f.lowered().assertions(), 12, 12).getFirst();
        assertEquals(r.toString(), InductionStatus.PROVED, r.status());
        assertTrue(r.detail(), r.detail().contains("l2s"));
        assertTrue(r.toString(), r.traceEstablished());

        KInductionChecker.Stats stats = checker.lastStats();
        assertTrue("l2s Step must be capped at PRE_SPACER_STEP_CAP (2), got " + stats.l2sStepCalls(),
                stats.l2sStepCalls() <= L2SChecker.PRE_SPACER_STEP_CAP);
        assertEquals("Only the liveness assertion should call Spacer (feasibility closed in Base)",
                1, stats.l2sSpacerCalls());

        // 2. Symbolic nonlinear division outside Spacer's fragment (`1 / (old + 1) = 1`):
        //    Spacer returns UNSUPPORTED and l2s falls back cleanly to deeper Step(k) to prove it.
        String nonlinearL2s = """
                x -> integer
                [ x = 0 ]
                assert [ F (X (let old = x.dref in X (1 / (old + 1) = 1))) ]
                """;
        Fixture nlFix = compile(nonlinearL2s);
        KInductionChecker nlChecker = newChecker(nlFix, null, null);
        InductionResult nlRes = nlChecker.checkAssertions(nlFix.lowered().assertions(), 6, 6).getFirst();
        assertEquals(nlRes.toString(), InductionStatus.PROVED, nlRes.status());
        assertTrue(nlRes.toString(), nlRes.traceEstablished());
        assertEquals("Nonlinear l2s assertion must invoke Spacer once before falling back",
                1, nlChecker.lastStats().l2sSpacerCalls());
        assertTrue("Nonlinear Spacer UNSUPPORTED must fall back to deeper l2s Step(k), got "
                + nlChecker.lastStats().l2sStepCalls(),
                nlChecker.lastStats().l2sStepCalls() > L2SChecker.PRE_SPACER_STEP_CAP);
    }

    /**
     * 20-bit maximal-length Boolean LFSR (taps 20 and 17, period {@code 2^20 - 1 = 1,048,575}).
     */
    private static String lfsr20Transitions() {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < 20; i++) sb.append("b").append(i).append(" ?\n");
        sb.append("[ initially (some b0");
        for (int i = 1; i < 20; i++) sb.append(" && no b").append(i);
        sb.append(") ]\n");
        for (int i = 1; i < 20; i++) {
            sb.append("[ (some b").append(i - 1).append(" => X some b").append(i)
              .append(") && (no b").append(i - 1).append(" => X no b").append(i).append(") ]\n");
        }
        sb.append("[ ((some b19 && no b16) || (no b19 && some b16)) => X some b0 ]\n");
        sb.append("[ ((some b19 && some b16) || (no b19 && no b16)) => X no b0 ]\n");
        return sb.toString();
    }

    /** Unique predecessor of the LFSR initial state on the cycle (reached at step {@code 2^20 - 2 = 1,048,574}). */
    private static String lfsr20TargetState() {
        StringBuilder sb = new StringBuilder("some b19");
        for (int i = 0; i < 19; i++) sb.append(" && no b").append(i);
        return sb.toString();
    }

    /**
     * Safety assertion on the 20-bit LFSR that is false at step {@code 2^20 - 2 = 1,048,574}.
     * Spacer can never return {@code PROVED} and cannot refute it within any short timeout or rlimit.
     */
    private static String lfsr20SafetyModel() {
        return lfsr20Transitions() + "assert [ !(" + lfsr20TargetState() + ") ]\n";
    }

    /**
     * Fair 20-bit LFSR that visits the target state infinitely often (period {@code 2^20 - 1 = 1,048,575}).
     * Because a fair run exists, l2s Spacer can never prove {@code NO_RUN} at any rlimit, and short
     * bounded Base cannot close a lasso of length {@code > 10^6}.
     */
    private static String lfsr20FairModel() {
        return lfsr20Transitions() + "[ G (F (" + lfsr20TargetState() + ")) ]\n";
    }

    @Test public void spacerTimeoutAndRlimitClassifyAsTimeoutWithoutDeepStepFallback() {
        // 1. Direct classification of Z3 Spacer stop reasons (timeout/cancellation vs rlimit/OOM vs non-budget).
        assertTrue(SpacerChcChecker.isTimeoutStopReason("timeout", 1));
        assertTrue(SpacerChcChecker.isTimeoutStopReason("canceled", 1));
        assertTrue(SpacerChcChecker.isTimeoutStopReason("cancelled", 1));
        assertTrue(SpacerChcChecker.isTimeoutStopReason("interrupted", 1));
        assertFalse(SpacerChcChecker.isTimeoutStopReason("timeout", 0));
        assertFalse(SpacerChcChecker.isTimeoutStopReason("canceled", 0));
        assertFalse(SpacerChcChecker.isTimeoutStopReason("max. resource limit exceeded", 15000));
        assertFalse(SpacerChcChecker.isTimeoutStopReason("out of memory", 15000));
        assertFalse(SpacerChcChecker.isTimeoutStopReason(null, 15000));

        assertTrue(SpacerChcChecker.isBudgetStopReason("timeout", 1, 0));
        assertTrue(SpacerChcChecker.isBudgetStopReason("canceled", 1, 0));
        assertTrue(SpacerChcChecker.isBudgetStopReason("cancelled", 1, 0));
        assertTrue(SpacerChcChecker.isBudgetStopReason("interrupted", 1, 0));
        assertTrue(SpacerChcChecker.isBudgetStopReason("out of memory", 15000, 0));
        assertTrue(SpacerChcChecker.isBudgetStopReason("max. resource limit exceeded", 15000, 100));
        assertTrue(SpacerChcChecker.isBudgetStopReason("rlimit", 15000, 100));
        assertFalse(SpacerChcChecker.isBudgetStopReason("timeout", 0, 0));
        assertFalse(SpacerChcChecker.isBudgetStopReason("max. resource limit exceeded", 15000, 0));
        assertFalse(SpacerChcChecker.isBudgetStopReason(null, 15000, 100));
        assertFalse(SpacerChcChecker.isBudgetStopReason("incomplete", 15000, 100));
        assertFalse(SpacerChcChecker.isBudgetStopReason("unknown", 15000, 0));

        // 2. Z3 Fixedpoint.query timeout and rlimit paths: SpacerChcChecker must classify both as
        //    TIMEOUT (never UNSUPPORTED) so neither KInductionChecker nor L2SChecker falls back to
        //    deep quadratic Step(k). Use the 20-bit LFSR for the wall-clock timeout check so Z3
        //    cannot beat the 1ms timer (even on OSes with ~15ms timer ticks) or prove the assertion.
        String lfsr20 = lfsr20SafetyModel();
        Z3Options tinyTimeout = new Z3Options(Map.of(), null, null, 1, 0, 10000, true, false, 256, 2);
        Fixture toFix = compile(lfsr20, tinyTimeout);
        SpacerChcChecker toSpacer = new SpacerChcChecker(toFix.input(), toFix.lowered(), toFix.lowering(),
                tinyTimeout, null, null);
        assertEquals("Spacer 1ms timeout must classify as TIMEOUT, not UNSUPPORTED",
                SpacerChcChecker.Outcome.TIMEOUT,
                toSpacer.tryProveStatus(toFix.lowered().assertions().getFirst(), false, List.of(), List.of(), List.of()));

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
        Z3Options tinyRlimit = new Z3Options(Map.of(), null, null, 15000, 100, 10000, true, false, 256, 2);
        Fixture rlFix = compile(modeSwitch, tinyRlimit);
        SpacerChcChecker rlSpacer = new SpacerChcChecker(rlFix.input(), rlFix.lowered(), rlFix.lowering(),
                tinyRlimit, null, null);
        assertEquals("Spacer rlimit exhaustion must classify as TIMEOUT, not UNSUPPORTED",
                SpacerChcChecker.Outcome.TIMEOUT,
                rlSpacer.tryProveStatus(rlFix.lowered().assertions().getFirst(), false, List.of(), List.of(), List.of()));

        Fixture lfsrRlFix = compile(lfsr20, tinyRlimit);
        SpacerChcChecker lfsrRlSpacer = new SpacerChcChecker(lfsrRlFix.input(), lfsrRlFix.lowered(), lfsrRlFix.lowering(),
                tinyRlimit, null, null);
        assertEquals("Spacer rlimit exhaustion on LFSR must classify as TIMEOUT, not UNSUPPORTED",
                SpacerChcChecker.Outcome.TIMEOUT,
                lfsrRlSpacer.tryProveStatus(lfsrRlFix.lowered().assertions().getFirst(), false, List.of(), List.of(), List.of()));

        // Hitting rlimit while an EncodingBudget is active (and clamping timeoutMillis) must still
        // return Outcome.TIMEOUT rather than throwing an encoding-timeout Inconclusive error.
        try (var ignoredBudget = EncodingBudget.start(5000)) {
            assertEquals("rlimit under active EncodingBudget must return TIMEOUT, not throw encoding timeout",
                    SpacerChcChecker.Outcome.TIMEOUT,
                    lfsrRlSpacer.tryProveStatus(lfsrRlFix.lowered().assertions().getFirst(), false,
                            List.of(), List.of(), List.of()));
        }

        // Conversely, hitting a wall-clock timeout clamped by an active EncodingBudget must throw Inconclusive.
        Z3Options longTimeout = new Z3Options(Map.of(), null, null, 15000, 0, 10000, true, false, 256, 2);
        Fixture encFix = compile(lfsr20, longTimeout);
        SpacerChcChecker encSpacer = new SpacerChcChecker(encFix.input(), encFix.lowered(), encFix.lowering(),
                longTimeout, null, null);
        Z3Backend.Inconclusive encTimeout = assertThrows(Z3Backend.Inconclusive.class, () -> {
            try (var ignoredBudget = EncodingBudget.start(50)) {
                encSpacer.tryProveStatus(encFix.lowered().assertions().getFirst(), false,
                        List.of(), List.of(), List.of());
            }
        });
        assertTrue(encTimeout.getMessage(), encTimeout.getMessage().contains("encoding timeout"));

        // 3. Safety KInductionChecker must finish Base(0..10) + Step(1..4), invoke Spacer, hit rlimit,
        //    and NOT fall back to Step(5..10).
        Z3Options safetyRlimit = new Z3Options(Map.of(), null, null, 15000, 500000, 10000, true, false, 256, 2);
        Fixture srFix = compile(lfsr20, safetyRlimit);
        KInductionChecker srChecker = newChecker(srFix, null, null);
        InductionResult srRes = srChecker.checkAssertions(srFix.lowered().assertions(), 10, 4).getFirst();
        assertEquals(srRes.toString(), InductionStatus.INCONCLUSIVE, srRes.status());
        assertEquals("Safety check must reach Spacer before stopping: " + srChecker.lastStats(),
                1, srChecker.lastStats().safetySpacerCalls());
        assertEquals("Safety Step(k) must stop at SAFETY_PRE_SPACER_STEP_CAP when Spacer hits rlimit: "
                + srChecker.lastStats(),
                KInductionChecker.SAFETY_PRE_SPACER_STEP_CAP, srChecker.lastStats().safetyStepMaxK());

        // 4. L2SChecker must finish Base(0..6), run capped Step(1..2), invoke Spacer, hit rlimit,
        //    and NOT fall back to Step(3..6).
        Z3Options l2sRlimit = new Z3Options(Map.of(), null, null, 15000, 500000, 10000, true, false, 256, 2);
        Fixture l2sFix = compile(lfsr20FairModel(), l2sRlimit);
        L2SChecker l2s = newL2s(l2sFix, null, null);
        Z3Backend.FeasibilityResult l2sFeas = l2s.checkModelFeasibility(6);
        assertEquals(l2sFeas.toString(), Z3Backend.FeasibilityStatus.UNKNOWN, l2sFeas.status());
        assertEquals("l2s Base(0..6) must complete before entering proveAfterBase", 6, l2s.checkedModelBaseDepth());
        assertEquals("l2s feasibility must reach Spacer before stopping", 1, l2s.spacerCalls());
        assertEquals("l2s Step(k) must stop at PRE_SPACER_STEP_CAP when Spacer hits rlimit",
                L2SChecker.PRE_SPACER_STEP_CAP, l2s.stepCalls());
    }

    @Test public void upfrontFeasibilitySubBudgetNeverStarvesFastK1SafetyProofs() {
        // Heavy infinite-state non-lasso model under a tight encoding timeout: Phase 0 upfront
        // feasibility uses a capped fractional sub-budget so it stops early and Stage A/B still
        // prove the fast k = 1 safety assertion (`x >= 0`) with traceEstablished = false.
        String heavyInf = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in X (x = ox + 1) ]
                a0 -> integer ?
                a1 -> integer ?
                a2 -> integer ?
                a3 -> integer ?
                a4 -> integer ?
                a5 -> integer ?
                a6 -> integer ?
                a7 -> integer ?
                a8 -> integer ?
                a9 -> integer ?
                a10 -> integer ?
                a11 -> integer ?
                assert [ x >= 0 ]
                """;
        // Warm up native Z3 JNI initialization outside the timed encoding budget so a cold JVM
        // cannot exhaust the budget before Phase 0 even starts.
        try (com.microsoft.z3.Context ignored = new com.microsoft.z3.Context()) {}
        Z3Options tightEncoding = new Z3Options(Map.of(), null, null, 15000, 0, 10000, true, false, 256, 2)
                .withEncodingTimeoutMillis(1500);
        Fixture f = compile(heavyInf, tightEncoding);
        KInductionChecker checker = newChecker(f, null, null);
        InductionResult r = checker.checkAssertions(f.lowered().assertions(), 1, 20).getFirst();
        assertEquals("Phase 0 upfront feasibility must not starve k=1 safety proof: " + r,
                InductionStatus.PROVED, r.status());
        assertEquals(1, r.depth());
        assertFalse(r.toString(), r.traceEstablished());
    }

    @Test public void safetyStepIsCappedBeforeSpacerWhilePreservingBmcAndUnsupportedFallback() {
        // 1. Assertion requiring Spacer CHC (`y >= 2 * x` across an unbounded mode switch) at maxDepth = 14:
        //    must cap safety Step(k) at SAFETY_PRE_SPACER_STEP_CAP (4) instead of unrolling Step(5..14).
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
        Fixture msFix = compile(modeSwitch);
        KInductionChecker msChecker = newChecker(msFix, null, null);
        InductionResult msRes = msChecker.checkAssertions(msFix.lowered().assertions(), 14, 14).getFirst();
        assertEquals(msRes.toString(), InductionStatus.PROVED, msRes.status());
        assertTrue(msRes.detail(), msRes.detail().contains("Spacer CHC"));
        assertTrue("Safety Step(k) must not unroll past SAFETY_PRE_SPACER_STEP_CAP before Spacer, got maxK="
                + msChecker.lastStats().safetyStepMaxK(),
                msChecker.lastStats().safetyStepMaxK() <= KInductionChecker.SAFETY_PRE_SPACER_STEP_CAP);
        assertEquals(1, msChecker.lastStats().safetySpacerCalls());

        // Large maxDepth (> SAFETY_PRE_SPACER_BASE_CAP = 20) still escalates to Spacer at k = 20 cleanly.
        KInductionChecker msDeepChecker = newChecker(msFix, null, null);
        InductionResult msDeepRes = msDeepChecker.checkAssertions(msFix.lowered().assertions(), 30, 10).getFirst();
        assertEquals(msDeepRes.toString(), InductionStatus.PROVED, msDeepRes.status());
        assertTrue(msDeepRes.detail(), msDeepRes.detail().contains("Spacer CHC"));
        assertEquals(KInductionChecker.SAFETY_PRE_SPACER_BASE_CAP, msDeepRes.depth());
        assertTrue(msDeepChecker.lastStats().safetyStepMaxK() <= KInductionChecker.SAFETY_PRE_SPACER_STEP_CAP);

        // 2. False safety assertion violated at step 8 (`maxDepth = 14`):
        //    Base(5..8) catches and certifies the step-8 counterexample without invoking Spacer or Step(5..8).
        String falseAtEight = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in X (x = (if ox < 9 then ox + 1 else 0)) ]
                assert [ x != 8 ]
                """;
        Fixture f8Fix = compile(falseAtEight);
        KInductionChecker f8Checker = newChecker(f8Fix, null, null);
        InductionResult f8Res = f8Checker.checkAssertions(f8Fix.lowered().assertions(), 14, 14).getFirst();
        assertEquals(f8Res.toString(), InductionStatus.COUNTEREXAMPLE, f8Res.status());
        assertEquals(8, f8Res.depth());
        assertNotNull(f8Res.witness());
        assertEquals("BMC Base(5..8) must certify step-8 failure before Spacer",
                0, f8Checker.lastStats().safetySpacerCalls());
        assertTrue(f8Checker.lastStats().safetyStepMaxK() <= KInductionChecker.SAFETY_PRE_SPACER_STEP_CAP);

        // 3. Spacer-ineligible theory (`string`) requiring SimplePath at k = 5:
        //    unreachable 5-state chain (`u0 -> u1 -> u2 -> u3 -> bad -> bad`) while reachable state stays `ok`.
        //    Spacer returns UNSUPPORTED and fallback Step(5) proves the assertion cleanly.
        String stringDeepStep = """
                s -> string
                [ s = "ok" || s = "u0" || s = "u1" || s = "u2" || s = "u3" || s = "bad" ]
                [ initially s = "ok" ]
                [ G (s = "ok" => X (s = "ok")) ]
                [ G (s = "u0" => X (s = "u1")) ]
                [ G (s = "u1" => X (s = "u2")) ]
                [ G (s = "u2" => X (s = "u3")) ]
                [ G (s = "u3" => X (s = "bad")) ]
                [ G (s = "bad" => X (s = "bad")) ]
                assert [ s != "bad" ]
                """;
        Fixture strFix = compile(stringDeepStep);
        KInductionChecker strChecker = newChecker(strFix, null, null);
        InductionResult strRes = strChecker.checkAssertions(strFix.lowered().assertions(), 6, 6).getFirst();
        assertEquals(strRes.toString(), InductionStatus.PROVED, strRes.status());
        assertEquals(5, strRes.depth());
        assertTrue(strRes.toString(), strRes.traceEstablished());
        assertEquals(5, strChecker.lastStats().safetyStepMaxK());
    }

    @Test public void upfrontFeasibilityRespectsNoInitPathInfiniteStateAndDefinednessBoundaries() {
        // 1. Delayed NoInitPath(4) short-circuits upfront before running safety Spacer or l2s Spacer,
        //    vacuously covering both safety and otherwise-unsupported assertions.
        String noInit4 = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in X (x = ox + 1) ]
                [ x <= 3 ]
                assert [ x >= 0 ]
                assert [ 1 = 0 ]
                assert [ let x0 = x.dref in G (x >= x0) ]
                """;
        Fixture noInitFix = compile(noInit4);
        KInductionChecker noInitChecker = newChecker(noInitFix, null, null);
        List<InductionResult> noInitRes = noInitChecker.checkAssertions(noInitFix.lowered().assertions(), 6, 6);
        assertEquals(3, noInitRes.size());
        for (InductionResult r : noInitRes) {
            assertEquals(r.toString(), InductionStatus.VACUOUS, r.status());
            assertEquals(4, r.depth());
            assertTrue(r.detail(), r.detail().contains("NoInitPath"));
            assertFalse(r.toString(), r.traceEstablished());
        }
        assertEquals(0, noInitChecker.lastStats().safetySpacerCalls());
        assertEquals(0, noInitChecker.lastStats().l2sSpacerCalls());

        // 2. Infinite-state NO_RUN soundness boundary (`counter_l2s_emptiness_unsound_infinite`):
        //    diverging `x` prevents finite-state l2s emptiness, so `x >= 0` stays PROVED with
        //    traceEstablished=false, `1 = 0` stays UNCONFIRMED_COUNTEREXAMPLE, and l2s Spacer is never called.
        String infEmpty = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in X (x = ox + 1) ]
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ x >= 0 ]
                assert [ 1 = 0 ]
                """;
        Fixture infEmptyFix = compile(infEmpty);
        KInductionChecker infEmptyChecker = newChecker(infEmptyFix, null, null);
        List<InductionResult> infEmptyRes = infEmptyChecker.checkAssertions(infEmptyFix.lowered().assertions(), 5, 5);
        assertEquals(2, infEmptyRes.size());
        assertEquals(infEmptyRes.get(0).toString(), InductionStatus.PROVED, infEmptyRes.get(0).status());
        assertFalse(infEmptyRes.get(0).toString(), infEmptyRes.get(0).traceEstablished());
        assertEquals(infEmptyRes.get(1).toString(), InductionStatus.UNCONFIRMED_COUNTEREXAMPLE, infEmptyRes.get(1).status());
        assertFalse(infEmptyRes.get(1).toString(), infEmptyRes.get(1).traceEstablished());
        assertEquals(0, infEmptyChecker.lastStats().l2sSpacerCalls());

        // 3. Infinite-state HAS_RUN certification (`l2sSystem_emptiness_certifies_hasFairRun`):
        //    certified fair lasso immediately certifies both `assert [ 1 = 0 ]` (COUNTEREXAMPLE) and
        //    `assert [ 1 / 0 = 1 ]` (UNDEFINED) at step 0, while optional absent `A ? { assert [ 1 / 0 = 1 ] }`
        //    remains PROVED.
        String infSat = """
                x -> integer
                [ initially x = 0 ]
                [ let ox = x.dref in (X (x = ox) || X (x = ox + 1)) ]
                b ?
                [ initially (sometime b) ]
                A ?
                    assert [ 1 / 0 = 1 ]
                [ G no A ]
                assert [ 1 = 0 ]
                assert [ 1 / 0 = 1 ]
                """;
        Fixture infSatFix = compile(infSat);
        KInductionChecker infSatChecker = newChecker(infSatFix, null, null);
        List<InductionResult> infSatRes = infSatChecker.checkAssertions(infSatFix.lowered().assertions(), 5, 5);
        assertEquals(3, infSatRes.size());
        assertEquals(infSatRes.get(0).toString(), InductionStatus.PROVED, infSatRes.get(0).status());
        assertTrue(infSatRes.get(0).toString(), infSatRes.get(0).traceEstablished());
        assertEquals(infSatRes.get(1).toString(), InductionStatus.COUNTEREXAMPLE, infSatRes.get(1).status());
        assertEquals(0, infSatRes.get(1).depth());
        assertNotNull(infSatRes.get(1).witness());
        assertTrue(infSatRes.get(1).toString(), infSatRes.get(1).traceEstablished());
        assertEquals(infSatRes.get(2).toString(), InductionStatus.UNDEFINED, infSatRes.get(2).status());
        assertEquals(0, infSatRes.get(2).depth());
        assertNotNull(infSatRes.get(2).witness());
        assertTrue(infSatRes.get(2).toString(), infSatRes.get(2).traceEstablished());
        assertEquals(0, infSatChecker.lastStats().l2sSpacerCalls());
    }
}
