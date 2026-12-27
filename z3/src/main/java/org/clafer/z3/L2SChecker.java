package org.clafer.z3;

import com.microsoft.z3.*;
import com.microsoft.z3.enumerations.Z3_decl_kind;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.clafer.z3.CandidateInvariantSynthesizer.LemmaTemplate;
import org.clafer.z3.CandidateInvariantSynthesizer.SlotState;
import org.clafer.z3.SafetyAssertionCompiler.CompiledAssertion;
import org.clafer.z3.SafetyAssertionCompiler.Monitor;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;
import org.clafer.z3.TemporalTester.FramePair;
import org.clafer.z3.Z3Backend.FeasibilityResult;
import org.clafer.z3.Z3Backend.FeasibilityStatus;

/**
 * Full-LTL liveness-to-safety (Biere {@code l2s}, FMICS 2002) verifier over Clafer's
 * fair Pnueli–Zaks temporal testers ({@link TemporalTester#fairnessSignals()}).
 *
 * <p>Implements the soundness boundary formalized in {@code clafer-semantics}
 * ({@code finite_buchi_l2s_sound} vs. {@code l2s_unsound_on_infinite_state}):
 * <ul>
 *   <li><b>Finite-state models</b> (object/boolean slots, or discrete {@code integer}/
 *       {@code decimal} slots proved bounded by explicit endpoints or 1-inductive box bounds —
 *       excluding {@code real}, {@code double}, {@code string}, and unbounded integers): proves
 *       full LTL assertions ({@code F}, {@code U}, {@code G F}, {@code F G}, {@code -->>}) and
 *       fairness-dependent safety properties by proving {@code ~BadLasso} via {@code l2s}
 *       k-induction with {@code SimplePath} and Z3 Spacer CHC, or certifies a fair infinite lasso
 *       counterexample whenever {@code BadLasso} is reachable.</li>
 *   <li><b>Infinite-state models:</b> {@code l2s} is not used to claim {@code PROVED}
 *       (except emptiness via {@code NoInitPath}); bounded {@code l2s} search is used only to
 *       find and certify fair lasso counterexamples.</li>
 * </ul>
 */
final class L2SChecker {
    enum Outcome { PROVED, VACUOUS_NO_RUN, CERTIFIED_FAIL, INCONCLUSIVE }

    record Result(Outcome outcome, int depth, Solution.Trace certifiedTrace, String detail) {}

    /**
     * Proved 1-inductive (or explicitly configured) observable-state-invariant numeric range
     * {@code alive(slotIdx) => lower <= ref(slotIdx) <= upper} for an {@code INTEGER} or
     * {@code DECIMAL} slot. Preserves {@code FairObsCongruence} because dead slots are never
     * constrained.
     */
    record SlotBound(int slotIdx, BigInteger lower, BigInteger upper, boolean explicitOnCur)
            implements LemmaTemplate {
        @Override
        public BoolExpr instantiate(Context ctx, SlotState state) {
            BoolExpr alive = state.alive(slotIdx);
            IntExpr ref = (IntExpr) state.reference(slotIdx);
            BoolExpr loExpr = lower == null ? null : ctx.mkGe(ref, ctx.mkInt(lower.toString()));
            BoolExpr hiExpr = upper == null ? null : ctx.mkLe(ref, ctx.mkInt(upper.toString()));
            if (loExpr == null && hiExpr == null) return ctx.mkTrue();
            BoolExpr body = loExpr == null ? hiExpr
                    : (hiExpr == null ? loExpr : ctx.mkAnd(loExpr, hiExpr));
            return ctx.mkImplies(alive, body);
        }
    }

    /**
     * Optional invariant/lemma provider supplying verified state-local invariants (Houdini
     * 1-inductive {@link LemmaTemplate}s and already-proved state-local safety assertions)
     * for {@code l2sSystemStrengthened} ({@code clafer-semantics} {@code TransitionSystem} /
     * {@code ModelVerification}).
     */
    interface StrengtheningProvider {
        StrengtheningProvider NONE = new StrengtheningProvider() {
            @Override public List<LemmaTemplate> currentHoudiniLemmas() { return List.of(); }
            @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return List.of(); }
            @Override public boolean houdiniHasRun() { return true; }
            @Override public List<Ir.Assertion> provedDefined() { return List.of(); }
            @Override public List<Ir.Assertion> provedTruth() { return List.of(); }
        };

        List<LemmaTemplate> currentHoudiniLemmas();
        List<LemmaTemplate> synthesizeHoudiniIfNeeded();
        boolean houdiniHasRun();
        List<Ir.Assertion> provedDefined();
        List<Ir.Assertion> provedTruth();
    }

    static final int PRE_SPACER_STEP_CAP = 2;

    private final ToIr.Result source;
    private final Ir.Model core;
    private final GuardedLowering lowering;
    private final Z3Options options;
    private final BigInteger low;
    private final BigInteger high;
    private final Sugarer.Naming naming;
    private final StrengtheningProvider strengthening;
    private Boolean cachedFiniteState;
    private List<SlotBound> cachedProvedSlotBounds = List.of();
    private FeasibilityResult cachedModelFeasibility;
    private int checkedModelBaseDepth = -1;
    private boolean cachedModelBaseTimedOutAtFullTimeout;
    private String cachedModelBaseTimeoutDetail;
    private int modelBaseQueryCount;
    private boolean checkedModelEmptinessProof;
    private SpacerChcChecker.Outcome cachedModelSpacerOutcome;
    private int checkedModelStepDepth;
    private int baseCalls;
    private int stepCalls;
    private int spacerCalls;

    L2SChecker(ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            Z3Options options, BigInteger low, BigInteger high, Sugarer.Naming naming) {
        this(source, core, lowering, options, low, high, naming, StrengtheningProvider.NONE);
    }

    L2SChecker(ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            Z3Options options, BigInteger low, BigInteger high, Sugarer.Naming naming,
            StrengtheningProvider strengthening) {
        this.source = source;
        this.core = core;
        this.lowering = lowering;
        this.options = options;
        this.low = low;
        this.high = high;
        this.naming = naming;
        this.strengthening = strengthening == null ? StrengtheningProvider.NONE : strengthening;
    }

    /**
     * Returns the proved 1-inductive (and explicit {@code low}/{@code high}) observable-state
     * bounds discovered by {@link #isProvablyFiniteState()}, empty if the model is not provably
     * finite-state or has no numeric slots.
     */
    List<SlotBound> provedSlotBounds() {
        isProvablyFiniteState();
        return cachedProvedSlotBounds;
    }

    /**
     * Soundly determines whether the model's observable state space {@code O} is provably finite
     * (cached per model).
     *
     * <p>Rejects {@code REAL}, {@code DOUBLE}, and {@code STRING} unconditionally as non-finite
     * for {@code l2s}. Accepts {@code INTEGER} immediately when both explicit endpoints
     * {@code low} and {@code high} are set; otherwise verifies by exact 1-induction
     * ({@code Base(0)} + {@code Step(1)}) that every live {@code INTEGER}/{@code DECIMAL} slot
     * stays within the concrete literal range {@code [minBound .. maxBound]} on every reachable
     * state.
     */
    boolean isProvablyFiniteState() {
        if (cachedFiniteState != null) return cachedFiniteState;
        cachedFiniteState = checkProvablyFiniteState();
        return cachedFiniteState;
    }

    private boolean checkProvablyFiniteState() {
        try (Context ctx = new Context()) {
            long digits = source.scopes().orElseThrow().decimalDigits();
            NumericEncoding numeric = new NumericEncoding(ctx, digits);
            TemporalTester probe = new TemporalTester(ctx, source, core, lowering, numeric, options, 0, true, low, high);
            SlotAllocator f0 = probe.frames.getFirst();

            List<Integer> explicitIntSlots = new ArrayList<>();
            List<Integer> unboundedIntSlots = new ArrayList<>();
            List<Integer> decimalSlots = new ArrayList<>();
            for (int i = 0; i < f0.slots.size(); i++) {
                Slot s = f0.slots.get(i);
                if (s.reference() == null) continue;
                switch (s.kind()) {
                    case OBJECT, BOOLEAN, BITVEC -> { /* finite candidate pool / fixed-width bitvector */ }
                    case INTEGER -> {
                        if (low == null || high == null) unboundedIntSlots.add(i);
                        else explicitIntSlots.add(i);
                    }
                    case DECIMAL -> decimalSlots.add(i);
                    case REAL, DOUBLE, STRING -> {
                        cachedProvedSlotBounds = List.of();
                        return false;
                    }
                }
            }
            List<SlotBound> explicitBounds = new ArrayList<>(explicitIntSlots.size());
            for (int idx : explicitIntSlots) explicitBounds.add(new SlotBound(idx, low, high, true));
            if (unboundedIntSlots.isEmpty() && decimalSlots.isEmpty()) {
                cachedProvedSlotBounds = List.copyOf(explicitBounds);
                return true;
            }

            // Collect concrete literal bounds ONLY from model declarations and constraints
            // (never from assertions or objectives, so unrelated assertions cannot affect
            // whether the base model is provably finite-state).
            TreeSet<BigInteger> intLits = new TreeSet<>();
            TreeSet<BigInteger> decLits = new TreeSet<>();
            intLits.add(BigInteger.ZERO);
            decLits.add(BigInteger.ZERO);
            int scale = Math.toIntExact(digits);
            for (Ir.Element element : core.elements()) collectNumericLiterals(element, scale, intLits, decLits);

            BigInteger intLo = low != null ? low : intLits.first();
            BigInteger intHi = high != null ? high : intLits.last();
            BigInteger decLo = decLits.first();
            BigInteger decHi = decLits.last();

            // Fast path: verify the simultaneous global box bound holds at Base(0) AND is 1-inductive at Step(1).
            if (verifyGlobalBox(ctx, probe, numeric, unboundedIntSlots, intLo, intHi, decimalSlots, decLo, decHi)) {
                List<SlotBound> proved = new ArrayList<>(explicitBounds.size()
                        + unboundedIntSlots.size() + decimalSlots.size());
                proved.addAll(explicitBounds);
                for (int idx : unboundedIntSlots) proved.add(new SlotBound(idx, intLo, intHi, false));
                for (int idx : decimalSlots) proved.add(new SlotBound(idx, decLo, decHi, false));
                cachedProvedSlotBounds = List.copyOf(proved);
                return true;
            }

            // Fallback: per-slot 1-inductive Houdini bound tightening over model literals, so one variable's
            // larger model constant (e.g. `limit := 10`) does not break another bounded counter (`0..3`).
            List<SlotBound> perSlot = verifyPerSlotBounds(ctx, probe, numeric,
                    unboundedIntSlots, intLits, decimalSlots, decLits);
            if (perSlot != null) {
                List<SlotBound> proved = new ArrayList<>(explicitBounds.size() + perSlot.size());
                proved.addAll(explicitBounds);
                proved.addAll(perSlot);
                cachedProvedSlotBounds = List.copyOf(proved);
                return true;
            }
            cachedProvedSlotBounds = List.of();
            return false;
        } catch (UnsupportedModel | Z3Backend.Inconclusive | Z3Exception e) {
            cachedProvedSlotBounds = List.of();
            return false;
        }
    }

    private boolean verifyGlobalBox(Context ctx, TemporalTester probe, NumericEncoding numeric,
            List<Integer> unboundedIntSlots, BigInteger intLo, BigInteger intHi,
            List<Integer> decimalSlots, BigInteger decLo, BigInteger decHi) {
        Solver initSolver = TemporalTester.newSolver(ctx, options);
        probe.assertModel(initSolver);
        BoolExpr box0 = boxBound(ctx, probe.frames.getFirst(), unboundedIntSlots, intLo, intHi, decimalSlots, decLo, decHi);
        initSolver.add(probe.not1(box0));
        if (TemporalTester.checkSat(initSolver, options)) return false;

        TemporalTester step = new TemporalTester(ctx, source, core, lowering, numeric, options, 1, false, low, high);
        Solver stepSolver = TemporalTester.newSolver(ctx, options);
        step.assertModel(stepSolver);
        BoolExpr stepBox0 = boxBound(ctx, step.frames.get(0), unboundedIntSlots, intLo, intHi, decimalSlots, decLo, decHi);
        BoolExpr stepBox1 = boxBound(ctx, step.frames.get(1), unboundedIntSlots, intLo, intHi, decimalSlots, decLo, decHi);
        stepSolver.add(stepBox0);
        stepSolver.add(step.not1(stepBox1));
        return !TemporalTester.checkSat(stepSolver, options);
    }

    private record SlotBoundCandidate(int slotIdx, boolean isLower, BigInteger value) {
        BoolExpr instantiate(Context ctx, SlotAllocator frame) {
            Slot s = frame.slots.get(slotIdx);
            IntExpr ref = (IntExpr) s.reference();
            IntExpr bound = ctx.mkInt(value.toString());
            return ctx.mkImplies(s.alive(), isLower ? ctx.mkGe(ref, bound) : ctx.mkLe(ref, bound));
        }
    }

    private List<SlotBound> verifyPerSlotBounds(Context ctx, TemporalTester probe, NumericEncoding numeric,
            List<Integer> unboundedIntSlots, TreeSet<BigInteger> intLits,
            List<Integer> decimalSlots, TreeSet<BigInteger> decLits) {
        final int maxSlots = 16;
        final int maxLits = 16;
        if (unboundedIntSlots.size() + decimalSlots.size() > maxSlots) return null;
        List<BigInteger> intValues = boundedDistinct(intLits, maxLits);
        List<BigInteger> decValues = boundedDistinct(decLits, maxLits);

        List<SlotBoundCandidate> candidates = new ArrayList<>();
        for (int idx : unboundedIntSlots) {
            if (low == null) for (BigInteger v : intValues) candidates.add(new SlotBoundCandidate(idx, true, v));
            if (high == null) for (BigInteger v : intValues) candidates.add(new SlotBoundCandidate(idx, false, v));
        }
        for (int idx : decimalSlots) {
            for (BigInteger v : decValues) {
                candidates.add(new SlotBoundCandidate(idx, true, v));
                candidates.add(new SlotBoundCandidate(idx, false, v));
            }
        }
        if (candidates.isEmpty()) return null;

        // Prune at Base(0).
        List<SlotBoundCandidate> active = new ArrayList<>(candidates);
        Solver initSolver = TemporalTester.newSolver(ctx, options,
                TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS);
        probe.assertModel(initSolver);
        SlotAllocator f0 = probe.frames.getFirst();
        List<BoolExpr> exprs = new ArrayList<>(active.size());
        for (SlotBoundCandidate c : active) exprs.add(c.instantiate(ctx, f0));
        while (!active.isEmpty()) {
            EncodingBudget.check();
            List<BoolExpr> negs = new ArrayList<>(active.size());
            for (BoolExpr e : exprs) negs.add(probe.not1(e));
            initSolver.push();
            try {
                initSolver.add(probe.any(negs));
                if (!TemporalTester.checkSat(initSolver, options,
                        TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS)) break;
                Model model = initSolver.getModel();
                List<SlotBoundCandidate> nextActive = new ArrayList<>(active.size());
                List<BoolExpr> nextExprs = new ArrayList<>(exprs.size());
                int removed = 0;
                for (int i = 0; i < active.size(); i++) {
                    if (model.eval(exprs.get(i), true).isTrue()) {
                        nextActive.add(active.get(i));
                        nextExprs.add(exprs.get(i));
                    } else {
                        removed++;
                    }
                }
                if (removed == 0) return null;
                active = nextActive;
                exprs = nextExprs;
            } finally {
                initSolver.pop();
            }
        }
        if (!allSlotsBounded(active, unboundedIntSlots, decimalSlots)) return null;

        // Houdini Step(1) fixpoint.
        TemporalTester step = new TemporalTester(ctx, source, core, lowering, numeric, options, 1, false, low, high);
        Solver stepSolver = TemporalTester.newSolver(ctx, options,
                TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS);
        step.assertModel(stepSolver);
        SlotAllocator s0 = step.frames.get(0), s1 = step.frames.get(1);
        List<BoolExpr> exprs0 = new ArrayList<>(active.size());
        List<BoolExpr> exprs1 = new ArrayList<>(active.size());
        for (SlotBoundCandidate c : active) {
            exprs0.add(c.instantiate(ctx, s0));
            exprs1.add(c.instantiate(ctx, s1));
        }
        while (!active.isEmpty()) {
            EncodingBudget.check();
            List<BoolExpr> negs1 = new ArrayList<>(active.size());
            for (BoolExpr e : exprs1) negs1.add(step.not1(e));
            stepSolver.push();
            try {
                for (BoolExpr e : exprs0) stepSolver.add(e);
                stepSolver.add(step.any(negs1));
                if (!TemporalTester.checkSat(stepSolver, options,
                        TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS)) break;
                Model model = stepSolver.getModel();
                List<SlotBoundCandidate> nextActive = new ArrayList<>(active.size());
                List<BoolExpr> next0 = new ArrayList<>(exprs0.size());
                List<BoolExpr> next1 = new ArrayList<>(exprs1.size());
                int removed = 0;
                for (int i = 0; i < active.size(); i++) {
                    if (model.eval(exprs1.get(i), true).isTrue()) {
                        nextActive.add(active.get(i));
                        next0.add(exprs0.get(i));
                        next1.add(exprs1.get(i));
                    } else {
                        removed++;
                    }
                }
                if (removed == 0) return null;
                active = nextActive;
                exprs0 = next0;
                exprs1 = next1;
                if (!allSlotsBounded(active, unboundedIntSlots, decimalSlots)) return null;
            } finally {
                stepSolver.pop();
            }
        }
        if (!allSlotsBounded(active, unboundedIntSlots, decimalSlots)) return null;

        // Extract tightest surviving 1-inductive [max(lower), min(upper)] per bounded slot.
        Map<Integer, BigInteger> maxLower = new HashMap<>();
        Map<Integer, BigInteger> minUpper = new HashMap<>();
        for (SlotBoundCandidate c : active) {
            if (c.isLower()) maxLower.merge(c.slotIdx(), c.value(), BigInteger::max);
            else minUpper.merge(c.slotIdx(), c.value(), BigInteger::min);
        }
        List<SlotBound> proved = new ArrayList<>(unboundedIntSlots.size() + decimalSlots.size());
        for (int idx : unboundedIntSlots) {
            BigInteger lo = low != null ? low : maxLower.get(idx);
            BigInteger hi = high != null ? high : minUpper.get(idx);
            if (lo == null || hi == null) return null;
            proved.add(new SlotBound(idx, lo, hi, false));
        }
        for (int idx : decimalSlots) {
            BigInteger lo = maxLower.get(idx);
            BigInteger hi = minUpper.get(idx);
            if (lo == null || hi == null) return null;
            proved.add(new SlotBound(idx, lo, hi, false));
        }
        return proved;
    }

    private boolean allSlotsBounded(List<SlotBoundCandidate> active,
            List<Integer> unboundedIntSlots, List<Integer> decimalSlots) {
        Set<Integer> hasLower = new HashSet<>();
        Set<Integer> hasUpper = new HashSet<>();
        for (SlotBoundCandidate c : active) {
            if (c.isLower()) hasLower.add(c.slotIdx());
            else hasUpper.add(c.slotIdx());
        }
        for (int idx : unboundedIntSlots) {
            if (low == null && !hasLower.contains(idx)) return false;
            if (high == null && !hasUpper.contains(idx)) return false;
        }
        for (int idx : decimalSlots) {
            if (!hasLower.contains(idx) || !hasUpper.contains(idx)) return false;
        }
        return true;
    }

    private static List<BigInteger> boundedDistinct(TreeSet<BigInteger> sorted, int limit) {
        if (sorted.size() <= limit) return new ArrayList<>(sorted);
        List<BigInteger> all = new ArrayList<>(sorted);
        List<BigInteger> out = new ArrayList<>(limit);
        int half = limit / 2;
        out.addAll(all.subList(0, half));
        out.addAll(all.subList(all.size() - (limit - half), all.size()));
        return out;
    }

    private static BoolExpr boxBound(Context ctx, SlotAllocator frame,
            List<Integer> intSlots, BigInteger intLo, BigInteger intHi,
            List<Integer> decSlots, BigInteger decLo, BigInteger decHi) {
        List<BoolExpr> bounds = new ArrayList<>();
        IntExpr iLo = ctx.mkInt(intLo.toString());
        IntExpr iHi = ctx.mkInt(intHi.toString());
        for (int idx : intSlots) {
            Slot s = frame.slots.get(idx);
            IntExpr ref = (IntExpr) s.reference();
            bounds.add(ctx.mkImplies(s.alive(), ctx.mkAnd(ctx.mkGe(ref, iLo), ctx.mkLe(ref, iHi))));
        }
        IntExpr dLo = ctx.mkInt(decLo.toString());
        IntExpr dHi = ctx.mkInt(decHi.toString());
        for (int idx : decSlots) {
            Slot s = frame.slots.get(idx);
            IntExpr ref = (IntExpr) s.reference();
            bounds.add(ctx.mkImplies(s.alive(), ctx.mkAnd(ctx.mkGe(ref, dLo), ctx.mkLe(ref, dHi))));
        }
        return bounds.isEmpty() ? ctx.mkTrue() : ctx.mkAnd(bounds.toArray(BoolExpr[]::new));
    }

    private static void collectNumericLiterals(Ir.Node node, int decimalDigits,
            Set<BigInteger> intLits, Set<BigInteger> decLits) {
        if (node instanceof Ir.IntLit lit) {
            BigInteger v = BigInteger.valueOf(lit.value());
            intLits.add(v);
            decLits.add(BigDecimal.valueOf(lit.value()).movePointRight(decimalDigits).toBigIntegerExact());
            return;
        }
        if (node instanceof Ir.DecimalLit lit) {
            decLits.add(new BigDecimal(lit.text()).movePointRight(decimalDigits).toBigIntegerExact());
            return;
        }
        if (node instanceof Ir.Unary u && u.op() == Ir.UnaryOp.MINUS) {
            if (u.arg() instanceof Ir.IntLit lit) {
                BigInteger v = BigInteger.valueOf(lit.value()).negate();
                intLits.add(v);
                decLits.add(BigDecimal.valueOf(lit.value()).movePointRight(decimalDigits).toBigIntegerExact().negate());
                return;
            }
            if (u.arg() instanceof Ir.DecimalLit lit) {
                decLits.add(new BigDecimal(lit.text()).movePointRight(decimalDigits).toBigIntegerExact().negate());
                return;
            }
        }
        for (Ir.Node child : Core.children(node)) collectNumericLiterals(child, decimalDigits, intLits, decLits);
    }

    int baseCalls() { return baseCalls; }
    int stepCalls() { return stepCalls; }
    int spacerCalls() { return spacerCalls; }
    int checkedModelBaseDepth() { return checkedModelBaseDepth; }
    int modelBaseCheckedThrough() { return checkedModelBaseDepth; }
    boolean modelBaseTimedOutAtFullTimeout() { return cachedModelBaseTimedOutAtFullTimeout; }
    int modelBaseQueryCount() { return modelBaseQueryCount; }
    boolean knownHasRun() {
        return cachedModelFeasibility != null && cachedModelFeasibility.status() == FeasibilityStatus.HAS_RUN;
    }

    /**
     * Records a certified {@link FeasibilityStatus#HAS_RUN} witness established outside
     * {@link L2SChecker} (e.g., pure-safety lasso search or counterexample certification)
     * so subsequent {@code l2s} checks can skip redundant {@code NoInitPath} queries.
     */
    void recordKnownHasRun(FeasibilityResult hasRun) {
        if (hasRun != null && hasRun.status() == FeasibilityStatus.HAS_RUN
                && (cachedModelFeasibility == null || cachedModelFeasibility.status() == FeasibilityStatus.UNKNOWN)) {
            cachedModelFeasibility = hasRun;
        }
    }

    /**
     * Bounded upfront fair-model feasibility probe: checks only {@code NoInitPath(0)} and
     * fair-lasso {@code Base(1..maxDepth)} under {@link TemporalTester#upfrontProbeBudgetMillis()},
     * without running {@code Step(k)} or Spacer CHC. Caches definitive {@code HAS_RUN} /
     * {@code NO_RUN} verdicts and remembers completed {@code Base} depths and full-timeout stops
     * so a subsequent {@link #checkModelFeasibility} call resumes without repeating work or timeouts.
     */
    FeasibilityResult checkModelFeasibilityBounded(int maxDepth) {
        return checkModelFeasibilityBase(maxDepth, true);
    }

    private FeasibilityResult checkModelFeasibilityBase(int maxDepth, boolean cappedProbe) {
        if (maxDepth < 1) throw new IllegalArgumentException("maxDepth must be at least 1");
        if (cachedModelFeasibility != null && cachedModelFeasibility.status() != FeasibilityStatus.UNKNOWN) {
            return cachedModelFeasibility;
        }
        if (checkedModelBaseDepth >= maxDepth) {
            return cachedModelFeasibility != null ? cachedModelFeasibility
                    : FeasibilityResult.unknown(maxDepth, "no fair lasso found within depth " + maxDepth);
        }
        if (!cappedProbe && cachedModelBaseTimedOutAtFullTimeout) {
            return FeasibilityResult.unknown(Math.max(0, checkedModelBaseDepth),
                    cachedModelBaseTimeoutDetail != null
                            ? cachedModelBaseTimeoutDetail
                            : "fair model feasibility timed out");
        }
        int probeBudgetMs = 0;
        int fullTimeout = 0;
        if (cappedProbe) {
            probeBudgetMs = TemporalTester.upfrontProbeBudgetMillis();
            if (probeBudgetMs <= 0) {
                return FeasibilityResult.unknown(Math.max(0, checkedModelBaseDepth),
                        "upfront feasibility probe skipped (tight encoding budget)");
            }
            fullTimeout = TemporalTester.effectiveTimeoutMillis(
                    options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, 0);
        }
        boolean inFullTimeoutQuery = false;
        try (var probeBudget = cappedProbe ? EncodingBudget.start(probeBudgetMs) : null) {
            if (checkedModelBaseDepth < 0) {
                EncodingBudget.check();
                try (Context ctx = new Context()) {
                    L2SProduct p0 = buildProduct(ctx, null, false, 0, true, false, false);
                    boolean hasInit;
                    if (cappedProbe) {
                        int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                        if (qTimeout <= 0) {
                            return FeasibilityResult.unknown(0, "upfront feasibility probe budget reached");
                        }
                        Solver s0 = TemporalTester.newSolver(
                                ctx, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        p0.assertInto(s0);
                        modelBaseQueryCount++;
                        inFullTimeoutQuery = qTimeout >= fullTimeout;
                        hasInit = TemporalTester.checkSat(
                                s0, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        inFullTimeoutQuery = false;
                    } else {
                        Solver s0 = TemporalTester.newSolver(ctx, options);
                        p0.assertInto(s0);
                        modelBaseQueryCount++;
                        inFullTimeoutQuery = true;
                        hasInit = TemporalTester.checkSat(s0, options);
                        inFullTimeoutQuery = false;
                    }
                    if (!hasInit) {
                        cachedModelFeasibility = FeasibilityResult.noRun(0,
                                "model has no infinite trace (NoInitPath at horizon 0)");
                        return cachedModelFeasibility;
                    }
                }
                checkedModelBaseDepth = 0;
            }

            for (int k = checkedModelBaseDepth + 1; k <= maxDepth; k++) {
                EncodingBudget.check();
                try (Context ctx = new Context()) {
                    L2SProduct base = buildProduct(ctx, null, false, k, true, false, false);
                    baseCalls++;
                    Solver solver;
                    boolean hasPath;
                    if (cappedProbe) {
                        int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                        if (qTimeout <= 0) {
                            return FeasibilityResult.unknown(Math.max(0, checkedModelBaseDepth),
                                    "upfront feasibility probe budget reached");
                        }
                        solver = TemporalTester.newSolver(
                                ctx, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        base.assertInto(solver);
                        modelBaseQueryCount++;
                        inFullTimeoutQuery = qTimeout >= fullTimeout;
                        hasPath = TemporalTester.checkSat(
                                solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        inFullTimeoutQuery = false;
                    } else {
                        solver = TemporalTester.newSolver(ctx, options);
                        base.assertInto(solver);
                        modelBaseQueryCount++;
                        inFullTimeoutQuery = true;
                        hasPath = TemporalTester.checkSat(solver, options);
                        inFullTimeoutQuery = false;
                    }
                    if (!hasPath) {
                        cachedModelFeasibility = FeasibilityResult.noRun(k,
                                "model has no infinite trace (NoInitPath at horizon " + k + ")");
                        return cachedModelFeasibility;
                    }
                    if (!base.badLasso[k].isFalse()) {
                        solver.add(base.badLasso[k]);
                        boolean hasLasso;
                        if (cappedProbe) {
                            int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                            if (qTimeout <= 0) {
                                return FeasibilityResult.unknown(Math.max(0, checkedModelBaseDepth),
                                        "upfront feasibility probe budget reached");
                            }
                            TemporalTester.configureSolver(
                                    ctx, solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                            inFullTimeoutQuery = qTimeout >= fullTimeout;
                            hasLasso = TemporalTester.checkSat(
                                    solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                            inFullTimeoutQuery = false;
                        } else {
                            inFullTimeoutQuery = true;
                            hasLasso = TemporalTester.checkSat(solver, options);
                            inFullTimeoutQuery = false;
                        }
                        if (hasLasso) {
                            Model model = solver.getModel();
                            Solution.Trace certified = base.decodeFairLasso(model, k, naming);
                            cachedModelFeasibility = FeasibilityResult.hasRun(k - 1, certified,
                                    "certified fair infinite lasso (l2s, cycle closed at step "
                                            + k + ", loop=" + certified.loopState() + ")");
                            return cachedModelFeasibility;
                        }
                    }
                }
                checkedModelBaseDepth = k;
            }

            if (!cappedProbe
                    && (cachedModelFeasibility == null || cachedModelFeasibility.status() == FeasibilityStatus.UNKNOWN)) {
                cachedModelFeasibility = FeasibilityResult.unknown(maxDepth,
                        "no fair lasso found within depth " + maxDepth);
            }
            return cachedModelFeasibility != null ? cachedModelFeasibility
                    : FeasibilityResult.unknown(maxDepth, "no fair lasso found within depth " + maxDepth);
        } catch (UnsupportedModel u) {
            return FeasibilityResult.unknown(Math.max(1, checkedModelBaseDepth + 1),
                    "unsupported construct for l2s verification: " + u.getMessage());
        } catch (Z3Backend.Inconclusive inc) {
            if (inFullTimeoutQuery && !EncodingBudget.isExpired()) {
                cachedModelBaseTimedOutAtFullTimeout = true;
                cachedModelBaseTimeoutDetail = inc.getMessage();
            }
            if (EncodingBudget.isExpired()) throw inc;
            return FeasibilityResult.unknown(Math.max(0, checkedModelBaseDepth), inc.getMessage());
        }
    }

    /**
     * Checks whether the base model itself has a fair infinite trace (cached per model).
     * Runs bounded {@code Base(0..maxDepth)} fair-lasso search first; only when no fair lasso
     * or {@code NoInitPath} is found up to {@code maxDepth} does a provably finite-state model
     * escalate to capped {@code l2s} {@code Step(1..2)} and Spacer CHC emptiness proving (at most
     * once per model).
     *
     * <p>Distinguishes three outcomes:
     * <ul>
     *   <li>{@link FeasibilityStatus#HAS_RUN}: a certified fair infinite lasso of the model was found
     *       (sound on both finite-state and infinite-state models),</li>
     *   <li>{@link FeasibilityStatus#NO_RUN}: no fair infinite trace exists, proved either by
     *       {@code NoInitPath} or by finite-state {@code l2s},</li>
     *   <li>{@link FeasibilityStatus#UNKNOWN}: neither a fair lasso nor emptiness could be established
     *       within the proof/certification depths and solver/encoding time budgets (for example, an infinite-state
     *       model without a fair lasso, or a finite-state model whose emptiness check timed out).</li>
     * </ul>
     */
    /** Records that {@code NoInitPath(0..depth)} has already been verified SAT by the caller. */
    void noteModelBaseCheckedThrough(int depth) {
        checkedModelBaseDepth = Math.max(checkedModelBaseDepth, depth);
    }

    FeasibilityResult checkModelFeasibility(int maxDepth) {
        return checkModelFeasibility(maxDepth, maxDepth);
    }

    FeasibilityResult checkModelFeasibility(int maxDepth, int certDepth) {
        if (maxDepth < 1) throw new IllegalArgumentException("maxDepth must be at least 1");
        if (certDepth < maxDepth) throw new IllegalArgumentException("certDepth must be at least maxDepth");
        if (cachedModelFeasibility != null && cachedModelFeasibility.status() != FeasibilityStatus.UNKNOWN) {
            return cachedModelFeasibility;
        }

        if (cachedModelBaseTimedOutAtFullTimeout) {
            if (tryProveNoModelRunBySpacer()) {
                return cachedModelFeasibility;
            }
            return FeasibilityResult.unknown(Math.max(0, checkedModelBaseDepth),
                    cachedModelBaseTimeoutDetail != null
                            ? cachedModelBaseTimeoutDetail
                            : "fair model feasibility timed out");
        }

        FeasibilityResult bounded = checkModelFeasibilityBase(certDepth, false);
        if (bounded.status() != FeasibilityStatus.UNKNOWN
                || (bounded.detail() != null && bounded.detail().startsWith("unsupported construct"))) {
            return bounded;
        }
        if (cachedModelBaseTimedOutAtFullTimeout) {
            if (tryProveNoModelRunBySpacer()) {
                return cachedModelFeasibility;
            }
            return FeasibilityResult.unknown(Math.max(0, checkedModelBaseDepth),
                    cachedModelBaseTimeoutDetail != null
                            ? cachedModelBaseTimeoutDetail
                            : "fair model feasibility timed out");
        }
        if (checkedModelEmptinessProof) {
            // If a prior Spacer call on a smaller maxDepth returned UNSUPPORTED (never on timeout
            // or refutation) and a larger maxDepth just extended Base, resume fallback Step(k)
            // over the newly verified Base horizon without re-invoking Spacer.
            int maxValidStep = Math.min(maxDepth, checkedModelBaseDepth);
            if (cachedModelSpacerOutcome == SpacerChcChecker.Outcome.UNSUPPORTED
                    && checkedModelStepDepth < maxValidStep) {
                try {
                    Result fallback = tryStepRange(null, false, checkedModelStepDepth + 1, maxValidStep);
                    checkedModelStepDepth = maxValidStep;
                    if (fallback != null && fallback.outcome() == Outcome.PROVED) {
                        cachedModelFeasibility = FeasibilityResult.noRun(fallback.depth(),
                                "model has no fair infinite trace (proved by finite-state l2s)");
                        return cachedModelFeasibility;
                    }
                } catch (UnsupportedModel u) {
                    return FeasibilityResult.unknown(certDepth,
                            "unsupported construct for l2s verification: " + u.getMessage());
                } catch (Z3Backend.Inconclusive inc) {
                    if (EncodingBudget.isExpired()) throw inc;
                    return FeasibilityResult.unknown(certDepth, inc.getMessage());
                }
            }
            return cachedModelFeasibility != null ? cachedModelFeasibility : bounded;
        }

        if (!isProvablyFiniteState()) {
            checkedModelEmptinessProof = true;
            cachedModelFeasibility = FeasibilityResult.unknown(certDepth,
                    "no fair lasso found within depth " + certDepth
                            + "; l2s emptiness proof requires a provably finite-state model");
            return cachedModelFeasibility;
        }

        SpacerChcChecker.Outcome[] spacerOutcomeOut = new SpacerChcChecker.Outcome[1];
        int[] maxStepCheckedOut = new int[1];
        Result proof = proveAfterBase(null, false, maxDepth, certDepth, checkedModelBaseDepth,
                spacerOutcomeOut, maxStepCheckedOut);
        checkedModelEmptinessProof = true;
        cachedModelSpacerOutcome = spacerOutcomeOut[0];
        checkedModelStepDepth = Math.max(checkedModelStepDepth, maxStepCheckedOut[0]);
        cachedModelFeasibility = switch (proof.outcome()) {
            case PROVED -> FeasibilityResult.noRun(proof.depth(),
                    "model has no fair infinite trace (proved by finite-state l2s)");
            case VACUOUS_NO_RUN -> FeasibilityResult.noRun(proof.depth(), proof.detail());
            case CERTIFIED_FAIL -> FeasibilityResult.hasRun(proof.depth(), proof.certifiedTrace(), proof.detail());
            case INCONCLUSIVE -> FeasibilityResult.unknown(proof.depth(), proof.detail());
        };
        return cachedModelFeasibility;
    }

    /**
     * Finite-state only: uses Z3 Spacer CHC on the strengthened model-only {@code l2s} product to prove
     * that no infinite run exists even beyond bounded {@code NoInitPath} depth (cached per model).
     */
    boolean tryProveNoModelRunBySpacer() {
        if (cachedModelFeasibility != null) {
            if (cachedModelFeasibility.status() == FeasibilityStatus.NO_RUN) return true;
            if (cachedModelFeasibility.status() == FeasibilityStatus.HAS_RUN) return false;
        }
        if (checkedModelEmptinessProof) return false;
        if (!isProvablyFiniteState()) {
            checkedModelEmptinessProof = true;
            return false;
        }
        if (!strengthening.houdiniHasRun()) strengthening.synthesizeHoudiniIfNeeded();
        SpacerChcChecker.Outcome outcome = tryProveBySpacerStatus(null, false);
        checkedModelEmptinessProof = true;
        cachedModelSpacerOutcome = outcome;
        boolean proved = outcome == SpacerChcChecker.Outcome.PROVED;
        if (proved) {
            cachedModelFeasibility = FeasibilityResult.noRun(Math.max(0, checkedModelBaseDepth),
                    "model has no infinite trace (proved by finite-state l2s)");
        }
        return proved;
    }

    /**
     * Checks {@code assertion}'s {@code defined} (if {@code checkDefined}) or {@code truth}
     * property under exact Büchi fairness via Biere {@code l2s}, using {@code maxDepth} for both
     * proof and fair-lasso certification depths.
     */
    Result check(Ir.Assertion assertion, boolean checkDefined, int maxDepth) {
        return check(assertion, checkDefined, maxDepth, maxDepth);
    }

    /**
     * Checks {@code assertion}'s {@code defined} (if {@code checkDefined}) or {@code truth}
     * property under exact Büchi fairness via Biere {@code l2s}. Runs bounded
     * {@code Base(0..certDepth)} fair-lasso search before finite-state {@code Step(1..2)} and
     * Spacer CHC escalation (capped at proof depth {@code maxDepth}), and deduplicates trivially
     * always-violated assertions (such as {@code assert [ 1 = 0 ]}) directly against cached model
     * emptiness.
     */
    Result check(Ir.Assertion assertion, boolean checkDefined, int maxDepth, int certDepth) {
        if (maxDepth < 1) throw new IllegalArgumentException("maxDepth must be at least 1");
        if (certDepth < maxDepth) throw new IllegalArgumentException("certDepth must be at least maxDepth");
        if (cachedModelFeasibility != null && cachedModelFeasibility.status() == FeasibilityStatus.NO_RUN) {
            return new Result(Outcome.VACUOUS_NO_RUN, cachedModelFeasibility.depth(), null,
                    cachedModelFeasibility.detail());
        }
        if (assertion == null) {
            FeasibilityResult feas = checkModelFeasibility(maxDepth, certDepth);
            return switch (feas.status()) {
                case HAS_RUN -> new Result(Outcome.CERTIFIED_FAIL, feas.depth(), feas.witness(), feas.detail());
                case NO_RUN -> new Result(Outcome.VACUOUS_NO_RUN, feas.depth(), null, feas.detail());
                case UNKNOWN -> new Result(Outcome.INCONCLUSIVE, feas.depth(), null, feas.detail());
            };
        }
        try {
            if (isTriviallyEmptinessEquivalent(assertion, checkDefined)) {
                FeasibilityResult feas = checkModelFeasibility(maxDepth, certDepth);
                String label = checkDefined
                        ? "certified fair infinite lasso witness where assertion is undefined at step 0"
                        : "certified fair infinite lasso counterexample";
                return switch (feas.status()) {
                    case NO_RUN -> new Result(Outcome.VACUOUS_NO_RUN, feas.depth(), null, feas.detail());
                    case HAS_RUN -> new Result(Outcome.CERTIFIED_FAIL, 0, feas.witness(),
                            label + " (" + feas.detail() + ")");
                    case UNKNOWN -> new Result(Outcome.INCONCLUSIVE, feas.depth(), null, feas.detail());
                };
            }
        } catch (UnsupportedModel u) {
            return new Result(Outcome.INCONCLUSIVE, 0, null,
                    "unsupported construct for l2s verification: " + u.getMessage());
        } catch (Z3Backend.Inconclusive inc) {
            if (EncodingBudget.isExpired()) throw inc;
            return new Result(Outcome.INCONCLUSIVE, 0, null, inc.getMessage());
        }
        return checkInternal(assertion, checkDefined, maxDepth, certDepth);
    }

    /**
     * Sound syntactic check for assertions whose {@code L2SProduct} is reachability-equivalent to
     * model emptiness ({@code assertion == null}, {@code viol := True}): compiling the assertion
     * adds no temporal latches, fairness signals, or model clauses, and {@code viol[0]} simplifies
     * unconditionally to {@code true} (e.g., {@code assert [ 1 = 0 ]}, {@code assert [ !true ]},
     * or {@code assert [ 1 / 0 = 1 ]} in definedness mode).
     */
    private boolean isTriviallyEmptinessEquivalent(Ir.Assertion assertion, boolean checkDefined) {
        EncodingBudget.check();
        try (Context ctx = new Context()) {
            NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
            TemporalTester tester = new TemporalTester(ctx, source, core, lowering, numeric, options, 0, true, low, high);
            int modelLatches = tester.allLatches().size();
            int modelFair = tester.fairnessSignals().size();
            int modelInit = tester.initClauses().size();
            int modelState = tester.stateClauses().size();
            int modelStep = tester.stepClauses().size();
            boolean hadPrev = tester.usesCapturedPrevious();

            SlotAllocator first = tester.frames.getFirst();
            TemporalEncoding.Attached attached = TemporalEncoding.attached(assertion);
            List<Slot> contexts = attached.type() == null
                    ? List.of(first.root)
                    : first.extent(first.declarations.get(attached.type()));
            List<BoolExpr> viol0Parts = new ArrayList<>(contexts.size());
            for (Slot self : contexts) {
                FramePair fp = tester.compileFormula(attached.body(), self.id(), Map.of(), true, false);
                BoolExpr prop0 = checkDefined ? fp.defined()[0] : fp.truth()[0];
                BoolExpr present0 = tester.slotAlive(self.id(), 0);
                viol0Parts.add(tester.and2(present0, tester.not1(prop0)));
            }
            if (tester.allLatches().size() != modelLatches
                    || tester.fairnessSignals().size() != modelFair
                    || tester.initClauses().size() != modelInit
                    || tester.stateClauses().size() != modelState
                    || tester.stepClauses().size() != modelStep
                    || tester.usesCapturedPrevious() != hadPrev) {
                return false;
            }
            BoolExpr viol0 = tester.any(viol0Parts);
            return viol0.isTrue() || viol0.simplify().isTrue();
        }
    }

    private Result checkInternal(Ir.Assertion assertion, boolean checkDefined, int maxDepth, int certDepth) {
        if (maxDepth < 1) throw new IllegalArgumentException("maxDepth must be at least 1");
        if (certDepth < maxDepth) throw new IllegalArgumentException("certDepth must be at least maxDepth");

        int currentDepth = 0;
        try {
            // 1. Bounded Base(0..certDepth): check NoInitPath (unless HAS_RUN is already certified)
            //    and search for a fair violating lasso across the full certification depth BEFORE Step / Spacer.
            boolean hasRun = knownHasRun();
            if (!hasRun) {
                EncodingBudget.check();
                try (Context ctx = new Context()) {
                    L2SProduct p0 = buildProduct(ctx, assertion, checkDefined, 0, true, false, false);
                    Solver s0 = TemporalTester.newSolver(ctx, options);
                    p0.assertInto(s0);
                    if (!TemporalTester.checkSat(s0, options)) {
                        cachedModelFeasibility = FeasibilityResult.noRun(0,
                                "model has no infinite trace (NoInitPath at horizon 0)");
                        return new Result(Outcome.VACUOUS_NO_RUN, 0, null,
                                "model has no infinite trace (NoInitPath at horizon 0)");
                    }
                }
            }

            int passedBaseDepth = 0;
            for (int k = 1; k <= certDepth; k++) {
                currentDepth = k;
                EncodingBudget.check();
                try (Context ctx = new Context()) {
                    L2SProduct base = buildProduct(ctx, assertion, checkDefined, k, true, false, false);
                    baseCalls++;
                    Solver solver = TemporalTester.newSolver(ctx, options);
                    base.assertInto(solver);
                    if (!hasRun && !TemporalTester.checkSat(solver, options)) {
                        cachedModelFeasibility = FeasibilityResult.noRun(k,
                                "model has no infinite trace (NoInitPath at horizon " + k + ")");
                        return new Result(Outcome.VACUOUS_NO_RUN, k, null,
                                "model has no infinite trace (NoInitPath at horizon " + k + ")");
                    }
                    if (!base.badLasso[k].isFalse()) {
                        solver.add(base.badLasso[k]);
                        if (TemporalTester.checkSat(solver, options)) {
                            Model model = solver.getModel();
                            Solution.Trace certified = base.decodeFairLasso(model, k, naming);
                            String detail = "certified fair infinite lasso counterexample (l2s, cycle closed at step "
                                    + k + ", loop=" + certified.loopState() + ")";
                            recordKnownHasRun(FeasibilityResult.hasRun(k - 1, certified, detail));
                            return new Result(Outcome.CERTIFIED_FAIL, k - 1, certified, detail);
                        }
                    }
                }
                passedBaseDepth = k;
            }

            // 2. Finite-state only: capped strengthened l2s Step(1..PRE_SPACER_STEP_CAP) followed by Spacer CHC.
            if (!isProvablyFiniteState()) {
                return new Result(Outcome.INCONCLUSIVE, certDepth, null,
                        "no fair lasso counterexample found within depth " + certDepth
                                + "; l2s liveness proof requires a provably finite-state model");
            }
            return proveAfterBase(assertion, checkDefined, maxDepth, certDepth, passedBaseDepth, null, null);
        } catch (UnsupportedModel u) {
            return new Result(Outcome.INCONCLUSIVE, currentDepth, null,
                    "unsupported construct for l2s verification: " + u.getMessage());
        } catch (Z3Backend.Inconclusive inc) {
            if (EncodingBudget.isExpired()) throw inc;
            return new Result(Outcome.INCONCLUSIVE, currentDepth, null, inc.getMessage());
        }
    }

    /**
     * Finite-state proof phase invoked only after bounded {@code Base} found no fair lasso:
     * runs capped strengthened {@code l2s} {@code Step(k)} for
     * {@code k = 1 .. min(maxDepth, passedBaseDepth, PRE_SPACER_STEP_CAP)}
     * (preserving {@code BaseHolds k} soundness) and then escalates directly to Z3 Spacer CHC.
     * Only when Spacer reports {@link SpacerChcChecker.Outcome#UNSUPPORTED} (e.g., symbolic
     * nonlinear division outside Spacer's fragment, never on timeout or refutation) does it fall
     * back to deeper {@code Step(k)} up to {@code min(maxDepth, passedBaseDepth)}.
     */
    private Result proveAfterBase(Ir.Assertion assertion, boolean checkDefined, int maxDepth, int certDepth,
            int passedBaseDepth, SpacerChcChecker.Outcome[] spacerOutcomeOut, int[] maxStepCheckedOut) {
        try {
            if (!strengthening.houdiniHasRun()) strengthening.synthesizeHoudiniIfNeeded();
            int maxValidStep = Math.min(maxDepth, passedBaseDepth);
            int stepLimit = Math.min(maxValidStep, PRE_SPACER_STEP_CAP);
            try {
                Result provedStep = tryStepRange(assertion, checkDefined, 1, stepLimit);
                if (maxStepCheckedOut != null && stepLimit > 0) maxStepCheckedOut[0] = stepLimit;
                if (provedStep != null) return provedStep;
            } catch (Z3Backend.Inconclusive inc) {
                // If pre-Spacer Step(k) hits a per-check timeout/rlimit (not EncodingBudget),
                // still escalate to Spacer CHC which is independent of Step(k).
                if (EncodingBudget.isExpired()) throw inc;
            }

            SpacerChcChecker.Outcome spacerOutcome = tryProveBySpacerStatus(assertion, checkDefined);
            if (spacerOutcomeOut != null) spacerOutcomeOut[0] = spacerOutcome;
            if (spacerOutcome == SpacerChcChecker.Outcome.PROVED) {
                return new Result(Outcome.PROVED, maxDepth, null,
                        "proved by finite-state l2s Z3 Spacer CHC (IC3/PDR)");
            }
            if (spacerOutcome == SpacerChcChecker.Outcome.UNSUPPORTED && stepLimit < maxValidStep) {
                Result fallbackStep = tryStepRange(assertion, checkDefined, stepLimit + 1, maxValidStep);
                if (maxStepCheckedOut != null) maxStepCheckedOut[0] = maxValidStep;
                if (fallbackStep != null) return fallbackStep;
            }
            return new Result(Outcome.INCONCLUSIVE, certDepth, null,
                    "finite-state l2s exhausted proof depth " + maxDepth
                            + " and fair-lasso certification depth " + certDepth + " without proof or fair lasso");
        } catch (UnsupportedModel u) {
            return new Result(Outcome.INCONCLUSIVE, 0, null,
                    "unsupported construct for l2s verification: " + u.getMessage());
        } catch (Z3Backend.Inconclusive inc) {
            if (EncodingBudget.isExpired()) throw inc;
            return new Result(Outcome.INCONCLUSIVE, 0, null, inc.getMessage());
        }
    }

    private Result tryStepRange(Ir.Assertion assertion, boolean checkDefined, int fromK, int toK) {
        for (int k = fromK; k <= toK; k++) {
            EncodingBudget.check();
            if (tryStep(assertion, checkDefined, k)) {
                return new Result(Outcome.PROVED, k, null,
                        "proved by finite-state l2s k-induction (k=" + k + ")");
            }
        }
        return null;
    }

    boolean tryStep(Ir.Assertion assertion, boolean checkDefined, int k) {
        try (Context ctx = new Context()) {
            L2SProduct step = buildProduct(ctx, assertion, checkDefined, k, false, true, false);
            stepCalls++;
            Solver solver = TemporalTester.newSolver(ctx, options);
            step.assertInto(solver);
            solver.add(step.simplePath(k));
            for (int t = 0; t < k; t++) solver.add(step.tester.not1(step.badLasso[t]));
            solver.add(step.badLasso[k]);
            return !TemporalTester.checkSat(solver, options);
        }
    }

    /**
     * Finite-state only: encodes strengthened {@link L2SProduct} at {@code horizon = 1,
     * anchoredAtInit = false} via the shared {@link SpacerChcChecker#solveReachabilityStatus} engine.
     */
    private SpacerChcChecker.Outcome tryProveBySpacerStatus(Ir.Assertion assertion, boolean checkDefined) {
        EncodingBudget.check();
        spacerCalls++;
        try (Context ctx = new Context()) {
            L2SProduct prod = buildProduct(ctx, assertion, checkDefined, 1, false, true, true);
            List<Expr<?>> l2sVars0 = new ArrayList<>();
            List<Expr<?>> l2sVars1 = new ArrayList<>();
            prod.appendL2SStateVars(l2sVars0, l2sVars1);
            List<BoolExpr> l2sTrans = new ArrayList<>(prod.l2sStateClauses.size() + prod.l2sStepClauses.size());
            l2sTrans.addAll(prod.l2sStateClauses);
            l2sTrans.addAll(prod.l2sStepClauses);
            BoolExpr bad0 = prod.l2sStrengthenedAt0.isEmpty()
                    ? prod.badLasso[0]
                    : prod.tester.and2(prod.badLasso[0], prod.tester.all(prod.l2sStrengthenedAt0));
            return SpacerChcChecker.solveReachabilityStatus(
                    prod.tester, l2sVars0, l2sVars1, prod.l2sInitClauses, l2sTrans,
                    bad0, null, "l2s_", options);
        } catch (Z3Exception | UnsupportedModel e) {
            EncodingBudget.check();
            return SpacerChcChecker.Outcome.UNSUPPORTED;
        }
    }

    private L2SProduct buildProduct(Context ctx, Ir.Assertion assertion, boolean checkDefined,
            int horizon, boolean anchoredAtInit, boolean strengthen, boolean forSpacer) {
        NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
        TemporalTester tester = new TemporalTester(ctx, source, core, lowering, numeric, options, horizon, anchoredAtInit, low, high);
        if (!strengthen) {
            return new L2SProduct(tester, assertion, checkDefined,
                    List.of(), List.of(), List.of(), List.of(), false, false);
        }
        return new L2SProduct(tester, assertion, checkDefined,
                cachedProvedSlotBounds,
                strengthening.currentHoudiniLemmas(),
                strengthening.provedDefined(),
                strengthening.provedTruth(),
                true, forSpacer);
    }

    // ------------------------------------------------------------------
    // Biere l2s product transition system over a TemporalTester window
    // ------------------------------------------------------------------

    private static final class L2SProduct {
        final TemporalTester tester;
        final Context ctx;
        final int horizon;
        final BoolExpr[] saved;
        final BoolExpr[] seenViol;
        final BoolExpr[][] seenFair;
        final List<Integer> dynamicSlotIndices = new ArrayList<>();
        final BoolExpr[][] saveAlive;
        final Expr<?>[][] saveRef;
        final BoolExpr[][] saveLatch;
        final boolean hasCapturedPrev;
        final BoolExpr[] saveHasPrev;
        final BoolExpr[][] savePrevAlive;
        final Expr<?>[][] savePrevRef;
        final int[] slotToDyn;

        final List<BoolExpr> l2sInitClauses = new ArrayList<>();
        final List<BoolExpr> l2sStateClauses = new ArrayList<>();
        final List<BoolExpr> l2sStrengthenedAt0 = new ArrayList<>();
        final List<BoolExpr> l2sStepClauses = new ArrayList<>();
        final BoolExpr[] badLasso;

        L2SProduct(TemporalTester tester, Ir.Assertion assertion, boolean checkDefined,
                List<SlotBound> slotBounds, List<LemmaTemplate> houdiniLemmas,
                List<Ir.Assertion> provedDefined, List<Ir.Assertion> provedTruth,
                boolean strengthen, boolean forSpacer) {
            this.tester = tester;
            this.ctx = tester.ctx;
            this.horizon = tester.horizon;

            SlotAllocator first = tester.frames.getFirst();
            BoolExpr[] viol = new BoolExpr[horizon + 1];
            if (assertion == null) {
                // Model-only fairness feasibility check: any fair lasso witnesses non-vacuity.
                for (int t = 0; t <= horizon; t++) viol[t] = ctx.mkTrue();
            } else {
                // Compile the assertion on the same TemporalTester so all its temporal testers
                // and Büchi fairness obligations join tester.allLatches() and tester.fairnessSignals().
                TemporalEncoding.Attached attached = TemporalEncoding.attached(assertion);
                List<Slot> contexts = attached.type() == null
                        ? List.of(first.root)
                        : first.extent(first.declarations.get(attached.type()));

                List<List<BoolExpr>> violByFrame = new ArrayList<>(horizon + 1);
                for (int t = 0; t <= horizon; t++) violByFrame.add(new ArrayList<>());
                for (Slot self : contexts) {
                    FramePair fp = tester.compileFormula(attached.body(), self.id(), Map.of(), true, false);
                    BoolExpr[] prop = checkDefined ? fp.defined() : fp.truth();
                    for (int t = 0; t <= horizon; t++) {
                        BoolExpr present = tester.slotAlive(self.id(), t);
                        violByFrame.get(t).add(tester.and2(present, tester.not1(prop[t])));
                    }
                }
                for (int t = 0; t <= horizon; t++) viol[t] = tester.any(violByFrame.get(t));
            }

            this.hasCapturedPrev = tester.usesCapturedPrevious();
            if (hasCapturedPrev && !tester.anchoredAtInit) tester.ensurePrevFrame0();

            // Identify non-static slots (static slots are already constant across all frames).
            slotToDyn = new int[first.slots.size()];
            Arrays.fill(slotToDyn, -1);
            for (int i = 0; i < first.slots.size(); i++) {
                Slot s = first.slots.get(i);
                if (!first.staticIds.contains(s.id())) {
                    slotToDyn[i] = dynamicSlotIndices.size();
                    dynamicSlotIndices.add(i);
                }
            }

            List<BoolExpr[]> baseLatches = tester.allLatches();
            List<BoolExpr[]> fairSignals = tester.fairnessSignals();
            int numDyn = dynamicSlotIndices.size();
            int numLatches = baseLatches.size();
            int numFair = fairSignals.size();

            saved = freshBools("l2sSaved");
            seenViol = freshBools("l2sViol");
            seenFair = new BoolExpr[numFair][];
            for (int r = 0; r < numFair; r++) seenFair[r] = freshBools("l2sFair!" + r);

            saveAlive = new BoolExpr[numDyn][];
            saveRef = new Expr<?>[numDyn][];
            for (int d = 0; d < numDyn; d++) {
                Slot s = first.slots.get(dynamicSlotIndices.get(d));
                saveAlive[d] = freshBools("l2sSaveAl!" + s.id());
                saveRef[d] = s.reference() == null ? null : freshRefs("l2sSaveRef!" + s.id(), s.reference().getSort());
            }

            saveLatch = new BoolExpr[numLatches][];
            for (int j = 0; j < numLatches; j++) saveLatch[j] = freshBools("l2sSaveL!" + j);

            if (hasCapturedPrev) {
                saveHasPrev = freshBools("l2sSaveHP");
                savePrevAlive = new BoolExpr[numDyn][];
                savePrevRef = new Expr<?>[numDyn][];
                for (int d = 0; d < numDyn; d++) {
                    Slot s = first.slots.get(dynamicSlotIndices.get(d));
                    savePrevAlive[d] = freshBools("l2sSavePAl!" + s.id());
                    savePrevRef[d] = s.reference() == null ? null : freshRefs("l2sSavePRef!" + s.id(), s.reference().getSort());
                }
            } else {
                saveHasPrev = null;
                savePrevAlive = null;
                savePrevRef = null;
            }

            // Init clauses (t = 0): loop has not been saved yet, no violation/fairness seen yet.
            l2sInitClauses.add(tester.not1(saved[0]));
            l2sInitClauses.add(tester.not1(seenViol[0]));
            for (int r = 0; r < numFair; r++) l2sInitClauses.add(tester.not1(seenFair[r][0]));

            // State clauses (t = 0 .. horizon): canonicalize unobservable shadow state.
            for (int t = 0; t <= horizon; t++) {
                BoolExpr notSaved = tester.not1(saved[t]);
                for (int r = 0; r < numFair; r++)
                    l2sStateClauses.add(ctx.mkImplies(notSaved, tester.not1(seenFair[r][t])));
                for (int d = 0; d < numDyn; d++) {
                    Slot s = first.slots.get(dynamicSlotIndices.get(d));
                    l2sStateClauses.add(ctx.mkImplies(notSaved, tester.not1(saveAlive[d][t])));
                    if (saveRef[d] != null) {
                        Expr<?> def = defaultValue(ctx, s);
                        l2sStateClauses.add(ctx.mkImplies(tester.not1(saveAlive[d][t]), ctx.mkEq(saveRef[d][t], def)));
                    }
                }
                for (int j = 0; j < numLatches; j++)
                    l2sStateClauses.add(ctx.mkImplies(notSaved, tester.not1(saveLatch[j][t])));
                if (hasCapturedPrev) {
                    l2sStateClauses.add(ctx.mkImplies(notSaved, tester.not1(saveHasPrev[t])));
                    BoolExpr noPrevSaved = tester.not1(saveHasPrev[t]);
                    for (int d = 0; d < numDyn; d++) {
                        Slot s = first.slots.get(dynamicSlotIndices.get(d));
                        l2sStateClauses.add(ctx.mkImplies(noPrevSaved, tester.not1(savePrevAlive[d][t])));
                        if (savePrevRef[d] != null) {
                            Expr<?> def = defaultValue(ctx, s);
                            l2sStateClauses.add(ctx.mkImplies(tester.not1(savePrevAlive[d][t]), ctx.mkEq(savePrevRef[d][t], def)));
                        }
                    }
                }
            }

            // Step clauses (t = 0 .. horizon - 1): save at loop entry, hold savedState, accumulate viol & fair.
            for (int t = 0; t < horizon; t++) {
                l2sStepClauses.add(ctx.mkImplies(saved[t], saved[t + 1]));
                l2sStepClauses.add(ctx.mkIff(seenViol[t + 1], tester.or2(seenViol[t], viol[t])));

                BoolExpr saveNow = tester.and2(tester.not1(saved[t]), saved[t + 1]);
                BoolExpr keepSaved = saved[t];

                // Snapshot s_t on saveNow; hold savedState constant on keepSaved.
                SlotAllocator ft = tester.frames.get(t);
                for (int d = 0; d < numDyn; d++) {
                    Slot st = ft.slots.get(dynamicSlotIndices.get(d));
                    l2sStepClauses.add(ctx.mkImplies(saveNow, ctx.mkIff(saveAlive[d][t + 1], st.alive())));
                    l2sStepClauses.add(ctx.mkImplies(keepSaved, ctx.mkIff(saveAlive[d][t + 1], saveAlive[d][t])));
                    if (saveRef[d] != null) {
                        l2sStepClauses.add(ctx.mkImplies(tester.and2(saveNow, st.alive()),
                                ctx.mkEq(saveRef[d][t + 1], st.reference())));
                        l2sStepClauses.add(ctx.mkImplies(keepSaved, ctx.mkEq(saveRef[d][t + 1], saveRef[d][t])));
                    }
                }
                for (int j = 0; j < numLatches; j++) {
                    l2sStepClauses.add(ctx.mkImplies(saveNow, ctx.mkIff(saveLatch[j][t + 1], baseLatches.get(j)[t])));
                    l2sStepClauses.add(ctx.mkImplies(keepSaved, ctx.mkIff(saveLatch[j][t + 1], saveLatch[j][t])));
                }
                if (hasCapturedPrev) {
                    BoolExpr hpT = hasPrevExpr(t);
                    l2sStepClauses.add(ctx.mkImplies(saveNow, ctx.mkIff(saveHasPrev[t + 1], hpT)));
                    l2sStepClauses.add(ctx.mkImplies(keepSaved, ctx.mkIff(saveHasPrev[t + 1], saveHasPrev[t])));
                    SlotAllocator prevFrameT = prevFrameOrNull(t);
                    for (int d = 0; d < numDyn; d++) {
                        if (prevFrameT != null) {
                            Slot pt = prevFrameT.slots.get(dynamicSlotIndices.get(d));
                            l2sStepClauses.add(ctx.mkImplies(tester.and2(saveNow, hpT),
                                    ctx.mkIff(savePrevAlive[d][t + 1], pt.alive())));
                            if (savePrevRef[d] != null) {
                                l2sStepClauses.add(ctx.mkImplies(tester.and2(saveNow, tester.and2(hpT, pt.alive())),
                                        ctx.mkEq(savePrevRef[d][t + 1], pt.reference())));
                            }
                        }
                        l2sStepClauses.add(ctx.mkImplies(keepSaved, ctx.mkIff(savePrevAlive[d][t + 1], savePrevAlive[d][t])));
                        if (savePrevRef[d] != null) {
                            l2sStepClauses.add(ctx.mkImplies(keepSaved, ctx.mkEq(savePrevRef[d][t + 1], savePrevRef[d][t])));
                        }
                    }
                }

                // Accumulate every Büchi fairness obligation strictly inside the saved cycle [loop .. L].
                for (int r = 0; r < numFair; r++) {
                    BoolExpr frt = fairSignals.get(r)[t];
                    l2sStepClauses.add(ctx.mkImplies(saveNow, ctx.mkIff(seenFair[r][t + 1], frt)));
                    l2sStepClauses.add(ctx.mkImplies(keepSaved,
                            ctx.mkIff(seenFair[r][t + 1], tester.or2(seenFair[r][t], frt))));
                }
            }

            // Safety bad predicate BadLasso[t]: loop closed back to savedState /\ seenViol /\ all seenFair.
            badLasso = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) {
                List<BoolExpr> parts = new ArrayList<>();
                parts.add(saved[t]);
                parts.add(seenViol[t]);
                for (int r = 0; r < numFair; r++) parts.add(seenFair[r][t]);

                SlotAllocator ft = tester.frames.get(t);
                for (int d = 0; d < numDyn; d++) {
                    Slot st = ft.slots.get(dynamicSlotIndices.get(d));
                    parts.add(ctx.mkIff(st.alive(), saveAlive[d][t]));
                    if (saveRef[d] != null) {
                        parts.add(ctx.mkImplies(st.alive(), ctx.mkEq(st.reference(), saveRef[d][t])));
                    }
                }
                for (int j = 0; j < numLatches; j++) {
                    parts.add(ctx.mkIff(baseLatches.get(j)[t], saveLatch[j][t]));
                }
                if (hasCapturedPrev) {
                    BoolExpr hpT = hasPrevExpr(t);
                    parts.add(ctx.mkIff(hpT, saveHasPrev[t]));
                    SlotAllocator prevFrameT = prevFrameOrNull(t);
                    if (prevFrameT != null) {
                        for (int d = 0; d < numDyn; d++) {
                            Slot pt = prevFrameT.slots.get(dynamicSlotIndices.get(d));
                            parts.add(ctx.mkImplies(hpT, ctx.mkIff(pt.alive(), savePrevAlive[d][t])));
                            if (savePrevRef[d] != null) {
                                parts.add(ctx.mkImplies(tester.and2(hpT, pt.alive()),
                                        ctx.mkEq(pt.reference(), savePrevRef[d][t])));
                            }
                        }
                    }
                }
                badLasso[t] = tester.all(parts);
            }

            if (strengthen) {
                applyStrengthening(first, assertion, checkDefined,
                        slotBounds, houdiniLemmas, provedDefined, provedTruth, forSpacer);
            }
        }

        /**
         * Implements {@code l2sSystemStrengthened} ({@code clafer-semantics}
         * {@code TransitionSystem} / {@code ModelVerification}): constrains BOTH {@code cur}
         * states ({@code ts.restrict L}) AND frozen loop-entry snapshots ({@code l2sSavedOk},
         * guarded by {@code saved[t]}), plus captured-previous frames when active, using only
         * observable-state-invariant ({@code FairObsCongruence}-preserving) state-local lemmas.
         */
        private void applyStrengthening(SlotAllocator first, Ir.Assertion targetAssertion,
                boolean checkDefined, List<SlotBound> slotBounds, List<LemmaTemplate> houdiniLemmas,
                List<Ir.Assertion> provedDefined, List<Ir.Assertion> provedTruth, boolean forSpacer) {
            int numDyn = dynamicSlotIndices.size();
            SlotState[] curStates = new SlotState[horizon + 1];
            SlotState[] savedStates = new SlotState[horizon + 1];
            SlotState[] savePrevStates = hasCapturedPrev ? new SlotState[horizon + 1] : null;
            for (int t = 0; t <= horizon; t++) {
                curStates[t] = SlotState.of(tester.frames.get(t));
                savedStates[t] = savedSlotState(t);
                if (hasCapturedPrev) savePrevStates[t] = savePrevSlotState(t);
            }
            SlotState prev0State = (hasCapturedPrev && !tester.anchoredAtInit)
                    ? SlotState.of(tester.ensurePrevFrame0()) : null;
            BoolExpr hp0 = (hasCapturedPrev && !tester.anchoredAtInit) ? tester.ensureHasPrev0() : null;

            // 1. Structural live target-extent invariant for OBJECT reference slots on `saved` / `savePrev`
            //    (StructuralEncoder already constrains `cur` and `prevFrame0`; dead references stay unguarded).
            for (int i = 0; i < first.slots.size(); i++) {
                Slot s = first.slots.get(i);
                if (s.reference() == null || s.kind() != Kind.OBJECT) continue;
                Ir.RefDecl refDecl = first.reference(s.declaration());
                if (refDecl == null) continue;
                Ir.ClaferDecl targetDecl = first.declarations.get(refDecl.target().text());
                if (targetDecl == null) continue;
                List<Slot> targets = first.extent(targetDecl);
                if (slotToDyn[i] < 0) {
                    boolean anyDynTarget = false;
                    for (Slot target : targets) {
                        if (slotToDyn[target.id() - 1] >= 0) { anyDynTarget = true; break; }
                    }
                    if (!anyDynTarget) continue;
                }
                for (int t = 0; t <= horizon; t++) {
                    BoolExpr sAlive = savedStates[t].alive(i);
                    Expr<?> sRef = savedStates[t].reference(i);
                    List<BoolExpr> choices = new ArrayList<>(targets.size());
                    for (Slot target : targets) {
                        choices.add(tester.and2(savedStates[t].alive(target.id() - 1),
                                ctx.mkEq(sRef, ctx.mkInt(target.id()))));
                    }
                    addStateInvariant(t, ctx.mkImplies(tester.and2(saved[t], sAlive), tester.any(choices)));
                    if (hasCapturedPrev) {
                        BoolExpr spAlive = savePrevStates[t].alive(i);
                        Expr<?> spRef = savePrevStates[t].reference(i);
                        List<BoolExpr> prevChoices = new ArrayList<>(targets.size());
                        for (Slot target : targets) {
                            prevChoices.add(tester.and2(savePrevStates[t].alive(target.id() - 1),
                                    ctx.mkEq(spRef, ctx.mkInt(target.id()))));
                        }
                        addStateInvariant(t, ctx.mkImplies(
                                tester.and2(saveHasPrev[t], spAlive), tester.any(prevChoices)));
                    }
                }
            }

            // 2. Proved 1-inductive (and explicit low/high) per-slot numeric bounds on `cur` AND `saved`.
            for (SlotBound bound : slotBounds) {
                boolean isDyn = slotToDyn[bound.slotIdx()] >= 0;
                if (!isDyn) {
                    BoolExpr cur0 = bound.instantiate(ctx, curStates[0]);
                    if (!bound.explicitOnCur()) {
                        addStateInvariant(0, cur0);
                    } else if (!cur0.isTrue()) {
                        l2sStrengthenedAt0.add(cur0);
                    }
                    continue;
                }
                for (int t = 0; t <= horizon; t++) {
                    BoolExpr curExpr = bound.instantiate(ctx, curStates[t]);
                    if (!bound.explicitOnCur()) {
                        addStateInvariant(t, curExpr);
                    } else if (t == 0 && !curExpr.isTrue()) {
                        l2sStrengthenedAt0.add(curExpr);
                    }
                    addStateInvariant(t, ctx.mkImplies(saved[t], bound.instantiate(ctx, savedStates[t])));
                }
                if (hasCapturedPrev) {
                    if (prev0State != null) {
                        BoolExpr prevExpr = ctx.mkImplies(hp0, bound.instantiate(ctx, prev0State));
                        if (!bound.explicitOnCur()) {
                            addStateInvariant(0, prevExpr);
                        } else if (!prevExpr.isTrue()) {
                            l2sStrengthenedAt0.add(prevExpr);
                        }
                    }
                    for (int t = 0; t <= horizon; t++) {
                        addStateInvariant(t, ctx.mkImplies(saveHasPrev[t], bound.instantiate(ctx, savePrevStates[t])));
                    }
                }
            }

            // 3. Houdini 1-inductive state-local LemmaTemplates (live-guarded / presence-only) on `cur` AND `saved`.
            for (LemmaTemplate lemma : houdiniLemmas) {
                BoolExpr cur0 = lemma.instantiate(ctx, curStates[0]);
                if (cur0.isTrue()) continue;
                if (forSpacer && !SpacerChcChecker.isFormulaEligible(cur0)) continue;
                BoolExpr saved0 = lemma.instantiate(ctx, savedStates[0]);
                if (saved0.equals(cur0)) {
                    addStateInvariant(0, cur0);
                    continue;
                }
                for (int t = 0; t <= horizon; t++) {
                    BoolExpr curT = t == 0 ? cur0 : lemma.instantiate(ctx, curStates[t]);
                    BoolExpr savedT = t == 0 ? saved0 : lemma.instantiate(ctx, savedStates[t]);
                    addStateInvariant(t, curT);
                    addStateInvariant(t, ctx.mkImplies(saved[t], savedT));
                }
                if (hasCapturedPrev) {
                    if (prev0State != null) {
                        addStateInvariant(0, ctx.mkImplies(hp0, lemma.instantiate(ctx, prev0State)));
                    }
                    for (int t = 0; t <= horizon; t++) {
                        addStateInvariant(t, ctx.mkImplies(saveHasPrev[t], lemma.instantiate(ctx, savePrevStates[t])));
                    }
                }
            }

            // 4. Already-proved purely state-local safety assertions (definedness and truth),
            //    verified stateless (zero latches, not 1-step edge) and over frame-0 observable slots only.
            boolean hasAssertions = !provedDefined.isEmpty() || (!checkDefined && !provedTruth.isEmpty());
            if (!hasAssertions) return;

            Set<Expr<?>> frame0SlotVars = new HashSet<>(first.slots.size() * 2);
            for (Slot s : first.slots) {
                frame0SlotVars.add(s.alive());
                if (s.reference() != null) frame0SlotVars.add(s.reference());
            }

            List<Expr<?>> dynFromList = new ArrayList<>(numDyn * 2);
            for (int d = 0; d < numDyn; d++) {
                Slot s = first.slots.get(dynamicSlotIndices.get(d));
                dynFromList.add(s.alive());
                if (s.reference() != null) dynFromList.add(s.reference());
            }
            Expr<?>[] dynFrom = dynFromList.toArray(Expr<?>[]::new);
            Expr<?>[][] savedTo = new Expr<?>[horizon + 1][dynFrom.length];
            Expr<?>[][] savePrevTo = hasCapturedPrev ? new Expr<?>[horizon + 1][dynFrom.length] : null;
            for (int t = 0; t <= horizon; t++) {
                int pos = 0;
                for (int d = 0; d < numDyn; d++) {
                    savedTo[t][pos] = saveAlive[d][t];
                    if (hasCapturedPrev) savePrevTo[t][pos] = savePrevAlive[d][t];
                    pos++;
                    if (saveRef[d] != null) {
                        savedTo[t][pos] = saveRef[d][t];
                        if (hasCapturedPrev) savePrevTo[t][pos] = savePrevRef[d][t];
                        pos++;
                    }
                }
            }
            Expr<?>[] prev0To = null;
            if (prev0State != null) {
                SlotAllocator prev0 = tester.ensurePrevFrame0();
                prev0To = new Expr<?>[dynFrom.length];
                int pos = 0;
                for (int d = 0; d < numDyn; d++) {
                    Slot ps = prev0.slots.get(dynamicSlotIndices.get(d));
                    prev0To[pos++] = ps.alive();
                    if (saveRef[d] != null) prev0To[pos++] = ps.reference();
                }
            }

            SafetyAssertionCompiler compiler = new SafetyAssertionCompiler(tester);
            Map<Ir.Assertion, CompiledAssertion> cache = new IdentityHashMap<>();
            List<Monitor> stateLocalMonitors = new ArrayList<>();
            for (Ir.Assertion a : provedDefined) {
                if (checkDefined && a == targetAssertion) continue;
                CompiledAssertion ca = compileSafe(compiler, cache, a);
                if (ca != null && isStatelessMonitor(ca.defined())) stateLocalMonitors.add(ca.defined());
            }
            if (!checkDefined) {
                for (Ir.Assertion a : provedTruth) {
                    if (a == targetAssertion) continue;
                    CompiledAssertion ca = compileSafe(compiler, cache, a);
                    if (ca != null && isStatelessMonitor(ca.truth())) stateLocalMonitors.add(ca.truth());
                }
            }

            Set<BoolExpr> seenH0 = new HashSet<>(stateLocalMonitors.size());
            for (Monitor m : stateLocalMonitors) {
                BoolExpr h0 = m.holds()[0];
                if (h0.isTrue() || !seenH0.add(h0)) continue;
                if (!usesOnlyAllowedConsts(h0, frame0SlotVars)) continue;
                if (forSpacer && !SpacerChcChecker.isFormulaEligible(h0)) continue;

                BoolExpr saved0 = dynFrom.length > 0 ? (BoolExpr) h0.substitute(dynFrom, savedTo[0]) : h0;
                if (saved0.equals(h0)) {
                    addStateInvariant(0, h0);
                    continue;
                }
                for (int t = 0; t <= horizon; t++) {
                    addStateInvariant(t, m.holds()[t]);
                    BoolExpr savedH = t == 0 ? saved0 : (BoolExpr) h0.substitute(dynFrom, savedTo[t]);
                    addStateInvariant(t, ctx.mkImplies(saved[t], savedH));
                }
                if (hasCapturedPrev) {
                    if (prev0To != null) {
                        BoolExpr prevH = (BoolExpr) h0.substitute(dynFrom, prev0To);
                        addStateInvariant(0, ctx.mkImplies(hp0, prevH));
                    }
                    for (int t = 0; t <= horizon; t++) {
                        BoolExpr savePrevH = (BoolExpr) h0.substitute(dynFrom, savePrevTo[t]);
                        addStateInvariant(t, ctx.mkImplies(saveHasPrev[t], savePrevH));
                    }
                }
            }
        }

        private void addStateInvariant(int t, BoolExpr clause) {
            if (clause.isTrue()) return;
            l2sStateClauses.add(clause);
            if (t == 0) l2sStrengthenedAt0.add(clause);
        }

        private SlotState savedSlotState(int t) {
            SlotAllocator first = tester.frames.getFirst();
            return new SlotState() {
                @Override public BoolExpr alive(int slotIndex) {
                    int d = slotToDyn[slotIndex];
                    return d >= 0 ? saveAlive[d][t] : first.slots.get(slotIndex).alive();
                }
                @Override public Expr<?> reference(int slotIndex) {
                    int d = slotToDyn[slotIndex];
                    if (d >= 0) return saveRef[d] == null ? null : saveRef[d][t];
                    return first.slots.get(slotIndex).reference();
                }
            };
        }

        private SlotState savePrevSlotState(int t) {
            SlotAllocator first = tester.frames.getFirst();
            return new SlotState() {
                @Override public BoolExpr alive(int slotIndex) {
                    int d = slotToDyn[slotIndex];
                    return d >= 0 ? savePrevAlive[d][t] : first.slots.get(slotIndex).alive();
                }
                @Override public Expr<?> reference(int slotIndex) {
                    int d = slotToDyn[slotIndex];
                    if (d >= 0) return savePrevRef[d] == null ? null : savePrevRef[d][t];
                    return first.slots.get(slotIndex).reference();
                }
            };
        }

        private static CompiledAssertion compileSafe(SafetyAssertionCompiler compiler,
                Map<Ir.Assertion, CompiledAssertion> cache, Ir.Assertion a) {
            if (cache.containsKey(a)) return cache.get(a);
            try {
                CompiledAssertion compiled = compiler.compile(a);
                cache.put(a, compiled);
                return compiled;
            } catch (UnsupportedModel e) {
                cache.put(a, null);
                return null;
            }
        }

        private static boolean isStatelessMonitor(Monitor m) {
            return m != null
                    && m.latches().isEmpty()
                    && !m.oneStepEdge()
                    && m.initClauses().isEmpty()
                    && m.stateClauses().isEmpty()
                    && m.stepClauses().isEmpty();
        }

        private static boolean usesOnlyAllowedConsts(Expr<?> root, Set<Expr<?>> allowedConsts) {
            Set<Expr<?>> visited = new HashSet<>();
            Deque<Expr<?>> stack = new ArrayDeque<>();
            stack.push(root);
            while (!stack.isEmpty()) {
                Expr<?> e = stack.pop();
                if (!visited.add(e)) continue;
                if (e.isQuantifier()) return false;
                if (e.isApp()) {
                    FuncDecl<?> decl = e.getFuncDecl();
                    if (decl.getDeclKind() == Z3_decl_kind.Z3_OP_UNINTERPRETED) {
                        if (e.getNumArgs() > 0 || !allowedConsts.contains(e)) return false;
                    }
                    for (Expr<?> arg : e.getArgs()) stack.push(arg);
                }
            }
            return true;
        }

        void assertInto(Solver solver) {
            tester.assertModel(solver);
            if (tester.anchoredAtInit) for (BoolExpr c : l2sInitClauses) solver.add(c);
            for (BoolExpr c : l2sStateClauses) solver.add(c);
            for (BoolExpr c : l2sStepClauses) solver.add(c);
        }

        BoolExpr simplePath(int lastIndex) {
            List<BoolExpr> neqs = new ArrayList<>();
            for (int i = 0; i < lastIndex; i++) {
                for (int j = i + 1; j <= lastIndex; j++) {
                    neqs.add(tester.not1(sameL2SState(i, j)));
                }
            }
            return tester.all(neqs);
        }

        private BoolExpr sameL2SState(int i, int j) {
            List<BoolExpr> eqs = new ArrayList<>();
            eqs.add(tester.sameObservableState(i, j, List.of()));
            eqs.add(ctx.mkIff(saved[i], saved[j]));
            eqs.add(ctx.mkIff(seenViol[i], seenViol[j]));
            for (BoolExpr[] sf : seenFair) eqs.add(ctx.mkIff(sf[i], sf[j]));
            for (int d = 0; d < saveAlive.length; d++) {
                eqs.add(ctx.mkIff(saveAlive[d][i], saveAlive[d][j]));
                if (saveRef[d] != null) eqs.add(ctx.mkEq(saveRef[d][i], saveRef[d][j]));
            }
            for (BoolExpr[] sl : saveLatch) eqs.add(ctx.mkIff(sl[i], sl[j]));
            if (hasCapturedPrev) {
                eqs.add(ctx.mkIff(saveHasPrev[i], saveHasPrev[j]));
                for (int d = 0; d < savePrevAlive.length; d++) {
                    eqs.add(ctx.mkIff(savePrevAlive[d][i], savePrevAlive[d][j]));
                    if (savePrevRef[d] != null) eqs.add(ctx.mkEq(savePrevRef[d][i], savePrevRef[d][j]));
                }
            }
            return tester.all(eqs);
        }

        void appendL2SStateVars(List<Expr<?>> vars0, List<Expr<?>> vars1) {
            vars0.add(saved[0]); vars1.add(saved[1]);
            vars0.add(seenViol[0]); vars1.add(seenViol[1]);
            for (BoolExpr[] sf : seenFair) { vars0.add(sf[0]); vars1.add(sf[1]); }
            for (int d = 0; d < saveAlive.length; d++) {
                vars0.add(saveAlive[d][0]); vars1.add(saveAlive[d][1]);
                if (saveRef[d] != null) { vars0.add(saveRef[d][0]); vars1.add(saveRef[d][1]); }
            }
            for (BoolExpr[] sl : saveLatch) { vars0.add(sl[0]); vars1.add(sl[1]); }
            if (hasCapturedPrev) {
                vars0.add(saveHasPrev[0]); vars1.add(saveHasPrev[1]);
                for (int d = 0; d < savePrevAlive.length; d++) {
                    vars0.add(savePrevAlive[d][0]); vars1.add(savePrevAlive[d][1]);
                    if (savePrevRef[d] != null) { vars0.add(savePrevRef[d][0]); vars1.add(savePrevRef[d][1]); }
                }
            }
        }

        Solution.Trace decodeFairLasso(Model model, int hitStep, Sugarer.Naming naming) {
            int loop = 0;
            for (int t = 0; t < hitStep; t++) {
                if (model.eval(saved[t], true).isFalse() && model.eval(saved[t + 1], true).isTrue()) {
                    loop = t;
                    break;
                }
            }
            List<ClaferModel> rawStates = tester.decodePrefix(model, hitStep - 1);
            return new Solution.Trace(Sugarer.sugarStates(naming, rawStates), loop);
        }

        private BoolExpr hasPrevExpr(int t) {
            if (t > 0) return ctx.mkTrue();
            return tester.anchoredAtInit ? ctx.mkFalse() : tester.ensureHasPrev0();
        }

        private SlotAllocator prevFrameOrNull(int t) {
            if (t > 0) return tester.frames.get(t - 1);
            return tester.anchoredAtInit ? null : tester.ensurePrevFrame0();
        }

        private BoolExpr[] freshBools(String prefix) {
            BoolExpr[] arr = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) arr[t] = ctx.mkBoolConst(prefix + "@" + t);
            return arr;
        }

        private Expr<?>[] freshRefs(String prefix, Sort sort) {
            Expr<?>[] arr = new Expr<?>[horizon + 1];
            for (int t = 0; t <= horizon; t++) arr[t] = ctx.mkConst(prefix + "@" + t, sort);
            return arr;
        }

        private static Expr<?> defaultValue(Context ctx, Slot s) {
            return switch (s.kind()) {
                case INTEGER, DECIMAL, OBJECT -> ctx.mkInt(0);
                case REAL -> ctx.mkReal(0);
                case DOUBLE -> ctx.mkFP(0.0, ctx.mkFPSort64());
                case STRING -> ctx.mkString("");
                case BITVEC -> ctx.mkBV(0, s.bitWidth());
                case BOOLEAN -> ctx.mkFalse();
            };
        }
    }
}
