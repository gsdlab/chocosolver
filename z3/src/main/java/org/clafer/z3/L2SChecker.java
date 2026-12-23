package org.clafer.z3;

import com.microsoft.z3.*;
import com.microsoft.z3.enumerations.Z3_decl_kind;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;
import org.clafer.z3.TemporalTester.FramePair;

/**
 * Full-LTL liveness-to-safety (Biere {@code l2s}, FMICS 2002) verifier over Clafer's exact
 * fair Pnueli–Zaks temporal testers ({@link TemporalTester#fairnessSignals()}).
 *
 * <p>Implements the Phase 0 soundness boundary ({@code finite_l2s_sound} vs.
 * {@code l2s_unsound_on_infinite_state} in {@code clafer-semantics}):
 * <ul>
 *   <li><b>Finite-state models</b> (all slots are object/boolean, or discrete {@code integer}/
 *       {@code decimal} slots proved bounded by explicit endpoints or 1-inductive bounds —
 *       never {@code real}, {@code double}, {@code string}, or unbounded integers): proves full
 *       LTL assertions ({@code F}, {@code U}, {@code G F}, {@code F G}, {@code -->>}, arbitrary
 *       Boolean/quantifier combinations) and fairness-dependent safety properties by proving
 *       {@code ~BadLasso} via {@code l2s} k-induction with {@code SimplePath} and Z3 Spacer CHC,
 *       or certifies a fair infinite lasso counterexample whenever {@code BadLasso} is reachable.</li>
 *   <li><b>Infinite-state models:</b> NEVER uses {@code l2s} to claim {@code PROVED}
 *       (except via {@code NoInitPath} when no infinite run exists at all); uses {@code l2s}
 *       bounded search strictly to discover and certify genuine fair lasso counterexamples.</li>
 * </ul>
 */
final class L2SChecker {
    enum Outcome { PROVED, VACUOUS_NO_RUN, CERTIFIED_FAIL, INCONCLUSIVE }

    record Result(Outcome outcome, int depth, Solution.Trace certifiedTrace, String detail) {}

    private static final int DEFAULT_SPACER_TIMEOUT_MS = 5000;
    private static final int PRE_SPACER_K_CAP = 6;

    private final ToIr.Result source;
    private final Ir.Model core;
    private final GuardedLowering lowering;
    private final Z3Options options;
    private final BigInteger low;
    private final BigInteger high;
    private final Sugarer.Naming naming;
    private Boolean cachedFiniteState;

    L2SChecker(ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            Z3Options options, BigInteger low, BigInteger high, Sugarer.Naming naming) {
        this.source = source;
        this.core = core;
        this.lowering = lowering;
        this.options = options;
        this.low = low;
        this.high = high;
        this.naming = naming;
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

            List<Integer> unboundedIntSlots = new ArrayList<>();
            List<Integer> decimalSlots = new ArrayList<>();
            for (int i = 0; i < f0.slots.size(); i++) {
                Slot s = f0.slots.get(i);
                if (s.reference() == null) continue;
                switch (s.kind()) {
                    case OBJECT, BOOLEAN -> { /* finite candidate pool */ }
                    case INTEGER -> {
                        if (low == null || high == null) unboundedIntSlots.add(i);
                    }
                    case DECIMAL -> decimalSlots.add(i);
                    case REAL, DOUBLE, STRING -> { return false; }
                }
            }
            if (unboundedIntSlots.isEmpty() && decimalSlots.isEmpty()) return true;

            // Collect concrete literal min/max bounds for discrete integer / scaled-decimal slots.
            BigInteger[] intRange = new BigInteger[]{BigInteger.ZERO, BigInteger.ZERO};
            BigInteger[] decRange = new BigInteger[]{BigInteger.ZERO, BigInteger.ZERO};
            collectNumericLiteralRanges(core, Math.toIntExact(digits), intRange, decRange);

            BigInteger intLo = low != null ? low : intRange[0];
            BigInteger intHi = high != null ? high : intRange[1];
            BigInteger decLo = decRange[0];
            BigInteger decHi = decRange[1];

            // Verify the simultaneous box bound holds at Base(0) AND is 1-inductive at Step(1).
            Solver initSolver = newSolver(ctx);
            probe.assertModel(initSolver);
            BoolExpr box0 = boxBound(ctx, f0, unboundedIntSlots, intLo, intHi, decimalSlots, decLo, decHi);
            initSolver.add(probe.not1(box0));
            if (checkSat(initSolver)) return false;

            TemporalTester step = new TemporalTester(ctx, source, core, lowering, numeric, options, 1, false, low, high);
            Solver stepSolver = newSolver(ctx);
            step.assertModel(stepSolver);
            BoolExpr stepBox0 = boxBound(ctx, step.frames.get(0), unboundedIntSlots, intLo, intHi, decimalSlots, decLo, decHi);
            BoolExpr stepBox1 = boxBound(ctx, step.frames.get(1), unboundedIntSlots, intLo, intHi, decimalSlots, decLo, decHi);
            stepSolver.add(stepBox0);
            stepSolver.add(step.not1(stepBox1));
            return !checkSat(stepSolver);
        } catch (UnsupportedModel | Z3Backend.Inconclusive | Z3Exception e) {
            return false;
        }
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

    private static void collectNumericLiteralRanges(Ir.Node node, int decimalDigits,
            BigInteger[] intRange, BigInteger[] decRange) {
        if (node instanceof Ir.IntLit lit) {
            BigInteger v = BigInteger.valueOf(lit.value());
            if (v.compareTo(intRange[0]) < 0) intRange[0] = v;
            if (v.compareTo(intRange[1]) > 0) intRange[1] = v;
            BigInteger scaled = BigDecimal.valueOf(lit.value()).movePointRight(decimalDigits).toBigIntegerExact();
            if (scaled.compareTo(decRange[0]) < 0) decRange[0] = scaled;
            if (scaled.compareTo(decRange[1]) > 0) decRange[1] = scaled;
        } else if (node instanceof Ir.DecimalLit lit) {
            BigInteger scaled = new BigDecimal(lit.text()).movePointRight(decimalDigits).toBigIntegerExact();
            if (scaled.compareTo(decRange[0]) < 0) decRange[0] = scaled;
            if (scaled.compareTo(decRange[1]) > 0) decRange[1] = scaled;
        } else if (node instanceof Ir.Unary u && u.op() == Ir.UnaryOp.MINUS) {
            if (u.arg() instanceof Ir.IntLit lit) {
                BigInteger v = BigInteger.valueOf(lit.value()).negate();
                if (v.compareTo(intRange[0]) < 0) intRange[0] = v;
                if (v.compareTo(intRange[1]) > 0) intRange[1] = v;
            } else if (u.arg() instanceof Ir.DecimalLit lit) {
                BigInteger scaled = new BigDecimal(lit.text()).movePointRight(decimalDigits).toBigIntegerExact().negate();
                if (scaled.compareTo(decRange[0]) < 0) decRange[0] = scaled;
                if (scaled.compareTo(decRange[1]) > 0) decRange[1] = scaled;
            }
        }
        for (Ir.Node child : Core.children(node)) collectNumericLiteralRanges(child, decimalDigits, intRange, decRange);
    }

    /**
     * Checks {@code assertion}'s {@code defined} (if {@code checkDefined}) or {@code truth}
     * property under exact Büchi fairness via Biere {@code l2s}.
     *
     * <p>If {@code !isProvablyFiniteState()}, only fair-lasso counterexample search (and
     * {@code NoInitPath} emptiness detection) is permitted; proofs via {@code l2s} are strictly
     * gated to provably finite-state models.
     */
    Result check(Ir.Assertion assertion, boolean checkDefined, int maxDepth) {
        if (maxDepth < 1) throw new IllegalArgumentException("maxDepth must be at least 1");
        boolean finite = isProvablyFiniteState();
        int spacerTriggerK = Math.min(maxDepth, PRE_SPACER_K_CAP);

        try {
            // 1. Check NoInitPath(0) before entering l2s loop.
            try (Context ctx = new Context()) {
                L2SProduct p0 = buildProduct(ctx, assertion, checkDefined, 0, true);
                Solver s0 = newSolver(ctx);
                p0.assertInto(s0);
                if (!checkSat(s0)) {
                    return new Result(Outcome.VACUOUS_NO_RUN, 0, null,
                            "model has no infinite trace (NoInitPath at horizon 0)");
                }
            }

            // 2. Iteratively run l2s Base(k) (always sound for certifying fair lassos) and,
            //    ONLY on provably finite-state models, l2s SimplePath Step(k) + Spacer CHC.
            for (int k = 1; k <= maxDepth; k++) {
                EncodingBudget.check();

                // 2a. Base(k): check NoInitPath(k) and search for a fair violating lasso of length <= k.
                try (Context ctx = new Context()) {
                    L2SProduct base = buildProduct(ctx, assertion, checkDefined, k, true);
                    Solver solver = newSolver(ctx);
                    base.assertInto(solver);
                    if (!checkSat(solver)) {
                        return new Result(Outcome.VACUOUS_NO_RUN, k, null,
                                "model has no infinite trace (NoInitPath at horizon " + k + ")");
                    }
                    List<BoolExpr> hits = new ArrayList<>(k);
                    for (int m = 1; m <= k; m++) hits.add(base.badLasso[m]);
                    solver.add(base.tester.any(hits));
                    if (checkSat(solver)) {
                        Model model = solver.getModel();
                        int hitStep = earliestTrue(model, base.badLasso, 1, k);
                        Solution.Trace certified = base.decodeFairLasso(model, hitStep, naming);
                        return new Result(Outcome.CERTIFIED_FAIL, hitStep - 1, certified,
                                "certified fair infinite lasso counterexample (l2s, cycle closed at step "
                                        + hitStep + ", loop=" + certified.loopState() + ")");
                    }
                }

                // 2b. Finite-state only: l2s Step(k) with SimplePath.
                if (finite) {
                    try (Context ctx = new Context()) {
                        L2SProduct step = buildProduct(ctx, assertion, checkDefined, k, false);
                        Solver solver = newSolver(ctx);
                        step.assertInto(solver);
                        solver.add(step.simplePath(k));
                        for (int t = 0; t < k; t++) solver.add(step.tester.not1(step.badLasso[t]));
                        solver.add(step.badLasso[k]);
                        if (!checkSat(solver)) {
                            return new Result(Outcome.PROVED, k, null,
                                    "proved by finite-state l2s k-induction (k=" + k + ")");
                        }
                    }

                    // 2c. Finite-state only: escalate to Spacer CHC on l2s product at spacerTriggerK
                    //     so long cycles prove in milliseconds without deep unrolling.
                    if (k == spacerTriggerK && tryProveBySpacer(assertion, checkDefined)) {
                        return new Result(Outcome.PROVED, k, null,
                                "proved by finite-state l2s Z3 Spacer CHC (IC3/PDR)");
                    }
                }
            }

            if (!finite) {
                return new Result(Outcome.INCONCLUSIVE, maxDepth, null,
                        "no fair lasso counterexample found within depth " + maxDepth
                                + "; l2s liveness proof requires a provably finite-state model");
            }
            return new Result(Outcome.INCONCLUSIVE, maxDepth, null,
                    "finite-state l2s reached depth " + maxDepth + " without proof or fair lasso");
        } catch (UnsupportedModel u) {
            return new Result(Outcome.INCONCLUSIVE, 0, null,
                    "unsupported construct for l2s verification: " + u.getMessage());
        } catch (Z3Backend.Inconclusive inc) {
            return new Result(Outcome.INCONCLUSIVE, 0, null, inc.getMessage());
        }
    }

    /**
     * Finite-state only: encodes {@link L2SProduct} at {@code horizon = 1, anchoredAtInit = false}
     * as Constrained Horn Clauses and runs Z3 Spacer to prove {@code ~BadLasso} invariant.
     */
    private boolean tryProveBySpacer(Ir.Assertion assertion, boolean checkDefined) {
        EncodingBudget.check();
        try (Context ctx = new Context()) {
            L2SProduct prod = buildProduct(ctx, assertion, checkDefined, 1, false);
            TemporalTester tester = prod.tester;
            if (!slotsEligibleForSpacer(tester.frames.getFirst())) return false;

            boolean hasCapturedPrev = tester.usesCapturedPrevious();
            if (hasCapturedPrev) tester.ensurePrevFrame0();

            List<Expr<?>> vars0 = new ArrayList<>();
            List<Expr<?>> vars1 = new ArrayList<>();
            List<BoolExpr> transEqs = new ArrayList<>();

            // 1. Base slots (static slots share the same constant across 0 and 1).
            SlotAllocator f0 = tester.frames.get(0);
            SlotAllocator f1 = tester.frames.get(1);
            for (int i = 0; i < f0.slots.size(); i++) {
                Slot s0 = f0.slots.get(i), s1 = f1.slots.get(i);
                vars0.add(s0.alive());
                vars1.add(s0.alive().equals(s1.alive()) ? s0.alive() : s1.alive());
                if (s0.reference() != null) {
                    vars0.add(s0.reference());
                    vars1.add(s0.reference().equals(s1.reference()) ? s0.reference() : s1.reference());
                }
            }

            // 2. Base model + assertion tester latches.
            for (BoolExpr[] latch : tester.allLatches()) {
                vars0.add(latch[0]);
                vars1.add(latch[1]);
            }

            // 3. Captured-previous 1-step Markov history.
            BoolExpr hp0 = null;
            if (hasCapturedPrev) {
                hp0 = tester.ensureHasPrev0();
                BoolExpr hp1 = ctx.mkBoolConst("l2sChcHasPrev@1");
                vars0.add(hp0);
                vars1.add(hp1);
                transEqs.add(hp1);
                SlotAllocator prev0 = tester.ensurePrevFrame0();
                for (int i = 0; i < prev0.slots.size(); i++) {
                    Slot ps0 = prev0.slots.get(i), cs0 = f0.slots.get(i);
                    if (ps0.alive().equals(cs0.alive()) && Objects.equals(ps0.reference(), cs0.reference())) continue;
                    vars0.add(ps0.alive());
                    vars1.add(cs0.alive());
                    if (ps0.reference() != null) {
                        vars0.add(ps0.reference());
                        vars1.add(cs0.reference());
                    }
                }
            }

            // 4. l2s monitor + shadow savedState variables.
            prod.appendL2SStateVars(vars0, vars1);

            List<BoolExpr> transClauses = new ArrayList<>();
            transClauses.addAll(tester.stateClauses());
            transClauses.addAll(tester.stepClauses());
            transClauses.addAll(tester.outClauses(0));
            transClauses.addAll(tester.outClauses(1));
            transClauses.addAll(prod.l2sStateClauses);
            transClauses.addAll(prod.l2sStepClauses);
            transClauses.addAll(transEqs);

            List<BoolExpr> initClauses = new ArrayList<>();
            initClauses.addAll(tester.initClauses());
            initClauses.addAll(prod.l2sInitClauses);
            if (hp0 != null) initClauses.add(tester.not1(hp0));
            initClauses.addAll(transClauses);

            BoolExpr initBody = tester.all(initClauses);
            BoolExpr transBody = tester.all(transClauses);
            BoolExpr bad0 = prod.badLasso[0];

            Set<Expr<?>> checked = new HashSet<>();
            if (!checkFormulaEligible(initBody, checked) || !checkFormulaEligible(transBody, checked)
                    || !checkFormulaEligible(bad0, checked)) {
                return false;
            }
            for (Expr<?> v : vars0) if (!checkFormulaEligible(v, checked)) return false;
            for (Expr<?> v : vars1) if (!checkFormulaEligible(v, checked)) return false;

            Sort[] sorts = new Sort[vars0.size()];
            for (int i = 0; i < vars0.size(); i++) sorts[i] = vars0.get(i).getSort();
            FuncDecl<BoolSort> inv = ctx.mkFuncDecl("L2SInv", sorts, ctx.mkBoolSort());
            FuncDecl<BoolSort> bad = ctx.mkFuncDecl("L2SBad", new Sort[0], ctx.mkBoolSort());

            Fixedpoint fp = ctx.mkFixedpoint();
            Params params = ctx.mkParams();
            params.add("engine", "spacer");
            params.add("spacer.global", true);
            long timeout = options.timeoutMillis() > 0 ? options.timeoutMillis() : DEFAULT_SPACER_TIMEOUT_MS;
            params.add("timeout", (int) Math.min(Integer.MAX_VALUE, timeout));
            if (options.resourceLimit() > 0) params.add("rlimit", options.resourceLimit());
            fp.setParameters(params);
            fp.registerRelation(inv);
            fp.registerRelation(bad);

            BoolExpr inv0 = (BoolExpr) inv.apply(vars0.toArray(Expr<?>[]::new));
            BoolExpr inv1 = (BoolExpr) inv.apply(vars1.toArray(Expr<?>[]::new));
            BoolExpr badApp = (BoolExpr) bad.apply();

            fp.addRule(quantifyRule(ctx, ctx.mkImplies(initBody, inv0), inv, bad), ctx.mkSymbol("l2s_init"));
            fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, transBody), inv1), inv, bad), ctx.mkSymbol("l2s_step"));
            fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, bad0), badApp), inv, bad), ctx.mkSymbol("l2s_bad"));

            EncodingBudget.check();
            return fp.query(badApp) == Status.UNSATISFIABLE;
        } catch (Z3Exception | UnsupportedModel | Z3Backend.Inconclusive e) {
            return false;
        }
    }

    private L2SProduct buildProduct(Context ctx, Ir.Assertion assertion, boolean checkDefined,
            int horizon, boolean anchoredAtInit) {
        NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
        TemporalTester tester = new TemporalTester(ctx, source, core, lowering, numeric, options, horizon, anchoredAtInit, low, high);
        return new L2SProduct(tester, assertion, checkDefined);
    }

    private Solver newSolver(Context ctx) {
        Solver solver = ctx.mkSolver();
        Params params = ctx.mkParams();
        params.add("timeout", options.timeoutMillis());
        params.add("rlimit", options.resourceLimit());
        solver.setParameters(params);
        return solver;
    }

    private boolean checkSat(Solver solver) {
        Status status = solver.check();
        String reason = solver.getReasonUnknown();
        if (status == Status.UNKNOWN && reason.toLowerCase(Locale.ROOT).contains("timeout")) {
            throw new Z3Backend.Inconclusive("UNKNOWN: " + reason + " (solver-check timeout=" + options.timeoutMillis()
                    + " ms). Raise --timeout (milliseconds) to allow more time per check.");
        }
        return Z3Backend.isSat(status, reason);
    }

    private static int earliestTrue(Model model, BoolExpr[] arr, int from, int to) {
        for (int t = from; t <= to; t++) {
            if (model.eval(arr[t], true).isTrue()) return t;
        }
        return to;
    }

    private static boolean slotsEligibleForSpacer(SlotAllocator f0) {
        for (Slot s : f0.slots) {
            if (s.reference() == null) continue;
            if (s.kind() == Kind.DOUBLE || s.kind() == Kind.STRING) return false;
        }
        return true;
    }

    private static boolean checkFormulaEligible(Expr<?> root, Set<Expr<?>> visited) {
        Deque<Expr<?>> stack = new ArrayDeque<>();
        stack.push(root);
        while (!stack.isEmpty()) {
            Expr<?> e = stack.pop();
            if (!visited.add(e)) continue;
            if (e.isQuantifier()) return false;
            Sort sort = e.getSort();
            if (!(sort instanceof BoolSort || sort instanceof IntSort || sort instanceof RealSort)) return false;
            if (e.isApp()) {
                FuncDecl<?> decl = e.getFuncDecl();
                if (decl.getDeclKind() == Z3_decl_kind.Z3_OP_UNINTERPRETED && e.getNumArgs() > 0) return false;
                for (Expr<?> arg : e.getArgs()) stack.push(arg);
            }
        }
        return true;
    }

    private static BoolExpr quantifyRule(Context ctx, BoolExpr rule,
            FuncDecl<BoolSort> inv, FuncDecl<BoolSort> bad) {
        LinkedHashSet<Expr<?>> constants = new LinkedHashSet<>();
        Set<Expr<?>> visited = new HashSet<>();
        Deque<Expr<?>> stack = new ArrayDeque<>();
        stack.push(rule);
        while (!stack.isEmpty()) {
            Expr<?> e = stack.pop();
            if (!visited.add(e)) continue;
            if (e.isApp()) {
                FuncDecl<?> decl = e.getFuncDecl();
                if (!decl.equals(inv) && !decl.equals(bad)
                        && decl.getDeclKind() == Z3_decl_kind.Z3_OP_UNINTERPRETED
                        && e.getNumArgs() == 0) {
                    constants.add(e);
                }
                for (Expr<?> arg : e.getArgs()) stack.push(arg);
            }
        }
        if (constants.isEmpty()) return rule;
        return ctx.mkForall(constants.toArray(Expr<?>[]::new), rule, 0, null, null, null, null);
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

        final List<BoolExpr> l2sInitClauses = new ArrayList<>();
        final List<BoolExpr> l2sStateClauses = new ArrayList<>();
        final List<BoolExpr> l2sStepClauses = new ArrayList<>();
        final BoolExpr[] badLasso;

        L2SProduct(TemporalTester tester, Ir.Assertion assertion, boolean checkDefined) {
            this.tester = tester;
            this.ctx = tester.ctx;
            this.horizon = tester.horizon;

            // Compile the assertion on the SAME TemporalTester so all its temporal testers
            // and exact Büchi fairness obligations join tester.allLatches() and tester.fairnessSignals().
            TemporalEncoding.Attached attached = TemporalEncoding.attached(assertion);
            SlotAllocator first = tester.frames.getFirst();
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
            BoolExpr[] viol = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) viol[t] = tester.any(violByFrame.get(t));

            this.hasCapturedPrev = tester.usesCapturedPrevious();
            if (hasCapturedPrev && !tester.anchoredAtInit) tester.ensurePrevFrame0();

            // Identify non-static slots (static slots are already constant across all frames).
            for (int i = 0; i < first.slots.size(); i++) {
                Slot s = first.slots.get(i);
                if (!first.staticIds.contains(s.id())) dynamicSlotIndices.add(i);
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
                        Expr<?> def = defaultValue(ctx, s.kind());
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
                            Expr<?> def = defaultValue(ctx, s.kind());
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

        private static Expr<?> defaultValue(Context ctx, Kind kind) {
            return switch (kind) {
                case INTEGER, DECIMAL, OBJECT -> ctx.mkInt(0);
                case REAL -> ctx.mkReal(0);
                case DOUBLE -> ctx.mkFP(0.0, ctx.mkFPSort64());
                case STRING -> ctx.mkString("");
                case BOOLEAN -> ctx.mkFalse();
            };
        }
    }
}
