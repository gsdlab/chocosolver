package org.clafer.z3;

import com.microsoft.z3.*;
import com.microsoft.z3.enumerations.Z3_decl_kind;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.z3.CandidateInvariantSynthesizer.LemmaTemplate;
import org.clafer.z3.SafetyAssertionCompiler.CompiledAssertion;
import org.clafer.z3.SafetyAssertionCompiler.Monitor;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;

/**
 * Constrained Horn Clause (CHC / IC3 / PDR) safety verifier powered by Z3's built-in
 * {@code Spacer} engine over the exact same 1-step {@link TemporalTester} and deterministic
 * {@link SafetyAssertionCompiler} monitor contract as {@link KInductionChecker}.
 *
 * <p>Encodes a single {@code TemporalTester(horizon = 1, anchoredAtInit = false)} as three Horn
 * clauses over the observable Markov state vector {@code V} (slots, T1 {@code everAlive} latches,
 * temporal-tester latches, monitor latches, and — when captured {@code previous} is present —
 * {@code hasPrev} plus the 1-step predecessor slot frame):
 * <ol>
 *   <li>{@code Init01(V0, V1, E) => Inv(V0)}</li>
 *   <li>{@code Inv(V0) /\ Trans(V0, V1, E) => Inv(V1)}</li>
 *   <li>{@code Inv(V0) /\ ~holds[0] => Bad} (plus {@code Inv(V0) /\ Trans /\ ~holds[1] => Bad}
 *       for 1-step relational edge monitors)</li>
 * </ol>
 *
 * <p>Soundness: {@code Status.UNSATISFIABLE} proves {@code Bad} is unreachable on every infinite
 * run of the Clafer model. {@code Status.SATISFIABLE} / {@code UNKNOWN} / unsupported theories
 * (e.g. IEEE floating-point or strings) never claim a proof or a certified counterexample.
 */
final class SpacerChcChecker {
    enum Outcome {
        /** Spacer proved {@code Bad} unreachable ({@code Status.UNSATISFIABLE}). */
        PROVED,
        /** Spacer found a CHC derivation of {@code Bad} ({@code Status.SATISFIABLE}). */
        REFUTED,
        /** Spacer hit its timeout, rlimit, or cancellation limit. */
        TIMEOUT,
        /** Model or formula is outside Spacer's supported fragment or returned non-timeout UNKNOWN. */
        UNSUPPORTED
    }

    private final ToIr.Result source;
    private final Ir.Model core;
    private final GuardedLowering lowering;
    private final Z3Options options;
    private final BigInteger low;
    private final BigInteger high;

    SpacerChcChecker(ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            Z3Options options, BigInteger low, BigInteger high) {
        this.source = source;
        this.core = core;
        this.lowering = lowering;
        this.options = options;
        this.low = low;
        this.high = high;
    }

    /**
     * Attempts to prove {@code assertion}'s {@code defined} (if {@code checkDefined}) or
     * {@code truth} property invariant over all infinite runs via Z3 Spacer CHC.
     *
     * @return {@code true} iff Spacer conclusively proved {@code Bad} unreachable ({@code UNSAT});
     *         {@code false} otherwise (SAT, UNKNOWN, unsupported theory, or timeout/rlimit)
     */
    boolean tryProve(Ir.Assertion assertion, boolean checkDefined,
            List<Ir.Assertion> provedDefinedAssertions, List<Ir.Assertion> provedTruthAssertions,
            List<LemmaTemplate> houdiniLemmas) {
        return tryProveStatus(assertion, checkDefined, provedDefinedAssertions, provedTruthAssertions, houdiniLemmas)
                == Outcome.PROVED;
    }

    /**
     * Attempts to prove {@code assertion}'s {@code defined} (if {@code checkDefined}) or
     * {@code truth} property invariant over all infinite runs via Z3 Spacer CHC, distinguishing
     * proof, refutation, resource timeout, and unsupported-theory fallback.
     */
    Outcome tryProveStatus(Ir.Assertion assertion, boolean checkDefined,
            List<Ir.Assertion> provedDefinedAssertions, List<Ir.Assertion> provedTruthAssertions,
            List<LemmaTemplate> houdiniLemmas) {
        EncodingBudget.check();
        try (Context ctx = new Context()) {
            NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
            TemporalTester tester = new TemporalTester(ctx, source, core, lowering, numeric, options, 1, false, low, high);

            SafetyAssertionCompiler compiler = new SafetyAssertionCompiler(tester);
            Map<Ir.Assertion, CompiledAssertion> cache = new IdentityHashMap<>();
            CompiledAssertion compiled = cache.computeIfAbsent(assertion, compiler::compile);
            Monitor target = checkDefined ? compiled.defined() : compiled.truth();
            if (target == null) return Outcome.UNSUPPORTED;

            List<Monitor> extraMonitors = new ArrayList<>();
            for (Ir.Assertion a : provedDefinedAssertions) {
                if (checkDefined && a == assertion) continue;
                CompiledAssertion lc = cache.computeIfAbsent(a, compiler::compile);
                if (lc.defined() != null) extraMonitors.add(lc.defined());
            }
            if (!checkDefined) {
                for (Ir.Assertion a : provedTruthAssertions) {
                    if (a == assertion) continue;
                    CompiledAssertion lc = cache.computeIfAbsent(a, compiler::compile);
                    if (lc.truth() != null) extraMonitors.add(lc.truth());
                }
            }

            List<Expr<?>> extraVars0 = new ArrayList<>();
            List<Expr<?>> extraVars1 = new ArrayList<>();
            for (BoolExpr[] latch : target.latches()) {
                extraVars0.add(latch[0]);
                extraVars1.add(latch[1]);
            }
            for (Monitor em : extraMonitors) {
                for (BoolExpr[] latch : em.latches()) {
                    extraVars0.add(latch[0]);
                    extraVars1.add(latch[1]);
                }
            }

            List<BoolExpr> extraInit = new ArrayList<>(target.initClauses());
            for (Monitor em : extraMonitors) extraInit.addAll(em.initClauses());

            SlotAllocator f0 = tester.frames.get(0);
            SlotAllocator f1 = tester.frames.get(1);
            List<BoolExpr> extraTrans = new ArrayList<>();
            extraTrans.addAll(target.stateClauses());
            extraTrans.addAll(target.stepClauses());
            for (Monitor em : extraMonitors) {
                extraTrans.addAll(em.stateClauses());
                extraTrans.addAll(em.stepClauses());
                extraTrans.add(em.holds()[0]);
                extraTrans.add(em.holds()[1]);
            }
            for (LemmaTemplate lemma : houdiniLemmas) {
                extraTrans.add(lemma.instantiate(ctx, f0));
                extraTrans.add(lemma.instantiate(ctx, f1));
            }

            BoolExpr bad0 = tester.not1(target.holds()[0]);
            BoolExpr bad1 = target.oneStepEdge() ? tester.not1(target.holds()[1]) : null;
            return solveReachabilityStatus(tester, extraVars0, extraVars1, extraInit, extraTrans, bad0, bad1, "", options);
        } catch (Z3Exception | UnsupportedModel e) {
            EncodingBudget.check();
            return Outcome.UNSUPPORTED;
        }
    }

    /**
     * Shared CHC/Spacer reachability solver used by both {@link SpacerChcChecker} and
     * {@link L2SChecker}. Encodes {@code tester} (at {@code horizon = 1, anchoredAtInit = false})
     * plus the caller's auxiliary state variables and clauses as Horn rules and returns
     * {@code true} iff Z3 Spacer proves {@code Bad} unreachable ({@code UNSAT}).
     * Propagates {@link Z3Backend.Inconclusive} when {@link EncodingBudget} expires.
     */
    static boolean solveReachability(
            TemporalTester tester,
            List<Expr<?>> extraVars0,
            List<Expr<?>> extraVars1,
            List<BoolExpr> extraInit,
            List<BoolExpr> extraTrans,
            BoolExpr bad0,
            BoolExpr bad1,
            String prefix,
            Z3Options options) {
        return solveReachabilityStatus(tester, extraVars0, extraVars1, extraInit, extraTrans,
                bad0, bad1, prefix, options) == Outcome.PROVED;
    }

    static Outcome solveReachabilityStatus(
            TemporalTester tester,
            List<Expr<?>> extraVars0,
            List<Expr<?>> extraVars1,
            List<BoolExpr> extraInit,
            List<BoolExpr> extraTrans,
            BoolExpr bad0,
            BoolExpr bad1,
            String prefix,
            Z3Options options) {
        Context ctx = tester.ctx;
        if (!slotsEligibleForSpacer(tester.frames.getFirst())) return Outcome.UNSUPPORTED;

        boolean hasCapturedPrev = tester.usesCapturedPrevious();
        if (hasCapturedPrev) tester.ensurePrevFrame0();

        List<Expr<?>> vars0 = new ArrayList<>();
        List<Expr<?>> vars1 = new ArrayList<>();
        List<BoolExpr> transEqs = new ArrayList<>();

        // 1. Base slots (static slots share the same constant across frames 0 and 1).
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

        // 2. Registered model and assertion temporal-tester latches.
        for (BoolExpr[] latch : tester.allLatches()) {
            vars0.add(latch[0]);
            vars1.add(latch[1]);
        }

        // 3. Captured-previous 1-step Markov history (hasPrev, prevSlots).
        BoolExpr hp0 = null;
        if (hasCapturedPrev) {
            hp0 = tester.ensureHasPrev0();
            BoolExpr hp1 = ctx.mkBoolConst(prefix + "chcHasPrev@1");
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

        // 4. Caller-supplied auxiliary state variables (safety monitors or l2s shadow state).
        vars0.addAll(extraVars0);
        vars1.addAll(extraVars1);

        List<BoolExpr> transClauses = new ArrayList<>();
        transClauses.addAll(tester.stateClauses());
        transClauses.addAll(tester.stepClauses());
        transClauses.addAll(tester.outClauses(0));
        transClauses.addAll(tester.outClauses(1));
        transClauses.addAll(extraTrans);
        transClauses.addAll(transEqs);

        List<BoolExpr> initClauses = new ArrayList<>();
        initClauses.addAll(tester.initClauses());
        initClauses.addAll(extraInit);
        if (hp0 != null) initClauses.add(tester.not1(hp0));
        initClauses.addAll(transClauses);

        BoolExpr initBody = tester.all(initClauses);
        BoolExpr transBody = tester.all(transClauses);

        // Validate every clause stays strictly within Spacer's supported Bool/Int/Real fragment.
        Set<Expr<?>> checked = new HashSet<>();
        if (!checkFormulaEligible(initBody, checked) || !checkFormulaEligible(transBody, checked)
                || !checkFormulaEligible(bad0, checked)
                || (bad1 != null && !checkFormulaEligible(bad1, checked))) {
            return Outcome.UNSUPPORTED;
        }
        for (Expr<?> v : vars0) if (!checkFormulaEligible(v, checked)) return Outcome.UNSUPPORTED;
        for (Expr<?> v : vars1) if (!checkFormulaEligible(v, checked)) return Outcome.UNSUPPORTED;

        Sort[] sorts = new Sort[vars0.size()];
        for (int i = 0; i < vars0.size(); i++) sorts[i] = vars0.get(i).getSort();
        FuncDecl<BoolSort> inv = ctx.mkFuncDecl(prefix + "Inv", sorts, ctx.mkBoolSort());
        FuncDecl<BoolSort> bad = ctx.mkFuncDecl(prefix + "Bad", new Sort[0], ctx.mkBoolSort());

        Fixedpoint fp = ctx.mkFixedpoint();
        Params params = ctx.mkParams();
        params.add("engine", "spacer");
        params.add("spacer.global", true);
        if (hasUnsafeSpacerGlobalSubphases()) {
            // Work around Z3 < 5.4.1 (z3-turnkey 5.3.3) Spacer global-guidance bugs under timeout/rlimit:
            // - Z3 #11633 (PR #11635): spacer.gg.subsume hits UNREACHABLE() at spacer_global_generalizer.cpp:337
            //   and ignores a failed find_model() call, dereferencing a null model_ref;
            // - Z3 #11486 (PR #11487): spacer.gg.concretize passes a null model_ref to pob_concretizer
            //   (SIGSEGV in model_evaluator::operator()(expr*)).
            // Keeping spacer.global=true retains spacer.gg.conjecture, which is purely syntactic.
            params.add("spacer.gg.subsume", false);
            params.add("spacer.gg.concretize", false);
        }
        int unclamped = options.timeoutMillis() > 0 ? options.timeoutMillis() : TemporalTester.DEFAULT_SPACER_TIMEOUT_MS;
        long remaining = EncodingBudget.remainingMillis();
        boolean clampedByBudget = remaining >= 0L && remaining < unclamped;
        int timeout = clampedByBudget ? (int) Math.max(1L, remaining) : unclamped;
        params.add("timeout", timeout);
        if (options.resourceLimit() > 0) params.add("rlimit", options.resourceLimit());
        fp.setParameters(params);
        fp.registerRelation(inv);
        fp.registerRelation(bad);

        BoolExpr inv0 = (BoolExpr) inv.apply(vars0.toArray(Expr<?>[]::new));
        BoolExpr inv1 = (BoolExpr) inv.apply(vars1.toArray(Expr<?>[]::new));
        BoolExpr badApp = (BoolExpr) bad.apply();

        fp.addRule(quantifyRule(ctx, ctx.mkImplies(initBody, inv0), inv, bad), ctx.mkSymbol(prefix + "init"));
        fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, transBody), inv1), inv, bad), ctx.mkSymbol(prefix + "step"));
        fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, bad0), badApp), inv, bad), ctx.mkSymbol(prefix + "bad0"));
        if (bad1 != null) {
            fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, tester.and2(transBody, bad1)), badApp), inv, bad),
                    ctx.mkSymbol(prefix + "bad1"));
        }

        EncodingBudget.check();
        try {
            Status status = fp.query(badApp);
            if (status == Status.UNSATISFIABLE) return Outcome.PROVED;
            if (status == Status.SATISFIABLE) return Outcome.REFUTED;
            EncodingBudget.check();
            String reason = fp.getReasonUnknown();
            if (isBudgetStopReason(reason, timeout, options.resourceLimit())) {
                if (clampedByBudget && isTimeoutStopReason(reason, timeout)) {
                    throw new Z3Backend.Inconclusive("encoding timeout reached during Spacer CHC search");
                }
                return Outcome.TIMEOUT;
            }
            return Outcome.UNSUPPORTED;
        } catch (Z3Exception e) {
            EncodingBudget.check();
            String reason = e.getMessage();
            if (isBudgetStopReason(reason, timeout, options.resourceLimit())) {
                if (clampedByBudget && isTimeoutStopReason(reason, timeout)) {
                    throw new Z3Backend.Inconclusive("encoding timeout reached during Spacer CHC search");
                }
                return Outcome.TIMEOUT;
            }
            return Outcome.UNSUPPORTED;
        }
    }

    private static final class VersionGuard {
        static final boolean UNSAFE_SPACER_GLOBAL_SUBPHASES =
                isAffectedSpacerGlobalVersion(Version.getMajor(), Version.getMinor(), Version.getBuild());
    }

    private static boolean hasUnsafeSpacerGlobalSubphases() {
        return VersionGuard.UNSAFE_SPACER_GLOBAL_SUBPHASES;
    }

    static boolean isAffectedSpacerGlobalVersion(int major, int minor, int build) {
        return major < 5 || (major == 5 && (minor < 4 || (minor == 4 && build < 1)));
    }

    static boolean isTimeoutStopReason(String reason, int timeout) {
        if (reason == null || timeout <= 0) return false;
        String lower = reason.toLowerCase(java.util.Locale.ROOT);
        return lower.contains("timeout") || lower.contains("canceled") || lower.contains("cancelled")
                || lower.contains("interrupted");
    }

    static boolean isBudgetStopReason(String reason, int timeout, int rlimit) {
        if (isTimeoutStopReason(reason, timeout)) return true;
        if (reason == null) return false;
        String lower = reason.toLowerCase(java.util.Locale.ROOT);
        if (lower.contains("memory")) return true;
        return rlimit > 0 && (lower.contains("rlimit") || lower.contains("resource"));
    }

    private static boolean slotsEligibleForSpacer(SlotAllocator f0) {
        for (Slot s : f0.slots) {
            if (s.reference() == null) continue;
            if (s.kind() == Kind.DOUBLE || s.kind() == Kind.STRING) return false;
        }
        return true;
    }

    static boolean isFormulaEligible(Expr<?> root) {
        return checkFormulaEligible(root, new HashSet<>());
    }

    private static boolean checkFormulaEligible(Expr<?> root, Set<Expr<?>> visited) {
        Deque<Expr<?>> stack = new ArrayDeque<>();
        stack.push(root);
        while (!stack.isEmpty()) {
            Expr<?> e = stack.pop();
            if (!visited.add(e)) continue;
            if (e.isQuantifier()) return false;
            Sort sort = e.getSort();
            if (!(sort instanceof BoolSort || sort instanceof IntSort || sort instanceof RealSort
                    || sort instanceof BitVecSort)) return false;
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
}
