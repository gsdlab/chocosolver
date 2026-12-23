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
    private static final int DEFAULT_SPACER_TIMEOUT_MS = 5000;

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
     * @param strengtheningAssertions assertions whose compiled monitors are already proved
     *                                invariant over all infinite runs (optional, may be empty)
     * @param strengtheningDefined    whether to also strengthen with {@code assertion}'s own
     *                                already-proved {@code defined} monitor (used in Truth phase)
     * @param houdiniLemmas           already-proved 1-inductive state-local lemmas
     * @return {@code true} iff Spacer conclusively proved {@code Bad} unreachable ({@code UNSAT});
     *         {@code false} otherwise (SAT, UNKNOWN, unsupported theory, or timeout/rlimit)
     */
    boolean tryProve(Ir.Assertion assertion, boolean checkDefined,
            List<Ir.Assertion> provedDefinedAssertions, List<Ir.Assertion> provedTruthAssertions,
            List<LemmaTemplate> houdiniLemmas) {
        EncodingBudget.check();
        try (Context ctx = new Context()) {
            NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
            TemporalTester tester = new TemporalTester(ctx, source, core, lowering, numeric, options, 1, false, low, high);

            // Fast slot-sort gate: Spacer operates cleanly on Bool / Int / Real.
            if (!slotsEligibleForSpacer(tester.frames.getFirst())) return false;

            SafetyAssertionCompiler compiler = new SafetyAssertionCompiler(tester);
            Map<Ir.Assertion, CompiledAssertion> cache = new IdentityHashMap<>();
            CompiledAssertion compiled = cache.computeIfAbsent(assertion, compiler::compile);
            Monitor target = checkDefined ? compiled.defined() : compiled.truth();
            if (target == null) return false;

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

            // Ensure prevFrame0 and its clauses are materialized before building the state vector.
            boolean hasCapturedPrev = tester.usesCapturedPrevious();
            if (hasCapturedPrev) tester.ensurePrevFrame0();

            List<Expr<?>> vars0 = new ArrayList<>();
            List<Expr<?>> vars1 = new ArrayList<>();
            List<BoolExpr> transEqs = new ArrayList<>();

            // 1. Current frame slots (static slots share the same constant across 0 and 1,
            //    preserving their exact value into Inv(vars1) with zero extra variables).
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

            // 2. Model temporal-tester and T1 everAlive latches.
            for (BoolExpr[] latch : tester.allLatches()) {
                vars0.add(latch[0]);
                vars1.add(latch[1]);
            }

            // 3. Target and strengthening monitor latches.
            for (BoolExpr[] latch : target.latches()) {
                vars0.add(latch[0]);
                vars1.add(latch[1]);
            }
            for (Monitor em : extraMonitors) {
                for (BoolExpr[] latch : em.latches()) {
                    vars0.add(latch[0]);
                    vars1.add(latch[1]);
                }
            }

            // 4. Captured-previous 1-step Markov history (hasPrev, prevSlots).
            BoolExpr hp0 = null;
            if (hasCapturedPrev) {
                hp0 = tester.ensureHasPrev0();
                BoolExpr hp1 = ctx.mkBoolConst("chcHasPrev@1");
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

            // Collect 1-step transition body (holds on every consecutive pair (pi(t), pi(t+1))).
            List<BoolExpr> transClauses = new ArrayList<>();
            transClauses.addAll(tester.stateClauses());
            transClauses.addAll(tester.stepClauses());
            transClauses.addAll(tester.outClauses(0));
            transClauses.addAll(tester.outClauses(1));
            transClauses.addAll(target.stateClauses());
            transClauses.addAll(target.stepClauses());
            for (Monitor em : extraMonitors) {
                transClauses.addAll(em.stateClauses());
                transClauses.addAll(em.stepClauses());
                transClauses.add(em.holds()[0]);
                transClauses.add(em.holds()[1]);
            }
            for (LemmaTemplate lemma : houdiniLemmas) {
                transClauses.add(lemma.instantiate(ctx, f0));
                transClauses.add(lemma.instantiate(ctx, f1));
            }
            transClauses.addAll(transEqs);

            // Collect initial clauses (holds on (pi(0), pi(1)) of every infinite run).
            List<BoolExpr> initClauses = new ArrayList<>();
            initClauses.addAll(tester.initClauses());
            initClauses.addAll(target.initClauses());
            for (Monitor em : extraMonitors) initClauses.addAll(em.initClauses());
            if (hp0 != null) initClauses.add(tester.not1(hp0));
            initClauses.addAll(transClauses);

            BoolExpr initBody = tester.all(initClauses);
            BoolExpr transBody = tester.all(transClauses);
            BoolExpr bad0 = tester.not1(target.holds()[0]);
            BoolExpr bad1 = target.oneStepEdge() ? tester.not1(target.holds()[1]) : null;

            // Validate every clause stays strictly within Spacer's supported Bool/Int/Real fragment.
            Set<Expr<?>> checked = new HashSet<>();
            if (!checkFormulaEligible(initBody, checked) || !checkFormulaEligible(transBody, checked)
                    || !checkFormulaEligible(bad0, checked)
                    || (bad1 != null && !checkFormulaEligible(bad1, checked))) {
                return false;
            }
            for (Expr<?> v : vars0) if (!checkFormulaEligible(v, checked)) return false;
            for (Expr<?> v : vars1) if (!checkFormulaEligible(v, checked)) return false;

            Sort[] sorts = new Sort[vars0.size()];
            for (int i = 0; i < vars0.size(); i++) sorts[i] = vars0.get(i).getSort();
            FuncDecl<BoolSort> inv = ctx.mkFuncDecl("Inv", sorts, ctx.mkBoolSort());
            FuncDecl<BoolSort> bad = ctx.mkFuncDecl("Bad", new Sort[0], ctx.mkBoolSort());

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

            Expr<?>[] arr0 = vars0.toArray(Expr<?>[]::new);
            Expr<?>[] arr1 = vars1.toArray(Expr<?>[]::new);
            BoolExpr inv0 = (BoolExpr) inv.apply(arr0);
            BoolExpr inv1 = (BoolExpr) inv.apply(arr1);
            BoolExpr badApp = (BoolExpr) bad.apply();

            // Rule 1: Init01(V0, V1, E) => Inv(V0)
            fp.addRule(quantifyRule(ctx, ctx.mkImplies(initBody, inv0), inv, bad), ctx.mkSymbol("init"));

            // Rule 2: Inv(V0) /\ Trans(V0, V1, E) => Inv(V1)
            fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, transBody), inv1), inv, bad), ctx.mkSymbol("step"));

            // Rule 3a: Inv(V0) /\ ~holds[0] => Bad
            fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, bad0), badApp), inv, bad), ctx.mkSymbol("bad0"));

            // Rule 3b (1-step relational edge monitors): Inv(V0) /\ Trans(V0, V1, E) /\ ~holds[1] => Bad
            if (bad1 != null) {
                fp.addRule(quantifyRule(ctx, ctx.mkImplies(tester.and2(inv0, tester.and2(transBody, bad1)), badApp), inv, bad),
                        ctx.mkSymbol("bad1"));
            }

            EncodingBudget.check();
            Status status = fp.query(badApp);
            return status == Status.UNSATISFIABLE;
        } catch (Z3Exception | UnsupportedModel | Z3Backend.Inconclusive e) {
            return false;
        }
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
}
