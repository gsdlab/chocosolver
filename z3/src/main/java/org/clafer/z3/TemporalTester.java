package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.*;
import static org.clafer.frontend.Ir.*;
import org.clafer.frontend.Ir.Quantifier;
import org.clafer.ig.ClaferModel;
import org.clafer.z3.ExpressionEncoder.Environment;
import org.clafer.z3.ExpressionEncoder.Term;
import org.clafer.z3.ExpressionEncoder.Value;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;

/**
 * Compositional Pnueli–Zaks 1-step temporal-tester unrolling over a finite symbolic window
 * {@code 0 .. horizon} for unbounded k-induction, T1 trace-wide {@code everAlive} scopes,
 * observational simple paths, and certified lasso suffixes.
 *
 * <p>Follows the formal contract in {@code clafer-semantics} ({@code TransitionSystem},
 * {@code TraceSystem}, {@code TemporalTester}):
 * <ul>
 *   <li>All non-primitive identity scopes are enforced trace-wide via a monotone {@code everAlive}
 *       history latch; primitive domains remain unbounded unless explicitly bounded by user options.</li>
 *   <li>Every lowered temporal constraint is compiled compositionally into 1-step tester equations;
 *       dropping Büchi fairness while keeping all 1-step equations is universally sound for safety
 *       proofs (including under {@code not}, {@code no}, {@code one}, and {@code lone}), and exact
 *       with zero fairness on the {@code IsPositiveSafety} fragment ({@link #exactSafetyModel}).</li>
 *   <li>Finite object captures cross arbitrary temporal operators via finite tester indexing;
 *       frame-dependent primitive/set captures (such as {@code let old = x.dref in X (x = old + 1)})
 *       are supported directly at 1-step depth ({@code X} / {@code previous}), while general
 *       unbounded freeze-LTL over primitive values raises {@link UnsupportedModel}.</li>
 * </ul>
 */
final class TemporalTester {
    record FramePair(BoolExpr[] defined, BoolExpr[] truth) {}

    record ConstBinding(List<ExpressionEncoder.Type> types, List<String> atoms) {}

    record NormalizedQuant(Quantifier kind, boolean bodyPositive, boolean underBarrier, boolean flipOuter) {}

    interface SignedBoolAlgebra<T> {
        T combine(T a, T b, boolean conjunction);
        T guardDefined(T leftNeg, T leftPos, T right, T combined);
    }

    static final int DEFAULT_KINDUCTION_TIMEOUT_MS = 10000;
    static final int DEFAULT_SPACER_TIMEOUT_MS = 5000;
    static final int MAX_HOUDINI_TIMEOUT_MS = 2000;
    static final int MAX_UPFRONT_PROBE_TIMEOUT_MS = 1000;
    private static final int MIN_UPFRONT_PROBE_BUDGET_MS = 50;
    private record TesterKey(int expId, int selfId, Map<String, ConstBinding> locals, boolean positive, boolean underBarrier) {}
    private record AnchorKey(boolean initially, int selfId) {}

    final Context ctx;
    final NumericEncoding numbers;
    final GuardedLowering lowering;
    final int horizon;
    final boolean anchoredAtInit;
    final List<SlotAllocator> frames = new ArrayList<>();
    final List<ExpressionEncoder> evaluators = new ArrayList<>();
    final List<ModelDecoder> decoders = new ArrayList<>();

    private final ToIr.Result source;
    private final Ir.Model core;
    private final Z3Options options;
    private final BigInteger low;
    private final BigInteger high;
    private final Set<String> statics = new HashSet<>();
    private final StaticFinality finality;

    private final List<BoolExpr> initClauses = new ArrayList<>();
    private final List<BoolExpr> stateClauses = new ArrayList<>();
    private final List<BoolExpr> stepClauses = new ArrayList<>();
    private final List<List<BoolExpr>> outClausesByFrame = new ArrayList<>();
    private final List<BoolExpr[]> allLatches = new ArrayList<>();
    private final List<BoolExpr[]> fairnessSignals = new ArrayList<>();
    private final Map<Integer, BoolExpr[]> everAliveLatches = new LinkedHashMap<>();
    private final Map<Exp, Integer> expIds = new IdentityHashMap<>();
    private final Map<TesterKey, FramePair> testerCache = new HashMap<>();
    private final Map<AnchorKey, BoolExpr[]> anchorCache = new HashMap<>();

    private boolean usesCapturedPrevious;
    private BoolExpr hasPrev0;
    private SlotAllocator prevFrame0;
    private ExpressionEncoder prevEvaluator0;
    private int activeOffset;

    boolean exactSafetyModel = true;
    private int freshCounter;

    TemporalTester(Context ctx, ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            NumericEncoding numbers, Z3Options options, int horizon, boolean anchoredAtInit,
            BigInteger low, BigInteger high) {
        if (horizon < 0) throw new IllegalArgumentException("Horizon must be nonnegative");
        this.ctx = ctx;
        this.source = source;
        this.core = core;
        this.options = options;
        this.low = low;
        this.high = high;
        this.numbers = numbers;
        this.lowering = lowering;
        this.horizon = horizon;
        this.anchoredAtInit = anchoredAtInit;
        TemporalEncoding.staticNames(source.model(), statics);
        for (int t = 0; t <= horizon; t++) {
            final int time = t;
            outClausesByFrame.add(new ArrayList<>());
            SlotAllocator slots = new SlotAllocator(ctx, core, source.scopes().orElseThrow(), options,
                    true, t, t == 0 ? null : frames.getFirst(), statics);
            frames.add(slots);
            ExpressionEncoder eval = new ExpressionEncoder(ctx, slots, numbers, lowering,
                    (exp, env) -> evaluateSingle(exp, env, time, true, true, activeOffset));
            evaluators.add(eval);
            new StructuralEncoder(ctx, slots, eval, stateClauses::add).encode(core, low, high);
            decoders.add(new ModelDecoder(ctx, slots, numeric(numbers)));
        }
        finality = new StaticFinality(frames.getFirst());
        encodeEverAliveScopes();
        compileModelConstraints(core.elements(), null);
    }

    private static NumericEncoding numeric(NumericEncoding numbers) { return numbers; }

    private void encodeEverAliveScopes() {
        SlotAllocator first = frames.getFirst();
        for (Ir.ClaferDecl decl : first.declarations.values()) {
            List<Slot> extent = first.extent(decl);
            long scope = first.scopes.getOrDefault(decl.name().text(), 1L);
            if (extent.size() <= scope) continue;
            for (Slot s : extent) {
                if (everAliveLatches.containsKey(s.id())) continue;
                BoolExpr[] latch = freshLatch("ever!" + s.id());
                everAliveLatches.put(s.id(), latch);
                initClauses.add(ctx.mkIff(latch[0], slotAlive(s.id(), 0)));
                for (int t = 0; t <= horizon; t++)
                    stateClauses.add(ctx.mkImplies(slotAlive(s.id(), t), latch[t]));
                for (int t = 0; t < horizon; t++)
                    stepClauses.add(ctx.mkIff(latch[t + 1], or2(latch[t], slotAlive(s.id(), t + 1))));
            }
            for (int t = 0; t <= horizon; t++) {
                ArithExpr<?> count = ctx.mkInt(0);
                for (Slot s : extent) {
                    BoolExpr ev = everAliveLatches.get(s.id())[t];
                    count = ctx.mkAdd(count, (IntExpr) ctx.mkITE(ev, ctx.mkInt(1), ctx.mkInt(0)));
                }
                stateClauses.add(ctx.mkLe(count, ctx.mkInt(scope)));
            }
        }
    }

    private void compileModelConstraints(List<Ir.Element> elements, String attachment) {
        for (Ir.Element element : elements) switch (element) {
            case Ir.ClaferDecl d -> compileModelConstraints(d.elements(), d.name().text());
            case Ir.Constraint c -> compileConstraint(c, attachment);
            case Ir.RootBlock r -> compileModelConstraints(new ArrayList<Ir.Element>(r.constraints()), null);
            case Ir.EnumDecl e -> throw new IllegalStateException("Unlowered enumeration");
        }
    }

    private void compileConstraint(Ir.Constraint constraint, String attachment) {
        for (Slot self : finality.contexts(constraint, attachment)) {
            FramePair pair = compileFormula(constraint.exp(), self.id(), Map.of(), true, false);
            for (int t = 0; t <= horizon; t++) {
                BoolExpr present = slotAlive(self.id(), t);
                BoolExpr both = and2(pair.defined()[t], pair.truth()[t]);
                BoolExpr clause = present.isTrue() ? both : ctx.mkImplies(present, both);
                if (!clause.isTrue()) outClausesByFrame.get(t).add(clause);
            }
        }
    }

    List<BoolExpr> initClauses() { return Collections.unmodifiableList(initClauses); }
    List<BoolExpr> stateClauses() { return Collections.unmodifiableList(stateClauses); }
    List<BoolExpr> stepClauses() { return Collections.unmodifiableList(stepClauses); }
    List<BoolExpr> outClauses(int t) { return Collections.unmodifiableList(outClausesByFrame.get(t)); }
    List<BoolExpr[]> allLatches() { return Collections.unmodifiableList(allLatches); }
    List<BoolExpr[]> fairnessSignals() { return Collections.unmodifiableList(fairnessSignals); }
    boolean usesCapturedPrevious() { return usesCapturedPrevious; }

    /** Assert all model clauses (plus {@code init} iff {@link #anchoredAtInit}) onto {@code solver}. */
    void assertModel(Solver solver) {
        assertModelUpTo(solver, horizon);
    }

    /**
     * Assert model clauses with {@code out} enforced through {@code lastOutFrame} (inclusive).
     * Used by lasso certification on {@code 0 .. L + 1} with {@code lastOutFrame = L} so every
     * state {@code 0 .. L} has a real successor in the window while {@code L + 1} equates to {@code loop}.
     */
    void assertModelUpTo(Solver solver, int lastOutFrame) {
        if (usesCapturedPrevious && !anchoredAtInit) ensurePrevFrame0();
        if (anchoredAtInit) for (BoolExpr c : initClauses) solver.add(c);
        for (BoolExpr c : stateClauses) solver.add(c);
        for (BoolExpr c : stepClauses) solver.add(c);
        for (int t = 0; t <= lastOutFrame; t++)
            for (BoolExpr c : outClausesByFrame.get(t)) solver.add(c);
    }

    /**
     * Observational state congruence {@code obs(i) = obs(j)}: compares slot presence,
     * live reference values (never absent-slot garbage), T1 {@code everAlive} latches,
     * all model temporal-tester latches, any supplied extra monitor latches, and — when
     * any model constraint reads a captured {@code previous} expression directly from the
     * predecessor frame — the 1-step predecessor slot state and {@code hasPrev} bit so
     * {@code ObsCongruence} and {@code LassoSuffix} remain exact.
     */
    BoolExpr sameObservableState(int i, int j, List<BoolExpr[]> extraLatches) {
        List<BoolExpr> eqs = new ArrayList<>();
        addSlotEquality(eqs, frames.get(i), frames.get(j));
        for (BoolExpr[] latch : allLatches) eqs.add(ctx.mkIff(latch[i], latch[j]));
        for (BoolExpr[] latch : extraLatches) eqs.add(ctx.mkIff(latch[i], latch[j]));
        if (usesCapturedPrevious) {
            BoolExpr hpI = hasPrevAt(i), hpJ = hasPrevAt(j);
            eqs.add(ctx.mkIff(hpI, hpJ));
            if (i > 0 && j > 0) {
                addSlotEquality(eqs, frames.get(i - 1), frames.get(j - 1));
            } else if (i == 0 && j > 0) {
                if (!anchoredAtInit) {
                    List<BoolExpr> prevEqs = new ArrayList<>();
                    addSlotEquality(prevEqs, ensurePrevFrame0(), frames.get(j - 1));
                    eqs.add(ctx.mkImplies(hpI, all(prevEqs)));
                }
            } else if (j == 0 && i > 0) {
                if (!anchoredAtInit) {
                    List<BoolExpr> prevEqs = new ArrayList<>();
                    addSlotEquality(prevEqs, frames.get(i - 1), ensurePrevFrame0());
                    eqs.add(ctx.mkImplies(hpJ, all(prevEqs)));
                }
            }
        }
        return all(eqs);
    }

    private void addSlotEquality(List<BoolExpr> eqs, SlotAllocator fi, SlotAllocator fj) {
        for (int idx = 0; idx < fi.slots.size(); idx++) {
            Slot si = fi.slots.get(idx), sj = fj.slots.get(idx);
            if (si.alive().equals(sj.alive()) && Objects.equals(si.reference(), sj.reference())) continue;
            eqs.add(ctx.mkIff(si.alive(), sj.alive()));
            if (si.reference() != null)
                eqs.add(ctx.mkImplies(si.alive(), ctx.mkEq(si.reference(), sj.reference())));
        }
    }

    private BoolExpr hasPrevAt(int t) {
        if (t > 0) return ctx.mkTrue();
        return anchoredAtInit ? ctx.mkFalse() : ensureHasPrev0();
    }

    BoolExpr ensureHasPrev0() {
        if (hasPrev0 == null) hasPrev0 = ctx.mkBoolConst("hasPrev#0");
        return hasPrev0;
    }

    SlotAllocator ensurePrevFrame0() {
        if (prevFrame0 == null) {
            BoolExpr hp0 = ensureHasPrev0();
            prevFrame0 = new SlotAllocator(ctx, core, source.scopes().orElseThrow(), options,
                    true, -1, frames.getFirst(), statics);
            prevEvaluator0 = new ExpressionEncoder(ctx, prevFrame0, numbers, lowering,
                    (exp, env) -> evaluateSingle(exp, env, -1, true, true, activeOffset));
            new StructuralEncoder(ctx, prevFrame0, prevEvaluator0,
                    clause -> stateClauses.add(ctx.mkImplies(hp0, clause))).encode(core, low, high);
            for (var entry : everAliveLatches.entrySet()) {
                int id = entry.getKey();
                stateClauses.add(ctx.mkImplies(and2(hp0, prevFrame0.slots.get(id - 1).alive()), entry.getValue()[0]));
            }
        }
        return prevFrame0;
    }

    private ExpressionEncoder evaluatorAt(int t) {
        if (t == -1) {
            ensurePrevFrame0();
            return prevEvaluator0;
        }
        return evaluators.get(t);
    }

    /** Simple-path constraint over indices {@code 0 .. lastIndex} (inclusive). */
    BoolExpr simplePath(int lastIndex, List<BoolExpr[]> extraLatches) {
        List<BoolExpr> neqs = new ArrayList<>();
        for (int i = 0; i < lastIndex; i++)
            for (int j = i + 1; j <= lastIndex; j++)
                neqs.add(ctx.mkNot(sameObservableState(i, j, extraLatches)));
        return all(neqs);
    }

    /** Decode frames {@code 0 .. lastFrame} (inclusive). */
    List<ClaferModel> decodePrefix(com.microsoft.z3.Model model, int lastFrame) {
        List<ClaferModel> out = new ArrayList<>(lastFrame + 1);
        for (int t = 0; t <= lastFrame; t++) out.add(decoders.get(t).decode(model));
        return out;
    }

    /** Pin observable slot state at frames {@code 0 .. lastFrame} from a counterexample model. */
    BoolExpr pinPrefixSlots(com.microsoft.z3.Model model, int lastFrame) {
        List<BoolExpr> eqs = new ArrayList<>();
        for (int t = 0; t <= lastFrame; t++) eqs.add(decoders.get(t).assignment(model));
        return all(eqs);
    }

    // ------------------------------------------------------------------
    // Shared latch helpers (also used by SafetyAssertionCompiler)
    // ------------------------------------------------------------------

    BoolExpr[] freshLatch(String prefix) {
        int id = freshCounter++;
        BoolExpr[] arr = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) arr[t] = ctx.mkBoolConst(prefix + "#" + id + "@" + t);
        allLatches.add(arr);
        return arr;
    }

    BoolExpr[] freshUnregisteredLatch(String prefix) {
        int id = freshCounter++;
        BoolExpr[] arr = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) arr[t] = ctx.mkBoolConst(prefix + "#" + id + "@" + t);
        return arr;
    }

    Slot slotAt(int slotId, int t) {
        SlotAllocator f = t == -1 ? ensurePrevFrame0() : frames.get(t);
        return slotId == 0 ? f.root : f.slots.get(slotId - 1);
    }

    BoolExpr slotAlive(int slotId, int t) {
        if (slotId == 0) return ctx.mkTrue();
        SlotAllocator f = t == -1 ? ensurePrevFrame0() : frames.get(t);
        return f.slots.get(slotId - 1).alive();
    }

    BoolExpr parentPresent(int slotId, int t) {
        if (slotId == 0) return ctx.mkTrue();
        SlotAllocator f = t == -1 ? ensurePrevFrame0() : frames.get(t);
        Slot self = f.slots.get(slotId - 1);
        return self.parent().alive();
    }

    BoolExpr and2(BoolExpr a, BoolExpr b) {
        if (a.isFalse() || b.isFalse()) return ctx.mkFalse();
        if (a.isTrue()) return b;
        if (b.isTrue()) return a;
        if (a.equals(b)) return a;
        return ctx.mkAnd(a, b);
    }

    BoolExpr or2(BoolExpr a, BoolExpr b) {
        if (a.isTrue() || b.isTrue()) return ctx.mkTrue();
        if (a.isFalse()) return b;
        if (b.isFalse()) return a;
        if (a.equals(b)) return a;
        return ctx.mkOr(a, b);
    }

    BoolExpr not1(BoolExpr a) {
        if (a.isTrue()) return ctx.mkFalse();
        if (a.isFalse()) return ctx.mkTrue();
        return ctx.mkNot(a);
    }

    BoolExpr all(List<BoolExpr> clauses) {
        List<BoolExpr> filtered = null;
        BoolExpr single = null;
        for (BoolExpr c : clauses) {
            if (c.isFalse()) return ctx.mkFalse();
            if (c.isTrue()) continue;
            if (single == null) single = c;
            else {
                if (filtered == null) { filtered = new ArrayList<>(clauses.size()); filtered.add(single); }
                filtered.add(c);
            }
        }
        if (filtered != null) return ctx.mkAnd(filtered.toArray(BoolExpr[]::new));
        return single == null ? ctx.mkTrue() : single;
    }

    BoolExpr any(List<BoolExpr> clauses) {
        List<BoolExpr> filtered = null;
        BoolExpr single = null;
        for (BoolExpr c : clauses) {
            if (c.isTrue()) return ctx.mkTrue();
            if (c.isFalse()) continue;
            if (single == null) single = c;
            else {
                if (filtered == null) { filtered = new ArrayList<>(clauses.size()); filtered.add(single); }
                filtered.add(c);
            }
        }
        if (filtered != null) return ctx.mkOr(filtered.toArray(BoolExpr[]::new));
        return single == null ? ctx.mkFalse() : single;
    }

    static boolean allTrue(BoolExpr[] arr) {
        for (BoolExpr b : arr) if (!b.isTrue()) return false;
        return true;
    }

    BoolExpr[] constArray(BoolExpr val) {
        BoolExpr[] arr = new BoolExpr[horizon + 1];
        Arrays.fill(arr, val);
        return arr;
    }

    // ------------------------------------------------------------------
    // Compositional Pnueli–Zaks compiler for frame-constant environments
    // ------------------------------------------------------------------

    /** Under a counting/value barrier, use Formula.raw at every descendant. */
    FramePair compileFormula(Exp exp, int selfId, Map<String, Value> constLocals,
            boolean positive, boolean underBarrier) {
        EncodingBudget.check();
        if (exp instanceof Call c && lowering.markers.contains(c.function()))
            return compileFormula(c.args().getFirst(), selfId, constLocals, positive, underBarrier);

        Map<String, ConstBinding> keyLocals = constBindingKey(constLocals);
        TesterKey key = new TesterKey(expIds.computeIfAbsent(exp, e -> expIds.size()), selfId, keyLocals, positive, underBarrier);
        FramePair cached = testerCache.get(key);
        if (cached != null) return cached;
        FramePair built = compileFormulaUncached(exp, selfId, constLocals, positive, underBarrier);
        testerCache.put(key, built);
        return built;
    }

    private FramePair compileFormulaUncached(Exp exp, int selfId, Map<String, Value> constLocals,
            boolean positive, boolean underBarrier) {
        // Inside one/lone (Formula.raw), negative truth is the classical complement
        // of the complete positive formula, never its signed temporal dual.
        if (underBarrier && !positive)
            return negatePair(compileFormula(exp, selfId, constLocals, true, true));
        switch (exp) {
            case Call c when c.isLet() -> {
                if (containsTemporalX(c)) {
                    return compileStepLatch(time -> evaluators.get(time).let(c,
                            new Environment(slotAt(selfId, time), constLocals),
                            bound -> evaluateSingle(c.args().get(2), bound, time, positive, underBarrier, 0)));
                }
                BoolExpr[] defs = new BoolExpr[horizon + 1];
                BoolExpr[] truths = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++) {
                    final int time = t;
                    Value v = evaluators.get(t).let(c, new Environment(slotAt(selfId, t), constLocals),
                            bound -> evaluateSingle(c.args().get(2), bound, time, positive, underBarrier, 0));
                    defs[t] = v.defined();
                    truths[t] = truthOf(v);
                }
                return new FramePair(defs, truths);
            }
            case Unary u when u.op() == UnaryOp.NOT -> {
                return compileFormula(u.arg(), selfId, constLocals, !positive, underBarrier);
            }
            case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                return evalSignedBinary(b, positive, lowering.guards.contains(b),
                        (sub, pos) -> compileFormula(sub, selfId, constLocals, pos, underBarrier), framePairAlgebra);
            }
            case IfThenElse i -> {
                return evalSignedIfThenElse(i, positive,
                        (sub, pos) -> compileFormula(sub, selfId, constLocals, pos, underBarrier), framePairAlgebra);
            }
            case Quantified q -> {
                return compileQuantified(q, selfId, constLocals, positive, underBarrier);
            }
            case Anchor a -> {
                BoolExpr[] guard = anchorGuard(a.initially(), selfId);
                FramePair body = compileFormula(a.body(), selfId, constLocals, positive, underBarrier);
                BoolExpr[] defs = new BoolExpr[horizon + 1];
                BoolExpr[] truths = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++) {
                    defs[t] = ctx.mkImplies(guard[t], body.defined()[t]);
                    truths[t] = ctx.mkImplies(guard[t], body.truth()[t]);
                }
                return new FramePair(defs, truths);
            }
            case Temporal temp -> {
                return compileTemporal(temp, selfId, constLocals, positive, underBarrier);
            }
            default -> {
                if (containsTemporalX(exp)) {
                    return compileStepLatch(time -> {
                        Value v = evaluators.get(time).evaluateLocal(exp,
                                new Environment(slotAt(selfId, time), constLocals), false);
                        return positive ? v : boolVal(not1(truthOf(v)), v.defined());
                    });
                }
                BoolExpr[] defs = new BoolExpr[horizon + 1];
                BoolExpr[] truths = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++) {
                    Value v = evaluators.get(t).evaluateLocal(exp, new Environment(slotAt(selfId, t), constLocals), false);
                    defs[t] = v.defined();
                    BoolExpr tr = truthOf(v);
                    truths[t] = positive ? tr : not1(tr);
                }
                return new FramePair(defs, truths);
            }
        }
    }

    private FramePair compileQuantified(Quantified q, int selfId, Map<String, Value> constLocals,
            boolean positive, boolean underBarrier) {
        NormalizedQuant nq = normalizeQuantifier(q.quantifier(), positive, underBarrier);
        final Quantifier effKind = nq.kind();
        final boolean bodySign = nq.bodyPositive();
        final boolean bodyBarrier = nq.underBarrier();
        final boolean outerNeg = nq.flipOuter();

        // If any quantifier domain expression contains TemporalOp.X, compile the whole quantifier
        // as a registered 1-step latch so frame `horizon` never produces unconstrained boundary vars.
        boolean declsHaveX = false;
        for (Decl d : q.decls()) if (containsTemporalX(d.set())) { declsHaveX = true; break; }
        if (declsHaveX) {
            return compileStepLatch(time -> {
                Value v = evaluators.get(time).quantified(new Quantified(q.span(), effKind, q.decls(), q.body()),
                        new Environment(slotAt(selfId, time), constLocals),
                        bound -> evaluateSingle(q.body(), bound, time, bodySign, bodyBarrier, 0));
                return outerNeg ? boolVal(not1(truthOf(v)), v.defined()) : v;
            });
        }

        // Check if every quantifier domain yields frame-constant object slot IDs (excluding
        // symbolic object references such as `x.dref` whose term values are symbolic `ref!id@t`).
        boolean allConstantObject = true;
        for (Decl d : q.decls()) {
            Value sample = evaluators.getFirst().evaluate(d.set(), new Environment(slotAt(selfId, 0), constLocals));
            if (sample.types().size() != 1 || sample.kind() != Kind.OBJECT || !allTermsConstant(sample)) {
                allConstantObject = false;
                break;
            }
        }
        if (!allConstantObject) {
            // Primitive/tuple domain: if the body contains TemporalOp.X, wrap as a registered
            // 1-step latch (bound on 0 .. horizon - 1) so loop closure enforces boundary consistency.
            if (containsTemporalX(q)) {
                return compileStepLatch(time -> {
                    Value v = evaluators.get(time).quantified(new Quantified(q.span(), effKind, q.decls(), q.body()),
                            new Environment(slotAt(selfId, time), constLocals),
                            bound -> evaluateSingle(q.body(), bound, time, bodySign, bodyBarrier, 0));
                    return outerNeg ? boolVal(not1(truthOf(v)), v.defined()) : v;
                });
            }
            BoolExpr[] defs = new BoolExpr[horizon + 1];
            BoolExpr[] truths = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) {
                final int time = t;
                Value v = evaluators.get(t).quantified(new Quantified(q.span(), effKind, q.decls(), q.body()),
                        new Environment(slotAt(selfId, t), constLocals),
                        bound -> evaluateSingle(q.body(), bound, time, bodySign, bodyBarrier, 0));
                defs[t] = v.defined();
                BoolExpr tr = truthOf(v);
                truths[t] = outerNeg ? not1(tr) : tr;
            }
            return new FramePair(defs, truths);
        }
        // Finite object quantifier: expand over concrete candidate slot IDs so the body's
        // environment stays frame-constant across temporal operators.
        BoolExpr[] defs = new BoolExpr[horizon + 1];
        BoolExpr[] truths = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) {
            final int time = t;
            Value v = evaluators.get(t).quantified(new Quantified(q.span(), effKind, q.decls(), q.body()),
                    new Environment(slotAt(selfId, t), constLocals), bound -> {
                        if (isFrameConstantEnv(bound.locals())) {
                            FramePair fp = compileFormula(q.body(), selfId, bound.locals(), bodySign, bodyBarrier);
                            return evaluators.get(time).bool(fp.truth()[time], fp.defined()[time]);
                        }
                        return evaluateSingle(q.body(), bound, time, bodySign, bodyBarrier, 0);
                    });
            defs[t] = v.defined();
            BoolExpr tr = truthOf(v);
            truths[t] = outerNeg ? not1(tr) : tr;
        }
        return new FramePair(defs, truths);
    }

    /**
     * Compiles a 1-step lookahead expression (containing a captured {@code X}) into a registered
     * tester latch pair bound on {@code 0 .. horizon - 1} via {@code stepClauses}. Because both
     * latches are in {@link #allLatches}, loop closure and {@code SimplePath} enforce exact
     * boundary consistency without ever introducing unconstrained terminal boundary variables.
     */
    private FramePair compileStepLatch(java.util.function.IntFunction<Value> evalAt) {
        BoolExpr[] truths = freshLatch("capT");
        if (horizon == 0) {
            BoolExpr[] defs = freshLatch("capD");
            return new FramePair(defs, truths);
        }
        BoolExpr[] rawDefs = new BoolExpr[horizon];
        boolean allDefTrue = true;
        for (int t = 0; t < horizon; t++) {
            Value v = evalAt.apply(t);
            stepClauses.add(ctx.mkIff(truths[t], truthOf(v)));
            rawDefs[t] = v.defined();
            if (!rawDefs[t].isTrue()) allDefTrue = false;
        }
        if (allDefTrue) return new FramePair(constArray(ctx.mkTrue()), truths);
        BoolExpr[] defs = freshLatch("capD");
        for (int t = 0; t < horizon; t++) stepClauses.add(ctx.mkIff(defs[t], rawDefs[t]));
        return new FramePair(defs, truths);
    }

    private FramePair compileTemporal(Temporal source, int selfId, Map<String, Value> constLocals,
            boolean positive, boolean underBarrier) {
        TemporalOp op = flipOp(source.op(), positive);
        if (op == TemporalOp.F || op == TemporalOp.U) exactSafetyModel = false;
        if (underBarrier && (op == TemporalOp.G || op == TemporalOp.W)) exactSafetyModel = false;

        FramePair a = compileFormula(source.args().getFirst(), selfId, constLocals, positive, underBarrier);
        FramePair b = source.args().size() == 2
                ? compileFormula(source.args().get(1), selfId, constLocals, positive, underBarrier)
                : a;

        BoolExpr[] leftTruth = a.truth();
        BoolExpr[] rightTruth = b.truth();
        if (!positive && (source.op() == TemporalOp.U || source.op() == TemporalOp.W)) {
            leftTruth = b.truth();
            rightTruth = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) rightTruth[t] = and2(a.truth()[t], b.truth()[t]);
        }

        BoolExpr[] bothDef = a == b ? a.defined() : new BoolExpr[horizon + 1];
        if (a != b) for (int t = 0; t <= horizon; t++) bothDef[t] = and2(a.defined()[t], b.defined()[t]);

        return switch (op) {
            case X -> {
                BoolExpr[] vt = buildNextLatch(selfId, leftTruth, "nextT");
                BoolExpr[] vd = allTrue(a.defined()) ? constArray(ctx.mkTrue())
                        : buildNextLatch(selfId, a.defined(), "nextD");
                yield new FramePair(vd, vt);
            }
            case PREVIOUS -> {
                BoolExpr[] vt = buildPreviousLatch(selfId, leftTruth, positive, "prevT");
                BoolExpr[] vd = allTrue(a.defined()) ? constArray(ctx.mkTrue())
                        : buildPreviousLatch(selfId, a.defined(), false, "prevD");
                yield new FramePair(vd, vt);
            }
            case G -> {
                BoolExpr[] vt = buildAlwaysLatch(selfId, leftTruth, "alwT");
                BoolExpr[] vd = allTrue(a.defined()) ? constArray(ctx.mkTrue())
                        : buildAlwaysLatch(selfId, a.defined(), "alwD");
                yield new FramePair(vd, vt);
            }
            case F -> {
                BoolExpr[] vt = buildEventuallyLatch(selfId, leftTruth, "evT");
                BoolExpr[] vd = allTrue(a.defined()) ? constArray(ctx.mkTrue())
                        : buildAlwaysLatch(selfId, a.defined(), "evD");
                yield new FramePair(vd, vt);
            }
            case U, W -> {
                boolean strong = op == TemporalOp.U;
                BoolExpr[] vt = buildUntilLatch(selfId, leftTruth, rightTruth, strong, strong ? "suT" : "wuT");
                BoolExpr[] vd = allTrue(bothDef) ? constArray(ctx.mkTrue())
                        : buildAlwaysLatch(selfId, bothDef, "unD");
                yield new FramePair(vd, vt);
            }
            case ONCE -> {
                BoolExpr[] vt = buildOnceLatch(selfId, leftTruth, "onceT");
                BoolExpr[] vd = allTrue(a.defined()) ? constArray(ctx.mkTrue())
                        : buildHistoricallyLatch(selfId, a.defined(), "onceD");
                yield new FramePair(vd, vt);
            }
            case HISTORICALLY -> {
                BoolExpr[] vt = buildHistoricallyLatch(selfId, leftTruth, "histT");
                BoolExpr[] vd = allTrue(a.defined()) ? constArray(ctx.mkTrue())
                        : buildHistoricallyLatch(selfId, a.defined(), "histD");
                yield new FramePair(vd, vt);
            }
            case SINCE -> {
                BoolExpr[] vt = buildSinceLatch(selfId, leftTruth, rightTruth, "sinceT");
                BoolExpr[] vd = allTrue(bothDef) ? constArray(ctx.mkTrue())
                        : buildHistoricallyLatch(selfId, bothDef, "sinceD");
                yield new FramePair(vd, vt);
            }
            case TRIGGERED -> {
                BoolExpr[] vt = buildTriggeredLatch(selfId, leftTruth, rightTruth, "trigT");
                BoolExpr[] vd = allTrue(bothDef) ? constArray(ctx.mkTrue())
                        : buildHistoricallyLatch(selfId, bothDef, "trigD");
                yield new FramePair(vd, vt);
            }
        };
    }

    // ------------------------------------------------------------------
    // 1-step tester latch builders (T2 parent-lifetime exact equations)
    // ------------------------------------------------------------------

    private BoolExpr[] buildNextLatch(int selfId, BoolExpr[] body, String name) {
        BoolExpr[] v = freshLatch(name);
        for (int t = 0; t < horizon; t++)
            stepClauses.add(ctx.mkIff(v[t], or2(not1(parentPresent(selfId, t + 1)), body[t + 1])));
        return v;
    }

    private BoolExpr[] buildPreviousLatch(int selfId, BoolExpr[] body, boolean strong, String name) {
        BoolExpr[] v = freshLatch(name);
        initClauses.add(strong ? not1(v[0]) : v[0]);
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            BoolExpr rhs = strong ? and2(p, body[t]) : or2(not1(p), body[t]);
            stepClauses.add(ctx.mkIff(v[t + 1], rhs));
        }
        return v;
    }

    private BoolExpr[] buildAlwaysLatch(int selfId, BoolExpr[] body, String name) {
        BoolExpr[] v = freshLatch(name);
        BoolExpr[] fair = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stateClauses.add(ctx.mkImplies(and2(p, v[t]), body[t]));
            stateClauses.add(ctx.mkImplies(not1(p), v[t]));
            fair[t] = or2(v[t], or2(not1(p), not1(body[t])));
        }
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stepClauses.add(ctx.mkIff(v[t], or2(not1(p), and2(body[t], v[t + 1]))));
        }
        fairnessSignals.add(fair);
        return v;
    }

    private BoolExpr[] buildEventuallyLatch(int selfId, BoolExpr[] body, String name) {
        BoolExpr[] v = freshLatch(name);
        BoolExpr[] fair = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stateClauses.add(ctx.mkImplies(or2(not1(p), body[t]), v[t]));
            fair[t] = or2(not1(v[t]), or2(not1(p), body[t]));
        }
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stepClauses.add(ctx.mkIff(v[t], or2(not1(p), or2(body[t], v[t + 1]))));
        }
        fairnessSignals.add(fair);
        return v;
    }

    private BoolExpr[] buildUntilLatch(int selfId, BoolExpr[] left, BoolExpr[] right, boolean strong, String name) {
        BoolExpr[] v = freshLatch(name);
        BoolExpr[] fair = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stateClauses.add(ctx.mkImplies(or2(not1(p), right[t]), v[t]));
            stateClauses.add(ctx.mkImplies(and2(p, and2(v[t], not1(right[t]))), left[t]));
            fair[t] = strong
                    ? or2(not1(v[t]), or2(not1(p), right[t]))
                    : or2(v[t], or2(not1(p), not1(left[t])));
        }
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stepClauses.add(ctx.mkIff(v[t], or2(not1(p), or2(right[t], and2(left[t], v[t + 1])))));
        }
        fairnessSignals.add(fair);
        return v;
    }

    private BoolExpr[] buildOnceLatch(int selfId, BoolExpr[] body, String name) {
        BoolExpr[] v = freshLatch(name);
        initClauses.add(ctx.mkIff(v[0], and2(parentPresent(selfId, 0), body[0])));
        for (int t = 0; t <= horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stateClauses.add(ctx.mkImplies(and2(p, body[t]), v[t]));
            stateClauses.add(ctx.mkImplies(v[t], p));
        }
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t + 1);
            stepClauses.add(ctx.mkIff(v[t + 1], and2(p, or2(body[t + 1], v[t]))));
        }
        return v;
    }

    private BoolExpr[] buildHistoricallyLatch(int selfId, BoolExpr[] body, String name) {
        BoolExpr[] v = freshLatch(name);
        initClauses.add(ctx.mkIff(v[0], or2(not1(parentPresent(selfId, 0)), body[0])));
        for (int t = 0; t <= horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stateClauses.add(ctx.mkImplies(and2(p, v[t]), body[t]));
            stateClauses.add(ctx.mkImplies(not1(p), v[t]));
        }
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t + 1);
            stepClauses.add(ctx.mkIff(v[t + 1], or2(not1(p), and2(body[t + 1], v[t]))));
        }
        return v;
    }

    private BoolExpr[] buildSinceLatch(int selfId, BoolExpr[] left, BoolExpr[] right, String name) {
        BoolExpr[] v = freshLatch(name);
        initClauses.add(ctx.mkIff(v[0], and2(parentPresent(selfId, 0), right[0])));
        for (int t = 0; t <= horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stateClauses.add(ctx.mkImplies(and2(p, right[t]), v[t]));
            stateClauses.add(ctx.mkImplies(v[t], p));
        }
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t + 1);
            stepClauses.add(ctx.mkIff(v[t + 1], and2(p, or2(right[t + 1], and2(left[t + 1], v[t])))));
        }
        return v;
    }

    private BoolExpr[] buildTriggeredLatch(int selfId, BoolExpr[] left, BoolExpr[] right, String name) {
        BoolExpr[] v = freshLatch(name);
        initClauses.add(ctx.mkIff(v[0], or2(not1(parentPresent(selfId, 0)), right[0])));
        for (int t = 0; t <= horizon; t++) {
            BoolExpr p = parentPresent(selfId, t);
            stateClauses.add(ctx.mkImplies(and2(p, v[t]), right[t]));
            stateClauses.add(ctx.mkImplies(not1(p), v[t]));
        }
        for (int t = 0; t < horizon; t++) {
            BoolExpr p = parentPresent(selfId, t + 1);
            stepClauses.add(ctx.mkIff(v[t + 1], or2(not1(p), and2(right[t + 1], or2(left[t + 1], v[t])))));
        }
        return v;
    }

    private BoolExpr[] anchorGuard(boolean initially, int selfId) {
        return anchorCache.computeIfAbsent(new AnchorKey(initially, selfId), k -> {
            BoolExpr[] guard = new BoolExpr[horizon + 1];
            if (initially) {
                BoolExpr[] prevAlive = freshLatch("prevAl!" + selfId);
                initClauses.add(not1(prevAlive[0]));
                for (int t = 0; t < horizon; t++)
                    stepClauses.add(ctx.mkIff(prevAlive[t + 1], slotAlive(selfId, t)));
                for (int t = 0; t <= horizon; t++)
                    guard[t] = and2(slotAlive(selfId, t), not1(prevAlive[t]));
            } else {
                BoolExpr[] nextAlive = freshLatch("nextAl!" + selfId);
                for (int t = 0; t < horizon; t++)
                    stepClauses.add(ctx.mkIff(nextAlive[t], slotAlive(selfId, t + 1)));
                for (int t = 0; t <= horizon; t++)
                    guard[t] = and2(slotAlive(selfId, t), not1(nextAlive[t]));
            }
            return guard;
        });
    }

    // ------------------------------------------------------------------
    // Direct frame evaluation for frame-dependent primitive/set captures
    // (supports state-local bodies and 1-step X / previous transitions)
    // ------------------------------------------------------------------

    private Value withEvalContext(int offset, java.util.function.Supplier<Value> action) {
        int prevOffset = activeOffset;
        activeOffset = offset;
        try {
            return action.get();
        } finally {
            activeOffset = prevOffset;
        }
    }

    Value evaluateSingle(Exp exp, Environment env, int t, boolean positive,
            boolean underBarrier, int offset) {
        EncodingBudget.check();
        if (exp instanceof Call c && lowering.markers.contains(c.function()))
            return evaluateSingle(c.args().getFirst(), env, t, positive, underBarrier, offset);

        if (t >= 0 && offset == 0 && isFrameConstantEnv(env.locals())) {
            FramePair fp = compileFormula(exp, env.self().id(), env.locals(), positive, underBarrier);
            return evaluators.get(t).bool(fp.truth()[t], fp.defined()[t]);
        }

        if (underBarrier && !positive) {
            Value value = evaluateSingle(exp, env, t, true, true, offset);
            return boolVal(not1(truthOf(value)), value.defined());
        }
        switch (exp) {
            case Call c when c.isLet() -> {
                return withEvalContext(offset, () -> evaluatorAt(t).let(c, atEnv(env, t),
                        bound -> evaluateSingle(c.args().get(2), bound, t, positive, underBarrier, offset)));
            }
            case Unary u when u.op() == UnaryOp.NOT -> {
                return evaluateSingle(u.arg(), env, t, !positive, underBarrier, offset);
            }
            case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                return evalSignedBinary(b, positive, lowering.guards.contains(b),
                        (sub, pos) -> evaluateSingle(sub, env, t, pos, underBarrier, offset), valueAlgebra);
            }
            case IfThenElse i -> {
                return evalSignedIfThenElse(i, positive,
                        (sub, pos) -> evaluateSingle(sub, env, t, pos, underBarrier, offset), valueAlgebra);
            }
            case Quantified q -> {
                NormalizedQuant nq = normalizeQuantifier(q.quantifier(), positive, underBarrier);
                Value v = withEvalContext(offset, () -> evaluatorAt(t).quantified(new Quantified(q.span(), nq.kind(), q.decls(), q.body()),
                        atEnv(env, t), bound -> evaluateSingle(q.body(), bound, t, nq.bodyPositive(), nq.underBarrier(), offset)));
                return nq.flipOuter() ? boolVal(not1(truthOf(v)), v.defined()) : v;
            }
            case Anchor a -> {
                if (offset != 0) throw new UnsupportedModel(a.span(),
                        "anchor inside temporal shift under captured primitive/set binding");
                BoolExpr guard = anchorGuard(a.initially(), env.self().id())[t];
                Value body = evaluateSingle(a.body(), env, t, positive, underBarrier, 0);
                return boolVal(ctx.mkImplies(guard, truthOf(body)), ctx.mkImplies(guard, body.defined()));
            }
            case Temporal temp -> {
                TemporalOp op = flipOp(temp.op(), positive);
                if (op == TemporalOp.X) {
                    if (offset + 1 > 1) throw new UnsupportedModel(temp.span(),
                            "captured primitive/set value crossing temporal next depth > 1 in k-induction");
                    if (t + 1 > horizon) {
                        throw new UnsupportedModel(temp.span(),
                                "captured temporal next operator exceeded 1-step unrolling horizon");
                    }
                    Value inner = evaluateSingle(temp.args().getFirst(), env, t + 1, positive, underBarrier, offset + 1);
                    BoolExpr p = parentPresent(env.self().id(), t + 1);
                    return boolVal(or2(not1(p), truthOf(inner)), ctx.mkImplies(p, inner.defined()));
                }
                if (op == TemporalOp.PREVIOUS) {
                    if (offset - 1 < -1) throw new UnsupportedModel(temp.span(),
                            "captured primitive/set value crossing temporal previous depth > 1 in k-induction");
                    if (offset == 0) usesCapturedPrevious = true;
                    if (t == 0) {
                        if (anchoredAtInit) return boolVal(ctx.mkBool(!positive), ctx.mkTrue());
                        BoolExpr hp0 = ensureHasPrev0();
                        ensurePrevFrame0();
                        Value inner = evaluateSingle(temp.args().getFirst(), env, -1, positive, underBarrier, offset - 1);
                        BoolExpr p = parentPresent(env.self().id(), -1);
                        BoolExpr trWhenPrev = positive ? and2(p, truthOf(inner)) : or2(not1(p), truthOf(inner));
                        BoolExpr tr = (BoolExpr) ctx.mkITE(hp0, trWhenPrev, ctx.mkBool(!positive));
                        BoolExpr def = ctx.mkImplies(hp0, ctx.mkImplies(p, inner.defined()));
                        return boolVal(tr, def);
                    }
                    Value inner = evaluateSingle(temp.args().getFirst(), env, t - 1, positive, underBarrier, offset - 1);
                    BoolExpr p = parentPresent(env.self().id(), t - 1);
                    BoolExpr tr = positive ? and2(p, truthOf(inner)) : or2(not1(p), truthOf(inner));
                    return boolVal(tr, ctx.mkImplies(p, inner.defined()));
                }
                throw new UnsupportedModel(temp.span(),
                        "unbounded temporal operator " + op + " over captured primitive/set value in k-induction");
            }
            default -> {
                Value v = withEvalContext(offset, () -> evaluatorAt(t).evaluateLocal(exp, atEnv(env, t), false));
                return positive ? v : boolVal(not1(truthOf(v)), v.defined());
            }
        }
    }

    // ------------------------------------------------------------------
    // Utility helpers
    // ------------------------------------------------------------------

    private final SignedBoolAlgebra<FramePair> framePairAlgebra = new SignedBoolAlgebra<>() {
        @Override public FramePair combine(FramePair a, FramePair b, boolean conjunction) {
            return combinePairs(a, b, conjunction);
        }
        @Override public FramePair guardDefined(FramePair leftNeg, FramePair leftPos, FramePair right, FramePair combined) {
            BoolExpr[] defs = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++)
                defs[t] = and2(leftNeg.defined()[t], ctx.mkImplies(leftPos.truth()[t], right.defined()[t]));
            return new FramePair(defs, combined.truth());
        }
    };

    private final SignedBoolAlgebra<Value> valueAlgebra = new SignedBoolAlgebra<>() {
        @Override public Value combine(Value a, Value b, boolean conjunction) {
            return combineValue(a, b, conjunction);
        }
        @Override public Value guardDefined(Value leftNeg, Value leftPos, Value right, Value combined) {
            return boolVal(truthOf(combined), and2(leftNeg.defined(), ctx.mkImplies(truthOf(leftPos), right.defined())));
        }
    };

    SignedBoolAlgebra<FramePair> framePairAlgebra() { return framePairAlgebra; }
    SignedBoolAlgebra<Value> valueAlgebra() { return valueAlgebra; }

    static Binary foldBinary(Binary b) {
        if (b.operands().size() == 2) return b;
        Exp folded = b.operands().getFirst();
        for (Exp operand : b.operands().subList(1, b.operands().size()))
            folded = new Binary(b.span(), b.op(), List.of(folded, operand));
        return (Binary) folded;
    }

    static NormalizedQuant normalizeQuantifier(Quantifier kind, boolean positive, boolean underBarrier) {
        if (kind == Quantifier.NO) {
            return new NormalizedQuant(positive ? Quantifier.ALL : Quantifier.SOME, !positive, underBarrier, false);
        }
        if (kind == Quantifier.ALL || kind == Quantifier.SOME) {
            Quantifier eff = positive ? kind : (kind == Quantifier.ALL ? Quantifier.SOME : Quantifier.ALL);
            return new NormalizedQuant(eff, positive, underBarrier, false);
        }
        // ONE / LONE counting barriers retain classical outer negation.
        return new NormalizedQuant(kind, true, true, !positive);
    }

    static <T> T evalSignedBinary(Binary b, boolean positive, boolean guarded,
            java.util.function.BiFunction<Exp, Boolean, T> eval, SignedBoolAlgebra<T> alg) {
        Binary bin = foldBinary(b);
        Exp left = bin.operands().get(0), right = bin.operands().get(1);
        if (bin.op() == BinaryOp.AND || bin.op() == BinaryOp.OR) {
            T a = eval.apply(left, positive);
            if (a == null) return null;
            T c = eval.apply(right, positive);
            if (c == null) return null;
            return alg.combine(a, c, (bin.op() == BinaryOp.AND) == positive);
        }
        if (bin.op() == BinaryOp.IMPLIES) {
            T a = eval.apply(left, !positive);
            if (a == null) return null;
            T c = eval.apply(right, positive);
            if (c == null) return null;
            T res = alg.combine(a, c, !positive);
            if (guarded) {
                T leftPos = eval.apply(left, true);
                if (leftPos == null) return null;
                return alg.guardDefined(a, leftPos, c, res);
            }
            return res;
        }
        T a = eval.apply(left, true), na = eval.apply(left, false);
        T c = eval.apply(right, true), nc = eval.apply(right, false);
        if (a == null || na == null || c == null || nc == null) return null;
        boolean iff = (bin.op() == BinaryOp.IFF) == positive;
        return iff ? alg.combine(alg.combine(na, c, false), alg.combine(nc, a, false), true)
                : alg.combine(alg.combine(a, nc, true), alg.combine(na, c, true), false);
    }

    static <T> T evalSignedIfThenElse(IfThenElse i, boolean positive,
            java.util.function.BiFunction<Exp, Boolean, T> eval, SignedBoolAlgebra<T> alg) {
        T c = eval.apply(i.condition(), true), nc = eval.apply(i.condition(), false);
        T a = eval.apply(i.then(), positive), b = eval.apply(i.otherwise(), positive);
        if (c == null || nc == null || a == null || b == null) return null;
        return positive ? alg.combine(alg.combine(nc, a, false), alg.combine(c, b, false), true)
                : alg.combine(alg.combine(c, a, true), alg.combine(nc, b, true), false);
    }

    static int effectiveTimeoutMillis(Z3Options options, int defaultMs, int maxCapMs) {
        int unclamped = unclampedTimeoutMillis(options, defaultMs, maxCapMs);
        long remaining = EncodingBudget.remainingMillis();
        if (remaining >= 0L) return (int) Math.min(unclamped, Math.max(1L, remaining));
        return unclamped;
    }

    private static int unclampedTimeoutMillis(Z3Options options, int defaultMs, int maxCapMs) {
        long t = options.timeoutMillis() > 0 ? options.timeoutMillis() : defaultMs;
        if (maxCapMs > 0 && t > maxCapMs) t = maxCapMs;
        return (int) Math.min(Integer.MAX_VALUE, t);
    }

    static int upfrontProbeBudgetMillis() {
        long budgetRem = EncodingBudget.remainingMillis();
        if (budgetRem < 0L) return MAX_UPFRONT_PROBE_TIMEOUT_MS;
        long share = budgetRem / 4;
        if (share < MIN_UPFRONT_PROBE_BUDGET_MS) return 0;
        return (int) Math.min(MAX_UPFRONT_PROBE_TIMEOUT_MS, share);
    }

    static int upfrontProbeQueryTimeoutMillis(int fullTimeoutMs) {
        long rem = EncodingBudget.remainingMillis();
        if (rem < 0L) return fullTimeoutMs;
        if (rem == 0L) return 0;
        return (int) Math.min(fullTimeoutMs, rem);
    }

    static void configureSolver(Context ctx, Solver solver, Z3Options options, int defaultTimeoutMs, int maxCapMs) {
        Params params = ctx.mkParams();
        int timeout = effectiveTimeoutMillis(options, defaultTimeoutMs, maxCapMs);
        params.add("timeout", timeout);
        params.add("rlimit", options.resourceLimit());
        solver.setParameters(params);
    }

    static Solver newSolver(Context ctx, Z3Options options) {
        return newSolver(ctx, options, DEFAULT_KINDUCTION_TIMEOUT_MS, 0);
    }

    static Solver newSolver(Context ctx, Z3Options options, int defaultTimeoutMs, int maxCapMs) {
        Solver solver = ctx.mkSolver();
        configureSolver(ctx, solver, options, defaultTimeoutMs, maxCapMs);
        return solver;
    }

    static boolean checkSat(Solver solver, Z3Options options) {
        return checkSat(solver, options, DEFAULT_KINDUCTION_TIMEOUT_MS, 0);
    }

    static boolean checkSat(Solver solver, Z3Options options, int defaultTimeoutMs, int maxCapMs) {
        int unclamped = unclampedTimeoutMillis(options, defaultTimeoutMs, maxCapMs);
        long beforeRemaining = EncodingBudget.remainingMillis();
        boolean clampedByBudget = beforeRemaining >= 0L && beforeRemaining < unclamped;
        int effective = clampedByBudget ? (int) Math.max(1L, beforeRemaining) : unclamped;
        Status status = solver.check();
        String reason = solver.getReasonUnknown();
        if (status == Status.UNKNOWN && SolverSession.isTimeoutReason(reason, effective, options.resourceLimit())) {
            EncodingBudget.check();
            if (clampedByBudget) {
                throw new Z3Backend.Inconclusive("encoding timeout reached during solver search");
            }
            throw timeoutInconclusive(reason, effective, options.timeoutMillis() == 0);
        }
        return Z3Backend.isSat(status, reason);
    }

    static Z3Backend.Inconclusive timeoutInconclusive(String reason, int effective, boolean isDefault) {
        return new Z3Backend.Inconclusive("UNKNOWN: " + reason + " ("
                + (isDefault ? "default k-induction " : "") + "solver-check timeout=" + effective
                + " ms). " + (isDefault ? "Pass --timeout <ms> (e.g. --timeout 60000)" : "Raise --timeout (milliseconds)")
                + " to allow more time per check.");
    }

    static TemporalOp flipOp(TemporalOp op, boolean positive) {
        if (positive) return op;
        return switch (op) {
            case F -> TemporalOp.G;
            case G -> TemporalOp.F;
            case U -> TemporalOp.W;
            case W -> TemporalOp.U;
            case ONCE -> TemporalOp.HISTORICALLY;
            case HISTORICALLY -> TemporalOp.ONCE;
            case SINCE -> TemporalOp.TRIGGERED;
            case TRIGGERED -> TemporalOp.SINCE;
            default -> op;
        };
    }

    FramePair negatePair(FramePair value) {
        if (value == null) return null;
        BoolExpr[] truths = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) truths[t] = not1(value.truth()[t]);
        return new FramePair(value.defined(), truths);
    }

    private FramePair combinePairs(FramePair a, FramePair b, boolean conjunction) {
        BoolExpr[] defs = new BoolExpr[horizon + 1];
        BoolExpr[] truths = new BoolExpr[horizon + 1];
        for (int t = 0; t <= horizon; t++) {
            defs[t] = and2(a.defined()[t], b.defined()[t]);
            truths[t] = conjunction ? and2(a.truth()[t], b.truth()[t]) : or2(a.truth()[t], b.truth()[t]);
        }
        return new FramePair(defs, truths);
    }

    private Value combineValue(Value a, Value b, boolean conjunction) {
        return boolVal(conjunction ? and2(truthOf(a), truthOf(b)) : or2(truthOf(a), truthOf(b)),
                and2(a.defined(), b.defined()));
    }

    private Value boolVal(BoolExpr tr, BoolExpr def) { return evaluators.getFirst().bool(tr, def); }

    static BoolExpr truthOf(Value v) { return (BoolExpr) v.terms().getFirst().value(); }

    private Environment atEnv(Environment env, int t) {
        return new Environment(slotAt(env.self().id(), t), env.locals());
    }

    private static boolean allTermsConstant(Value v) {
        for (Term term : v.terms()) {
            for (Expr<?> e : term.tuple())
                if (!e.isNumeral() && !e.isTrue() && !e.isFalse() && !e.isString()) return false;
        }
        return true;
    }

    static boolean isFrameConstantEnv(Map<String, Value> locals) {
        if (locals.isEmpty()) return true;
        for (Value v : locals.values()) {
            if (!v.defined().isTrue() && !v.defined().isFalse()) return false;
            for (Term term : v.terms()) {
                if (!term.active().isTrue() && !term.active().isFalse()) return false;
                for (Expr<?> e : term.tuple())
                    if (!e.isNumeral() && !e.isTrue() && !e.isFalse() && !e.isString()) return false;
            }
        }
        return true;
    }

    static Map<String, ConstBinding> constBindingKey(Map<String, Value> locals) {
        if (locals.isEmpty()) return Map.of();
        Map<String, ConstBinding> out = new TreeMap<>();
        for (var entry : locals.entrySet()) {
            List<String> atoms = new ArrayList<>();
            for (Term term : entry.getValue().terms()) {
                StringBuilder sb = new StringBuilder();
                sb.append(term.active().isTrue() ? "1:" : "0:");
                for (Expr<?> e : term.tuple()) sb.append(e.toString()).append(',');
                atoms.add(sb.toString());
            }
            out.put(entry.getKey(), new ConstBinding(entry.getValue().types(), atoms));
        }
        return out;
    }

    private static boolean containsTemporalX(Ir.Node node) {
        if (node instanceof Temporal t && t.op() == TemporalOp.X) return true;
        for (Ir.Node child : Core.children(node)) if (containsTemporalX(child)) return true;
        return false;
    }

}
