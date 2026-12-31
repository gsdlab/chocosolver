package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.*;
import static org.clafer.frontend.Ir.*;
import org.clafer.frontend.Ir.Quantifier;
import org.clafer.z3.ExpressionEncoder.Environment;
import org.clafer.z3.ExpressionEncoder.Value;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;
import org.clafer.z3.TemporalTester.FramePair;

/**
 * Deterministic safety-assertion monitor compiler implementing {@code SafetyDuality} and
 * {@code SafetySpec} from {@code clafer-semantics/Clafer/Behavioral/TemporalTester.lean}.
 *
 * <p>Compiles strict {@code Defined} and signed {@code Truth} separately into deterministic
 * past-time invariants (zero nondeterministic prophecy):
 * <ul>
 *   <li>Pure past / state-local assertions ({@code IsPastOnly}) compile directly.</li>
 *   <li>Safety future wrappers ({@code G}, {@code !F}, {@code X}, {@code W}, {@code !U},
 *       {@code finally}, guarded implications, conjunctions, universal quantifiers, and
 *       1-step relational {@code let}/{@code all} + {@code X}) dualize exactly to past latches
 *       preserving T2 parent-lifetime cancellation.</li>
 *   <li>Strict {@code Defined} of liveness assertions ({@code F}, {@code U}) still dualizes
 *       exactly to {@code Lifetime.once}, while liveness {@code Truth} is explicitly marked
 *       unsupported so k-induction reports {@code INCONCLUSIVE} rather than unsoundly relaxing it.</li>
 * </ul>
 */
final class SafetyAssertionCompiler {
    record Monitor(
            List<BoolExpr> initClauses,
            List<BoolExpr> stateClauses,
            List<BoolExpr> stepClauses,
            List<BoolExpr[]> latches,
            BoolExpr[] holds,
            boolean oneStepEdge) {
        void assertInto(Solver solver, boolean anchoredAtInit) {
            if (anchoredAtInit) for (BoolExpr c : initClauses) solver.add(c);
            for (BoolExpr c : stateClauses) solver.add(c);
            for (BoolExpr c : stepClauses) solver.add(c);
        }
    }

    record CompiledAssertion(
            Monitor defined,
            String definedUnsupported,
            Monitor truth,
            String truthUnsupported) {}

    private final TemporalTester tester;
    private final Context ctx;
    private final int horizon;

    SafetyAssertionCompiler(TemporalTester tester) {
        this.tester = tester;
        this.ctx = tester.ctx;
        this.horizon = tester.horizon;
    }

    CompiledAssertion compile(Ir.Assertion assertion) {
        TemporalEncoding.Attached attached = TemporalEncoding.attached(assertion);
        SlotAllocator first = tester.frames.getFirst();
        List<Slot> contexts = attached.type() == null
                ? List.of(first.root)
                : first.extent(first.declarations.get(attached.type()));

        Builder defBuilder = new Builder();
        String defUnsupported = null;
        for (Slot self : contexts) {
            BoolExpr[] guard = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) guard[t] = tester.slotAlive(self.id(), t);
            String err = defBuilder.compileDefined(guard, self.id(), Map.of(), attached.body());
            if (err != null) { defUnsupported = err; break; }
        }
        Monitor defMonitor = defUnsupported == null ? defBuilder.build() : null;

        Builder truthBuilder = new Builder();
        String truthUnsupported = null;
        for (Slot self : contexts) {
            BoolExpr[] guard = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) guard[t] = tester.slotAlive(self.id(), t);
            String err = truthBuilder.compileTruth(guard, self.id(), Map.of(), attached.body(), true);
            if (err != null) { truthUnsupported = err; break; }
        }
        Monitor truthMonitor = truthUnsupported == null ? truthBuilder.build() : null;

        return new CompiledAssertion(defMonitor, defUnsupported, truthMonitor, truthUnsupported);
    }

    /** True iff {@code exp} contains no future operators ({@code X}, {@code G}, {@code W}, {@code F}, {@code U}, {@code finally}). */
    static boolean isPastOnly(Ir.Node node) {
        if (node instanceof Temporal t) {
            if (t.op() == TemporalOp.X || t.op() == TemporalOp.G || t.op() == TemporalOp.W
                    || t.op() == TemporalOp.F || t.op() == TemporalOp.U) return false;
        }
        if (node instanceof Anchor a && !a.initially()) return false;
        for (Ir.Node child : Core.children(node)) if (!isPastOnly(child)) return false;
        return true;
    }

    /** True iff {@code node} contains an {@code initially} anchor (whose positive and negative signed evaluations overlap away from birth). */
    private static boolean containsInitially(Ir.Node node) {
        if (node instanceof Anchor a && a.initially()) return true;
        for (Ir.Node child : Core.children(node)) if (containsInitially(child)) return true;
        return false;
    }

    private final class Builder {
        private static final int MAX_DISJUNCTION_SPLITS = 16;

        private record PastKey(int expId, int selfId, Map<String, TemporalTester.ConstBinding> locals, boolean positive, boolean raw) {}
        private record SignedExp(Exp exp, boolean positive) {}

        private final List<BoolExpr> initClauses = new ArrayList<>();
        private final List<BoolExpr> stateClauses = new ArrayList<>();
        private final List<BoolExpr> stepClauses = new ArrayList<>();
        private final List<BoolExpr[]> latches = new ArrayList<>();
        private final List<List<BoolExpr>> obligationsByFrame = new ArrayList<>();
        private final Map<Integer, BoolExpr[]> startsCache = new HashMap<>();
        private final Map<Exp, Integer> pastExpIds = new IdentityHashMap<>();
        private final Map<PastKey, FramePair> pastCache = new HashMap<>();
        private boolean oneStepEdge;
        private int disjunctionSplits;

        Builder() {
            for (int t = 0; t <= horizon; t++) obligationsByFrame.add(new ArrayList<>());
        }

        Monitor build() {
            BoolExpr[] holds = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) holds[t] = tester.all(obligationsByFrame.get(t));
            return new Monitor(initClauses, stateClauses, stepClauses, latches, holds, oneStepEdge);
        }

        private void require(int t, BoolExpr clause) {
            if (!clause.isTrue()) obligationsByFrame.get(t).add(clause);
        }

        private void requireAll(BoolExpr[] guard, BoolExpr[] prop) {
            for (int t = 0; t <= horizon; t++) require(t, ctx.mkImplies(guard[t], prop[t]));
        }

        private BoolExpr[] newLatch(String prefix) {
            BoolExpr[] arr = tester.freshUnregisteredLatch(prefix);
            latches.add(arr);
            return arr;
        }

        private BoolExpr[] prevGuard(BoolExpr[] guard, String prefix) {
            BoolExpr[] prev = newLatch(prefix);
            initClauses.add(tester.not1(prev[0]));
            for (int t = 0; t < horizon; t++)
                stepClauses.add(ctx.mkIff(prev[t + 1], guard[t]));
            return prev;
        }

        private BoolExpr[] onceGuard(int selfId, BoolExpr[] guard, String prefix) {
            if (selfId == 0 && TemporalTester.allTrue(guard)) return tester.constArray(ctx.mkTrue());
            BoolExpr[] once = newLatch(prefix);
            initClauses.add(ctx.mkIff(once[0], tester.and2(tester.parentPresent(selfId, 0), guard[0])));
            for (int t = 0; t <= horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t);
                stateClauses.add(ctx.mkImplies(tester.and2(p, guard[t]), once[t]));
                stateClauses.add(ctx.mkImplies(once[t], p));
            }
            for (int t = 0; t < horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t + 1);
                stepClauses.add(ctx.mkIff(once[t + 1], tester.and2(p, tester.or2(guard[t + 1], once[t]))));
            }
            return once;
        }

        private BoolExpr[] startsGuard(int selfId) {
            return startsCache.computeIfAbsent(selfId, id -> {
                BoolExpr[] prevAlive = newLatch("mPrevAl!" + id);
                initClauses.add(tester.not1(prevAlive[0]));
                for (int t = 0; t < horizon; t++)
                    stepClauses.add(ctx.mkIff(prevAlive[t + 1], tester.slotAlive(id, t)));
                BoolExpr[] g = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++)
                    g[t] = tester.and2(tester.slotAlive(id, t), tester.not1(prevAlive[t]));
                return g;
            });
        }

        private BoolExpr[] nextGuard(int selfId, BoolExpr[] guard, String prefix) {
            BoolExpr[] prevG = prevGuard(guard, prefix);
            BoolExpr[] nextG = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++)
                nextG[t] = tester.and2(prevG[t], tester.parentPresent(selfId, t));
            return nextG;
        }

        private String compileSub(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                Exp exp, boolean positive, boolean definedMode) {
            return definedMode
                    ? compileDefined(guard, selfId, locals, exp)
                    : compileTruth(guard, selfId, locals, exp, positive);
        }

        /**
         * Shared anchor compilation for both strict {@code Defined} and signed {@code Truth}.
         * For {@code finally}, dualizes {@code g -> (alive /\ X !alive -> prop)} to
         * {@code Y(g /\ alive) /\ !alive -> Y(prop)} so nested {@code G (finally ...)} or
         * {@code X (finally ...)} only fires at actual death transitions.
         */
        private String compileAnchor(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                Anchor a, boolean positive, boolean definedMode) {
            if (a.initially()) {
                BoolExpr[] starts = startsGuard(selfId);
                BoolExpr[] nextG = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++) nextG[t] = tester.and2(guard[t], starts[t]);
                return compileSub(nextG, selfId, locals, a.body(), positive, definedMode);
            }
            if (!isPastOnly(a.body())) return "finally assertion with future subformula";
            FramePair bp = evalPast(a.body(), selfId, locals, definedMode || positive);
            if (bp == null) return "past operator over captured primitive/set value in finally";
            BoolExpr[] activeGuard = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++)
                activeGuard[t] = tester.and2(guard[t], tester.slotAlive(selfId, t));
            BoolExpr[] prevActive = prevGuard(activeGuard, definedMode ? "mFinDG" : "mFinTG");
            BoolExpr[] prevProp = newLatch(definedMode ? "mFinDD" : "mFinTT");
            BoolExpr[] prop = definedMode ? bp.defined() : bp.truth();
            initClauses.add(prevProp[0]);
            for (int t = 0; t < horizon; t++) stepClauses.add(ctx.mkIff(prevProp[t + 1], prop[t]));
            for (int t = 0; t <= horizon; t++)
                require(t, ctx.mkImplies(tester.and2(prevActive[t], tester.not1(tester.slotAlive(selfId, t))), prevProp[t]));
            return null;
        }

        // --------------------------------------------------------------
        // Deterministic strict Defined compilation (SafetyDuality)
        // --------------------------------------------------------------

        String compileDefined(BoolExpr[] guard, int selfId, Map<String, Value> locals, Exp exp) {
            EncodingBudget.check();
            if (exp instanceof Call c && tester.lowering.markers.contains(c.function()))
                return compileDefined(guard, selfId, locals, c.args().getFirst());

            if (isPastOnly(exp)) {
                FramePair fp = evalPast(exp, selfId, locals, true);
                if (fp == null) return "past operator over captured primitive/set value in assertion";
                requireAll(guard, fp.defined());
                return null;
            }

            switch (exp) {
                case Unary u when u.op() == UnaryOp.NOT -> {
                    return compileDefined(guard, selfId, locals, u.arg());
                }
                case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                    Binary bin = TemporalTester.foldBinary(b);
                    Exp left = bin.operands().get(0), right = bin.operands().get(1);
                    String err = compileDefined(guard, selfId, locals, left);
                    if (err != null) return err;
                    if (bin.op() == BinaryOp.IMPLIES && tester.lowering.guards.contains(b)) {
                        if (!isPastOnly(left)) return "guarded implication with non-past guard in assertion";
                        FramePair lp = evalPast(left, selfId, locals, true);
                        if (lp == null) return "past operator over captured primitive/set value in guard";
                        BoolExpr[] guarded = new BoolExpr[horizon + 1];
                        for (int t = 0; t <= horizon; t++) guarded[t] = tester.and2(guard[t], lp.truth()[t]);
                        return compileDefined(guarded, selfId, locals, right);
                    }
                    return compileDefined(guard, selfId, locals, right);
                }
                case IfThenElse i -> {
                    String err = compileDefined(guard, selfId, locals, i.condition());
                    if (err != null) return err;
                    err = compileDefined(guard, selfId, locals, i.then());
                    if (err != null) return err;
                    return compileDefined(guard, selfId, locals, i.otherwise());
                }
                case Anchor a -> {
                    return compileAnchor(guard, selfId, locals, a, true, true);
                }
                case Temporal temp -> {
                    return switch (temp.op()) {
                        case X -> compileDefined(nextGuard(selfId, guard, "mNextDG"), selfId, locals, temp.args().getFirst());
                        case G, F -> compileDefined(onceGuard(selfId, guard, "mAlwDG"), selfId, locals, temp.args().getFirst());
                        case W, U -> {
                            BoolExpr[] once = onceGuard(selfId, guard, "mUnDG");
                            String err = compileDefined(once, selfId, locals, temp.args().getFirst());
                            yield err != null ? err : compileDefined(once, selfId, locals, temp.args().get(1));
                        }
                        default -> "nested future operator inside past operator " + temp.op() + " in assertion";
                    };
                }
                case Call c when c.isLet() -> {
                    return compileLet(guard, selfId, locals, c, true, true);
                }
                case Quantified q -> {
                    return compileQuant(guard, selfId, locals, q, true, true);
                }
                default -> {
                    return "unsupported future construct in assertion definedness";
                }
            }
        }

        private String compileLet(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                Call c, boolean positive, boolean definedMode) {
            Exp rhs = c.args().get(1), body = c.args().get(2);
            if (!isStateLocal(rhs)) return "temporal operator in let binding RHS of assertion";
            Value sample = evalPastValue(rhs, selfId, locals, 0);
            boolean needsOccurrences = sample != null
                    && sample.kind() != Kind.OBJECT
                    && sample.kind() != Kind.BOOLEAN
                    && ExpressionEncoder.aggregates(body);
            Value occSample = needsOccurrences
                    ? tester.evaluators.getFirst().occurrences(rhs, new Environment(tester.slotAt(selfId, 0), locals))
                    : null;
            if (definedMode) {
                for (int t = 0; t <= horizon; t++) {
                    Value rhsVal = t == 0 ? sample : evalPastValue(rhs, selfId, locals, t);
                    if (rhsVal == null) return "unsupported let RHS in assertion";
                    BoolExpr rhsDef = rhsVal.defined();
                    if (needsOccurrences) {
                        Value occVal = t == 0 ? occSample
                                : tester.evaluators.get(t).occurrences(rhs, new Environment(tester.slotAt(selfId, t), locals));
                        rhsDef = tester.and2(rhsDef, occVal.defined());
                    }
                    require(t, ctx.mkImplies(guard[t], rhsDef));
                }
            }
            if (isOneStep(body)) {
                oneStepEdge = true;
                final boolean innerSign = definedMode || positive;
                for (int t = 1; t <= horizon; t++) {
                    final int prevT = t - 1;
                    final int curT = t;
                    Value res = tester.evaluators.get(prevT).let(c,
                            new Environment(tester.slotAt(selfId, prevT), locals),
                            bound -> evalOneStep(body, bound, prevT, curT, innerSign));
                    require(curT, ctx.mkImplies(guard[prevT], definedMode ? res.defined() : TemporalTester.truthOf(res)));
                }
                return null;
            }
            String var = ((NameExp) c.args().getFirst()).name();
            if (sample != null) {
                Value boundSample = new Value(sample.types(), sample.terms(), ctx.mkTrue());
                Value boundOcc = occSample == null ? null : new Value(occSample.types(), occSample.terms(), ctx.mkTrue());
                String occKey = ExpressionEncoder.occurrencesOf(var);
                if (TemporalTester.isFrameConstantEnv(Map.of(var, boundSample))
                        && (boundOcc == null || TemporalTester.isFrameConstantEnv(Map.of(occKey, boundOcc)))) {
                    Map<String, Value> nextLocals = new HashMap<>(locals);
                    nextLocals.put(var, boundSample);
                    nextLocals.remove(occKey);
                    if (boundOcc != null) nextLocals.put(occKey, boundOcc);
                    return compileSub(guard, selfId, nextLocals, body, positive, definedMode);
                }
            }
            if (extractCommonNext(body) != null)
                return "1-step relational let assertion requires a state-local body inside X";
            return "unbounded temporal operator under let binding in assertion";
        }

        private String compileQuant(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                Quantified q, boolean positive, boolean definedMode) {
            for (Decl d : q.decls()) if (!isStateLocal(d.set()))
                return "temporal operator in quantifier domain of assertion";
            boolean bodySign = true;
            if (!definedMode) {
                TemporalTester.NormalizedQuant nq = TemporalTester.normalizeQuantifier(q.quantifier(), positive, false);
                if (q.quantifier() == Quantifier.ONE || q.quantifier() == Quantifier.LONE)
                    return "counting quantifier (" + q.quantifier() + ") over future subformula in assertion";
                if (nq.kind() != Quantifier.ALL)
                    return "existential quantifier over future subformula in assertion";
                bodySign = nq.bodyPositive();
            }
            if (isOneStep(q.body())) {
                oneStepEdge = true;
                if (definedMode) {
                    for (int t = 0; t <= horizon; t++) {
                        final int time = t;
                        // Evaluate dependent domains in their binding environments, without
                        // imposing the body until the adjacent target frame is available.
                        Value domains = tester.evaluators.get(t).quantified(q,
                                new Environment(tester.slotAt(selfId, t), locals),
                                bound -> tester.evaluators.get(time).bool(ctx.mkTrue(), ctx.mkTrue()));
                        require(t, ctx.mkImplies(guard[t], domains.defined()));
                    }
                }
                final boolean innerSign = definedMode || bodySign;
                for (int t = 1; t <= horizon; t++) {
                    final int prevT = t - 1;
                    final int curT = t;
                    Value res = tester.evaluators.get(prevT).quantified(
                            new Quantified(q.span(), Quantifier.ALL, q.decls(), q.body()),
                            new Environment(tester.slotAt(selfId, prevT), locals),
                            bound -> evalOneStep(q.body(), bound, prevT, curT, innerSign));
                    require(curT, ctx.mkImplies(guard[prevT], definedMode ? res.defined() : TemporalTester.truthOf(res)));
                }
                return null;
            }
            boolean allObject = true;
            for (Decl d : q.decls()) {
                Value sample = tester.evaluators.getFirst().evaluate(d.set(), new Environment(tester.slotAt(selfId, 0), locals));
                if (sample.types().size() != 1 || sample.kind() != Kind.OBJECT) { allObject = false; break; }
            }
            if (allObject && q.decls().size() == 1 && q.decls().getFirst().locals().size() == 1) {
                Decl d = q.decls().getFirst();
                String var = d.locals().getFirst().text();
                Value[] sets = new Value[horizon + 1];
                for (int t = 0; t <= horizon; t++) {
                    sets[t] = tester.evaluators.get(t).evaluate(d.set(), new Environment(tester.slotAt(selfId, t), locals));
                    if (definedMode) require(t, ctx.mkImplies(guard[t], sets[t].defined()));
                }
                List<Slot> pool = candidatePool(sets[0]);
                for (Slot cand : pool) {
                    BoolExpr[] memGuard = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++)
                        memGuard[t] = tester.and2(guard[t], slotInSet(sets[t], cand.id()));
                    Map<String, Value> nextLocals = new HashMap<>(locals);
                    nextLocals.put(var, new Value(sets[0].types(),
                            List.of(new ExpressionEncoder.Term(ctx.mkTrue(), ctx.mkInt(cand.id()))), ctx.mkTrue()));
                    nextLocals.remove(ExpressionEncoder.occurrencesOf(var));
                    String err = compileSub(memGuard, selfId, nextLocals, q.body(), bodySign, definedMode);
                    if (err != null) return err;
                }
                return null;
            }
            if (extractCommonNext(q.body()) != null)
                return "1-step relational quantified assertion requires a state-local body inside X";
            return "quantified temporal assertion outside deterministic safety fragment";
        }

        /**
         * The two-state fragment of {@code SafetyDuality.IsOneStep}. Counting quantifiers
         * with future bodies remain outside this evaluator: they require classical raw truth.
         */
        private boolean isOneStep(Exp exp) {
            if (isStateLocal(exp)) return true;
            return switch (exp) {
                case Call c when tester.lowering.markers.contains(c.function()) -> isOneStep(c.args().getFirst());
                case Unary u when u.op() == UnaryOp.NOT -> isOneStep(u.arg());
                case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) ->
                    b.operands().stream().allMatch(this::isOneStep);
                case IfThenElse i -> isOneStep(i.condition()) && isOneStep(i.then()) && isOneStep(i.otherwise());
                case Temporal temp -> temp.op() == TemporalOp.X && isStateLocal(temp.args().getFirst());
                case Call c when c.isLet() -> isStateLocal(c.args().get(1)) && isOneStep(c.args().get(2));
                case Quantified q -> q.quantifier() != Quantifier.ONE && q.quantifier() != Quantifier.LONE
                        && q.decls().stream().allMatch(d -> isStateLocal(d.set())) && isOneStep(q.body());
                default -> false;
            };
        }

        /**
         * Implements {@code SafetyDuality.evalOneStepDefined}/{@code evalOneStepDenote}:
         * bindings and local leaves use the source frame; each X leaf uses the target frame
         * with T2 cancellation in both signs. Cancellation must not guard the whole body,
         * since its source-frame truth and strict definedness still matter after parent death.
         */
        private Value evalOneStep(Exp exp, Environment env, int source, int target, boolean positive) {
            EncodingBudget.check();
            if (isStateLocal(exp)) return evalSingleAt(exp, env, source, positive);
            return switch (exp) {
                case Call c when tester.lowering.markers.contains(c.function()) ->
                    evalOneStep(c.args().getFirst(), env, source, target, positive);
                case Unary u when u.op() == UnaryOp.NOT -> evalOneStep(u.arg(), env, source, target, !positive);
                case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) ->
                    TemporalTester.evalSignedBinary(b, positive, tester.lowering.guards.contains(b),
                            (sub, pos) -> evalOneStep(sub, env, source, target, pos), tester.valueAlgebra());
                case IfThenElse i -> TemporalTester.evalSignedIfThenElse(i, positive,
                        (sub, pos) -> evalOneStep(sub, env, source, target, pos), tester.valueAlgebra());
                case Temporal temp when temp.op() == TemporalOp.X -> {
                    Value body = evalSingleAt(temp.args().getFirst(), env, target, positive);
                    BoolExpr parent = tester.parentPresent(env.self().id(), target);
                    yield tester.evaluators.get(source).bool(ctx.mkImplies(parent, TemporalTester.truthOf(body)),
                            ctx.mkImplies(parent, body.defined()));
                }
                case Call c when c.isLet() -> tester.evaluators.get(source).let(c, env,
                        bound -> evalOneStep(c.args().get(2), bound, source, target, positive));
                case Quantified q -> {
                    TemporalTester.NormalizedQuant nq = TemporalTester.normalizeQuantifier(q.quantifier(), positive, false);
                    yield tester.evaluators.get(source).quantified(
                            new Quantified(q.span(), nq.kind(), q.decls(), q.body()), env,
                            bound -> evalOneStep(q.body(), bound, source, target, nq.bodyPositive()));
                }
                default -> throw new IllegalArgumentException("not a 1-step safety expression: " + exp);
            };
        }

        // --------------------------------------------------------------
        // Deterministic signed Truth compilation (SafetyDuality)
        // --------------------------------------------------------------

        String compileTruth(BoolExpr[] guard, int selfId, Map<String, Value> locals, Exp exp, boolean positive) {
            EncodingBudget.check();
            if (exp instanceof Call c && tester.lowering.markers.contains(c.function()))
                return compileTruth(guard, selfId, locals, c.args().getFirst(), positive);

            if (isPastOnly(exp)) {
                FramePair fp = evalPast(exp, selfId, locals, positive);
                if (fp == null) return "past operator over captured primitive/set value in assertion";
                requireAll(guard, fp.truth());
                return null;
            }

            switch (exp) {
                case Unary u when u.op() == UnaryOp.NOT -> {
                    return compileTruth(guard, selfId, locals, u.arg(), !positive);
                }
                case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                    Exp lifted = extractCommonNext(b);
                    if (lifted != null) {
                        return compileTruth(nextGuard(selfId, guard, "mNextTG"), selfId, locals, lifted, positive);
                    }
                    Binary bin = TemporalTester.foldBinary(b);
                    Exp left = bin.operands().get(0), right = bin.operands().get(1);
                    if ((bin.op() == BinaryOp.AND && positive) || (bin.op() == BinaryOp.OR && !positive)) {
                        String err = compileTruth(guard, selfId, locals, left, positive);
                        return err != null ? err : compileTruth(guard, selfId, locals, right, positive);
                    }
                    if (bin.op() == BinaryOp.IMPLIES && !positive) {
                        String err = compileTruth(guard, selfId, locals, left, true);
                        return err != null ? err : compileTruth(guard, selfId, locals, right, false);
                    }
                    if (bin.op() == BinaryOp.IMPLIES && positive) {
                        return compileDisjunction(guard, selfId, locals, left, false, right, true);
                    }
                    if (bin.op() == BinaryOp.OR && positive) {
                        return compileDisjunction(guard, selfId, locals, left, true, right, true);
                    }
                    if (bin.op() == BinaryOp.AND && !positive) {
                        return compileDisjunction(guard, selfId, locals, left, false, right, false);
                    }
                    if ((bin.op() == BinaryOp.IFF && positive) || (bin.op() == BinaryOp.XOR && !positive)) {
                        String err = compileDisjunction(guard, selfId, locals, left, false, right, true);
                        return err != null ? err : compileDisjunction(guard, selfId, locals, right, false, left, true);
                    }
                    return "non-safety Boolean combination of future operators in assertion";
                }
                case IfThenElse i -> {
                    Exp lifted = extractCommonNext(i);
                    if (lifted != null) {
                        return compileTruth(nextGuard(selfId, guard, "mNextTG"), selfId, locals, lifted, positive);
                    }
                    if (!isPastOnly(i.condition()))
                        return "conditional assertion with future condition";
                    return compileConditional(guard, selfId, locals, i, positive, List.of());
                }
                case Anchor a -> {
                    return compileAnchor(guard, selfId, locals, a, positive, false);
                }
                case Temporal temp -> {
                    TemporalOp op = TemporalTester.flipOp(temp.op(), positive);
                    return switch (op) {
                        case X -> compileTruth(nextGuard(selfId, guard, "mNextTG"), selfId, locals, temp.args().getFirst(), positive);
                        case G -> compileTruth(onceGuard(selfId, guard, "mAlwTG"), selfId, locals, temp.args().getFirst(), positive);
                        case W -> {
                            Exp ea = temp.args().getFirst(), eb = temp.args().get(1);
                            if (!isPastOnly(ea) || !isPastOnly(eb))
                                yield "weakUntil assertion with nested future operands";
                            FramePair pa = evalPast(ea, selfId, locals, positive);
                            FramePair pb = evalPast(eb, selfId, locals, positive);
                            if (pa == null || pb == null)
                                yield "past operator over captured primitive/set value in weakUntil";
                            BoolExpr[] left = pa.truth(), right = pb.truth();
                            if (!positive && (temp.op() == TemporalOp.U || temp.op() == TemporalOp.W)) {
                                left = pb.truth();
                                right = new BoolExpr[horizon + 1];
                                for (int t = 0; t <= horizon; t++) right[t] = tester.and2(pa.truth()[t], pb.truth()[t]);
                            }
                            BoolExpr[] pending = newLatch("mWuPend");
                            BoolExpr p0 = tester.parentPresent(selfId, 0);
                            initClauses.add(ctx.mkIff(pending[0],
                                    tester.and2(guard[0], tester.and2(p0, tester.not1(right[0])))));
                            for (int t = 0; t <= horizon; t++) {
                                BoolExpr pt = tester.parentPresent(selfId, t);
                                BoolExpr active = tester.and2(pt, tester.not1(right[t]));
                                stateClauses.add(ctx.mkImplies(tester.and2(guard[t], active), pending[t]));
                                stateClauses.add(ctx.mkImplies(pending[t], active));
                                require(t, ctx.mkImplies(pending[t], left[t]));
                            }
                            for (int t = 0; t < horizon; t++) {
                                BoolExpr pt1 = tester.parentPresent(selfId, t + 1);
                                BoolExpr active1 = tester.and2(pt1, tester.not1(right[t + 1]));
                                stepClauses.add(ctx.mkIff(pending[t + 1],
                                        tester.and2(active1, tester.or2(guard[t + 1], pending[t]))));
                            }
                            yield null;
                        }
                        case F, U -> "liveness assertion (" + op + ") requires fairness/l2s verification beyond safety k-induction";
                        default -> "nested future operator inside past operator " + op + " in assertion";
                    };
                }
                case Call c when c.isLet() -> {
                    return compileLet(guard, selfId, locals, c, positive, false);
                }
                case Quantified q -> {
                    return compileQuant(guard, selfId, locals, q, positive, false);
                }
                default -> {
                    return "unsupported future construct in assertion truth";
                }
            }
        }

        /**
         * Pulls an outermost {@code X} out of a non-guarded Boolean combination of {@code X}-headed
         * formulas. Exact under Clafer's signed NNF + T2 parent-lifetime semantics for both
         * {@code Defined} and signed {@code Truth} (both polarities), since {@code X} evaluates to
         * {@code ~parentPresent(t+1) \/ body(t+1)} in both polarities and {@code ~p \/} distributes
         * over both conjunction and disjunction.
         */
        private Exp extractCommonNext(Exp exp) {
            if (exp instanceof Call c && tester.lowering.markers.contains(c.function()))
                return extractCommonNext(c.args().getFirst());
            if (exp instanceof Temporal temp && temp.op() == TemporalOp.X)
                return temp.args().getFirst();
            if (exp instanceof Unary u && u.op() == UnaryOp.NOT) {
                Exp inner = extractCommonNext(u.arg());
                return inner == null ? null : new Unary(u.span(), UnaryOp.NOT, inner);
            }
            if (exp instanceof Binary b && !tester.lowering.guards.contains(b)
                    && Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op())) {
                List<Exp> lifted = new ArrayList<>(b.operands().size());
                for (Exp operand : b.operands()) {
                    Exp inner = extractCommonNext(operand);
                    if (inner == null) return null;
                    lifted.add(inner);
                }
                return new Binary(b.span(), b.op(), lifted);
            }
            if (exp instanceof IfThenElse i) {
                Exp c = extractCommonNext(i.condition());
                if (c == null) return null;
                Exp t = extractCommonNext(i.then());
                if (t == null) return null;
                Exp e = extractCommonNext(i.otherwise());
                if (e == null) return null;
                return new IfThenElse(i.span(), c, t, e);
            }
            return null;
        }

        private String compileDisjunction(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                Exp a, boolean posA, Exp b, boolean posB) {
            return compileDisjunction(guard, selfId, locals, List.of(new SignedExp(a, posA), new SignedExp(b, posB)));
        }

        private void flattenDisjunct(Exp exp, boolean positive, List<SignedExp> out) {
            while (true) {
                if (exp instanceof Call c && tester.lowering.markers.contains(c.function())) {
                    exp = c.args().getFirst();
                } else if (exp instanceof Unary u && u.op() == UnaryOp.NOT) {
                    exp = u.arg();
                    positive = !positive;
                } else {
                    break;
                }
            }
            if (exp instanceof Binary b && Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES).contains(b.op())) {
                Binary bin = TemporalTester.foldBinary(b);
                Exp left = bin.operands().get(0), right = bin.operands().get(1);
                if ((bin.op() == BinaryOp.OR && positive) || (bin.op() == BinaryOp.AND && !positive)) {
                    flattenDisjunct(left, positive, out);
                    flattenDisjunct(right, positive, out);
                    return;
                }
                if (bin.op() == BinaryOp.IMPLIES && positive) {
                    flattenDisjunct(left, false, out);
                    flattenDisjunct(right, true, out);
                    return;
                }
            }
            out.add(new SignedExp(exp, positive));
        }

        private String compileDisjunction(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                List<SignedExp> rawDisjuncts) {
            EncodingBudget.check();
            List<SignedExp> flat = new ArrayList<>();
            for (SignedExp d : rawDisjuncts) flattenDisjunct(d.exp(), d.positive(), flat);

            // Absorb `initially` anchors into the guard: `(starts -> body) \/ R` == `starts -> (body \/ R)`
            // in both polarities (since negation pushes inside `initially`).
            BoolExpr[] effGuard = guard;
            boolean changedAnchor = true;
            while (changedAnchor) {
                changedAnchor = false;
                List<SignedExp> nextFlat = new ArrayList<>(flat.size());
                for (SignedExp d : flat) {
                    if (d.exp() instanceof Anchor a && a.initially()) {
                        if (effGuard == guard) effGuard = guard.clone();
                        BoolExpr[] starts = startsGuard(selfId);
                        for (int t = 0; t <= horizon; t++) effGuard[t] = tester.and2(effGuard[t], starts[t]);
                        flattenDisjunct(a.body(), d.positive(), nextFlat);
                        changedAnchor = true;
                    } else {
                        nextFlat.add(d);
                    }
                }
                flat = nextFlat;
            }

            List<SignedExp> past = new ArrayList<>();
            List<SignedExp> future = new ArrayList<>();
            for (SignedExp d : flat) {
                if (isPastOnly(d.exp())) past.add(d);
                else future.add(d);
            }

            if (future.isEmpty()) {
                List<BoolExpr[]> pastTruths = new ArrayList<>(past.size());
                for (SignedExp p : past) {
                    FramePair pp = evalPast(p.exp(), selfId, locals, p.positive());
                    if (pp == null) return "past operator over captured primitive/set value in assertion";
                    pastTruths.add(pp.truth());
                }
                for (int t = 0; t <= horizon; t++) {
                    List<BoolExpr> disj = new ArrayList<>(pastTruths.size());
                    for (BoolExpr[] pt : pastTruths) disj.add(pt[t]);
                    require(t, ctx.mkImplies(effGuard[t], tester.any(disj)));
                }
                return null;
            }

            if (!past.isEmpty()) {
                if (effGuard == guard) effGuard = guard.clone();
                for (SignedExp p : past) {
                    FramePair pp = evalPast(p.exp(), selfId, locals, p.positive());
                    if (pp == null) return "past operator over captured primitive/set value in assertion";
                    for (int t = 0; t <= horizon; t++) effGuard[t] = tester.and2(effGuard[t], tester.not1(pp.truth()[t]));
                }
            }

            if (future.size() == 1) {
                SignedExp only = future.getFirst();
                return compileTruth(effGuard, selfId, locals, only.exp(), only.positive());
            }

            // Pull a common `X` out of all remaining future disjuncts (e.g. `X a || X b`, `X a => X b`,
            // `p && X a => X b`, `X X a => X X b`).
            List<SignedExp> liftedNext = new ArrayList<>(future.size());
            boolean allNext = true;
            for (SignedExp f : future) {
                Exp inner = extractCommonNext(f.exp());
                if (inner == null) { allNext = false; break; }
                liftedNext.add(new SignedExp(inner, f.positive()));
            }
            if (allNext) {
                return compileDisjunction(nextGuard(selfId, effGuard, "mNextTG"), selfId, locals, liftedNext);
            }

            // Distribute a conjunctive future disjunct or past-conditioned if-then-else across the disjunction
            // (bounded to avoid exponential blowup).
            if (disjunctionSplits < MAX_DISJUNCTION_SPLITS) {
                for (int i = 0; i < future.size(); i++) {
                    SignedExp f = future.get(i);
                    List<SignedExp> rest = new ArrayList<>(future.size() - 1);
                    for (int j = 0; j < future.size(); j++) if (j != i) rest.add(future.get(j));
                    if (f.exp() instanceof Binary b
                            && Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op())) {
                        Binary bin = TemporalTester.foldBinary(b);
                        Exp left = bin.operands().get(0), right = bin.operands().get(1);
                        if ((bin.op() == BinaryOp.AND && f.positive()) || (bin.op() == BinaryOp.OR && !f.positive())) {
                            disjunctionSplits++;
                            List<SignedExp> b1 = new ArrayList<>(rest); b1.add(new SignedExp(left, f.positive()));
                            String err = compileDisjunction(effGuard, selfId, locals, b1);
                            if (err != null) return err;
                            List<SignedExp> b2 = new ArrayList<>(rest); b2.add(new SignedExp(right, f.positive()));
                            return compileDisjunction(effGuard, selfId, locals, b2);
                        }
                        if (bin.op() == BinaryOp.IMPLIES && !f.positive()) {
                            disjunctionSplits++;
                            List<SignedExp> b1 = new ArrayList<>(rest); b1.add(new SignedExp(left, true));
                            String err = compileDisjunction(effGuard, selfId, locals, b1);
                            if (err != null) return err;
                            List<SignedExp> b2 = new ArrayList<>(rest); b2.add(new SignedExp(right, false));
                            return compileDisjunction(effGuard, selfId, locals, b2);
                        }
                        if ((bin.op() == BinaryOp.IFF && f.positive()) || (bin.op() == BinaryOp.XOR && !f.positive())) {
                            disjunctionSplits++;
                            List<SignedExp> b1 = new ArrayList<>(rest);
                            b1.add(new SignedExp(left, false)); b1.add(new SignedExp(right, true));
                            String err = compileDisjunction(effGuard, selfId, locals, b1);
                            if (err != null) return err;
                            List<SignedExp> b2 = new ArrayList<>(rest);
                            b2.add(new SignedExp(right, false)); b2.add(new SignedExp(left, true));
                            return compileDisjunction(effGuard, selfId, locals, b2);
                        }
                    } else if (f.exp() instanceof IfThenElse ite && isPastOnly(ite.condition())) {
                        disjunctionSplits++;
                        return compileConditional(effGuard, selfId, locals, ite, f.positive(), rest);
                    }
                }
            }

            return "disjunction of two future formulas in assertion is outside deterministic safety duality";
        }

        /**
         * Compiles {@code guard => (rest \/ eval(ite, positive))} for a past-only condition.
         * When {@code ite.condition()} contains an {@code initially} anchor, its positive ({@code cp})
         * and negative ({@code cn}) signed evaluations satisfy {@code cp \/ cn == true} but can both
         * hold away from birth:
         * <ul>
         *   <li>{@code positive == true}: {@code (cn \/ then) /\ (cp \/ else)} splits into
         *       {@code ~cn -> then} and {@code ~cp -> else}.</li>
         *   <li>{@code positive == false}: {@code (cp /\ then_neg) \/ (cn /\ else_neg)} splits into
         *       {@code ~cn -> then_neg}, {@code ~cp -> else_neg}, and
         *       {@code (cp /\ cn) -> (then_neg \/ else_neg)}.</li>
         * </ul>
         */
        private String compileConditional(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                IfThenElse ite, boolean positive, List<SignedExp> rest) {
            FramePair cp = evalPast(ite.condition(), selfId, locals, true);
            if (cp == null) return "past operator over captured primitive/set value in conditional";
            boolean anchored = containsInitially(ite.condition());
            FramePair cn = anchored ? evalPast(ite.condition(), selfId, locals, false) : null;
            if (anchored && cn == null) return "past operator over captured primitive/set value in conditional";
            BoolExpr[] gThen = new BoolExpr[horizon + 1], gElse = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) {
                gThen[t] = tester.and2(guard[t], anchored ? tester.not1(cn.truth()[t]) : cp.truth()[t]);
                gElse[t] = tester.and2(guard[t], tester.not1(cp.truth()[t]));
            }
            if (rest.isEmpty()) {
                String err = compileTruth(gThen, selfId, locals, ite.then(), positive);
                if (err != null) return err;
                err = compileTruth(gElse, selfId, locals, ite.otherwise(), positive);
                if (err != null) return err;
                if (!positive && anchored) {
                    BoolExpr[] gBoth = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++)
                        gBoth[t] = tester.and2(guard[t], tester.and2(cp.truth()[t], cn.truth()[t]));
                    return compileDisjunction(gBoth, selfId, locals, ite.then(), false, ite.otherwise(), false);
                }
                return null;
            }
            List<SignedExp> b1 = new ArrayList<>(rest); b1.add(new SignedExp(ite.then(), positive));
            String err = compileDisjunction(gThen, selfId, locals, b1);
            if (err != null) return err;
            List<SignedExp> b2 = new ArrayList<>(rest); b2.add(new SignedExp(ite.otherwise(), positive));
            err = compileDisjunction(gElse, selfId, locals, b2);
            if (err != null) return err;
            if (!positive && anchored) {
                BoolExpr[] gBoth = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++)
                    gBoth[t] = tester.and2(guard[t], tester.and2(cp.truth()[t], cn.truth()[t]));
                List<SignedExp> b3 = new ArrayList<>(rest);
                b3.add(new SignedExp(ite.then(), false));
                b3.add(new SignedExp(ite.otherwise(), false));
                return compileDisjunction(gBoth, selfId, locals, b3);
            }
            return null;
        }

        // --------------------------------------------------------------
        // Deterministic past-only evaluator (compilePastDet)
        // --------------------------------------------------------------

        private FramePair evalPast(Exp exp, int selfId, Map<String, Value> locals, boolean positive) {
            return evalPast(exp, selfId, locals, positive, false);
        }

        private FramePair evalPast(Exp exp, int selfId, Map<String, Value> locals, boolean positive, boolean raw) {
            EncodingBudget.check();
            if (exp instanceof Call c && tester.lowering.markers.contains(c.function()))
                return evalPast(c.args().getFirst(), selfId, locals, positive, raw);
            PastKey key = new PastKey(pastExpIds.computeIfAbsent(exp, e -> pastExpIds.size()),
                    selfId, TemporalTester.constBindingKey(locals), positive, raw);
            if (pastCache.containsKey(key)) return pastCache.get(key);
            FramePair result = evalPastUncached(exp, selfId, locals, positive, raw);
            pastCache.put(key, result);
            return result;
        }

        private FramePair evalPastUncached(Exp exp, int selfId, Map<String, Value> locals, boolean positive, boolean raw) {
            if (raw && !positive)
                return tester.negatePair(evalPast(exp, selfId, locals, true, true));

            switch (exp) {
                case Unary u when u.op() == UnaryOp.NOT -> {
                    return evalPast(u.arg(), selfId, locals, !positive, raw);
                }
                case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                    return TemporalTester.evalSignedBinary(b, positive, tester.lowering.guards.contains(b),
                            (sub, pos) -> evalPast(sub, selfId, locals, pos, raw), tester.framePairAlgebra());
                }
                case IfThenElse i -> {
                    return TemporalTester.evalSignedIfThenElse(i, positive,
                            (sub, pos) -> evalPast(sub, selfId, locals, pos, raw), tester.framePairAlgebra());
                }
                case Anchor a -> {
                    if (!a.initially()) return null;
                    BoolExpr[] starts = startsGuard(selfId);
                    FramePair body = evalPast(a.body(), selfId, locals, positive, raw);
                    if (body == null) return null;
                    BoolExpr[] defs = new BoolExpr[horizon + 1], truths = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++) {
                        defs[t] = ctx.mkImplies(starts[t], body.defined()[t]);
                        truths[t] = ctx.mkImplies(starts[t], body.truth()[t]);
                    }
                    return new FramePair(defs, truths);
                }
                case Temporal temp -> {
                    TemporalOp op = TemporalTester.flipOp(temp.op(), positive);
                    FramePair a = evalPast(temp.args().getFirst(), selfId, locals, positive, raw);
                    FramePair b = temp.args().size() == 2 ? evalPast(temp.args().get(1), selfId, locals, positive, raw) : a;
                    if (a == null || b == null) return null;
                    BoolExpr[] bothDef = a == b ? a.defined() : new BoolExpr[horizon + 1];
                    if (a != b) for (int t = 0; t <= horizon; t++) bothDef[t] = tester.and2(a.defined()[t], b.defined()[t]);
                    return switch (op) {
                        case PREVIOUS -> {
                            BoolExpr[] vt = buildPastPrevious(selfId, a.truth(), positive, "mPrevT");
                            BoolExpr[] vd = TemporalTester.allTrue(a.defined()) ? tester.constArray(ctx.mkTrue())
                                    : buildPastPrevious(selfId, a.defined(), false, "mPrevD");
                            yield new FramePair(vd, vt);
                        }
                        case ONCE -> {
                            BoolExpr[] vt = buildPastOnce(selfId, a.truth(), "mOnceT");
                            BoolExpr[] vd = TemporalTester.allTrue(a.defined()) ? tester.constArray(ctx.mkTrue())
                                    : buildPastHistorically(selfId, a.defined(), "mOnceD");
                            yield new FramePair(vd, vt);
                        }
                        case HISTORICALLY -> {
                            BoolExpr[] vt = buildPastHistorically(selfId, a.truth(), "mHistT");
                            BoolExpr[] vd = TemporalTester.allTrue(a.defined()) ? tester.constArray(ctx.mkTrue())
                                    : buildPastHistorically(selfId, a.defined(), "mHistD");
                            yield new FramePair(vd, vt);
                        }
                        case SINCE -> {
                            BoolExpr[] vt = buildPastSince(selfId, a.truth(), b.truth(), "mSinT");
                            BoolExpr[] vd = TemporalTester.allTrue(bothDef) ? tester.constArray(ctx.mkTrue())
                                    : buildPastHistorically(selfId, bothDef, "mSinD");
                            yield new FramePair(vd, vt);
                        }
                        case TRIGGERED -> {
                            BoolExpr[] vt = buildPastTriggered(selfId, a.truth(), b.truth(), "mTriT");
                            BoolExpr[] vd = TemporalTester.allTrue(bothDef) ? tester.constArray(ctx.mkTrue())
                                    : buildPastHistorically(selfId, bothDef, "mTriD");
                            yield new FramePair(vd, vt);
                        }
                        default -> null;
                    };
                }
                case Call c when c.isLet() -> {
                    if (!isStateLocal(c.args().get(1))) return null;
                    boolean stateLocalBody = isStateLocal(c.args().get(2));
                    BoolExpr[] defs = new BoolExpr[horizon + 1], truths = new BoolExpr[horizon + 1];
                    boolean[] failed = new boolean[1];
                    for (int t = 0; t <= horizon; t++) {
                        final int time = t;
                        Value v = tester.evaluators.get(t).let(c, new Environment(tester.slotAt(selfId, t), locals), bound -> {
                            if (stateLocalBody) return evalSingleAt(c.args().get(2), bound, time, positive);
                            if (TemporalTester.isFrameConstantEnv(bound.locals())) {
                                FramePair fp = evalPast(c.args().get(2), selfId, bound.locals(), positive);
                                if (fp == null) { failed[0] = true; return tester.evaluators.get(time).bool(ctx.mkTrue(), ctx.mkTrue()); }
                                return tester.evaluators.get(time).bool(fp.truth()[time], fp.defined()[time]);
                            }
                            failed[0] = true;
                            return tester.evaluators.get(time).bool(ctx.mkTrue(), ctx.mkTrue());
                        });
                        if (failed[0]) return null;
                        defs[t] = v.defined();
                        truths[t] = TemporalTester.truthOf(v);
                    }
                    return new FramePair(defs, truths);
                }
                case Quantified q -> {
                    for (Decl d : q.decls()) if (!isStateLocal(d.set())) return null;
                    TemporalTester.NormalizedQuant nq = TemporalTester.normalizeQuantifier(q.quantifier(), positive, raw);
                    BoolExpr[] defs = new BoolExpr[horizon + 1], truths = new BoolExpr[horizon + 1];
                    boolean[] failed = new boolean[1];
                    for (int t = 0; t <= horizon; t++) {
                        final int time = t;
                        Value v = tester.evaluators.get(t).quantified(new Quantified(q.span(), nq.kind(), q.decls(), q.body()),
                                new Environment(tester.slotAt(selfId, t), locals), bound -> {
                                    if (TemporalTester.isFrameConstantEnv(bound.locals())) {
                                        FramePair fp = evalPast(q.body(), selfId, bound.locals(), nq.bodyPositive(), nq.underBarrier());
                                        if (fp == null) { failed[0] = true; return tester.evaluators.get(time).bool(ctx.mkTrue(), ctx.mkTrue()); }
                                        return tester.evaluators.get(time).bool(fp.truth()[time], fp.defined()[time]);
                                    }
                                    Value sv = evalSingleAt(q.body(), bound, time, nq.bodyPositive());
                                    if (sv == null) { failed[0] = true; return tester.evaluators.get(time).bool(ctx.mkTrue(), ctx.mkTrue()); }
                                    return sv;
                                });
                        if (failed[0]) return null;
                        defs[t] = v.defined();
                        BoolExpr tr = TemporalTester.truthOf(v);
                        truths[t] = nq.flipOuter() ? tester.not1(tr) : tr;
                    }
                    return new FramePair(defs, truths);
                }
                default -> {
                    if (!isStateLocal(exp)) return null;
                    BoolExpr[] defs = new BoolExpr[horizon + 1], truths = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++) {
                        Value v = tester.evaluators.get(t).evaluateLocal(exp, new Environment(tester.slotAt(selfId, t), locals), false);
                        defs[t] = v.defined();
                        BoolExpr tr = TemporalTester.truthOf(v);
                        truths[t] = positive ? tr : tester.not1(tr);
                    }
                    return new FramePair(defs, truths);
                }
            }
        }

        private Value evalPastValue(Exp exp, int selfId, Map<String, Value> locals, int t) {
            if (!isStateLocal(exp)) return null;
            return tester.evaluators.get(t).evaluateLocal(exp, new Environment(tester.slotAt(selfId, t), locals), false);
        }

        private Value evalSingleAt(Exp exp, Environment env, int t, boolean positive) {
            if (exp instanceof Call c && tester.lowering.markers.contains(c.function()))
                return evalSingleAt(c.args().getFirst(), env, t, positive);
            if (!isStateLocal(exp)) return null;
            switch (exp) {
                case Unary u when u.op() == UnaryOp.NOT -> { return evalSingleAt(u.arg(), env, t, !positive); }
                case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                    return TemporalTester.evalSignedBinary(b, positive, tester.lowering.guards.contains(b),
                            (sub, pos) -> evalSingleAt(sub, env, t, pos), tester.valueAlgebra());
                }
                case IfThenElse i -> {
                    return TemporalTester.evalSignedIfThenElse(i, positive,
                            (sub, pos) -> evalSingleAt(sub, env, t, pos), tester.valueAlgebra());
                }
                case Call c when c.isLet() -> {
                    return tester.evaluators.get(t).let(c, new Environment(tester.slotAt(env.self().id(), t), env.locals()),
                            bound -> evalSingleAt(c.args().get(2), bound, t, positive));
                }
                case Quantified q -> {
                    TemporalTester.NormalizedQuant nq = TemporalTester.normalizeQuantifier(q.quantifier(), positive, false);
                    Value v = tester.evaluators.get(t).quantified(new Quantified(q.span(), nq.kind(), q.decls(), q.body()),
                            new Environment(tester.slotAt(env.self().id(), t), env.locals()),
                            bound -> evalSingleAt(q.body(), bound, t, nq.bodyPositive()));
                    return nq.flipOuter() ? tester.evaluators.get(t).bool(tester.not1(TemporalTester.truthOf(v)), v.defined()) : v;
                }
                default -> {
                    Value v = tester.evaluators.get(t).evaluateLocal(exp,
                            new Environment(tester.slotAt(env.self().id(), t), env.locals()), false);
                    return positive ? v : tester.evaluators.get(t).bool(tester.not1(TemporalTester.truthOf(v)), v.defined());
                }
            }
        }

        private BoolExpr[] buildPastPrevious(int selfId, BoolExpr[] body, boolean strong, String name) {
            BoolExpr[] v = newLatch(name);
            initClauses.add(strong ? tester.not1(v[0]) : v[0]);
            for (int t = 0; t < horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t);
                BoolExpr rhs = strong ? tester.and2(p, body[t]) : tester.or2(tester.not1(p), body[t]);
                stepClauses.add(ctx.mkIff(v[t + 1], rhs));
            }
            return v;
        }

        private BoolExpr[] buildPastOnce(int selfId, BoolExpr[] body, String name) {
            BoolExpr[] v = newLatch(name);
            initClauses.add(ctx.mkIff(v[0], tester.and2(tester.parentPresent(selfId, 0), body[0])));
            for (int t = 0; t <= horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t);
                stateClauses.add(ctx.mkImplies(tester.and2(p, body[t]), v[t]));
                stateClauses.add(ctx.mkImplies(v[t], p));
            }
            for (int t = 0; t < horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t + 1);
                stepClauses.add(ctx.mkIff(v[t + 1], tester.and2(p, tester.or2(body[t + 1], v[t]))));
            }
            return v;
        }

        private BoolExpr[] buildPastHistorically(int selfId, BoolExpr[] body, String name) {
            BoolExpr[] v = newLatch(name);
            initClauses.add(ctx.mkIff(v[0], tester.or2(tester.not1(tester.parentPresent(selfId, 0)), body[0])));
            for (int t = 0; t <= horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t);
                stateClauses.add(ctx.mkImplies(tester.and2(p, v[t]), body[t]));
                stateClauses.add(ctx.mkImplies(tester.not1(p), v[t]));
            }
            for (int t = 0; t < horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t + 1);
                stepClauses.add(ctx.mkIff(v[t + 1], tester.or2(tester.not1(p), tester.and2(body[t + 1], v[t]))));
            }
            return v;
        }

        private BoolExpr[] buildPastSince(int selfId, BoolExpr[] left, BoolExpr[] right, String name) {
            BoolExpr[] v = newLatch(name);
            initClauses.add(ctx.mkIff(v[0], tester.and2(tester.parentPresent(selfId, 0), right[0])));
            for (int t = 0; t <= horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t);
                stateClauses.add(ctx.mkImplies(tester.and2(p, right[t]), v[t]));
                stateClauses.add(ctx.mkImplies(v[t], p));
            }
            for (int t = 0; t < horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t + 1);
                stepClauses.add(ctx.mkIff(v[t + 1], tester.and2(p, tester.or2(right[t + 1], tester.and2(left[t + 1], v[t])))));
            }
            return v;
        }

        private BoolExpr[] buildPastTriggered(int selfId, BoolExpr[] left, BoolExpr[] right, String name) {
            BoolExpr[] v = newLatch(name);
            initClauses.add(ctx.mkIff(v[0], tester.or2(tester.not1(tester.parentPresent(selfId, 0)), right[0])));
            for (int t = 0; t <= horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t);
                stateClauses.add(ctx.mkImplies(tester.and2(p, v[t]), right[t]));
                stateClauses.add(ctx.mkImplies(tester.not1(p), v[t]));
            }
            for (int t = 0; t < horizon; t++) {
                BoolExpr p = tester.parentPresent(selfId, t + 1);
                stepClauses.add(ctx.mkIff(v[t + 1], tester.or2(tester.not1(p), tester.and2(right[t + 1], tester.or2(left[t + 1], v[t])))));
            }
            return v;
        }

        private List<Slot> candidatePool(Value set) {
            String typeName = set.objectType();
            SlotAllocator f0 = tester.frames.getFirst();
            if (typeName == null || typeName.isEmpty()) return f0.slots;
            List<Slot> out = new ArrayList<>();
            Set<Integer> seen = new HashSet<>();
            for (String part : typeName.split("\\|")) {
                if (part.equals("root")) { if (seen.add(0)) out.add(f0.root); continue; }
                Ir.ClaferDecl decl = f0.declarations.get(part);
                if (decl != null) for (Slot s : f0.extent(decl)) if (seen.add(s.id())) out.add(s);
            }
            return out;
        }

        private BoolExpr slotInSet(Value set, int slotId) {
            List<BoolExpr> hits = new ArrayList<>();
            IntExpr target = ctx.mkInt(slotId);
            for (ExpressionEncoder.Term term : set.terms())
                hits.add(tester.and2(term.active(), ctx.mkEq(term.value(), target)));
            return tester.any(hits);
        }

        private static boolean isStateLocal(Ir.Node node) {
            if (node instanceof Temporal || node instanceof Anchor) return false;
            for (Ir.Node child : Core.children(node)) if (!isStateLocal(child)) return false;
            return true;
        }
    }
}
