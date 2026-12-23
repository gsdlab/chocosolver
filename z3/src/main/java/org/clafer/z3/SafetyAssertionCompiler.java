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

    private final class Builder {
        private record PastKey(int expId, int selfId, Map<String, TemporalTester.ConstBinding> locals, boolean positive) {}

        private final List<BoolExpr> initClauses = new ArrayList<>();
        private final List<BoolExpr> stateClauses = new ArrayList<>();
        private final List<BoolExpr> stepClauses = new ArrayList<>();
        private final List<BoolExpr[]> latches = new ArrayList<>();
        private final List<List<BoolExpr>> obligationsByFrame = new ArrayList<>();
        private final Map<Integer, BoolExpr[]> startsCache = new HashMap<>();
        private final Map<Exp, Integer> pastExpIds = new IdentityHashMap<>();
        private final Map<PastKey, FramePair> pastCache = new HashMap<>();
        private boolean oneStepEdge;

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
                    if (b.operands().size() != 2) {
                        Exp folded = b.operands().getFirst();
                        for (Exp operand : b.operands().subList(1, b.operands().size()))
                            folded = new Binary(b.span(), b.op(), List.of(folded, operand));
                        return compileDefined(guard, selfId, locals, folded);
                    }
                    Exp left = b.operands().get(0), right = b.operands().get(1);
                    String err = compileDefined(guard, selfId, locals, left);
                    if (err != null) return err;
                    if (b.op() == BinaryOp.IMPLIES && tester.lowering.guards.contains(b)) {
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
                    if (a.initially()) {
                        BoolExpr[] starts = startsGuard(selfId);
                        BoolExpr[] nextG = new BoolExpr[horizon + 1];
                        for (int t = 0; t <= horizon; t++) nextG[t] = tester.and2(guard[t], starts[t]);
                        return compileDefined(nextG, selfId, locals, a.body());
                    }
                    if (!isPastOnly(a.body())) return "finally assertion with future subformula";
                    FramePair bp = evalPast(a.body(), selfId, locals, true);
                    if (bp == null) return "past operator over captured primitive/set value in finally";
                    BoolExpr[] prevG = prevGuard(guard, "mFinDG");
                    BoolExpr[] prevDef = newLatch("mFinDD");
                    initClauses.add(prevDef[0]);
                    for (int t = 0; t < horizon; t++) stepClauses.add(ctx.mkIff(prevDef[t + 1], bp.defined()[t]));
                    for (int t = 0; t <= horizon; t++)
                        require(t, ctx.mkImplies(tester.and2(prevG[t], tester.not1(tester.slotAlive(selfId, t))), prevDef[t]));
                    return null;
                }
                case Temporal temp -> {
                    return switch (temp.op()) {
                        case X -> {
                            BoolExpr[] prevG = prevGuard(guard, "mNextDG");
                            BoolExpr[] nextG = new BoolExpr[horizon + 1];
                            for (int t = 0; t <= horizon; t++)
                                nextG[t] = tester.and2(prevG[t], tester.parentPresent(selfId, t));
                            yield compileDefined(nextG, selfId, locals, temp.args().getFirst());
                        }
                        case G, F -> {
                            BoolExpr[] once = onceGuard(selfId, guard, "mAlwDG");
                            yield compileDefined(once, selfId, locals, temp.args().getFirst());
                        }
                        case W, U -> {
                            BoolExpr[] once = onceGuard(selfId, guard, "mUnDG");
                            String err = compileDefined(once, selfId, locals, temp.args().getFirst());
                            yield err != null ? err : compileDefined(once, selfId, locals, temp.args().get(1));
                        }
                        default -> "nested future operator inside past operator " + temp.op() + " in assertion";
                    };
                }
                case Call c when c.isLet() -> {
                    return compileLetDefined(guard, selfId, locals, c);
                }
                case Quantified q -> {
                    return compileQuantDefined(guard, selfId, locals, q);
                }
                default -> {
                    return "unsupported future construct in assertion definedness";
                }
            }
        }

        private String compileLetDefined(BoolExpr[] guard, int selfId, Map<String, Value> locals, Call c) {
            Exp rhs = c.args().get(1), body = c.args().get(2);
            if (!isStateLocal(rhs)) return "temporal operator in let binding RHS of assertion";
            Value[] rhsVals = new Value[horizon + 1];
            for (int t = 0; t <= horizon; t++) {
                rhsVals[t] = evalPastValue(rhs, selfId, locals, t);
                if (rhsVals[t] == null) return "unsupported let RHS in assertion";
                require(t, ctx.mkImplies(guard[t], rhsVals[t].defined()));
            }
            String var = ((NameExp) c.args().getFirst()).name();
            if (TemporalTester.isFrameConstantEnv(Map.of(var, rhsVals[0]))) {
                Map<String, Value> nextLocals = new HashMap<>(locals);
                nextLocals.put(var, new Value(rhsVals[0].types(), rhsVals[0].terms(), ctx.mkTrue()));
                return compileDefined(guard, selfId, nextLocals, body);
            }
            Exp unwrapped = unwrapNot(body);
            if (unwrapped instanceof Temporal temp && temp.op() == TemporalOp.X) {
                Exp inner = temp.args().getFirst();
                if (!isStateLocal(inner))
                    return "1-step relational let assertion requires a state-local body inside X";
                oneStepEdge = true;
                for (int t = 1; t <= horizon; t++) {
                    final int prevT = t - 1;
                    final int curT = t;
                    BoolExpr edgeGuard = tester.and2(guard[prevT], tester.parentPresent(selfId, curT));
                    Value res = tester.evaluators.get(prevT).let(c,
                            new Environment(tester.slotAt(selfId, prevT), locals),
                            bound -> evalSingleAt(inner, bound, curT, true));
                    require(curT, ctx.mkImplies(edgeGuard, res.defined()));
                }
                return null;
            }
            return "unbounded temporal operator under let binding in assertion";
        }

        private String compileQuantDefined(BoolExpr[] guard, int selfId, Map<String, Value> locals, Quantified q) {
            for (Decl d : q.decls()) if (!isStateLocal(d.set()))
                return "temporal operator in quantifier domain of assertion";
            // Check if finite object domain (can push constant slot IDs across arbitrary safety duality).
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
                    require(t, ctx.mkImplies(guard[t], sets[t].defined()));
                }
                // Enumerate all candidate slots that appear in the object type's pool.
                List<Slot> pool = candidatePool(sets[0]);
                for (Slot cand : pool) {
                    BoolExpr[] memGuard = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++)
                        memGuard[t] = tester.and2(guard[t], slotInSet(sets[t], cand.id()));
                    Map<String, Value> nextLocals = new HashMap<>(locals);
                    nextLocals.put(var, new Value(sets[0].types(),
                            List.of(new ExpressionEncoder.Term(ctx.mkTrue(), ctx.mkInt(cand.id()))), ctx.mkTrue()));
                    String err = compileDefined(memGuard, selfId, nextLocals, q.body());
                    if (err != null) return err;
                }
                return null;
            }
            // 1-step relational primitive quantifier: q x : set | X inner (where inner is state-local).
            Exp unwrapped = unwrapNot(q.body());
            if (unwrapped instanceof Temporal temp && temp.op() == TemporalOp.X) {
                Exp inner = temp.args().getFirst();
                if (!isStateLocal(inner))
                    return "1-step relational quantified assertion requires a state-local body inside X";
                oneStepEdge = true;
                for (int t = 0; t <= horizon; t++) {
                    for (Decl d : q.decls()) {
                        Value set = tester.evaluators.get(t).evaluate(d.set(), new Environment(tester.slotAt(selfId, t), locals));
                        require(t, ctx.mkImplies(guard[t], set.defined()));
                    }
                }
                for (int t = 1; t <= horizon; t++) {
                    final int prevT = t - 1;
                    final int curT = t;
                    BoolExpr edgeGuard = tester.and2(guard[prevT], tester.parentPresent(selfId, curT));
                    Value res = tester.evaluators.get(prevT).quantified(
                            new Quantified(q.span(), Quantifier.ALL, q.decls(), inner),
                            new Environment(tester.slotAt(selfId, prevT), locals),
                            bound -> evalSingleAt(inner, bound, curT, true));
                    require(curT, ctx.mkImplies(edgeGuard, res.defined()));
                }
                return null;
            }
            return "quantified temporal assertion outside deterministic safety fragment";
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
                    if (b.operands().size() != 2) {
                        Exp folded = b.operands().getFirst();
                        for (Exp operand : b.operands().subList(1, b.operands().size()))
                            folded = new Binary(b.span(), b.op(), List.of(folded, operand));
                        return compileTruth(guard, selfId, locals, folded, positive);
                    }
                    Exp left = b.operands().get(0), right = b.operands().get(1);
                    if ((b.op() == BinaryOp.AND && positive) || (b.op() == BinaryOp.OR && !positive)) {
                        String err = compileTruth(guard, selfId, locals, left, positive);
                        return err != null ? err : compileTruth(guard, selfId, locals, right, positive);
                    }
                    if (b.op() == BinaryOp.IMPLIES && !positive) {
                        String err = compileTruth(guard, selfId, locals, left, true);
                        return err != null ? err : compileTruth(guard, selfId, locals, right, false);
                    }
                    if (b.op() == BinaryOp.IMPLIES && positive) {
                        return compileDisjunction(guard, selfId, locals, left, false, right, true);
                    }
                    if (b.op() == BinaryOp.OR && positive) {
                        return compileDisjunction(guard, selfId, locals, left, true, right, true);
                    }
                    if (b.op() == BinaryOp.AND && !positive) {
                        return compileDisjunction(guard, selfId, locals, left, false, right, false);
                    }
                    if (b.op() == BinaryOp.IFF && positive) {
                        String err = compileDisjunction(guard, selfId, locals, left, false, right, true);
                        return err != null ? err : compileDisjunction(guard, selfId, locals, right, false, left, true);
                    }
                    return "non-safety Boolean combination of future operators in assertion";
                }
                case IfThenElse i -> {
                    if (!isPastOnly(i.condition()))
                        return "conditional assertion with future condition";
                    FramePair cp = evalPast(i.condition(), selfId, locals, true);
                    if (cp == null) return "past operator over captured primitive/set value in conditional";
                    BoolExpr[] gThen = new BoolExpr[horizon + 1], gElse = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++) {
                        gThen[t] = tester.and2(guard[t], cp.truth()[t]);
                        gElse[t] = tester.and2(guard[t], tester.not1(cp.truth()[t]));
                    }
                    String err = compileTruth(gThen, selfId, locals, i.then(), positive);
                    return err != null ? err : compileTruth(gElse, selfId, locals, i.otherwise(), positive);
                }
                case Anchor a -> {
                    if (a.initially()) {
                        BoolExpr[] starts = startsGuard(selfId);
                        BoolExpr[] nextG = new BoolExpr[horizon + 1];
                        for (int t = 0; t <= horizon; t++) nextG[t] = tester.and2(guard[t], starts[t]);
                        return compileTruth(nextG, selfId, locals, a.body(), positive);
                    }
                    if (!isPastOnly(a.body())) return "finally assertion with future subformula";
                    FramePair bp = evalPast(a.body(), selfId, locals, positive);
                    if (bp == null) return "past operator over captured primitive/set value in finally";
                    BoolExpr[] prevG = prevGuard(guard, "mFinTG");
                    BoolExpr[] prevT = newLatch("mFinTT");
                    initClauses.add(prevT[0]);
                    for (int t = 0; t < horizon; t++) stepClauses.add(ctx.mkIff(prevT[t + 1], bp.truth()[t]));
                    for (int t = 0; t <= horizon; t++)
                        require(t, ctx.mkImplies(tester.and2(prevG[t], tester.not1(tester.slotAlive(selfId, t))), prevT[t]));
                    return null;
                }
                case Temporal temp -> {
                    TemporalOp op = TemporalTester.flipOp(temp.op(), positive);
                    return switch (op) {
                        case X -> {
                            BoolExpr[] prevG = prevGuard(guard, "mNextTG");
                            BoolExpr[] nextG = new BoolExpr[horizon + 1];
                            for (int t = 0; t <= horizon; t++)
                                nextG[t] = tester.and2(prevG[t], tester.parentPresent(selfId, t));
                            yield compileTruth(nextG, selfId, locals, temp.args().getFirst(), positive);
                        }
                        case G -> {
                            BoolExpr[] once = onceGuard(selfId, guard, "mAlwTG");
                            yield compileTruth(once, selfId, locals, temp.args().getFirst(), positive);
                        }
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
                    return compileLetTruth(guard, selfId, locals, c, positive);
                }
                case Quantified q -> {
                    return compileQuantTruth(guard, selfId, locals, q, positive);
                }
                default -> {
                    return "unsupported future construct in assertion truth";
                }
            }
        }

        private String compileDisjunction(BoolExpr[] guard, int selfId, Map<String, Value> locals,
                Exp a, boolean posA, Exp b, boolean posB) {
            if (isPastOnly(a)) {
                FramePair pa = evalPast(a, selfId, locals, posA);
                if (pa == null) return "past operator over captured primitive/set value in assertion";
                BoolExpr[] g = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++) g[t] = tester.and2(guard[t], tester.not1(pa.truth()[t]));
                return compileTruth(g, selfId, locals, b, posB);
            }
            if (isPastOnly(b)) {
                FramePair pb = evalPast(b, selfId, locals, posB);
                if (pb == null) return "past operator over captured primitive/set value in assertion";
                BoolExpr[] g = new BoolExpr[horizon + 1];
                for (int t = 0; t <= horizon; t++) g[t] = tester.and2(guard[t], tester.not1(pb.truth()[t]));
                return compileTruth(g, selfId, locals, a, posA);
            }
            return "disjunction of two future formulas in assertion is outside deterministic safety duality";
        }

        private String compileLetTruth(BoolExpr[] guard, int selfId, Map<String, Value> locals, Call c, boolean positive) {
            Exp rhs = c.args().get(1), body = c.args().get(2);
            if (!isStateLocal(rhs)) return "temporal operator in let binding RHS of assertion";
            Value sample = evalPastValue(rhs, selfId, locals, 0);
            String var = ((NameExp) c.args().getFirst()).name();
            if (sample != null && TemporalTester.isFrameConstantEnv(Map.of(var, sample))) {
                Map<String, Value> nextLocals = new HashMap<>(locals);
                nextLocals.put(var, new Value(sample.types(), sample.terms(), ctx.mkTrue()));
                return compileTruth(guard, selfId, nextLocals, body, positive);
            }
            boolean sign = positive;
            Exp cur = body;
            while (cur instanceof Unary u && u.op() == UnaryOp.NOT) { sign = !sign; cur = u.arg(); }
            if (cur instanceof Temporal temp && temp.op() == TemporalOp.X) {
                Exp inner = temp.args().getFirst();
                if (!isStateLocal(inner))
                    return "1-step relational let assertion requires a state-local body inside X";
                oneStepEdge = true;
                final boolean innerSign = sign;
                for (int t = 1; t <= horizon; t++) {
                    final int prevT = t - 1;
                    final int curT = t;
                    BoolExpr edgeGuard = tester.and2(guard[prevT], tester.parentPresent(selfId, curT));
                    Value res = tester.evaluators.get(prevT).let(c,
                            new Environment(tester.slotAt(selfId, prevT), locals),
                            bound -> evalSingleAt(inner, bound, curT, innerSign));
                    require(curT, ctx.mkImplies(edgeGuard, TemporalTester.truthOf(res)));
                }
                return null;
            }
            return "unbounded temporal operator under let binding in assertion";
        }

        private static Exp unwrapNot(Exp e) {
            while (e instanceof Unary u && u.op() == UnaryOp.NOT) e = u.arg();
            return e;
        }

        private String compileQuantTruth(BoolExpr[] guard, int selfId, Map<String, Value> locals, Quantified q, boolean positive) {
            for (Decl d : q.decls()) if (!isStateLocal(d.set()))
                return "temporal operator in quantifier domain of assertion";
            Quantifier kind = q.quantifier();
            boolean bodySign = positive;
            if (kind == Quantifier.NO) { kind = positive ? Quantifier.ALL : Quantifier.SOME; bodySign = !positive; }
            else if (kind == Quantifier.ALL || kind == Quantifier.SOME) {
                if (!positive) kind = kind == Quantifier.ALL ? Quantifier.SOME : Quantifier.ALL;
            } else {
                return "counting quantifier (" + kind + ") over future subformula in assertion";
            }
            if (kind != Quantifier.ALL) {
                return "existential quantifier over future subformula in assertion";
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
                for (int t = 0; t <= horizon; t++)
                    sets[t] = tester.evaluators.get(t).evaluate(d.set(), new Environment(tester.slotAt(selfId, t), locals));
                List<Slot> pool = candidatePool(sets[0]);
                for (Slot cand : pool) {
                    BoolExpr[] memGuard = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++)
                        memGuard[t] = tester.and2(guard[t], slotInSet(sets[t], cand.id()));
                    Map<String, Value> nextLocals = new HashMap<>(locals);
                    nextLocals.put(var, new Value(sets[0].types(),
                            List.of(new ExpressionEncoder.Term(ctx.mkTrue(), ctx.mkInt(cand.id()))), ctx.mkTrue()));
                    String err = compileTruth(memGuard, selfId, nextLocals, q.body(), bodySign);
                    if (err != null) return err;
                }
                return null;
            }
            // 1-step relational universal quantifier: all old : x.dref | X inner (where inner is state-local).
            boolean sign = bodySign;
            Exp cur = q.body();
            while (cur instanceof Unary u && u.op() == UnaryOp.NOT) { sign = !sign; cur = u.arg(); }
            if (cur instanceof Temporal temp && temp.op() == TemporalOp.X) {
                Exp inner = temp.args().getFirst();
                if (!isStateLocal(inner))
                    return "1-step relational quantified assertion requires a state-local body inside X";
                oneStepEdge = true;
                final boolean innerSign = sign;
                for (int t = 1; t <= horizon; t++) {
                    final int prevT = t - 1;
                    final int curT = t;
                    BoolExpr edgeGuard = tester.and2(guard[prevT], tester.parentPresent(selfId, curT));
                    Value res = tester.evaluators.get(prevT).quantified(
                            new Quantified(q.span(), Quantifier.ALL, q.decls(), inner),
                            new Environment(tester.slotAt(selfId, prevT), locals),
                            bound -> evalSingleAt(inner, bound, curT, innerSign));
                    require(curT, ctx.mkImplies(edgeGuard, TemporalTester.truthOf(res)));
                }
                return null;
            }
            return "quantified temporal assertion outside deterministic safety fragment";
        }

        // --------------------------------------------------------------
        // Deterministic past-only evaluator (compilePastDet)
        // --------------------------------------------------------------

        private FramePair evalPast(Exp exp, int selfId, Map<String, Value> locals, boolean positive) {
            EncodingBudget.check();
            if (exp instanceof Call c && tester.lowering.markers.contains(c.function()))
                return evalPast(c.args().getFirst(), selfId, locals, positive);
            PastKey key = new PastKey(pastExpIds.computeIfAbsent(exp, e -> pastExpIds.size()),
                    selfId, TemporalTester.constBindingKey(locals), positive);
            if (pastCache.containsKey(key)) return pastCache.get(key);
            FramePair result = evalPastUncached(exp, selfId, locals, positive);
            pastCache.put(key, result);
            return result;
        }

        private FramePair evalPastUncached(Exp exp, int selfId, Map<String, Value> locals, boolean positive) {

            switch (exp) {
                case Unary u when u.op() == UnaryOp.NOT -> {
                    return evalPast(u.arg(), selfId, locals, !positive);
                }
                case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                    if (b.operands().size() != 2) {
                        Exp folded = b.operands().getFirst();
                        for (Exp operand : b.operands().subList(1, b.operands().size()))
                            folded = new Binary(b.span(), b.op(), List.of(folded, operand));
                        return evalPast(folded, selfId, locals, positive);
                    }
                    Exp left = b.operands().get(0), right = b.operands().get(1);
                    if (b.op() == BinaryOp.AND || b.op() == BinaryOp.OR) {
                        FramePair a = evalPast(left, selfId, locals, positive);
                        FramePair c = evalPast(right, selfId, locals, positive);
                        if (a == null || c == null) return null;
                        return combine(a, c, (b.op() == BinaryOp.AND) == positive);
                    }
                    if (b.op() == BinaryOp.IMPLIES) {
                        FramePair a = evalPast(left, selfId, locals, !positive);
                        FramePair c = evalPast(right, selfId, locals, positive);
                        if (a == null || c == null) return null;
                        FramePair res = combine(a, c, !positive);
                        if (tester.lowering.guards.contains(b)) {
                            FramePair lp = evalPast(left, selfId, locals, true);
                            if (lp == null) return null;
                            BoolExpr[] defs = new BoolExpr[horizon + 1];
                            for (int t = 0; t <= horizon; t++)
                                defs[t] = tester.and2(a.defined()[t], ctx.mkImplies(lp.truth()[t], c.defined()[t]));
                            return new FramePair(defs, res.truth());
                        }
                        return res;
                    }
                    FramePair a = evalPast(left, selfId, locals, true);
                    FramePair na = evalPast(left, selfId, locals, false);
                    FramePair c = evalPast(right, selfId, locals, true);
                    FramePair nc = evalPast(right, selfId, locals, false);
                    if (a == null || na == null || c == null || nc == null) return null;
                    boolean iff = (b.op() == BinaryOp.IFF) == positive;
                    return iff ? combine(combine(na, c, false), combine(nc, a, false), true)
                            : combine(combine(a, nc, true), combine(na, c, true), false);
                }
                case IfThenElse i -> {
                    FramePair c = evalPast(i.condition(), selfId, locals, true);
                    FramePair nc = evalPast(i.condition(), selfId, locals, false);
                    FramePair a = evalPast(i.then(), selfId, locals, positive);
                    FramePair b = evalPast(i.otherwise(), selfId, locals, positive);
                    if (c == null || nc == null || a == null || b == null) return null;
                    return positive ? combine(combine(nc, a, false), combine(c, b, false), true)
                            : combine(combine(c, a, true), combine(nc, b, true), false);
                }
                case Anchor a -> {
                    if (!a.initially()) return null;
                    BoolExpr[] starts = startsGuard(selfId);
                    FramePair body = evalPast(a.body(), selfId, locals, positive);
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
                    FramePair a = evalPast(temp.args().getFirst(), selfId, locals, positive);
                    FramePair b = temp.args().size() == 2 ? evalPast(temp.args().get(1), selfId, locals, positive) : a;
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
                    if (!isStateLocal(c.args().get(1)) || !isStateLocal(c.args().get(2))) return null;
                    BoolExpr[] defs = new BoolExpr[horizon + 1], truths = new BoolExpr[horizon + 1];
                    for (int t = 0; t <= horizon; t++) {
                        final int time = t;
                        Value v = tester.evaluators.get(t).let(c, new Environment(tester.slotAt(selfId, t), locals),
                                bound -> evalSingleAt(c.args().get(2), bound, time, positive));
                        defs[t] = v.defined();
                        truths[t] = TemporalTester.truthOf(v);
                    }
                    return new FramePair(defs, truths);
                }
                case Quantified q -> {
                    for (Decl d : q.decls()) if (!isStateLocal(d.set())) return null;
                    Quantifier kind = q.quantifier();
                    boolean sign = positive;
                    if (kind == Quantifier.NO) { kind = positive ? Quantifier.ALL : Quantifier.SOME; sign = !positive; }
                    else if (kind == Quantifier.ALL || kind == Quantifier.SOME) {
                        if (!positive) kind = kind == Quantifier.ALL ? Quantifier.SOME : Quantifier.ALL;
                    } else sign = true;
                    final boolean bodySign = sign;
                    final Quantifier effKind = kind;
                    BoolExpr[] defs = new BoolExpr[horizon + 1], truths = new BoolExpr[horizon + 1];
                    boolean[] failed = new boolean[1];
                    for (int t = 0; t <= horizon; t++) {
                        final int time = t;
                        Value v = tester.evaluators.get(t).quantified(new Quantified(q.span(), effKind, q.decls(), q.body()),
                                new Environment(tester.slotAt(selfId, t), locals), bound -> {
                                    if (TemporalTester.isFrameConstantEnv(bound.locals())) {
                                        FramePair fp = evalPast(q.body(), selfId, bound.locals(), bodySign);
                                        if (fp == null) { failed[0] = true; return tester.evaluators.get(time).bool(ctx.mkTrue(), ctx.mkTrue()); }
                                        return tester.evaluators.get(time).bool(fp.truth()[time], fp.defined()[time]);
                                    }
                                    Value sv = evalSingleAt(q.body(), bound, time, bodySign);
                                    if (sv == null) { failed[0] = true; return tester.evaluators.get(time).bool(ctx.mkTrue(), ctx.mkTrue()); }
                                    return sv;
                                });
                        if (failed[0]) return null;
                        defs[t] = v.defined();
                        BoolExpr tr = TemporalTester.truthOf(v);
                        truths[t] = (!positive && (effKind == Quantifier.ONE || effKind == Quantifier.LONE)) ? tester.not1(tr) : tr;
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
                    if (b.operands().size() != 2) {
                        Exp folded = b.operands().getFirst();
                        for (Exp operand : b.operands().subList(1, b.operands().size()))
                            folded = new Binary(b.span(), b.op(), List.of(folded, operand));
                        return evalSingleAt(folded, env, t, positive);
                    }
                    Exp l = b.operands().get(0), r = b.operands().get(1);
                    if (b.op() == BinaryOp.AND || b.op() == BinaryOp.OR) {
                        Value a = evalSingleAt(l, env, t, positive), c = evalSingleAt(r, env, t, positive);
                        return tester.evaluators.get(t).bool(
                                (b.op() == BinaryOp.AND) == positive ? tester.and2(TemporalTester.truthOf(a), TemporalTester.truthOf(c))
                                        : tester.or2(TemporalTester.truthOf(a), TemporalTester.truthOf(c)),
                                tester.and2(a.defined(), c.defined()));
                    }
                    if (b.op() == BinaryOp.IMPLIES) {
                        Value a = evalSingleAt(l, env, t, !positive), c = evalSingleAt(r, env, t, positive);
                        BoolExpr tr = !positive ? tester.and2(TemporalTester.truthOf(a), TemporalTester.truthOf(c))
                                : tester.or2(TemporalTester.truthOf(a), TemporalTester.truthOf(c));
                        BoolExpr def = tester.lowering.guards.contains(b)
                                ? tester.and2(a.defined(), ctx.mkImplies(TemporalTester.truthOf(evalSingleAt(l, env, t, true)), c.defined()))
                                : tester.and2(a.defined(), c.defined());
                        return tester.evaluators.get(t).bool(tr, def);
                    }
                    Value a = evalSingleAt(l, env, t, true), na = evalSingleAt(l, env, t, false);
                    Value c = evalSingleAt(r, env, t, true), nc = evalSingleAt(r, env, t, false);
                    boolean iff = (b.op() == BinaryOp.IFF) == positive;
                    BoolExpr tr = iff
                            ? tester.and2(tester.or2(TemporalTester.truthOf(na), TemporalTester.truthOf(c)),
                                    tester.or2(TemporalTester.truthOf(nc), TemporalTester.truthOf(a)))
                            : tester.or2(tester.and2(TemporalTester.truthOf(a), TemporalTester.truthOf(nc)),
                                    tester.and2(TemporalTester.truthOf(na), TemporalTester.truthOf(c)));
                    return tester.evaluators.get(t).bool(tr, tester.and2(a.defined(), c.defined()));
                }
                case IfThenElse i -> {
                    Value c = evalSingleAt(i.condition(), env, t, true), nc = evalSingleAt(i.condition(), env, t, false);
                    Value a = evalSingleAt(i.then(), env, t, positive), b = evalSingleAt(i.otherwise(), env, t, positive);
                    BoolExpr tr = positive
                            ? tester.and2(tester.or2(TemporalTester.truthOf(nc), TemporalTester.truthOf(a)),
                                    tester.or2(TemporalTester.truthOf(c), TemporalTester.truthOf(b)))
                            : tester.or2(tester.and2(TemporalTester.truthOf(c), TemporalTester.truthOf(a)),
                                    tester.and2(TemporalTester.truthOf(nc), TemporalTester.truthOf(b)));
                    return tester.evaluators.get(t).bool(tr, tester.and2(c.defined(), tester.and2(a.defined(), b.defined())));
                }
                case Call c when c.isLet() -> {
                    return tester.evaluators.get(t).let(c, new Environment(tester.slotAt(env.self().id(), t), env.locals()),
                            bound -> evalSingleAt(c.args().get(2), bound, t, positive));
                }
                case Quantified q -> {
                    Quantifier kind = q.quantifier();
                    boolean sign = positive;
                    if (kind == Quantifier.NO) { kind = positive ? Quantifier.ALL : Quantifier.SOME; sign = !positive; }
                    else if (kind == Quantifier.ALL || kind == Quantifier.SOME) {
                        if (!positive) kind = kind == Quantifier.ALL ? Quantifier.SOME : Quantifier.ALL;
                    } else sign = true;
                    final boolean bodySign = sign;
                    Value v = tester.evaluators.get(t).quantified(new Quantified(q.span(), kind, q.decls(), q.body()),
                            new Environment(tester.slotAt(env.self().id(), t), env.locals()),
                            bound -> evalSingleAt(q.body(), bound, t, bodySign));
                    return !positive && (kind == Quantifier.ONE || kind == Quantifier.LONE)
                            ? tester.evaluators.get(t).bool(tester.not1(TemporalTester.truthOf(v)), v.defined()) : v;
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

        private FramePair combine(FramePair a, FramePair b, boolean conjunction) {
            BoolExpr[] defs = new BoolExpr[horizon + 1], truths = new BoolExpr[horizon + 1];
            for (int t = 0; t <= horizon; t++) {
                defs[t] = tester.and2(a.defined()[t], b.defined()[t]);
                truths[t] = conjunction ? tester.and2(a.truth()[t], b.truth()[t]) : tester.or2(a.truth()[t], b.truth()[t]);
            }
            return new FramePair(defs, truths);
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
