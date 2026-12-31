package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.Core;
import static org.clafer.frontend.Ir.*;
import org.clafer.frontend.Ir.Quantifier;
import org.clafer.z3.ExpressionEncoder.Environment;
import org.clafer.z3.ExpressionEncoder.Value;

/**
 * Signed, partial PLTL on a fixed lasso, with virtual loop visits for past history.
 * The loop is unrolled through the maximum past nesting depth before identifying
 * future positions (PLTL stabilization: Biere et al., LMCS 2006, Proposition 5.2).
 * Past operators still read the real finite prefix. State predicates and fixed
 * captured values are shared with the physical frames; see the README contract.
 */
final class TemporalFormula {
    private record Key(int expression, Environment environment, int time, boolean positive, boolean raw) {}
    private final Context ctx;
    private final List<SlotAllocator> frames;
    private final GuardedLowering lowering;
    private final Map<Key, Value> cache = new HashMap<>();
    private final Map<Exp, Integer> ids = new IdentityHashMap<>();
    private final ExpressionEncoder[] evaluators;
    final int length, cycle;
    private final int loop;

    TemporalFormula(Context ctx, List<SlotAllocator> frames, NumericEncoding numbers,
            GuardedLowering lowering, int loop, int depth) {
        this.ctx = ctx; this.frames = frames; this.lowering = lowering; this.loop = loop;
        long expanded = frames.size() + (long) depth * (frames.size() - loop);
        if (expanded > 10000) throw new IllegalArgumentException("Temporal history expansion exceeds 10000 states");
        length = (int) expanded;
        cycle = loop + depth * (frames.size() - loop);
        evaluators = new ExpressionEncoder[length];
        for (int t = 0; t < length; t++) {
            final int time = t;
            evaluators[t] = new ExpressionEncoder(ctx, frame(t), numbers, lowering,
                    (expression, env) -> evaluate(expression, env, time, true, true));
        }
    }

    static boolean formula(Exp e) {
        return switch (e) {
            case Temporal t -> true;
            case Anchor a -> true;
            case Quantified q -> true;
            case QuantifiedSet q -> true;
            case Connected c -> true;
            case Call c -> c.isLet() ? formula(c.args().get(2))
                    : c.function().equals("prefix") || c.function().equals("suffix")
                            || org.clafer.frontend.BitVec.isComparisonCall(c.function());
            case Unary u -> u.op() == UnaryOp.NOT;
            case Binary b -> switch (b.op()) {
                case AND, OR, IMPLIES, IFF, XOR, EQ, NE, LT, LE, GT, GE, IN, NOT_IN -> true;
                default -> false;
            };
            case IfThenElse i -> formula(i.then()) || formula(i.otherwise());
            default -> false;
        };
    }

    static int pastDepth(Node node, GuardedLowering lowering) {
        int depth = Core.children(node).stream().mapToInt(n -> pastDepth(n, lowering)).max().orElse(0);
        return depth + (node instanceof Anchor a && a.initially() || node instanceof Temporal t
                && Set.of(TemporalOp.PREVIOUS, TemporalOp.ONCE, TemporalOp.HISTORICALLY,
                        TemporalOp.SINCE, TemporalOp.TRIGGERED).contains(t.op()) ? 1 : 0);
    }

    int physical(int t) { return t < frames.size() ? t : loop + (t - loop) % (frames.size() - loop); }
    private SlotAllocator frame(int t) { return frames.get(physical(t)); }
    private int next(int t) { return t + 1 < length ? t + 1 : cycle; }
    private Environment at(Environment env, int t) {
        var slots = frame(t);
        return new Environment(env.self().id() == 0 ? slots.root : slots.slots.get(env.self().id() - 1), env.locals());
    }
    private BoolExpr alive(Environment env, int t) { return at(env, t).self().alive(); }
    private BoolExpr parent(Environment env, int t) {
        var self = at(env, t).self();
        return self.id() == 0 ? ctx.mkTrue() : self.parent().alive();
    }
    private BoolExpr truth(Value v) { return (BoolExpr) v.terms().getFirst().value(); }
    private Value bool(BoolExpr value, BoolExpr defined) { return evaluators[0].bool(value, defined); }
    private BoolExpr and(Collection<BoolExpr> values) { return ctx.mkAnd(values.toArray(BoolExpr[]::new)); }
    private BoolExpr or(Collection<BoolExpr> values) { return ctx.mkOr(values.toArray(BoolExpr[]::new)); }
    private Value combine(Value a, Value b, boolean conjunction) {
        return bool(conjunction ? ctx.mkAnd(truth(a), truth(b)) : ctx.mkOr(truth(a), truth(b)),
                ctx.mkAnd(a.defined(), b.defined()));
    }

    Value evaluate(Exp exp, Environment env, int t, boolean positive) {
        return evaluate(exp, env, t, positive, false);
    }

    private Value evaluate(Exp exp, Environment env, int t, boolean positive, boolean raw) {
        EncodingBudget.check();
        if (exp instanceof Call c && lowering.markers.contains(c.function()))
            return evaluate(c.args().getFirst(), env, t, positive, raw);
        Key key = new Key(ids.computeIfAbsent(exp, e -> ids.size()), at(env, 0), t, positive, raw);
        Value found = cache.get(key);
        if (found != null) return found;
        Value result = encode(exp, env, t, positive, raw);
        cache.put(key, result);
        return result;
    }

    NumericEncoding.Scalar scalar(Exp exp, int t) {
        return evaluators[t].scalar(evaluators[t].evaluate(exp, new Environment(frame(t).root, Map.of())));
    }

    private Value encode(Exp exp, Environment env, int t, boolean positive, boolean raw) {
        // Formula.raw complements the whole result, including T2 cancellation and
        // anchor vacuity; signed negation instead propagates into temporal bodies.
        if (raw && !positive) {
            Value value = evaluate(exp, env, t, true, true);
            return bool(ctx.mkNot(truth(value)), value.defined());
        }
        switch (exp) {
            case Call c when c.isLet() -> {
                return evaluators[t].let(c, at(env, t), bound -> evaluate(c.args().get(2), bound, t, positive, raw));
            }
            case Unary u when u.op() == UnaryOp.NOT -> { return evaluate(u.arg(), env, t, !positive, raw); }
            case Binary b when Set.of(BinaryOp.AND, BinaryOp.OR, BinaryOp.IMPLIES, BinaryOp.IFF, BinaryOp.XOR).contains(b.op()) -> {
                if (b.operands().size() != 2) {
                    Exp folded = b.operands().getFirst();
                    for (Exp operand : b.operands().subList(1, b.operands().size()))
                        folded = new Binary(b.span(), b.op(), List.of(folded, operand));
                    return evaluate(folded, env, t, positive, raw);
                }
                Exp left = b.operands().get(0), right = b.operands().get(1);
                if (b.op() == BinaryOp.AND || b.op() == BinaryOp.OR)
                    return combine(evaluate(left, env, t, positive, raw), evaluate(right, env, t, positive, raw),
                            (b.op() == BinaryOp.AND) == positive);
                if (b.op() == BinaryOp.IMPLIES) {
                    Value a = evaluate(left, env, t, !positive, raw), c = evaluate(right, env, t, positive, raw);
                    Value result = combine(a, c, !positive);
                    if (lowering.guards.contains(b)) return bool(truth(result), ctx.mkAnd(a.defined(),
                            ctx.mkImplies(truth(evaluate(left, env, t, true, raw)), c.defined())));
                    return result;
                }
                Value a = evaluate(left, env, t, true, raw), na = evaluate(left, env, t, false, raw);
                Value c = evaluate(right, env, t, true, raw), nc = evaluate(right, env, t, false, raw);
                boolean iff = (b.op() == BinaryOp.IFF) == positive;
                return iff ? combine(combine(na, c, false), combine(nc, a, false), true)
                        : combine(combine(a, nc, true), combine(na, c, true), false);
            }
            case IfThenElse i -> {
                Value c = evaluate(i.condition(), env, t, true, raw), nc = evaluate(i.condition(), env, t, false, raw);
                Value a = evaluate(i.then(), env, t, positive, raw), b = evaluate(i.otherwise(), env, t, positive, raw);
                return positive ? combine(combine(nc, a, false), combine(c, b, false), true)
                        : combine(combine(c, a, true), combine(nc, b, true), false);
            }
            case Quantified q -> {
                Quantifier kind = q.quantifier();
                boolean sign = positive;
                if (kind == Quantifier.NO) { kind = positive ? Quantifier.ALL : Quantifier.SOME; sign = !positive; }
                else if (kind == Quantifier.ALL || kind == Quantifier.SOME) {
                    if (!positive) kind = kind == Quantifier.ALL ? Quantifier.SOME : Quantifier.ALL;
                } else sign = true; // Counting barriers retain classical outer negation.
                final boolean bodySign = sign;
                Value value = evaluators[t].quantified(new Quantified(q.span(), kind, q.decls(), q.body()), at(env, t),
                        bound -> evaluate(q.body(), bound, t, bodySign, raw || kindIsCounting(q.quantifier())));
                return !positive && (kind == Quantifier.ONE || kind == Quantifier.LONE)
                        ? bool(ctx.mkNot(truth(value)), value.defined()) : value;
            }
            case Anchor a -> {
                BoolExpr guard = ctx.mkAnd(alive(env, t), a.initially()
                        ? t == 0 ? ctx.mkTrue() : ctx.mkNot(alive(env, t - 1))
                        : ctx.mkNot(alive(env, next(t))));
                Value body = evaluate(a.body(), env, t, positive, raw);
                return bool(ctx.mkImplies(guard, truth(body)), ctx.mkImplies(guard, body.defined()));
            }
            case Temporal temporal -> { return temporal(temporal, env, t, positive, raw); }
            default -> {
                Value value = evaluators[t].evaluateLocal(exp, at(env, t), false);
                return positive ? value : bool(ctx.mkNot(truth(value)), value.defined());
            }
        }
    }

    private static boolean kindIsCounting(Quantifier kind) {
        return kind == Quantifier.ONE || kind == Quantifier.LONE;
    }

    private Value temporal(Temporal source, Environment env, int t, boolean positive, boolean raw) {
        TemporalOp op = source.op();
        if (!positive) op = switch (op) {
            case F -> TemporalOp.G; case G -> TemporalOp.F;
            case U -> TemporalOp.W; case W -> TemporalOp.U;
            case ONCE -> TemporalOp.HISTORICALLY; case HISTORICALLY -> TemporalOp.ONCE;
            case SINCE -> TemporalOp.TRIGGERED; case TRIGGERED -> TemporalOp.SINCE;
            default -> op;
        };
        if (op == TemporalOp.X || op == TemporalOp.PREVIOUS) {
            boolean previous = op == TemporalOp.PREVIOUS;
            if (previous && t == 0) return bool(ctx.mkBool(!positive), ctx.mkTrue());
            int target = previous ? t - 1 : next(t);
            Value a = evaluate(source.args().getFirst(), env, target, positive, raw);
            BoolExpr p = parent(env, target);
            BoolExpr value = previous && positive ? ctx.mkAnd(p, truth(a)) : ctx.mkOr(ctx.mkNot(p), truth(a));
            return bool(value, ctx.mkImplies(p, a.defined()));
        }
        boolean past = Set.of(TemporalOp.ONCE, TemporalOp.HISTORICALLY, TemporalOp.SINCE, TemporalOp.TRIGGERED).contains(op);
        List<Integer> times = new ArrayList<>();
        if (past) for (int j = t; j >= 0; j--) times.add(j);
        else {
            boolean[] seen = new boolean[length];
            for (int j = t; !seen[j]; j = next(j)) { seen[j] = true; times.add(j); }
        }
        List<BoolExpr> demands = new ArrayList<>(), witnesses = new ArrayList<>(), always = new ArrayList<>();
        BoolExpr through = ctx.mkTrue(), prefix = ctx.mkTrue();
        for (int j : times) {
            BoolExpr p = parent(env, j);
            Value a = evaluate(source.args().getFirst(), env, j, positive, raw);
            Value b = source.args().size() == 2 ? evaluate(source.args().get(1), env, j, positive, raw) : a;
            through = ctx.mkAnd(through, p);
            demands.add(ctx.mkImplies(through, ctx.mkAnd(a.defined(), b.defined())));
            BoolExpr left = truth(a), right = truth(b);
            if (!positive && (source.op() == TemporalOp.U || source.op() == TemporalOp.W)) {
                left = truth(b); right = ctx.mkAnd(truth(a), truth(b));
            }
            switch (op) {
                case F -> witnesses.add(ctx.mkAnd(prefix, ctx.mkOr(ctx.mkNot(p), left)));
                case G -> always.add(ctx.mkImplies(through, left));
                case U, W -> {
                    witnesses.add(ctx.mkAnd(prefix, ctx.mkOr(ctx.mkNot(p), right)));
                    always.add(ctx.mkImplies(through, left));
                }
                case ONCE -> witnesses.add(ctx.mkAnd(through, left));
                case HISTORICALLY -> always.add(ctx.mkImplies(through, left));
                case SINCE -> witnesses.add(ctx.mkAnd(prefix, p, right));
                case TRIGGERED -> witnesses.add(ctx.mkAnd(prefix, p, ctx.mkNot(right)));
                default -> throw new IllegalStateException();
            }
            if (op == TemporalOp.U || op == TemporalOp.W || op == TemporalOp.SINCE)
                prefix = ctx.mkAnd(prefix, p, left);
            else if (op == TemporalOp.TRIGGERED) prefix = ctx.mkAnd(prefix, p, ctx.mkNot(left));
            else prefix = ctx.mkAnd(prefix, p);
        }
        BoolExpr value = switch (op) {
            case G, HISTORICALLY -> and(always);
            case W -> ctx.mkOr(or(witnesses), and(always));
            case TRIGGERED -> ctx.mkNot(or(witnesses));
            default -> or(witnesses);
        };
        return bool(value, and(demands));
    }
}
