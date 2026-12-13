package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigDecimal;
import java.util.*;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Ir.Quantifier;
import org.clafer.frontend.Ir.Pattern;
import org.clafer.frontend.Lexer;
import static org.clafer.frontend.Ir.*;
import static org.clafer.z3.SlotAllocator.Kind.*;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;
import org.clafer.z3.NumericEncoding.Scalar;

/** Finite guarded collections; all binders are expanded, never SMT quantifiers. */
@SuppressWarnings({"rawtypes", "unchecked"})
final class ExpressionEncoder {
    record Term(BoolExpr active, Expr<?> value) {}
    record Value(Kind kind, List<Term> terms, BoolExpr defined, String objectType) {}
    record Environment(Slot self, Map<String, Value> locals) {}
    final Context ctx;
    final SlotAllocator slots;
    final NumericEncoding numbers;

    ExpressionEncoder(Context ctx, SlotAllocator slots, NumericEncoding numbers) {
        this.ctx = ctx;
        this.slots = slots;
        this.numbers = numbers;
    }

    Value single(Kind kind, Expr<?> value, BoolExpr defined) {
        return new Value(kind, List.of(new Term(ctx.mkTrue(), value)), defined, null);
    }

    Value bool(BoolExpr truth, BoolExpr defined) { return single(BOOLEAN, truth, defined); }
    BoolExpr truth(Value value) {
        if (value.kind() != BOOLEAN) throw new IllegalArgumentException("Expected a Boolean expression");
        return (BoolExpr) value.terms().getFirst().value();
    }
    BoolExpr all(List<BoolExpr> clauses) { return ctx.mkAnd(clauses.toArray(BoolExpr[]::new)); }
    BoolExpr any(List<BoolExpr> clauses) { return ctx.mkOr(clauses.toArray(BoolExpr[]::new)); }

    Value object(Slot slot) {
        return new Value(OBJECT, List.of(new Term(slot.alive(), ctx.mkInt(slot.id()))), ctx.mkTrue(),
                slot == slots.root ? "root" : slot.declaration().name().text());
    }

    Value evaluate(Exp exp, Environment env) {
        return switch (exp) {
            case This e -> object(env.self());
            case NameExp e -> {
                if (env.locals().containsKey(e.name())) yield env.locals().get(e.name());
                if (e.name().equals("root")) yield object(slots.root);
                ClaferDecl d = slots.declarations.get(e.name());
                if (d == null) throw new UnsupportedModel(e.span(), "name " + e.name());
                yield new Value(OBJECT, slots.extent(d).stream()
                        .map(s -> new Term(s.alive(), ctx.mkInt(s.id()))).toList(), ctx.mkTrue(), e.name());
            }
            case IntLit e -> single(INTEGER, ctx.mkInt(e.value()), ctx.mkTrue());
            case DecimalLit e -> single(DECIMAL, ctx.mkInt(new BigDecimal(e.text())
                    .movePointRight(numbers.digits).toBigIntegerExact().toString()), ctx.mkTrue());
            case DoubleLit e -> single(DOUBLE, ctx.mkFP(Double.parseDouble(e.text()), ctx.mkFPSort64()), ctx.mkTrue());
            case StringLit e -> single(STRING, stringLiteral(Lexer.unescape(e.text())), ctx.mkTrue());
            case NoClafer e -> new Value(OBJECT, List.of(), ctx.mkTrue(), null);
            case Join e -> join(e, env);
            case Dref e -> dereference(evaluate(e.left(), env), e);
            case ParentOf e -> parent(evaluate(e.left(), env));
            case Unary e -> unary(e, env);
            case Binary e -> {
                Value result = evaluate(e.operands().getFirst(), env);
                for (int i = 1; i < e.operands().size(); i++)
                    result = binary(e.op(), result, evaluate(e.operands().get(i), env), e);
                yield result;
            }
            case IfThenElse e -> conditional(e, env);
            case Quantified e -> quantified(e, env);
            case QuantifiedSet e -> {
                Value set = evaluate(e.set(), env);
                yield bool(countTest(e.quantifier(), cardinality(set)), set.defined());
            }
            case Call e -> call(e, env);
            case Cast e -> throw new UnsupportedModel(e.span(), "explicit relational casts (phase 2)");
            case RelationOf e -> throw new UnsupportedModel(e.span(), "first-class relations (phase 2)");
            case Connected e -> throw new UnsupportedModel(e.span(), "connected (phase 2)");
            case ConstantSet e -> throw new UnsupportedModel(e.span(), "constant relation tables (phase 2)");
            case Temporal e -> throw new UnsupportedModel(e.span(), "temporal operators (phase 4)");
            case Anchor e -> throw new IllegalStateException("Unlowered anchor");
            case Pattern e -> throw new IllegalStateException("Unlowered pattern");
            case Transition e -> throw new IllegalStateException("Unlowered transition");
        };
    }

    private Value join(Join e, Environment env) {
        Value left = evaluate(e.left(), env);
        if (!(e.right() instanceof NameExp name)) throw new UnsupportedModel(e.span(), "relational composition (phase 2)");
        ClaferDecl child = slots.declarations.get(name.name());
        if (child == null) throw new UnsupportedModel(e.span(), "navigation to " + name.name());
        List<Term> out = new ArrayList<>();
        for (Slot s : slots.extent(child)) {
            List<BoolExpr> from = new ArrayList<>();
            for (Term t : left.terms()) from.add(ctx.mkAnd(t.active(), ctx.mkEq(t.value(), ctx.mkInt(s.parent().id()))));
            out.add(new Term(ctx.mkAnd(s.alive(), any(from)), ctx.mkInt(s.id())));
        }
        return new Value(OBJECT, out, left.defined(), name.name());
    }

    private Value parent(Value left) {
        List<Term> out = new ArrayList<>();
        for (Slot s : slots.slots) for (Term t : left.terms())
            out.add(new Term(ctx.mkAnd(t.active(), ctx.mkEq(t.value(), ctx.mkInt(s.id())), s.parent().alive()),
                    ctx.mkInt(s.parent().id())));
        return new Value(OBJECT, out, left.defined(), null);
    }

    Value dereference(Value left, Node source) {
        if (left.kind() != OBJECT) throw new UnsupportedModel(source.span(), "dereferencing a primitive value");
        ClaferDecl type = slots.declarations.get(left.objectType());
        RefDecl ref = type == null ? null : slots.reference(type);
        if (ref == null) {
            if (left.terms().isEmpty()) return new Value(OBJECT, List.of(), left.defined(), null);
            throw new UnsupportedModel(source.span(), "dereferencing an untyped collection");
        }
        Kind kind = SlotAllocator.kind(ref.target().text());
        List<Term> out = new ArrayList<>();
        for (Slot s : slots.extent(type)) for (Term t : left.terms()) {
            BoolExpr active = ctx.mkAnd(t.active(), s.alive(), ctx.mkEq(t.value(), ctx.mkInt(s.id())));
            out.add(new Term(active, s.reference()));
        }
        return new Value(kind, out, left.defined(), kind == OBJECT ? ref.target().text() : null);
    }

    /** Membership uses value identity. IEEE numeric comparisons are handled separately. */
    List<Term> distinct(Value value) {
        List<Term> out = new ArrayList<>();
        for (Term t : value.terms()) {
            List<BoolExpr> active = new ArrayList<>(List.of(t.active()));
            for (Term prior : out) active.add(ctx.mkNot(ctx.mkAnd(prior.active(), ctx.mkEq(prior.value(), t.value()))));
            out.add(new Term(all(active), t.value()));
        }
        return out;
    }

    IntExpr cardinality(Value value) {
        ArithExpr result = ctx.mkInt(0);
        for (Term t : distinct(value)) result = ctx.mkAdd(result, (IntExpr) ctx.mkITE(t.active(), ctx.mkInt(1), ctx.mkInt(0)));
        return (IntExpr) result;
    }

    Scalar scalar(Value value) {
        if (value.kind() == OBJECT || value.kind() == BOOLEAN) throw new IllegalArgumentException("Expected a primitive operand");
        Expr<?> result = numbers.zero(value.kind());
        List<Term> terms = distinct(value);
        if (value.kind() == STRING || value.kind() == DOUBLE) {
            // Floating-point sums are order-sensitive. Only singleton implicit extraction is admitted here.
            for (Term t : terms) result = ctx.mkITE(t.active(), (Expr) t.value(), (Expr) result);
            return new Scalar(value.kind(), result, ctx.mkAnd(value.defined(), ctx.mkEq(cardinality(value), ctx.mkInt(1))));
        }
        for (Term t : terms) result = ctx.mkAdd((ArithExpr) result,
                (ArithExpr) ctx.mkITE(t.active(), (Expr) t.value(), (Expr) numbers.zero(value.kind())));
        return new Scalar(value.kind(), result, value.defined());
    }

    private Value unary(Unary e, Environment env) {
        Value a = evaluate(e.arg(), env);
        return switch (e.op()) {
            case NOT -> bool(ctx.mkNot(truth(a)), a.defined());
            case CARD -> single(INTEGER, cardinality(a), a.defined());
            case MINUS -> {
                Scalar s = scalar(a);
                yield single(s.kind(), numbers.negate(s.value()), s.defined());
            }
            case LENGTH -> {
                Scalar s = scalar(a);
                yield single(INTEGER, ctx.mkLength((Expr) s.value()), s.defined());
            }
            case SUM -> {
                Value refs = dereference(a, e);
                if (refs.kind() == DOUBLE || refs.kind() == STRING || refs.kind() == OBJECT)
                    throw new UnsupportedModel(e.span(), "sum of " + refs.kind());
                Expr<?> sum = numbers.zero(refs.kind());
                // Each head contributes once; equal targets of distinct heads retain their occurrences.
                for (Term t : distinct(a)) {
                    Value one = new Value(OBJECT, List.of(t), a.defined(), a.objectType());
                    Scalar v = scalar(dereference(one, e));
                    sum = ctx.mkAdd((ArithExpr) sum, (ArithExpr) v.value());
                }
                yield single(refs.kind(), sum, refs.defined());
            }
            case PRODUCT, MIN, MAX, INVERSE, CLOSURE, REFLEXIVE_CLOSURE ->
                throw new UnsupportedModel(e.span(), e.op() + " (phase 2)");
        };
    }

    private Value converted(Value value, Kind kind) {
        List<Term> out = new ArrayList<>();
        List<BoolExpr> defined = new ArrayList<>(List.of(value.defined()));
        for (Term t : value.terms()) {
            Scalar s = numbers.convert(numbers.scalar(value.kind(), t.value()), kind);
            out.add(new Term(t.active(), s.value()));
            defined.add(ctx.mkImplies(t.active(), s.defined()));
        }
        return new Value(kind, out, all(defined), value.objectType());
    }

    private BoolExpr included(Value a, Value b, boolean numericEquality) {
        List<BoolExpr> clauses = new ArrayList<>();
        for (Term x : a.terms()) {
            List<BoolExpr> matches = new ArrayList<>();
            for (Term y : b.terms()) matches.add(ctx.mkAnd(y.active(), numericEquality
                    ? numbers.equal(x.value(), y.value()) : ctx.mkEq(x.value(), y.value())));
            clauses.add(ctx.mkImplies(x.active(), any(matches)));
        }
        return all(clauses);
    }

    private Value binary(BinaryOp op, Value a, Value b, Node source) {
        BoolExpr domain = ctx.mkAnd(a.defined(), b.defined());
        switch (op) {
            case AND: return bool(ctx.mkAnd(truth(a), truth(b)), domain);
            case OR: return bool(ctx.mkOr(truth(a), truth(b)), domain);
            case IMPLIES: return bool(ctx.mkImplies(truth(a), truth(b)), domain);
            case IFF: return bool(ctx.mkIff(truth(a), truth(b)), domain);
            case XOR: return bool(ctx.mkXor(truth(a), truth(b)), domain);
            case EQ, NE, IN, NOT_IN: {
                Kind common = numbers.common(a.kind(), b.kind());
                a = converted(a, common); b = converted(b, common);
                // Scalar double equality is IEEE equality; membership remains set membership.
                boolean ieee = (op == BinaryOp.EQ || op == BinaryOp.NE) && common == DOUBLE;
                BoolExpr test = included(a, b, ieee);
                if (op == BinaryOp.EQ || op == BinaryOp.NE) test = ctx.mkAnd(test, included(b, a, ieee));
                if (op == BinaryOp.NE || op == BinaryOp.NOT_IN) test = ctx.mkNot(test);
                return bool(test, ctx.mkAnd(a.defined(), b.defined()));
            }
            case LT, LE, GT, GE: {
                Scalar x = scalar(a), y = scalar(b);
                Kind kind = numbers.common(x.kind(), y.kind());
                x = numbers.convert(x, kind); y = numbers.convert(y, kind);
                return bool(numbers.compare(op, x.value(), y.value()), ctx.mkAnd(x.defined(), y.defined()));
            }
            case ADD: {
                if (a.kind() == STRING && b.kind() == STRING) {
                    Scalar x = scalar(a), y = scalar(b);
                    return single(STRING, ctx.mkConcat(string(x.value()), string(y.value())), ctx.mkAnd(x.defined(), y.defined()));
                }
                break;
            }
            case UNION, DIFF, INTER, DOMAIN, RANGE:
                throw new UnsupportedModel(source.span(), op + " (phase 2)");
            default: break;
        }
        Scalar result = numbers.binary(op, scalar(a), scalar(b));
        return single(result.kind(), result.value(), result.defined());
    }

    private Value conditional(IfThenElse e, Environment env) {
        Value condition = evaluate(e.condition(), env), a = evaluate(e.then(), env), b = evaluate(e.otherwise(), env);
        Kind kind = numbers.common(a.kind(), b.kind());
        a = converted(a, kind); b = converted(b, kind);
        BoolExpr domain = ctx.mkAnd(condition.defined(), a.defined(), b.defined());
        if (kind == BOOLEAN) return bool((BoolExpr) ctx.mkITE(truth(condition), truth(a), truth(b)), domain);
        List<Term> out = new ArrayList<>();
        for (Term t : a.terms()) out.add(new Term(ctx.mkAnd(truth(condition), t.active()), t.value()));
        for (Term t : b.terms()) out.add(new Term(ctx.mkAnd(ctx.mkNot(truth(condition)), t.active()), t.value()));
        return new Value(kind, out, domain, Objects.equals(a.objectType(), b.objectType()) ? a.objectType() : null);
    }

    private Value call(Call e, Environment env) {
        List<Scalar> args = e.args().stream().map(x -> scalar(evaluate(x, env))).toList();
        BoolExpr domain = all(args.stream().map(Scalar::defined).toList());
        if (args.size() != 2) throw new UnsupportedModel(e.span(), "string call arity " + args.size());
        Expr<SeqSort<CharSort>> a = string(args.get(0).value()), b = string(args.get(1).value());
        return switch (e.function()) {
            case "concat" -> single(STRING, ctx.mkConcat(a, b), domain);
            case "prefix" -> bool(ctx.mkPrefixOf(a, b), domain);
            case "suffix" -> bool(ctx.mkSuffixOf(a, b), domain);
            default -> throw new UnsupportedModel(e.span(), "function " + e.function());
        };
    }

    private Expr<SeqSort<CharSort>> string(Expr<?> value) {
        return (Expr<SeqSort<CharSort>>) value;
    }

    private SeqExpr<CharSort> stringLiteral(String value) {
        // mkString interprets SMT Unicode escapes. Encode each code point so a literal
        // backslash followed by u{...} cannot be interpreted as a second source escape.
        StringBuilder encoded = new StringBuilder();
        value.codePoints().forEach(code -> encoded.append("\\u{").append(Integer.toHexString(code)).append('}'));
        return ctx.mkString(encoded.toString());
    }

    private BoolExpr countTest(Quantifier q, IntExpr n) {
        return switch (q) {
            case SOME -> ctx.mkGt(n, ctx.mkInt(0));
            case ONE -> ctx.mkEq(n, ctx.mkInt(1));
            case LONE -> ctx.mkLe(n, ctx.mkInt(1));
            case NO -> ctx.mkEq(n, ctx.mkInt(0));
            case ALL -> throw new IllegalArgumentException("all requires a body");
        };
    }

    private Value quantified(Quantified e, Environment env) {
        List<BoolExpr> hits = new ArrayList<>(), domains = new ArrayList<>(), allBodies = new ArrayList<>();
        bind(e, 0, 0, env, ctx.mkTrue(), null, new ArrayList<>(), hits, domains, allBodies);
        BoolExpr result;
        if (e.quantifier() == Quantifier.ALL) result = all(allBodies);
        else {
            Value hitSet = new Value(INTEGER, java.util.stream.IntStream.range(0, hits.size())
                    .mapToObj(i -> new Term(hits.get(i), ctx.mkInt(i))).toList(), ctx.mkTrue(), null);
            result = countTest(e.quantifier(), cardinality(hitSet));
        }
        return bool(result, all(domains));
    }

    private void bind(Quantified q, int declaration, int local, Environment env, BoolExpr active,
            Value capturedDomain, List<Expr<?>> chosen, List<BoolExpr> hits, List<BoolExpr> domains, List<BoolExpr> allBodies) {
        if (declaration == q.decls().size()) {
            Value body = evaluate(q.body(), env);
            hits.add(ctx.mkAnd(active, truth(body)));
            domains.add(ctx.mkImplies(active, body.defined()));
            allBodies.add(ctx.mkImplies(active, truth(body)));
            return;
        }
        Decl decl = q.decls().get(declaration);
        if (local == decl.locals().size()) {
            bind(q, declaration + 1, 0, env, active, null, new ArrayList<>(), hits, domains, allBodies);
            return;
        }
        Value set = capturedDomain == null ? evaluate(decl.set(), env) : capturedDomain;
        domains.add(ctx.mkImplies(active, set.defined()));
        for (Term term : distinct(set)) {
            List<BoolExpr> guards = new ArrayList<>(List.of(active, term.active()));
            if (decl.disjoint()) for (Expr<?> previous : chosen) guards.add(ctx.mkNot(ctx.mkEq(previous, term.value())));
            Map<String, Value> locals = new HashMap<>(env.locals());
            locals.put(decl.locals().get(local).text(), new Value(set.kind(),
                    List.of(new Term(ctx.mkTrue(), term.value())), ctx.mkTrue(), set.objectType()));
            List<Expr<?>> next = new ArrayList<>(chosen); next.add(term.value());
            bind(q, declaration, local + 1, new Environment(env.self(), locals), all(guards), set, next, hits, domains, allBodies);
        }
    }
}
