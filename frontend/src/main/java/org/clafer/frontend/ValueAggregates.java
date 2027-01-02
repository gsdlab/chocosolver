package org.clafer.frontend;

import java.util.*;
import java.util.stream.Collectors;
import static org.clafer.frontend.Ir.*;

/**
 * Replaces the sums and products of values, {@code sum old} for a name bound by
 * {@code let old = v.dref}, by those of references, {@code sum v.dref}, which
 * the backends have. A captured set of values has equal values once, so the
 * aggregate, which counts each occurrence, is captured beside it, where the
 * {@code let} is:
 * {@code let old_sum = sum v.dref in let old = v.dref in X (old_sum = 2)}.
 * <p>
 * This is for numbers whose sums can be split and are exact, those of Choco-solver and
 * Alloy. Z3 captures the occurrences instead, since a sum of doubles is rounded
 * in the order of all of them.
 */
final class ValueAggregates {

    /** A name of a let, with the names of its aggregates that the body uses, by operator. */
    private static final class Binding {
        private final String name;
        private final Map<UnaryOp, String> used = new EnumMap<>(UnaryOp.class);

        private Binding(String name) {
            this.name = name;
        }
    }

    private final Set<String> taken;

    /**
     * @param taken the names in the model; the names that this adds are added to it
     */
    ValueAggregates(Set<String> taken) {
        this.taken = taken;
    }

    static boolean isIn(Node node) {
        return node instanceof Unary u && (u.op() == UnaryOp.SUM_VALUES || u.op() == UnaryOp.PRODUCT_VALUES)
                || Core.children(node).stream().anyMatch(ValueAggregates::isIn);
    }

    List<Element> elements(List<Element> elements) {
        return elements.stream().map(this::element).toList();
    }

    private Element element(Element element) {
        return switch (element) {
            case ClaferDecl d -> new ClaferDecl(d.span(), d.isAbstract(), d.modifiers(), d.groupCard(), d.name(),
                    d.superName(), d.ref(), d.card(), d.abstractMultiplicity(),
                    d.initializer().map(i -> new Initializer(i.span(), i.kind(), expression(i.value()))),
                    elements(d.elements()), d.origin());
            case Constraint c -> constraint(c);
            case RootBlock r -> new RootBlock(r.span(), r.constraints().stream().map(this::constraint).toList());
            default -> element;
        };
    }

    private Constraint constraint(Constraint c) {
        return new Constraint(c.span(), expression(c.exp()), c.origin());
    }

    Exp expression(Exp e) {
        return isIn(e) ? rewrite(e, Map.of()) : e;
    }

    /**
     * @param env the local names: those of the enclosing lets, and the variables of the
     * quantifiers, which have one value and no binding
     */
    private Exp rewrite(Exp e, Map<String, Binding> env) {
        return switch (e) {
            case Unary u when u.op() == UnaryOp.SUM_VALUES -> aggregate(UnaryOp.SUM, u.arg(), env);
            case Unary u when u.op() == UnaryOp.PRODUCT_VALUES -> aggregate(UnaryOp.PRODUCT, u.arg(), env);
            case Call c when c.isLet() -> let(c, env, inner -> rewrite(c.args().get(2), inner));
            case FilteredAggregate a -> {
                Map<String, Binding> inner = new HashMap<>(env);
                inner.put(a.local().text(), null);
                yield new FilteredAggregate(a.span(), a.product(), a.local(), rewrite(a.domain(), env),
                        rewrite(a.filter(), inner), rewrite(a.body(), inner));
            }
            case Quantified q -> {
                Map<String, Binding> inner = new HashMap<>(env);
                List<Decl> decls = new ArrayList<>();
                for (Decl d : q.decls()) {
                    decls.add(new Decl(d.span(), d.disjoint(), d.locals(), rewrite(d.set(), inner)));
                    d.locals().forEach(n -> inner.put(n.text(), null));
                }
                yield new Quantified(q.span(), q.quantifier(), decls, rewrite(q.body(), inner));
            }
            default -> ToCore.mapChildren(e, x -> rewrite(x, env));
        };
    }

    private Exp let(Call c, Map<String, Binding> env, java.util.function.Function<Map<String, Binding>, Exp> body) {
        NameExp name = (NameExp) c.args().getFirst();
        Exp value = c.args().get(1);
        Binding binding = new Binding(name.name());
        Map<String, Binding> inner = new HashMap<>(env);
        inner.put(name.name(), binding);
        Exp result = body.apply(inner);
        // the aggregates evaluate, and require, the whole value; the set may not be needed
        if (binding.used.isEmpty() || uses(result, name.name())) {
            result = new Call(c.span(), c.function(), List.of(name, rewrite(value, env), result));
        }
        // outside the let, since its value may use the same name of an outer one
        for (Map.Entry<UnaryOp, String> used : binding.used.entrySet()) {
            result = new Call(c.span(), c.function(), List.of(new NameExp(name.span(), used.getValue()),
                    aggregate(used.getKey(), value, env), result));
        }
        return result;
    }

    private static boolean uses(Node node, String name) {
        return node instanceof NameExp n && n.name().equals(name)
                || Core.children(node).stream().anyMatch(child -> uses(child, name));
    }

    /** The sum or product of the values of the expression, each as often as it occurs. */
    private Exp aggregate(UnaryOp op, Exp e, Map<String, Binding> env) {
        return switch (e) {
            case Dref d -> new Unary(e.span(), op, rewrite(d.left(), env));
            case NameExp n when env.get(n.name()) != null -> new NameExp(n.span(),
                    env.get(n.name()).used.computeIfAbsent(op, o -> fresh(n.name() + (o == UnaryOp.SUM ? "_sum" : "_product"))));
            case Binary b when b.op() == BinaryOp.UNION -> new Binary(b.span(),
                    op == UnaryOp.SUM ? BinaryOp.ADD : BinaryOp.MUL,
                    b.operands().stream().map(x -> aggregate(op, x, env)).toList());
            case IfThenElse i -> new IfThenElse(i.span(), rewrite(i.condition(), env),
                    aggregate(op, i.then(), env), aggregate(op, i.otherwise(), env));
            case Call c when c.isLet() -> let(c, env, inner -> aggregate(op, c.args().get(2), inner));
            case NoClafer n -> new IntLit(n.span(), op == UnaryOp.SUM ? 0 : 1);
            // one value: a variable of a quantifier, a number, or the result of an operator
            case NameExp n when env.containsKey(n.name()) -> n;
            case IntLit n -> n;
            case BitVecLit n -> n;
            case DecimalLit n -> n;
            case DoubleLit n -> n;
            case FilteredAggregate a -> rewrite(a, env);
            // min/max select zero or one value; an empty selection sums to 0 and multiplies to 1
            case Unary u when u.op() == UnaryOp.MIN || u.op() == UnaryOp.MAX -> {
                Exp extreme = rewrite(u, env);
                yield op == UnaryOp.SUM
                        ? new Binary(u.span(), BinaryOp.ADD, List.of(extreme, new IntLit(u.span(), 0)))
                        : new IfThenElse(u.span(), new QuantifiedSet(u.span(), Quantifier.SOME, extreme),
                                extreme, new IntLit(u.span(), 1));
            }
            case Unary u -> rewrite(u, env);
            case Binary b when !SetOps.contains(b.op()) -> rewrite(b, env);
            // a difference or an intersection has equal values once; arithmetic adds its values
            case Binary b when op == UnaryOp.SUM -> new Binary(b.span(), BinaryOp.ADD,
                    List.of(rewrite(b, env), new IntLit(b.span(), 0)));
            // not values: the backends report the operator
            default -> new Unary(e.span(), op == UnaryOp.SUM ? UnaryOp.SUM_VALUES : UnaryOp.PRODUCT_VALUES, rewrite(e, env));
        };
    }

    private static final Set<BinaryOp> SetOps = EnumSet.of(BinaryOp.DIFF, BinaryOp.INTER, BinaryOp.DOMAIN, BinaryOp.RANGE);

    private String fresh(String base) {
        String name = base;
        for (int i = 1; !taken.add(name); i++) {
            name = base + "_" + i;
        }
        return name;
    }
}
