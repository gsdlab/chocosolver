package org.clafer.frontend;

import java.util.*;
import java.util.function.Function;
import java.util.function.Predicate;
import org.clafer.frontend.Symbols.ClaferSymbol;
import static org.clafer.frontend.Resolver.*;
import static org.clafer.frontend.Ir.Quantifier.*;

/**
 * Core lowering of the typed export tree. Mirrors Intermediate/{Core,Initializers,
 * Finality,AbstractMultiplicity}. Unlike explicit IR lowering, it retains expression
 * types, resolved bindings, nested assertions/goals and original source locations.
 * The tree is private to an export; compiler symbols and expressions are immutable.
 */
final class TypedCore {
    sealed interface Element permits Declaration, Constraint, Goal, Initializer {}
    record Origin(String construct, SourceSpan span) {}
    static final class Declaration implements Element {
        final ClaferSymbol symbol;
        List<Element> elements;
        boolean initial, fin, enumeration, referencesLowered;
        Symbols.Interval card;
        Origin origin;
        Declaration(ClaferSymbol symbol, List<Element> elements, boolean temporal) {
            this.symbol = symbol;
            this.elements = elements;
            initial = symbol.isInitial();
            fin = symbol.isFinal() || symbol.isEnum() && temporal;
            enumeration = symbol.isEnum();
            card = symbol.card();
        }
    }
    record Constraint(boolean hard, P expression, Origin origin) implements Element {}
    record Goal(boolean maximize, P expression) implements Element {}
    record Initializer(boolean constant, boolean set, boolean explicitClock, P expression) implements Element {}

    private final boolean temporal;
    private final Resolver resolver;
    private final Map<String, Declaration> declarations = new LinkedHashMap<>();
    private final Set<String> taken = new HashSet<>();
    private int guard = 1;
    private static final Set<String> TRANSITIONS = Set.of("-->", "-[]->", "-->>", "-[]->>");
    private static final Set<String> PATTERNS = Set.of("never", "sometime", "lonce", "always", "precede", "follow");
    private static final Set<String> TEMPORAL = Set.of("X", "F", "G", "U", "W", "initially", "finally",
            "previous", "weakprevious", "once", "historically", "since", "triggered");

    private TypedCore(boolean temporal, Resolver resolver) {
        this.temporal = temporal;
        this.resolver = resolver;
    }

    static List<Element> lower(List<Element> elements, boolean temporal, Resolver resolver) {
        TypedCore core = new TypedCore(temporal, resolver);
        core.collect(elements);
        List<Element> result = core.initializers(elements);
        result = core.expressions(result, p -> p, true);
        result = core.expressions(result, TypedCore::lowerExpression, false);
        for (Declaration d : core.declarations.values()) {
            if (d.enumeration) { d.enumeration = false; d.origin = origin(d, "enum"); }
        }
        core.collect(result);
        // All finality constraints use the original reference modifiers, including inherited ones.
        for (Declaration d : core.declarations.values()) d.elements.addAll(core.finality(d));
        for (Declaration d : core.declarations.values()) { d.fin = false; d.referencesLowered = true; }
        result = core.initial(result, null);
        core.collect(result);
        result = core.anchors(result, "root");
        return core.bounds(result);
    }

    private void collect(List<Element> elements) {
        for (Element e : elements) {
            if (e instanceof Declaration d) {
                declarations.put(d.symbol.uid(), d);
                taken.add(d.symbol.uid()); taken.add(d.symbol.name());
                collect(d.elements);
            } else walk(expression(e), p -> {
                if (p.exp() instanceof Q q) q.decls().forEach(v -> taken.addAll(v.locals()));
                if (p.exp() instanceof LetE l) taken.add(l.local());
                if (p.exp() instanceof FoldE a) taken.add(a.local());
                return false;
            });
        }
    }

    private static P expression(Element e) {
        return switch (e) {
            case Constraint c -> c.expression(); case Goal g -> g.expression();
            case Initializer i -> i.expression(); default -> throw new IllegalArgumentException("declaration");
        };
    }
    private static Origin origin(Declaration d, String construct) { return new Origin(construct, d.symbol.declaration().span()); }
    private static P bool(P at, String op, P... args) { return fun(Prim.TBoolean, at.span(), op, args); }
    private static P fun(Type type, SourceSpan at, String op, P... args) { return new P(type, at, new Fun(op, List.of(args))); }
    private static TClafer clafer(String uid) { return new TClafer(List.of(uid)); }
    private static P id(Type type, SourceSpan at, String name, boolean top, Bind binding, String uid) {
        return new P(type, at, new Id("", name, top, binding, uid));
    }
    private static P global(SourceSpan at, String name, boolean top, String uid) {
        return id(clafer(uid), at, name, top, Bind.GLOBAL, uid);
    }
    private static P quantify(P at, Ir.Quantifier quantifier, List<D> decls, P body) {
        return new P(Prim.TBoolean, at.span(), new Q(quantifier, decls, body));
    }
    private static P some(P set) { return quantify(set, SOME, List.of(), set); }
    private static P all(P at, String local, P set, P body) { return quantify(at, ALL, List.of(new D(false, List.of(local), set)), body); }
    private static P integer(SourceSpan at, long n) { return new P(Prim.TInteger, at, new IntE(n)); }
    private static P not(P at, P p) {
        if (p.exp() instanceof Q q && q.quant() == SOME && q.decls().isEmpty())
            return quantify(at, NO, List.of(), q.body());
        return bool(at, "!", p);
    }
    private static P map(P p, Function<P, P> f) {
        return p.withExp(switch (p.exp()) {
            case Fun x -> new Fun(x.op(), x.args().stream().map(f).toList());
            case Q x -> new Q(x.quant(), x.decls().stream().map(d -> new D(d.disj(), d.locals(), f.apply(d.body()))).toList(), f.apply(x.body()));
            case FoldE a -> new FoldE(a.product(), a.local(), f.apply(a.domain()), f.apply(a.filter()), f.apply(a.body()));
            case LetE x -> new LetE(x.local(), f.apply(x.value()), f.apply(x.body()), x.formula());
            default -> p.exp();
        });
    }
    private static P transform(P p, Function<P, P> f) { return f.apply(map(p, c -> transform(c, f))); }
    private static boolean walk(P p, Predicate<P> predicate) {
        if (predicate.test(p)) return true;
        return switch (p.exp()) {
            case Fun f -> f.args().stream().anyMatch(x -> walk(x, predicate));
            case Q q -> q.decls().stream().anyMatch(d -> walk(d.body(), predicate)) || walk(q.body(), predicate);
            case FoldE a -> walk(a.domain(), predicate) || walk(a.filter(), predicate) || walk(a.body(), predicate);
            case LetE l -> walk(l.value(), predicate) || walk(l.body(), predicate);
            default -> false;
        };
    }
    private static boolean needsDefinedness(P p) { return walk(p, x -> x.exp() instanceof LetE || x.exp() instanceof FoldE); }
    private static boolean rich(String op) { return TRANSITIONS.contains(op) || PATTERNS.contains(op.split(" ")[0]); }
    private static boolean hasTemporal(P p) { return walk(p, x -> x.exp() instanceof Fun f && (TEMPORAL.contains(f.op()) || rich(f.op()))); }
    private static boolean anchored(P p) { return walk(p, x -> x.exp() instanceof Fun f && Set.of("initially", "finally").contains(f.op())); }
    private String fresh(String base, String extra) {
        for (int i = 1;; i++) {
            String name = base + "_" + i;
            if (!taken.contains(name) && !name.equals(extra)) return name;
        }
    }

    private List<Element> initializers(List<Element> elements) {
        List<Element> result = new ArrayList<>();
        for (Element e : elements) {
            result.add(e);
            if (!(e instanceof Declaration d)) continue;
            List<Element> kept = new ArrayList<>();
            for (Element child : initializers(d.elements)) {
                if (!(child instanceof Initializer i)) { kept.add(child); continue; }
                String name = i.constant() ? "=" : i.explicitClock() ? i.set() ? ":= together" : ":= each" : ":=";
                P eq = i.expression();
                P value = ((Fun) eq.exp()).args().get(1);
                if (temporal && !i.constant() && !i.set() && !hasTemporal(value))
                    kept.add(new Constraint(true, initialValue(d, eq), origin(d, name)));
                else {
                    P lowered;
                    if (temporal && !i.constant() && !i.set()) lowered = each(d, eq, true);
                    else if (!temporal && !i.constant() && !i.set() && !d.symbol.isAbstract()
                            && d.card.high() != 0 && d.card.high() != 1) lowered = each(d, eq, false);
                    else {
                        if (needsDefinedness(eq)) lowered = !d.symbol.isAbstract() && (d.card.high() == 0 || d.card.high() == 1)
                                ? each(d, eq, false) : all(eq, fresh(d.symbol.name(), null), initialized(eq), eq);
                        else lowered = bool(eq, "=>", some(initialized(eq)), eq);
                        if (temporal && !i.constant() && i.set()) lowered = bool(eq, "initially", lowered);
                    }
                    result.add(new Constraint(true, lowered, origin(d, name)));
                }
            }
            d.elements = kept;
        }
        return result;
    }
    private static P initialized(P eq) {
        P lhs = ((Fun) eq.exp()).args().getFirst();
        return lhs.exp() instanceof Fun f && f.op().equals(".") && f.args().get(1).exp() instanceof Id i && i.id().equals("dref")
                ? f.args().getFirst() : lhs;
    }
    private static P replaceLhs(P eq, P own, P value) {
        Fun f = (Fun) eq.exp();
        P lhs = f.args().getFirst();
        if (lhs.exp() instanceof Fun join && join.op().equals(".")) lhs = lhs.withExp(new Fun(".", List.of(own, join.args().get(1))));
        return eq.withExp(new Fun(f.op(), List.of(lhs, value)));
    }
    private P each(Declaration d, P eq, boolean appearing) {
        P xs = initialized(eq), value = ((Fun) eq.exp()).args().get(1);
        String v = fresh(d.symbol.name(), null);
        P local = id(xs.type(), eq.span(), v, !appearing, Bind.LOCAL, v);
        P body = replaceLhs(eq, local, value);
        if (appearing) {
            P condition = bool(eq, "!", bool(eq, "previous", bool(eq, "in", local, xs)));
            if (needsDefinedness(value)) {
                String g = fresh("guard", v);
                P domain = fun(xs.type(), eq.span(), "ifthenelse", condition, local, global(eq.span(), "noclafer", true, "noclafer"));
                body = all(eq, g, domain, body);
            } else body = bool(eq, "=>", condition, body);
        }
        return all(eq, v, xs, body);
    }
    private P initialValue(Declaration d, P eq) {
        P xs = initialized(eq), value = ((Fun) eq.exp()).args().get(1);
        P own = id(xs.type(), eq.span(), "this", true, Bind.GLOBAL, d.symbol.uid());
        value = transform(value, p -> {
            if (!(p.exp() instanceof Id i) || !i.id().equals("this")) return p;
            if (d.symbol.parent().isEmpty()) return p.withExp(new Id("", "root", true, Bind.GLOBAL, "root"));
            P self = global(eq.span(), "this", true, d.symbol.uid());
            P parent = id(p.type(), eq.span(), "parent", false, Bind.GLOBAL, d.symbol.parent().orElseThrow().uid());
            return p.withExp(new Fun(".", List.of(self, parent)));
        });
        return bool(eq, "initially", replaceLhs(eq, own, value));
    }
    private List<Element> expressions(List<Element> elements, Function<P, P> f, boolean mark) {
        List<Element> out = new ArrayList<>();
        for (Element e : elements) out.add(switch (e) {
            case Declaration d -> { d.elements = expressions(d.elements, f, mark); yield d; }
            case Constraint c -> {
                Origin[] origin = { c.origin() };
                if (mark && origin[0] == null) walk(c.expression(), p -> {
                    if (p.exp() instanceof Fun fun && rich(fun.op())) {
                        String op = fun.op().replace("between", "between and");
                        if (op.startsWith("precede") || op.startsWith("follow")) op = "must " + op;
                        origin[0] = new Origin(op, p.span()); return true;
                    }
                    return false;
                });
                yield new Constraint(c.hard(), f.apply(c.expression()), origin[0]);
            }
            case Goal g -> new Goal(g.maximize(), f.apply(g.expression()));
            case Initializer i -> throw new IllegalStateException("Initializer not lowered");
        });
        return out;
    }

    private static P lowerExpression(P p) {
        if (p.exp() instanceof Fun f) {
            if (TRANSITIONS.contains(f.op())) { P[] parts = transition(p); return bool(p, "=>", parts); }
            if (PATTERNS.contains(f.op().split(" ")[0])) return pattern(p, f.op(), f.args().stream().map(TypedCore::lowerExpression).toList());
        }
        return map(p, TypedCore::lowerExpression);
    }
    private static P[] transition(P p) {
        Fun f = (Fun) p.exp();
        List<P> args = f.args();
        boolean guarded = f.op().contains("[]"), sync = f.op().endsWith(">>");
        P a = lowerExpression(args.getFirst());
        int target = guarded ? 2 : 1;
        P pre = guarded ? bool(p, "&&", a, lowerExpression(args.get(1))) : a;
        P b = args.get(target), step;
        if (b.exp() instanceof Fun next && TRANSITIONS.contains(next.op())) step = bool(b, "&&", transition(b));
        else step = lowerExpression(b);
        if (sync) {
            P lasting = args.size() > target + 1 ? bool(p, "&&", lowerExpression(args.get(target + 1)), a) : a;
            step = bool(p, "U", lasting, step);
        } else step = bool(p, "X", step);
        return new P[]{pre, step};
    }

    private Type referenceType(Type t) {
        return switch (t) {
            case TClafer c when c.hi().size() == 1 -> {
                List<String> hierarchy = new ArrayList<>(c.hi());
                Declaration d = declarations.get(c.hi().getFirst());
                ClaferSymbol symbol = d == null ? null : d.symbol;
                while (symbol != null && symbol.superClafer().isPresent()) {
                    symbol = symbol.superClafer().get(); hierarchy.add(symbol.uid());
                }
                yield new TClafer(hierarchy);
            }
            case TMap m -> new TMap(referenceType(m.so()), referenceType(m.ta()));
            case TUnion u -> new TUnion(u.un().stream().map(this::referenceType).toList());
            case TRel r -> new TRel(referenceType(r.dom()), referenceType(r.rng()));
            default -> t;
        };
    }

    private List<Element> finality(Declaration d) {
        ClaferSymbol x = d.symbol;
        ClaferSymbol inherited = x.superClafer().orElse(null);
        while (inherited != null && inherited.reference().isEmpty()) inherited = inherited.superClafer().orElse(null);
        boolean own = x.reference().isPresent();
        ClaferSymbol owner = own ? x : inherited;
        boolean inheritedFixed = inherited != null && inherited.refModifiers().stream()
                .anyMatch(m -> m == Symbols.RefModifier.FinalRef || m == Symbols.RefModifier.FinalRefTarget);
        boolean each = own ? d.fin || x.refModifiers().stream().anyMatch(m -> m == Symbols.RefModifier.FinalRef || m == Symbols.RefModifier.FinalRefTarget)
                : (d.fin || x.refModifiers().contains(Symbols.RefModifier.FinalRef)) && !inheritedFixed;
        boolean targets = x.refModifiers().contains(Symbols.RefModifier.FinalTarget);
        SourceSpan s = x.declaration().span();
        P self = global(s, "this", true, x.uid());
        P parent = x.parent().isEmpty() ? global(s, "root", true, "root")
                : fun(clafer(x.parent().get().uid()), s, ".", self, global(s, "parent", true, x.parent().get().uid()));
        P siblings = fun(clafer(x.uid()), s, ".", parent, global(s, x.uid(), x.parent().isEmpty(), x.uid()));
        String vc = fresh(x.name(), null), vt = fresh(x.name(), vc);
        P c = id(clafer(x.uid()), s, vc, true, Bind.LOCAL, vc);
        Type target = owner == null ? Prim.TInteger : referenceType(resolver.exportedReference(owner).type());
        P t = id(target, s, vt, true, Bind.LOCAL, vt);
        Function<P, P> dref = p -> fun(target, s, ".", p,
                id(new TMap(clafer(owner.uid()), target), s, "dref", true, Bind.GLOBAL, x.uid()));
        Function<P, P> since = p -> bool(self, "=>", bool(self, "previous", some(parent)), bool(self, "previous", p));
        List<Element> out = new ArrayList<>();
        if (d.fin && !x.isAbstract()) {
            out.add(new Constraint(true, all(self, vc, self, bool(self, "X", bool(self, "in", c, siblings))), origin(d, "final")));
            out.add(new Constraint(true, all(self, vc, self, since.apply(bool(self, "in", c, siblings))), origin(d, "final")));
        }
        if (each && owner != null) out.add(new Constraint(true,
                all(self, vc, self, all(self, vt, dref.apply(c), bool(self, "X",
                        bool(self, "=>", some(dref.apply(c)), bool(self, "in", t, dref.apply(c)))))), origin(d, d.fin ? "final" : "finalref")));
        if (targets && owner != null) {
            out.add(new Constraint(true, all(self, vt, dref.apply(self), bool(self, "X", bool(self, "in", t, dref.apply(siblings)))), origin(d, "finaltarget")));
            out.add(new Constraint(true, all(self, vt, dref.apply(self), since.apply(bool(self, "in", t, dref.apply(siblings)))), origin(d, "finaltarget")));
        }
        return out;
    }
    private List<Element> initial(List<Element> elements, Declaration parent) {
        List<Element> out = new ArrayList<>(elements);
        for (Element e : elements) if (e instanceof Declaration d) {
            d.elements = initial(d.elements, d);
            if (d.initial && !(d.symbol.isAbstract() && d.symbol.parent().isEmpty())) {
                SourceSpan s = d.symbol.declaration().span();
                P instances = global(s, d.symbol.uid(), parent == null, d.symbol.uid());
                if (parent != null) instances = fun(clafer(d.symbol.uid()), s, ".", global(s, "this", true, parent.symbol.uid()), instances);
                out.add(new Constraint(true, bool(instances, "initially", some(instances)), origin(d, "initial")));
            }
            d.initial = false;
        }
        return out;
    }
    private List<Element> anchors(List<Element> elements, String context) {
        List<Element> out = new ArrayList<>();
        for (Element e : elements) out.add(switch (e) {
            case Declaration d -> { d.elements = anchors(d.elements, d.symbol.uid()); yield d; }
            case Constraint c -> new Constraint(c.hard(), signed(context, true, c.expression()), c.origin());
            case Goal g -> new Goal(g.maximize(), signed(context, true, g.expression()));
            default -> throw new IllegalStateException("Initializer not lowered");
        });
        return out;
    }
    private P signed(String ctx, boolean sign, P p) {
        if (p.exp() instanceof Fun f) {
            List<P> a = f.args();
            switch (f.op()) {
                case "initially", "finally" -> { return guarded(ctx, sign, p, boundary(ctx, p, f.op().equals("initially")), signed(ctx, sign, a.getFirst())); }
                case "!" -> { return p.withExp(new Fun("!", List.of(signed(ctx, !sign, a.getFirst())))); }
                case "=>" -> { return p.withExp(new Fun("=>", List.of(signed(ctx, !sign, a.get(0)), signed(ctx, sign, a.get(1))))); }
                case "<=>" -> { if (anchored(p)) return signed(ctx, sign, bool(p, "&&", bool(p, "=>", a.get(0), a.get(1)), bool(p, "=>", a.get(1), a.get(0)))); }
                case "xor" -> { if (anchored(p)) return signed(ctx, sign, bool(p, "||", bool(p, "&&", a.get(0), not(p, a.get(1))), bool(p, "&&", not(p, a.get(0)), a.get(1)))); }
                case "ifthenelse" -> {
                    if (p.type() != Prim.TBoolean) return classical(ctx, p);
                    if (anchored(p)) return signed(ctx, sign, bool(p, "&&", bool(p, "=>", a.get(0), a.get(1)), bool(p, "=>", not(p, a.get(0)), a.get(2))));
                }
                default -> {}
            }
        }
        if (p.exp() instanceof Q q) return p.withExp(new Q(q.quant(), q.decls().stream()
                .map(d -> new D(d.disj(), d.locals(), classical(ctx, d.body()))).toList(),
                q.quant() == ONE || q.quant() == LONE ? classical(ctx, q.body()) : signed(ctx, q.quant() == NO ? !sign : sign, q.body())));
        if (p.exp() instanceof FoldE) return classical(ctx, p);
        if (p.exp() instanceof LetE l) return p.withExp(new LetE(l.local(), classical(ctx, l.value()), signed(ctx, sign, l.body()), l.formula()));
        return map(p, child -> signed(ctx, sign, child));
    }
    private P classical(String ctx, P p) {
        if (p.exp() instanceof Fun f && Set.of("initially", "finally").contains(f.op()))
            return guarded(ctx, true, p, boundary(ctx, p, f.op().equals("initially")), classical(ctx, f.args().getFirst()));
        return map(p, c -> classical(ctx, c));
    }
    private static P boundary(String ctx, P p, boolean birth) {
        P self = global(p.span(), ctx.equals("root") ? "root" : "this", true, ctx);
        P present = quantify(p, SOME, List.of(), self);
        if (!birth) return bool(p, "&&", present, bool(p, "X", quantify(p, NO, List.of(), self)));
        P previous = bool(p, "!", bool(p, "previous", present));
        return ctx.equals("root") ? previous : bool(p, "&&", present, previous);
    }
    private P guarded(String ctx, boolean sign, P p, P condition, P body) {
        if (!needsDefinedness(body)) return bool(p, sign ? "=>" : "&&", condition, body);
        String name;
        do { name = "guard_" + guard++; } while (!taken.add(name));
        P yes, no;
        if (ctx.equals("root")) {
            yes = integer(p.span(), 0); no = fun(Prim.TInteger, p.span(), "**", yes, integer(p.span(), 1));
        } else { yes = global(p.span(), "this", true, ctx); no = global(p.span(), "noclafer", true, "noclafer"); }
        P domain = fun(yes.type(), p.span(), "ifthenelse", condition, yes, no);
        return quantify(p, sign ? ALL : SOME, List.of(new D(false, List.of(name), domain)), body);
    }
    private List<Element> bounds(List<Element> elements) {
        List<Element> out = new ArrayList<>();
        for (Element e : elements) {
            out.add(e);
            if (!(e instanceof Declaration d)) continue;
            d.elements = bounds(d.elements);
            if (!d.symbol.isAbstract() || d.symbol.parent().isPresent() || d.card.equals(new Symbols.Interval(0, -1))) continue;
            SourceSpan s = d.symbol.declaration().span();
            int low = d.card.low(), high = d.card.high();
            P count = fun(Prim.TInteger, s, "#", global(s, d.symbol.uid(), true, d.symbol.uid()));
            List<P> comparisons = new ArrayList<>();
            if (low == high) comparisons.add(bool(count, "=", count, integer(s, low)));
            else {
                if (low > 0) comparisons.add(bool(count, ">=", count, integer(s, low)));
                if (high >= 0) comparisons.add(bool(count, "<=", count, integer(s, high)));
            }
            if (!comparisons.isEmpty()) out.add(new Constraint(true, comparisons.size() == 1 ? comparisons.getFirst()
                    : bool(count, "&&", comparisons.get(0), comparisons.get(1)), origin(d, "abstract " + low + ".." + (high < 0 ? "*" : high))));
            d.card = new Symbols.Interval(0, -1);
        }
        return out;
    }
    private static P pattern(P pe, String op, List<P> args) {
        String[] parts = op.split(" ", 2);
        Ir.PatternKind kind = Ir.PatternKind.valueOf(parts[0].toUpperCase(Locale.ROOT));
        Ir.PatternScope patternScope = parts.length == 1 ? Ir.PatternScope.GLOBALLY
                : Ir.PatternScope.valueOf(parts[1].replace(' ', '_').toUpperCase(Locale.ROOT));
        Function<P, P> f = a -> bool(pe, "F", a);
        Function<P, P> g = a -> bool(pe, "G", a);
        java.util.function.BinaryOperator<P> u = (a, b) -> bool(pe, "U", a, b);
        java.util.function.BinaryOperator<P> w = (a, b) -> bool(pe, "W", a, b);
        java.util.function.BinaryOperator<P> impl = (a, b) -> bool(pe, "=>", a, b);
        java.util.function.BinaryOperator<P> and = (a, b) -> bool(pe, "&&", a, b);
        java.util.function.BinaryOperator<P> or = (a, b) -> bool(pe, "||", a, b);
        int own = kind.arity();
        P p = args.get(own - 1);
        P sArg = own == 2 ? args.get(0) : null;
        List<P> scope = args.subList(own, args.size());
        P q = null, r = null;
        switch (patternScope) {
            case BEFORE -> r = scope.get(0);
            case AFTER -> q = scope.get(0);
            case BETWEEN, AFTER_UNTIL -> {
                q = scope.get(0);
                r = scope.get(1);
            }
            default -> {
            }
        }
        return switch (kind) {
            case NEVER -> switch (patternScope) {
                case GLOBALLY -> g.apply(not(pe, p));
                case BEFORE -> impl.apply(f.apply(r), u.apply(not(pe, p), r));
                case AFTER -> g.apply(impl.apply(q, g.apply(not(pe, p))));
                case BETWEEN -> g.apply(impl.apply(and.apply(and.apply(q, not(pe, r)), f.apply(r)), u.apply(not(pe, p), r)));
                case AFTER_UNTIL -> g.apply(impl.apply(and.apply(q, not(pe, r)), w.apply(not(pe, p), r)));
            };
            case SOMETIME -> switch (patternScope) {
                case GLOBALLY -> f.apply(p);
                case BEFORE -> w.apply(not(pe, r), and.apply(p, not(pe, r)));
                case AFTER -> or.apply(g.apply(not(pe, q)), f.apply(and.apply(q, f.apply(p))));
                case BETWEEN -> g.apply(impl.apply(and.apply(q, not(pe, r)), w.apply(not(pe, r), and.apply(p, not(pe, r)))));
                case AFTER_UNTIL -> g.apply(impl.apply(and.apply(q, not(pe, r)), u.apply(not(pe, r), and.apply(p, not(pe, r)))));
            };
            case LONCE -> switch (patternScope) {
                case GLOBALLY -> w.apply(not(pe, p), w.apply(p, g.apply(not(pe, p))));
                case BEFORE -> impl.apply(f.apply(r), u.apply(and.apply(not(pe, p), not(pe, r)),
                        or.apply(r, u.apply(and.apply(p, not(pe, r)), or.apply(r, u.apply(not(pe, p), r))))));
                case AFTER -> impl.apply(f.apply(q), u.apply(not(pe, q),
                        and.apply(q, w.apply(not(pe, p), w.apply(p, g.apply(not(pe, p)))))));
                case BETWEEN -> g.apply(impl.apply(and.apply(q, f.apply(r)), u.apply(and.apply(not(pe, p), not(pe, r)),
                        or.apply(r, u.apply(and.apply(p, not(pe, r)), or.apply(r, u.apply(not(pe, p), r)))))));
                case AFTER_UNTIL -> g.apply(impl.apply(q, u.apply(and.apply(not(pe, p), not(pe, r)),
                        or.apply(r, u.apply(and.apply(p, not(pe, r)),
                                or.apply(or.apply(r, w.apply(not(pe, p), r)), g.apply(p)))))));
            };
            case ALWAYS -> switch (patternScope) {
                case GLOBALLY -> g.apply(p);
                case BEFORE -> impl.apply(f.apply(r), u.apply(p, r));
                case AFTER -> g.apply(impl.apply(q, g.apply(p)));
                case BETWEEN -> g.apply(impl.apply(and.apply(and.apply(q, not(pe, r)), f.apply(r)), u.apply(p, r)));
                case AFTER_UNTIL -> g.apply(impl.apply(and.apply(q, not(pe, r)), w.apply(p, r)));
            };
            case PRECEDE -> switch (patternScope) {
                case GLOBALLY -> w.apply(not(pe, p), sArg);
                case BEFORE -> impl.apply(f.apply(r), u.apply(not(pe, p), or.apply(sArg, r)));
                case AFTER -> impl.apply(f.apply(q), u.apply(not(pe, q), and.apply(q, w.apply(not(pe, p), sArg))));
                case BETWEEN -> g.apply(impl.apply(and.apply(and.apply(q, not(pe, r)), f.apply(r)),
                        u.apply(not(pe, p), or.apply(sArg, r))));
                case AFTER_UNTIL -> g.apply(impl.apply(and.apply(q, not(pe, r)), w.apply(not(pe, p), or.apply(sArg, r))));
            };
            case FOLLOW -> switch (patternScope) {
                case GLOBALLY -> g.apply(impl.apply(p, f.apply(sArg)));
                case BEFORE -> impl.apply(f.apply(r), u.apply(impl.apply(p, u.apply(not(pe, r), and.apply(sArg, not(pe, r)))), r));
                case AFTER -> g.apply(impl.apply(q, g.apply(impl.apply(p, f.apply(sArg)))));
                case BETWEEN -> g.apply(impl.apply(and.apply(and.apply(q, not(pe, r)), f.apply(r)),
                        u.apply(impl.apply(p, u.apply(not(pe, r), and.apply(sArg, not(pe, r)))), r)));
                case AFTER_UNTIL -> g.apply(impl.apply(and.apply(q, not(pe, r)),
                        w.apply(impl.apply(p, u.apply(not(pe, r), and.apply(sArg, not(pe, r)))), r)));
            };
        };
    }
}
