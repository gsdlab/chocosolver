package org.clafer.alloy;

import java.util.*;
import java.util.function.Function;
import java.util.function.BiFunction;
import static org.clafer.alloy.Mirror.*;
import org.clafer.frontend.Ir;

/** Finite first-order value capture. Tuple padding represents the empty set without set quantifiers. */
final class AlloyLet {
    // Native aliases can still depend on the state; quantified/captured aliases cannot.
    // Non-empty identities may outlive their membership in the current live extent.
    private record Binding(PExp value, long bound, boolean rigid, boolean nonEmpty, boolean live) {}
    private static final Set<String> TEMPORAL = Set.of("X", "F", "G", "U", "W", "previous",
            "weakprevious", "once", "historically", "since", "triggered", "initially", "finally");
    private final Map<String, IClafer> clafers;
    private final Map<String, Long> scopes = new HashMap<>();
    private final Set<String> taken = new HashSet<>();
    private int fresh;

    AlloyLet(Map<String, IClafer> clafers, List<Map.Entry<String, Long>> scopes) {
        this.clafers = clafers;
        scopes.forEach(s -> this.scopes.put(s.getKey(), s.getValue()));
        taken.addAll(clafers.keySet());
    }

    void lower(IClafer root) {
        names(root);
        lowerConstraints(root);
    }

    private void names(IClafer c) {
        for (IElement e : c.elements) {
            if (e instanceof IClafer sub) names(sub);
            else if (e instanceof IConstraint k) names(k.pexp());
        }
    }
    private void names(PExp p) {
        if (p.exp() instanceof IClaferId n) taken.add(n.sident());
        if (p.exp() instanceof ILet l) { taken.add(l.name()); names(l.value()); names(l.body()); }
        if (p.exp() instanceof IFunExp f) f.exps().forEach(this::names);
        if (p.exp() instanceof IDeclPExp q) {
            q.oDecls().forEach(d -> { taken.addAll(d.decls()); names(d.body()); }); names(q.bpexp());
        }
    }
    private String fresh() {
        String name;
        do { name = "capture_" + fresh++; } while (!taken.add(name));
        return name;
    }
    private void lowerConstraints(IClafer c) {
        for (int i = 0; i < c.elements.size(); i++) {
            IElement e = c.elements.get(i);
            if (e instanceof IClafer sub) lowerConstraints(sub);
            else if (e instanceof IConstraint k) {
                PExp p = k.pexp();
                // The attached instance is live here, but need not survive a temporal step.
                Map<String, Binding> env = Map.of("this", new Binding(
                        new PExp(new TClafer(List.of(c.uid)), p.pid(), p.inPos(),
                                new IClaferId("this", true, false)), 1, false, true, true));
                PExp result = needsDefinedness(p) ? and(p, defined(p, env, false, false), value(p, env, false)) : unguard(p);
                c.elements.set(i, new IConstraint(k.isHard(), result, k.origin()));
            }
        }
    }
    private static boolean needsDefinedness(PExp p) {
        return p.exp() instanceof ILet || p.exp() instanceof IFunExp f && (filtered(f) || f.exps().stream().anyMatch(AlloyLet::needsDefinedness))
                || p.exp() instanceof IDeclPExp q && (needsDefinedness(q.bpexp()) || q.oDecls().stream().anyMatch(d -> needsDefinedness(d.body())));
    }
    private static PExp unguard(PExp p) {
        if (p.exp() instanceof IFunExp f) return p.withExp(new IFunExp(f.op().equals("$guard") ? "=>" : f.op(),
                f.exps().stream().map(AlloyLet::unguard).toList()));
        if (p.exp() instanceof IDeclPExp q) return p.withExp(new IDeclPExp(q.quant(), q.oDecls().stream()
                .map(d -> new IDecl(d.isDisj(), d.decls(), unguard(d.body()))).toList(), unguard(q.bpexp())));
        return p;
    }
    private static PExp op(PExp at, IType type, String op, PExp... args) {
        return new PExp(type, at.pid(), at.inPos(), new IFunExp(op, List.of(args)));
    }
    private static PExp bool(PExp at, String op, PExp... args) {
        if ((op.equals("=") || op.equals("!=")) && args[0].exp() instanceof IInt a && args[1].exp() instanceof IInt b) {
            boolean result = (a.value() == b.value()) == op.equals("=");
            return op(at, TPrim.TBoolean, "=", integer(at, 0), integer(at, result ? 0 : 1));
        }
        return op(at, TPrim.TBoolean, op, args);
    }
    private static PExp integer(PExp at, long value) { return new PExp(TPrim.TInteger, at.pid(), at.inPos(), new IInt(value)); }
    private static PExp truth(PExp at) { return bool(at, "=", integer(at, 0), integer(at, 0)); }
    private static boolean isTrue(PExp p) {
        return p.exp() instanceof IFunExp f && f.op().equals("=") && f.exps().get(0).exp().equals(f.exps().get(1).exp());
    }
    private static boolean isFalse(PExp p) {
        return p.exp() instanceof IFunExp f && f.op().equals("=")
                && f.exps().get(0).exp() instanceof IInt a && f.exps().get(1).exp() instanceof IInt b
                && a.value() != b.value();
    }
    private static PExp and(PExp at, PExp a, PExp b) {
        if (isFalse(a)) return a;
        if (isFalse(b)) return b;
        return isTrue(a) ? b : isTrue(b) ? a : bool(at, "&&", a, b);
    }
    private static PExp local(PExp at, IType type, String name) {
        return new PExp(type, at.pid(), at.inPos(), new IClaferId(name, false, true));
    }
    private static PExp quant(PExp at, Ir.Quantifier kind, List<IDecl> decls, PExp body) {
        return new PExp(TPrim.TBoolean, at.pid(), at.inPos(), new IDeclPExp(kind, decls, body));
    }

    private PExp value(PExp p, Map<String, Binding> env, boolean raw) {
        return switch (p.exp()) {
            case IClaferId n when n.local() && env.containsKey(n.sident()) -> env.get(n.sident()).value();
            case ILet l -> {
                if (p.type() == TPrim.TBoolean || nativeLet(l, env))
                    yield bind(p, l, env, raw, inner -> value(l.body(), inner, raw));
                PExp result = local(p, p.type(), fresh());
                PExp domain = local(p, p.type(), p.type() instanceof TPrim ? "Int" : "(univ - Int)");
                PExp body = bind(p, l, env, raw, inner -> bool(p, "in", result, value(l.body(), inner, raw)));
                yield op(p, p.type(), "$comprehension", result, domain, body);
            }
            case IFunExp f when filtered(f) -> filteredValue(p, f, env);
            case IFunExp f -> {
                boolean childRaw = raw || (f.op().equals("ifthenelse") && p.type() != TPrim.TBoolean);
                yield p.withExp(new IFunExp(f.op().equals("$guard") ? "=>" : f.op(),
                        f.exps().stream().map(a -> value(a, temporalEnv(f.op(), env), childRaw)).toList()));
            }
            case IDeclPExp q -> {
                Map<String, Binding> inner = new HashMap<>(env);
                List<IDecl> declarations = new ArrayList<>();
                for (IDecl d : q.oDecls()) {
                    PExp domain = value(d.body(), inner, raw);
                    List<String> names = new ArrayList<>();
                    boolean domainLive = live(d.body(), inner);
                    for (String name : d.decls()) {
                        String renamed = fresh(); names.add(renamed);
                        inner.put(name, new Binding(local(p, d.body().type(), renamed), 1, true, true, domainLive));
                    }
                    declarations.add(new IDecl(d.isDisj(), names, domain));
                }
                boolean bodyRaw = raw || q.quant() == Ir.Quantifier.ONE || q.quant() == Ir.Quantifier.LONE;
                yield p.withExp(new IDeclPExp(q.quant(), declarations, value(q.bpexp(), inner, bodyRaw)));
            }
            default -> p;
        };
    }

    private static boolean filtered(IFunExp f) {
        return f.op().equals("$filteredSum") || f.op().equals("$filteredProduct");
    }

    private PExp filteredValue(PExp p, IFunExp f, Map<String, Binding> env) {
        String original = ((IClaferId) f.exps().getFirst().exp()).sident();
        PExp domain = value(f.exps().get(1), env, true);
        boolean product = f.op().equals("$filteredProduct");
        if (!product) {
            String name = fresh();
            PExp local = local(p, domain.type(), name);
            Map<String, Binding> inner = new HashMap<>(env);
            inner.put(original, new Binding(local, 1, true, true, live(f.exps().get(1), env)));
            return op(p, TPrim.TInteger, "$sum", local, domain, op(p, TPrim.TInteger, "ifthenelse",
                    value(f.exps().get(2), inner, true), value(f.exps().get(3), inner, true), integer(p, 0)));
        }
        // Exact cardinality cases enumerate identities, never subsets of integer values.
        long limit = bound(f.exps().get(1), env);
        if (limit < 0 || limit > Integer.MAX_VALUE) throw new AlloyInput.Unsupported("filtered product requires a finite domain scope", p.inPos());
        PExp result = local(p, TPrim.TInteger, fresh());
        PExp cases = null;
        for (int count = 0; count <= limit; count++) {
            List<String> names = new ArrayList<>();
            PExp total = integer(p, 1);
            PExp members = null;
            for (int i = 0; i < count; i++) {
                String name = fresh(); names.add(name);
                Map<String, Binding> inner = new HashMap<>(env);
                PExp member = local(p, domain.type(), name);
                members = members == null ? member : op(p, domain.type(), "++", members, member);
                inner.put(original, new Binding(member, 1, true, true, live(f.exps().get(1), env)));
                PExp term = op(p, TPrim.TInteger, "ifthenelse", value(f.exps().get(2), inner, true),
                        value(f.exps().get(3), inner, true), integer(p, 1));
                total = op(p, TPrim.TInteger, "*", total, term);
            }
            PExp equality = bool(p, "=", result, total);
            PExp branch = names.isEmpty() ? and(p, quant(p, Ir.Quantifier.NO, List.of(), domain), equality)
                    : quant(p, Ir.Quantifier.SOME, List.of(new IDecl(true, names, domain)),
                            and(p, bool(p, "=", domain, members), equality));
            cases = cases == null ? branch : bool(p, "||", cases, branch);
        }
        return op(p, TPrim.TInteger, "$comprehension", result, local(p, TPrim.TInteger, "Int"), cases);
    }

    private PExp bind(PExp at, ILet let, Map<String, Binding> env, boolean raw, Function<Map<String, Binding>, PExp> body) {
        if (nativeLet(let, env)) {
            PExp evaluated = value(let.value(), env, raw);
            PExp rhs = raw ? op(evaluated, evaluated.type(), "$raw", evaluated) : evaluated;
            String name = fresh();
            PExp alias = local(at, evaluated.type(), name);
            Map<String, Binding> inner = new HashMap<>(env);
            inner.put(let.name(), new Binding(alias, bound(let.value(), env), rigid(let.value(), env),
                    nonEmpty(let.value(), env), live(let.value(), env)));
            PExp result = body.apply(inner);
            return isTrue(result) ? result : op(at, result.type(), "$let", alias,
                    op(evaluated, evaluated.type(), "$value", rhs), result);
        }
        return freeze(let.value(), env, raw, (captured, count) -> {
            Map<String, Binding> inner = new HashMap<>(env);
            inner.put(let.name(), new Binding(captured, count, true, nonEmpty(let.value(), env), live(let.value(), env)));
            return body.apply(inner);
        });
    }

    private PExp freeze(PExp source, Map<String, Binding> env, boolean raw, BiFunction<PExp, Long, PExp> body) {
        PExp evaluated = value(source, env, raw);
        long count = bound(source, env);
        PExp at = source;
        if (rigid(source, env) || count == 0) return body.apply(evaluated, count);
        // The integer universe has no scope-independent tuple bound. Freeze the
        // state-dependent operands instead; set algebra on those values is rigid.
        if (count < 0) {
            if (source.exp() instanceof IFunExp f && Set.of("++", "--", "**", "ifthenelse").contains(f.op())) {
                boolean childRaw = raw || (f.op().equals("ifthenelse") && source.type() != TPrim.TBoolean);
                return freezeArguments(source, f, env, childRaw, 0, new ArrayList<>(), body);
            }
            throw new AlloyInput.Unsupported("cannot bound the value captured by let");
        }
        PExp rhs = raw ? op(evaluated, evaluated.type(), "$raw", evaluated) : evaluated;
        PExp frozenRhs = op(evaluated, evaluated.type(), "$value", rhs);
        if (evaluated.type() == TPrim.TBoolean) {
            String name = fresh();
            PExp flag = bool(at, "=", local(at, TPrim.TInteger, name), integer(at, 1));
            PExp match = bool(at, "<=>", flag, frozenRhs);
            PExp domain = op(at, TPrim.TInteger, "++", integer(at, 0), integer(at, 1));
            PExp result = body.apply(flag, 1L);
            return isTrue(result) ? result : quant(at, Ir.Quantifier.SOME,
                    List.of(new IDecl(false, List.of(name), domain)), and(at, match, result));
        }
        // A singleton needs neither an empty-set sentinel nor an equality guard.
        if (count == 1 && nonEmpty(source, env)) {
            String name = fresh();
            PExp result = body.apply(local(at, evaluated.type(), name), 1L);
            return isTrue(result) ? result : quant(at, Ir.Quantifier.SOME,
                    List.of(new IDecl(false, List.of(name), frozenRhs)), result);
        }
        if (count > Integer.MAX_VALUE) throw new AlloyInput.Unsupported("let capture exceeds the supported finite scope");
        boolean primitive = evaluated.type() instanceof TPrim;
        PExp padding = primitive ? local(at, new TClafer(List.of("root")), "root") : integer(at, 0);
        PExp domain = op(at, evaluated.type(), "++", frozenRhs, padding);
        List<String> names = new ArrayList<>();
        PExp members = null;
        for (int i = 0; i < count; i++) {
            String name = fresh(); names.add(name);
            PExp member = local(at, evaluated.type(), name);
            members = members == null ? member : op(at, evaluated.type(), "++", members, member);
        }
        PExp captured = op(at, evaluated.type(), "--", members, padding);
        // Keep numeric typing after the padding atom has been removed.
        if (primitive) captured = op(at, evaluated.type(), "**", captured, local(at, evaluated.type(), "Int"));
        PExp result = body.apply(captured, count);
        return isTrue(result) ? result : quant(at, Ir.Quantifier.SOME, List.of(new IDecl(false, names, domain)),
                and(at, bool(at, "=", captured, frozenRhs), result));
    }

    private PExp freezeArguments(PExp source, IFunExp f, Map<String, Binding> env, boolean raw, int index,
            List<PExp> values, BiFunction<PExp, Long, PExp> body) {
        if (index == f.exps().size()) return body.apply(source.withExp(new IFunExp(f.op(), List.copyOf(values))), -1L);
        return freeze(f.exps().get(index), env, raw, (captured, count) -> {
            List<PExp> next = new ArrayList<>(values);
            next.add(captured);
            return freezeArguments(source, f, env, raw, index + 1, next, body);
        });
    }

    private PExp defined(PExp p, Map<String, Binding> env, boolean strict, boolean raw) {
        if (!strict && !needsDefinedness(p)) return truth(p);
        if (p.exp() instanceof ILet l) return and(p, defined(l.value(), env, true, raw),
                bind(p, l, env, raw, inner -> defined(l.body(), inner, strict, raw)));
        if (p.exp() instanceof IDeclPExp q && !q.oDecls().isEmpty()) return definedQuantified(p, q, env, strict, raw, 0);
        if (p.exp() instanceof IFunExp f && filtered(f)) {
            PExp domain = f.exps().get(1);
            String original = ((IClaferId) f.exps().getFirst().exp()).sident();
            String name = fresh();
            Map<String, Binding> inner = new HashMap<>(env);
            inner.put(original, new Binding(local(p, domain.type(), name), 1, true, true, live(domain, env)));
            PExp required = and(p, defined(f.exps().get(2), inner, true, true),
                    bool(p, "=>", op(p, TPrim.TBoolean, "$raw", value(f.exps().get(2), inner, true)),
                            defined(f.exps().get(3), inner, true, true)));
            PExp domainVal = value(domain, env, true);
            return and(p, defined(domain, env, true, true), quant(p, Ir.Quantifier.ALL,
                    List.of(new IDecl(false, List.of(name), op(domainVal, domainVal.type(), "$raw", domainVal))), required));
        }
        if (p.exp() instanceof IFunExp f) {
            List<PExp> args = f.exps();
            boolean childRaw = raw || (f.op().equals("ifthenelse") && p.type() != TPrim.TBoolean);
            if (f.op().equals("$guard")) return and(p, defined(args.get(0), env, strict, childRaw),
                    bool(p, "=>", value(args.get(0), env, childRaw), defined(args.get(1), env, strict, childRaw)));
            List<PExp> ds = args.stream().map(a -> defined(a, temporalEnv(f.op(), env), strict, childRaw)).toList();
            PExp demand = truth(p);
            for (PExp d : ds) demand = and(p, demand, d);
            if (List.of("initially", "finally", "X").contains(f.op()))
                return isTrue(demand) ? demand : bool(p, f.op(), demand);
            if (f.op().equals("previous")) return isTrue(demand) ? demand : bool(p, "weakprevious", demand);
            if (List.of("F", "G", "U", "W").contains(f.op()))
                return isTrue(demand) ? demand : bool(p, "G", demand);
            if (List.of("once", "historically", "since", "triggered").contains(f.op()))
                return isTrue(demand) ? demand : bool(p, "historically", demand);
            if (strict && List.of("/", "%").contains(f.op())) {
                PExp divisor = value(args.get(1), env, childRaw);
                if (!(divisor.exp() instanceof IInt)) divisor = op(p, TPrim.TInteger, "+", divisor, integer(p, 0));
                demand = and(p, demand, bool(p, "!=", divisor, integer(p, 0)));
            }
            return demand;
        }
        if (p.exp() instanceof IDeclPExp q) return defined(q.bpexp(), env, strict, raw);
        return truth(p);
    }
    private PExp definedQuantified(PExp p, IDeclPExp q, Map<String, Binding> env, boolean strict, boolean raw, int i) {
        if (i == q.oDecls().size()) {
            boolean bodyRaw = raw || q.quant() == Ir.Quantifier.ONE || q.quant() == Ir.Quantifier.LONE;
            return defined(q.bpexp(), env, strict, bodyRaw);
        }
        IDecl d = q.oDecls().get(i);
        PExp domain = value(d.body(), env, raw);
        Map<String, Binding> inner = new HashMap<>(env);
        List<String> names = new ArrayList<>();
        boolean domainLive = live(d.body(), env);
        for (String name : d.decls()) {
            String renamed = fresh(); names.add(renamed);
            inner.put(name, new Binding(local(p, d.body().type(), renamed), 1, true, true, domainLive));
        }
        PExp body = definedQuantified(p, q, inner, strict, raw, i + 1);
        PExp required = isTrue(body) ? body
                : isFalse(body) && (!d.isDisj() || names.size() == 1)
                ? quant(p, Ir.Quantifier.NO, List.of(), domain)
                : quant(p, Ir.Quantifier.ALL, List.of(new IDecl(d.isDisj(), names, domain)), body);
        return and(p, defined(d.body(), env, strict, raw), required);
    }

    // initially/finally guard the current state; the other operators can leave it.
    private static Map<String, Binding> temporalEnv(String op, Map<String, Binding> env) {
        if (!TEMPORAL.contains(op) || op.equals("initially") || op.equals("finally")) return env;
        Map<String, Binding> shifted = new HashMap<>();
        env.forEach((name, b) -> shifted.put(name,
                new Binding(b.value(), b.bound(), b.rigid(), b.rigid() && b.nonEmpty(), false)));
        return shifted;
    }

    // Mirrors Full.LetAnalysis / Partial.letBind in clafer-compiler-lean.
    // defined() independently retains the strict RHS obligation, even if unused.
    private static boolean nativeLet(ILet let, Map<String, Binding> env) {
        return rigid(let.value(), env) || !usedUnderTemporal(let.body(), let.name(), false);
    }

    /** Lexical scope matters in both nested let RHSs and sequential quantifier domains. */
    private static boolean usedUnderTemporal(PExp p, String name, boolean under) {
        if (p.exp() instanceof IClaferId n) return under && n.local() && n.sident().equals(name);
        if (p.exp() instanceof IFunExp f) return f.exps().stream()
                .anyMatch(a -> usedUnderTemporal(a, name, under || TEMPORAL.contains(f.op())));
        if (p.exp() instanceof ILet l) return usedUnderTemporal(l.value(), name, under)
                || !l.name().equals(name) && usedUnderTemporal(l.body(), name, under);
        if (p.exp() instanceof IDeclPExp q) {
            for (IDecl d : q.oDecls()) {
                if (usedUnderTemporal(d.body(), name, under)) return true;
                if (d.decls().contains(name)) return false;
            }
            return usedUnderTemporal(q.bpexp(), name, under);
        }
        return false;
    }

    private static boolean rigid(PExp p, Map<String, Binding> env) {
        if (p.exp() instanceof IInt) return true;
        if (p.exp() instanceof IClaferId n) {
            if (n.local()) return env.containsKey(n.sident()) && env.get(n.sident()).rigid();
            return Set.of("root", "Int", "int", "integer", "string", "noclafer").contains(n.sident());
        }
        if (p.exp() instanceof IFunExp f) return !f.op().equals(".") && !TEMPORAL.contains(f.op())
                && f.exps().stream().allMatch(a -> rigid(a, env));
        return false;
    }

    /** True only for values guaranteed non-empty at this evaluation state. */
    private boolean nonEmpty(PExp p, Map<String, Binding> env) {
        if (p.exp() instanceof IInt) return true;
        if (p.exp() instanceof IClaferId n) {
            if (n.local() || n.sident().equals("this"))
                return env.containsKey(n.sident()) && env.get(n.sident()).nonEmpty();
            if (n.sident().equals("root")) return true;
            IClafer c = clafers.get(n.sident());
            return c != null && !c.isAbstract && c.isTopLevel() && c.card.low() >= 1;
        }
        if (p.exp() instanceof IFunExp f) {
            List<PExp> a = f.exps();
            if (Set.of("+", "-", "*", "/", "%", "#").contains(f.op())) return true;
            if (f.op().equals("ifthenelse")) return nonEmpty(a.get(1), env) && nonEmpty(a.get(2), env);
            if (f.op().equals(".") && nonEmpty(a.get(0), env)
                    && a.get(1).exp() instanceof IClaferId n && !n.local()) {
                if (n.sident().equals("dref")) return live(a.get(0), env);
                if (n.sident().equals("parent")) return a.get(0).type() instanceof TClafer t
                        && !t.hi().isEmpty() && !t.hi().contains("root") && live(a.get(0), env);
                IClafer child = childOf(a.get(0), n.sident());
                return child != null && child.card.low() >= 1 && live(a.get(0), env);
            }
        }
        return false;
    }

    /** Frozen identities remain non-empty after a time shift, but may no longer be live. */
    private boolean live(PExp p, Map<String, Binding> env) {
        if (p.exp() instanceof IClaferId n) {
            if (n.local() || n.sident().equals("this"))
                return env.containsKey(n.sident()) && env.get(n.sident()).live();
            return n.sident().equals("root") || clafers.containsKey(n.sident());
        }
        if (p.exp() instanceof IFunExp f && f.op().equals(".")
                && f.exps().get(1).exp() instanceof IClaferId n) {
            return (n.local() || !n.sident().equals("parent")) && live(f.exps().get(0), env);
        }
        return false;
    }

    private IClafer childOf(PExp parent, String name) {
        IClafer child = clafers.get(name);
        return child != null && !child.isAbstract && parent.type() instanceof TClafer t
                && t.hi().contains(child.parentUid) ? child : null;
    }
    private long bound(PExp p, Map<String, Binding> env) {
        if (p.type() == TPrim.TBoolean || p.exp() instanceof IInt) return 1;
        if (p.exp() instanceof IClaferId n) {
            if (n.local() || n.sident().equals("this"))
                return env.containsKey(n.sident()) ? env.get(n.sident()).bound() : 1;
            if (n.sident().equals("noclafer")) return 0;
            if (n.sident().equals("root")) return 1;
            if (Set.of("Int", "int", "integer", "string").contains(n.sident())) return -1;
            return extentBound(n.sident());
        }
        if (p.exp() instanceof ILet l) {
            Map<String, Binding> inner = new HashMap<>(env);
            inner.put(l.name(), new Binding(l.value(), bound(l.value(), env), rigid(l.value(), env), nonEmpty(l.value(), env), live(l.value(), env)));
            return bound(l.body(), inner);
        }
        if (p.exp() instanceof IFunExp f) {
            List<PExp> a = f.exps();
            return switch (f.op()) {
                case "++" -> unionBound(bound(a.get(0), env), bound(a.get(1), env));
                case "**" -> intersectionBound(bound(a.get(0), env), bound(a.get(1), env));
                case "--", "min", "max" -> bound(a.get(0), env);
                case "ifthenelse" -> maxBound(bound(a.get(1), env), bound(a.get(2), env));
                case "." -> {
                    PExp right = a.get(1);
                    if (navigationRelation(right)) yield bound(a.get(0), env);
                    if (right.exp() instanceof IClaferId n) {
                        IClafer child = childOf(a.get(0), n.sident());
                        long left = bound(a.get(0), env);
                        if (child != null && child.card.high() == 1 && left >= 0)
                            yield intersectionBound(left, bound(right, env));
                    }
                    yield bound(right, env);
                }
                default -> 1;
            };
        }
        return 1;
    }

    /** Each source has at most one current reference/parent, including union-typed navigation. */
    private static boolean navigationRelation(PExp p) {
        if (p.exp() instanceof IClaferId n) return !n.local() && Set.of("dref", "parent").contains(n.sident());
        return p.exp() instanceof IFunExp f && f.op().equals("++")
                && f.exps().stream().allMatch(AlloyLet::navigationRelation);
    }

    private long extentBound(String uid) {
        IClafer c = clafers.get(uid);
        if (c == null || !c.isAbstract) return scopes.getOrDefault(uid, 1L);
        long bound = 0;
        for (IClafer sub : clafers.values()) {
            if (uid.equals(sub.superUid)) bound = unionBound(bound, extentBound(sub.uid));
        }
        return Math.max(bound, scopes.getOrDefault(uid, 0L));
    }

    private static long maxBound(long a, long b) {
        return a < 0 || b < 0 ? -1 : Math.max(a, b);
    }

    private static long unionBound(long a, long b) {
        if (a < 0 || b < 0) return -1;
        // A scope this large is rejected before allocating capture variables.
        return Math.min((long) Integer.MAX_VALUE + 1, a + b);
    }

    private static long intersectionBound(long a, long b) {
        return a < 0 ? b : b < 0 ? a : Math.min(a, b);
    }

}
