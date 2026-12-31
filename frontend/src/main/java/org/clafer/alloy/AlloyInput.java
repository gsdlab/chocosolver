package org.clafer.alloy;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import org.clafer.alloy.Mirror.IClafer;
import org.clafer.alloy.Mirror.IClaferId;
import org.clafer.alloy.Mirror.IConstraint;
import org.clafer.alloy.Mirror.IDecl;
import org.clafer.alloy.Mirror.IDeclPExp;
import org.clafer.alloy.Mirror.IFunExp;
import org.clafer.alloy.Mirror.IInt;
import org.clafer.alloy.Mirror.ILet;
import org.clafer.alloy.Mirror.IReference;
import org.clafer.alloy.Mirror.IType;
import org.clafer.alloy.Mirror.Interval;
import org.clafer.alloy.Mirror.PExp;
import org.clafer.alloy.Mirror.TClafer;
import org.clafer.alloy.Mirror.TMap;
import org.clafer.alloy.Mirror.TPrim;
import org.clafer.alloy.Mirror.TUnion;
import org.clafer.frontend.BitVec;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Ir.Assertion;
import org.clafer.frontend.Ir.Binary;
import org.clafer.frontend.Ir.BinaryOp;
import org.clafer.frontend.Ir.Card;
import org.clafer.frontend.Ir.ClaferDecl;
import org.clafer.frontend.Ir.Constraint;
import org.clafer.frontend.Ir.Element;
import org.clafer.frontend.Ir.EnumDecl;
import org.clafer.frontend.Ir.Exp;
import org.clafer.frontend.Ir.Join;
import org.clafer.frontend.Ir.Model;
import org.clafer.frontend.Ir.ModifierKind;
import org.clafer.frontend.Ir.NameExp;
import org.clafer.frontend.Ir.Quantified;
import org.clafer.frontend.Ir.RootBlock;
import org.clafer.frontend.ExplicitPrinter;
import org.clafer.frontend.SourceSpan;
import org.clafer.frontend.ToCore;

/**
 * The input of the Alloy generator, as the compiler builds it in
 * {@code Clafer.hs} ({@code generate}) for {@code -m alloy}: from the rich
 * IR, the abstract clafers that nothing needs removed
 * ({@code removeUnusedAbstracts}); its core ({@code lowerToCore}) with the
 * bounds of all the abstract clafers as constraints
 * ({@code lowerAbstractBounds AllBounds}); the strings as integers
 * ({@code astrModule}); the clafers whose UIDs cannot be Alloy names renamed
 * ({@code alloyNames}); and from the rich IR, the static clafers
 * ({@code staticClafers}) and the literals of the enumerations
 * ({@code enumLiterals}). Then the {@link Mirror} that {@link AlloyLtl} reads.
 */
final class AlloyInput {

    /**
     * A construct that the port does not translate, with its source when known.
     */
    static final class Unsupported extends RuntimeException {

        private final SourceSpan span;

        Unsupported(String message) { this(message, null); }

        Unsupported(String message, SourceSpan span) {
            super(message, null, false, false);
            this.span = span;
        }

        SourceSpan span() { return span; }

        Unsupported at(SourceSpan source) { return span == null ? new Unsupported(getMessage(), source) : this; }
    }

    /**
     * @param names the Alloy name of each clafer of the core, by UID
     * @param strings each string literal's integer, in the order of first
     * occurrence
     */
    record Input(IClafer root, Set<String> statics, Set<String> staticRefs, Set<String> literals,
            List<Map.Entry<String, Long>> scopes, int traceLength, Map<String, String> names,
            Map<String, Integer> strings) {
    }

    /**
     * @param rich the rich explicit IR of a temporal model
     * @param scopes the scopes of the rich IR, by UID, in the order of the
     * UIDs
     * @param traceLength the trace length
     * @param keepUnused {@code -k}: no abstract clafer is removed
     */
    static Input input(Model rich, Map<String, Long> scopes, int traceLength, boolean keepUnused) {
        return input(rich, scopes, traceLength, keepUnused, false, false, false);
    }

    static Input input(Model rich, Map<String, Long> scopes, int traceLength, boolean keepUnused,
            boolean optimizeNavigation, boolean allowSingletonContext, boolean staticModel) {
        // what the compiler gives no Alloy output for, anywhere in the model (Clafer.hs)
        unavailable(rich);
        // the nested assertions, which the explicit IR quantifies over their clafer's instances
        List<NestedAssertion> assertions = rich.assertions().stream().map(AlloyInput::unnest).toList();
        Set<String> removed = new HashSet<>();
        Model solved = keepUnused ? rich : removeUnusedAbstracts(rich, assertions, removed);
        Set<String> statics = new LinkedHashSet<>();
        Set<String> staticRefs = new LinkedHashSet<>();
        staticClafers(solved.elements(), statics, staticRefs);
        Set<String> literals = new LinkedHashSet<>();
        for (Element e : solved.elements()) {
            if (e instanceof EnumDecl en) {
                en.literals().forEach(l -> literals.add(l.text()));
                // in a temporal model, an enumeration and its literals are final (ToCore.lowerEnums)
                if (rich.options().traceLength().isPresent()) {
                    statics.add(en.name().text());
                    en.literals().forEach(l -> statics.add(l.text()));
                }
            }
        }
        org.clafer.frontend.GuardedCore lowering = new org.clafer.frontend.GuardedCore();
        Model core = lowering.lowerForAlloy(solved);
        List<Element> elements = lowerNestedBounds(core.elements());
        List<NestedAssertion> coreAssertions = core.assertions().stream().map(AlloyInput::unnest).toList();
        if (optimizeNavigation) {
            AlloyNavigationOptimizer.Result optimized = AlloyNavigationOptimizer.optimize(
                    elements, coreAssertions, statics, staticModel, allowSingletonContext,
                    lowering.markers, lowering.guards);
            elements = optimized.elements();
            coreAssertions = optimized.assertions();
        }

        Map<String, String> names = AlloyNames.alloyNames(uids(elements));
        AlloyInput in = new AlloyInput(names, literals);
        in.lowering = lowering;
        in.collect(elements, null);
        in.collectLocalNames(elements, coreAssertions);
        IClafer root = new IClafer(AlloyLtl.rootIdent, false, null, null, new Interval(1, 1), new Interval(0, -1), "");
        in.uidMap.put(root.uid, root);
        for (Element e : elements) {
            in.element(e, root);
        }
        for (NestedAssertion a : coreAssertions) {
            IClafer context = a.clafer() == null ? root : in.uidMap.get(in.r(a.clafer()));
            if (context == null) {
                throw new Unsupported("the assertion of a clafer that is not in the model");
            }
            PExp p = in.conv(a.exp(), context.uid, Map.of());
            context.elements.add(new IConstraint(false, new PExp(p.type(), p.pid(), a.span(), p.exp()),
                    Optional.empty()));
        }
        List<Map.Entry<String, Long>> scopeList = new ArrayList<>();
        scopes.forEach((uid, scope) -> {
            // the scope file has every clafer; getScopeStrategy gives the scopes other than 1
            if (!removed.contains(uid) && scope != 1) {
                scopeList.add(Map.entry(in.r(uid), scope));
            }
        });
        return new Input(root, rename(statics, in), rename(staticRefs, in), rename(literals, in), scopeList,
                traceLength, names, in.strings);
    }

    private static Set<String> rename(Set<String> uids, AlloyInput in) {
        Set<String> out = new LinkedHashSet<>();
        uids.forEach(u -> out.add(in.r(u)));
        return out;
    }

    // ----------------------------------------------------------------------
    // the nested assertions
    // ----------------------------------------------------------------------
    /**
     * An assertion, with the clafer it was written in, or null at the top
     * level.
     */
    record NestedAssertion(SourceSpan span, String clafer, Exp exp) {
    }

    /**
     * The clafer and body of an assertion that {@code ToIr} quantified over
     * the instances of its clafer ({@code all this_ : A.b | ...}, the
     * quantifier, its declaration and the assertion with one span).
     */
    static NestedAssertion unnest(Assertion a) {
        if (a.exp() instanceof Quantified q && q.quantifier() == Ir.Quantifier.ALL && q.decls().size() == 1
                && q.span().equals(a.span())) {
            Ir.Decl d = q.decls().get(0);
            if (!d.disjoint() && d.locals().size() == 1 && d.locals().get(0).text().matches("this_+")
                    && d.span().equals(a.span())) {
                String clafer = lastName(d.set());
                if (clafer != null) {
                    return new NestedAssertion(a.span(), clafer, localToThis(q.body(), d.locals().getFirst().text()));
                }
            }
        }
        return new NestedAssertion(a.span(), null, a.exp());
    }

    private static String lastName(Exp e) {
        return switch (e) {
            case NameExp n -> n.name();
            case Join j when j.right() instanceof NameExp n && lastName(j.left()) != null -> n.name();
            default -> null;
        };
    }

    private static Exp localToThis(Exp e, String local) {
        return localToThis(e, local, false);
    }

    private static Exp localToThis(Exp e, String local, boolean relation) {
        if (e instanceof NameExp n) {
            return !relation && n.name().equals(local) ? new Ir.This(n.span()) : n;
        }
        if (e instanceof Join j) {
            return new Join(j.span(), localToThis(j.left(), local, relation), localToThis(j.right(), local, true));
        }
        if (e instanceof Ir.Unary u) {
            boolean argRelation = u.op() == Ir.UnaryOp.INVERSE
                    || u.op() == Ir.UnaryOp.CLOSURE
                    || u.op() == Ir.UnaryOp.REFLEXIVE_CLOSURE;
            return new Ir.Unary(u.span(), u.op(), localToThis(u.arg(), local, argRelation));
        }
        if (e instanceof Binary b) {
            List<Exp> ops = new ArrayList<>(b.operands().size());
            for (int i = 0; i < b.operands().size(); i++) {
                boolean argRelation = switch (b.op()) {
                    case DOMAIN -> i == 1 && relation;
                    case RANGE -> i == 0 && relation;
                    case UNION, INTER, DIFF -> relation;
                    default -> false;
                };
                ops.add(localToThis(b.operands().get(i), local, argRelation));
            }
            return new Binary(b.span(), b.op(), List.copyOf(ops));
        }
        if (e instanceof Ir.Connected c) {
            return new Ir.Connected(c.span(), localToThis(c.nodes(), local, false),
                    localToThis(c.relation(), local, true), c.directed());
        }
        if (e instanceof Ir.IfThenElse ite) {
            return new Ir.IfThenElse(ite.span(), localToThis(ite.condition(), local, false),
                    localToThis(ite.then(), local, relation), localToThis(ite.otherwise(), local, relation));
        }
        if (e instanceof Quantified q) {
            List<Ir.Decl> decls = new ArrayList<>(q.decls().size());
            boolean shadowed = false;
            for (Ir.Decl d : q.decls()) {
                decls.add(shadowed ? d : new Ir.Decl(d.span(), d.disjoint(), d.locals(), localToThis(d.set(), local, false)));
                if (d.locals().stream().anyMatch(l -> l.text().equals(local))) {
                    shadowed = true;
                }
            }
            return new Quantified(q.span(), q.quantifier(), List.copyOf(decls),
                    shadowed ? q.body() : localToThis(q.body(), local, false));
        }
        if (e instanceof Ir.FilteredAggregate a) {
            Exp domain = localToThis(a.domain(), local, false);
            if (a.local().text().equals(local)) {
                return new Ir.FilteredAggregate(a.span(), a.product(), a.local(), domain, a.filter(), a.body());
            }
            return new Ir.FilteredAggregate(a.span(), a.product(), a.local(), domain,
                    localToThis(a.filter(), local, false), localToThis(a.body(), local, false));
        }
        if (e instanceof Ir.Call c && c.isLet()) {
            Exp value = localToThis(c.args().get(1), local, false);
            if (((NameExp) c.args().getFirst()).name().equals(local)) {
                return new Ir.Call(c.span(), c.function(), List.of(c.args().getFirst(), value, c.args().get(2)));
            }
            return new Ir.Call(c.span(), c.function(),
                    List.of(c.args().getFirst(), value, localToThis(c.args().get(2), local, relation)));
        }
        if (e instanceof Ir.Cast c) {
            return new Ir.Cast(c.span(), c.up(), localToThis(c.base(), local, relation), c.type());
        }
        return mapChildren(e, child -> localToThis(child, local, false));
    }

    private static Exp mapChildren(Exp e, java.util.function.Function<Exp, Exp> t) {
        return switch (e) {
            case Join x -> new Join(x.span(), t.apply(x.left()), t.apply(x.right()));
            case Ir.Dref x -> new Ir.Dref(x.span(), t.apply(x.left()));
            case Ir.ParentOf x -> new Ir.ParentOf(x.span(), t.apply(x.left()));
            case Ir.Unary x -> new Ir.Unary(x.span(), x.op(), t.apply(x.arg()));
            case Binary x -> new Binary(x.span(), x.op(), x.operands().stream().map(t).toList());
            case Ir.IfThenElse x -> new Ir.IfThenElse(x.span(), t.apply(x.condition()), t.apply(x.then()),
                    t.apply(x.otherwise()));
            case Ir.FilteredAggregate a -> new Ir.FilteredAggregate(a.span(), a.product(), a.local(),
                    t.apply(a.domain()), t.apply(a.filter()), t.apply(a.body()));
            case Quantified x -> new Quantified(x.span(), x.quantifier(), x.decls().stream()
                    .map(d -> new Ir.Decl(d.span(), d.disjoint(), d.locals(), t.apply(d.set()))).toList(),
                    t.apply(x.body()));
            case Ir.QuantifiedSet x -> new Ir.QuantifiedSet(x.span(), x.quantifier(), t.apply(x.set()));
            case Ir.Call x -> new Ir.Call(x.span(), x.function(), x.args().stream().map(t).toList());
            case Ir.Temporal x -> new Ir.Temporal(x.span(), x.op(), x.args().stream().map(t).toList());
            case Ir.Anchor x -> new Ir.Anchor(x.span(), x.initially(), t.apply(x.body()));
            case Ir.Pattern x -> new Ir.Pattern(x.span(), x.kind(), x.scope(), x.args().stream().map(t).toList());
            case Ir.Transition x -> new Ir.Transition(x.span(), x.sync(), t.apply(x.from()), x.guard().map(t),
                    t.apply(x.to()));
            case Ir.Cast x -> new Ir.Cast(x.span(), x.up(), t.apply(x.base()), x.type());
            case Ir.Connected x -> new Ir.Connected(x.span(), t.apply(x.nodes()), t.apply(x.relation()), x.directed());
            default -> e;
        };
    }

    /**
     * The constructs for which the compiler gives no Alloy output: a decimal,
     * real or double literal, a reference to a decimal, real or double, and
     * the product operator, in a constraint, goal or assertion.
     */
    private static void unavailable(Model m) {
        List<Exp> exps = new ArrayList<>();
        unavailable(m.elements(), exps);
        m.objectives().forEach(o -> exps.add(o.exp()));
        m.assertions().forEach(a -> exps.add(a.exp()));
        for (Exp e : exps) {
            unavailable(e);
        }
    }

    private static void unavailable(List<Element> elements, List<Exp> exps) {
        for (Element e : elements) {
            switch (e) {
                case Constraint k -> exps.add(k.exp());
                case RootBlock b -> b.constraints().forEach(k -> exps.add(k.exp()));
                case ClaferDecl c -> {
                    c.ref().ifPresent(r -> {
                        String target = r.target().text();
                        switch (target) {
                            case "real", "double", "decimal" -> throw new Unsupported("a reference to a "
                                    + target, r.target().span());
                            default -> {
                                if (BitVec.isTypeName(target)) {
                                    throw new Unsupported("a reference to bitvector type " + target
                                            + "; use --backend z3", r.target().span());
                                }
                            }
                        }
                    });
                    c.initializer().ifPresent(i -> exps.add(i.value()));
                    unavailable(c.elements(), exps);
                }
                default -> {
                }
            }
        }
    }

    private static void unavailable(Exp e) {
        switch (e) {
            case Ir.DecimalLit x -> throw new Unsupported("a decimal literal", x.span());
            case Ir.DoubleLit x -> throw new Unsupported("a real or double literal", x.span());
            case Ir.BitVecLit x -> throw new Unsupported("a bitvector literal; use --backend z3", x.span());
            case Ir.Call x when BitVec.isIrCall(x.function()) -> throw new Unsupported(
                    "the bitvector operation " + x.function() + "; use --backend z3", x.span());
            case Ir.Unary u when u.op() == Ir.UnaryOp.PRODUCT -> throw new Unsupported("the product operator", u.span());
            default -> mapChildren(e, x -> {
                unavailable(x);
                return x;
            });
        }
    }

    /**
     * The largest integer in the model, as claferIG's
     * {@code findNecessaryBitwidth} finds it: the absolute values of its
     * integer literals and the upper bounds of the cardinalities of its
     * clafers.
     */
    static long maxInModel(Model m) {
        List<Exp> exps = new ArrayList<>();
        long[] max = {0};
        maxCards(m.elements(), exps, max);
        m.objectives().forEach(o -> exps.add(o.exp()));
        m.assertions().forEach(a -> exps.add(a.exp()));
        for (Exp e : exps) {
            maxInts(e, max);
        }
        return max[0];
    }

    private static void maxCards(List<Element> elements, List<Exp> exps, long[] max) {
        for (Element e : elements) {
            switch (e) {
                case Constraint k -> exps.add(k.exp());
                case RootBlock b -> b.constraints().forEach(k -> exps.add(k.exp()));
                case ClaferDecl c -> {
                    max[0] = Math.max(max[0], c.card().high());
                    c.initializer().ifPresent(i -> exps.add(i.value()));
                    maxCards(c.elements(), exps, max);
                }
                default -> {
                }
            }
        }
    }

    private static void maxInts(Exp e, long[] max) {
        if (e instanceof Ir.IntLit i) {
            max[0] = Math.max(max[0], Math.abs(i.value()));
        }
        mapChildren(e, x -> {
            maxInts(x, max);
            return x;
        });
    }

    // ----------------------------------------------------------------------
    // Optimizer.removeUnusedAbstracts
    // ----------------------------------------------------------------------
    /**
     * Removes the top-level abstract clafers that nothing needs: no concrete
     * clafer, constraint or assertion names them or a clafer they lead to,
     * and they have no lower bound.
     */
    private static Model removeUnusedAbstracts(Model m, List<NestedAssertion> assertions, Set<String> removed) {
        List<ClaferDecl> tops = new ArrayList<>();
        for (Element e : m.elements()) {
            if (e instanceof ClaferDecl c) {
                tops.add(c);
            }
        }
        // neededRoots
        List<String> needed = new ArrayList<>();
        for (ClaferDecl c : tops) {
            if (!c.isAbstract()) {
                needed.add(c.name().text());
            }
        }
        collectNames(m.elements(), needed);
        for (NestedAssertion a : assertions) {
            names(a.exp(), needed);
        }
        for (ClaferDecl c : tops) {
            if (c.isAbstract() && c.abstractMultiplicity().map(a -> a.card().low() > 0).orElse(c.card().low() > 0)) {
                needed.add(c.name().text());
            }
        }
        // findUnneededAbs
        List<ClaferDecl> maybeNeeded = tops;
        while (!needed.isEmpty() && !maybeNeeded.isEmpty()) {
            List<ClaferDecl> neededNow = new ArrayList<>();
            List<ClaferDecl> rest = new ArrayList<>();
            for (ClaferDecl c : maybeNeeded) {
                (needed.contains(c.name().text()) ? neededNow : rest).add(c);
            }
            maybeNeeded = rest;
            LinkedHashSet<String> next = new LinkedHashSet<>();
            for (ClaferDecl c : neededNow) {
                getNeeded(c, next);
            }
            needed = new ArrayList<>(next);
        }
        List<ClaferDecl> unneeded = needed.isEmpty() ? maybeNeeded : List.of();
        if (unneeded.isEmpty()) {
            return m;
        }
        Set<ClaferDecl> drop = new HashSet<>(unneeded);
        List<Element> out = new ArrayList<>();
        for (Element e : m.elements()) {
            if (e instanceof ClaferDecl c && drop.contains(c)) {
                universe(c, removed);
            } else {
                out.add(e);
            }
        }
        return new Model(m.span(), m.options(), out, m.objectives(), m.assertions());
    }

    private static void universe(ClaferDecl c, Set<String> out) {
        out.add(c.name().text());
        for (Element e : c.elements()) {
            if (e instanceof ClaferDecl d) {
                universe(d, out);
            }
        }
    }

    private static void getNeeded(ClaferDecl c, Set<String> out) {
        c.superName().ifPresent(s -> out.add(s.text()));
        c.ref().ifPresent(r -> out.add(r.target().text()));
        for (Element e : c.elements()) {
            if (e instanceof ClaferDecl d) {
                getNeeded(d, out);
            }
        }
    }

    private static void collectNames(List<Element> elements, List<String> out) {
        for (Element e : elements) {
            switch (e) {
                case Constraint k -> names(k.exp(), out);
                case ClaferDecl c -> collectNames(c.elements(), out);
                case RootBlock b -> b.constraints().forEach(k -> names(k.exp(), out));
                default -> {
                }
            }
        }
    }

    private static void names(Exp e, List<String> out) {
        switch (e) {
            case NameExp n -> out.add(n.name());
            case Ir.RelationOf r -> out.add(r.clafer().text());
            case Ir.Cast c -> {
                c.type().forEach(n -> out.add(n.text()));
                names(c.base(), out);
            }
            default -> {
                List<Exp> children = new ArrayList<>();
                mapChildren(e, x -> {
                    children.add(x);
                    return x;
                });
                children.forEach(x -> names(x, out));
            }
        }
    }

    // ----------------------------------------------------------------------
    // Finality.staticClafers
    // ----------------------------------------------------------------------
    /**
     * Least fixed point of static parent chains and abstract pools whose concrete
     * subtypes are all static. Top-level abstract declarations have no containment
     * parent: their lexical position does not make their instances permanent.
     * See clafer-compiler-lean's Backend/Alloy/Behavioral/Full/StaticFinality.lean
     * (staticChainStep) and clafer-semantics' Behavioral/CapacityBounds.lean
     * (StaticFinalChain). Finality is scoped to the actual parent's lifetime.
     */
    private static void staticClafers(List<Element> elements, Set<String> statics, Set<String> staticRefs) {
        Map<String, ClaferDecl> declarations = new LinkedHashMap<>();
        Map<String, String> parents = new HashMap<>();
        collectStaticDeclarations(elements, null, declarations, parents);
        Set<String> finals = new HashSet<>();
        Map<String, Set<String>> concreteSubtypes = new HashMap<>();
        for (ClaferDecl c : declarations.values()) {
            Set<String> seen = new HashSet<>();
            for (ClaferDecl ancestor = c; ancestor != null && seen.add(ancestor.name().text());
                    ancestor = ancestor.superName().map(n -> declarations.get(n.text())).orElse(null)) {
                if (ancestor.modifiers().stream().anyMatch(m -> m.kind() == ModifierKind.FINAL)) {
                    finals.add(c.name().text());
                }
                if (!c.isAbstract()) {
                    concreteSubtypes.computeIfAbsent(ancestor.name().text(), k -> new HashSet<>())
                            .add(c.name().text());
                }
            }
        }
        boolean changed;
        do {
            changed = false;
            for (ClaferDecl c : declarations.values()) {
                String uid = c.name().text();
                String parent = parents.get(uid);
                boolean staticParent = parent == null ? !c.isAbstract() : statics.contains(parent);
                boolean staticPool = c.isAbstract()
                        && statics.containsAll(concreteSubtypes.getOrDefault(uid, Set.of()));
                if ((finals.contains(uid) && staticParent) || staticPool) {
                    changed |= statics.add(uid);
                }
            }
        } while (changed);
        for (ClaferDecl c : declarations.values()) {
            String uid = c.name().text();
            // A static pool alone does not fix its reference values.
            if (statics.contains(uid) && finals.contains(uid) && c.ref().isPresent()) {
                staticRefs.add(uid);
            }
        }
    }

    private static void collectStaticDeclarations(List<Element> elements, String parent,
            Map<String, ClaferDecl> declarations, Map<String, String> parents) {
        for (Element e : elements) {
            if (e instanceof ClaferDecl c) {
                declarations.put(c.name().text(), c);
                parents.put(c.name().text(), parent);
                collectStaticDeclarations(c.elements(), c.name().text(), declarations, parents);
            }
        }
    }

    // ----------------------------------------------------------------------
    // AbstractMultiplicity.lowerAbstractBounds AllBounds, the nested bounds
    // ----------------------------------------------------------------------
    /**
     * The bounds of the nested abstract clafers as constraints next to them,
     * {@code #this.A} in their parent; {@code ToCore} has lowered the
     * top-level ones.
     */
    private static List<Element> lowerNestedBounds(List<Element> elements) {
        List<Element> out = new ArrayList<>();
        for (Element e : elements) {
            if (e instanceof ClaferDecl c) {
                out.add(lowerIn(c));
            } else {
                out.add(e);
            }
        }
        return out;
    }

    private static ClaferDecl lowerIn(ClaferDecl c) {
        List<Element> out = new ArrayList<>();
        for (Element e : c.elements()) {
            if (e instanceof ClaferDecl d) {
                ClaferDecl lowered = lowerIn(d);
                Card b = d.card();
                if (d.isAbstract() && !b.isAny()) {
                    out.add(withCard(lowered, new Card(b.span(), 0, Card.Unbounded)));
                    boundOf(d, b).ifPresent(p -> out.add(new Constraint(d.span(), p,
                            Optional.of(new Ir.Origin("abstract " + b, Optional.empty())))));
                } else {
                    out.add(lowered);
                }
            } else {
                out.add(e);
            }
        }
        return new ClaferDecl(c.span(), c.isAbstract(), c.modifiers(), c.groupCard(), c.name(), c.superName(),
                c.ref(), c.card(), c.abstractMultiplicity(), c.initializer(), out, c.origin());
    }

    private static ClaferDecl withCard(ClaferDecl c, Card card) {
        return new ClaferDecl(c.span(), c.isAbstract(), c.modifiers(), c.groupCard(), c.name(), c.superName(),
                c.ref(), card, c.abstractMultiplicity(), c.initializer(), c.elements(), c.origin());
    }

    private static Optional<Exp> boundOf(ClaferDecl c, Card b) {
        SourceSpan s = c.span();
        Exp count = new Ir.Unary(s, Ir.UnaryOp.CARD, new Join(s, new Ir.This(s), new NameExp(s, c.name().text())));
        List<Exp> ps = new ArrayList<>();
        if (b.low() == b.high()) {
            ps.add(new Binary(s, BinaryOp.EQ, List.of(count, new Ir.IntLit(s, b.low()))));
        } else {
            if (b.low() > 0) {
                ps.add(new Binary(s, BinaryOp.GE, List.of(count, new Ir.IntLit(s, b.low()))));
            }
            if (b.high() >= 0) {
                ps.add(new Binary(s, BinaryOp.LE, List.of(count, new Ir.IntLit(s, b.high()))));
            }
        }
        if (ps.isEmpty()) {
            return Optional.empty();
        }
        Exp p = ps.get(ps.size() - 1);
        for (int i = ps.size() - 2; i >= 0; i--) {
            p = new Binary(s, BinaryOp.AND, List.of(ps.get(i), p));
        }
        return Optional.of(p);
    }

    // ----------------------------------------------------------------------
    // the mirror
    // ----------------------------------------------------------------------
    private org.clafer.frontend.GuardedCore lowering;
    private final Map<String, String> names;
    private final Set<String> enumLiterals;
    private final Set<String> aliveNames = new HashSet<>();
    private final Set<String> rawLocalNames = new HashSet<>();
    private final Map<String, IClafer> uidMap = new HashMap<>();
    /**
     * The clafers of the core by their UIDs, for the types.
     */
    private final Map<String, ClaferDecl> decls = new HashMap<>();
    private final Map<String, String> parents = new HashMap<>();
    /**
     * {@code astrModule}: each string's integer, in the order of first
     * occurrence.
     */
    private final Map<String, Integer> strings = new LinkedHashMap<>();

    private record Local(IType type, String alloyName) {
    }

    private AlloyInput(Map<String, String> names, Set<String> rawEnumLiterals) {
        this.names = names;
        this.enumLiterals = new HashSet<>();
        rawEnumLiterals.forEach(lit -> this.enumLiterals.add(names.getOrDefault(lit, lit)));
    }

    private String r(String uid) {
        return names.getOrDefault(uid, uid);
    }

    private void collectLocalNames(List<Element> elements, List<NestedAssertion> assertions) {
        for (String uid : decls.keySet()) {
            aliveNames.add(AlloyLtl.aliveName(r(uid)));
        }
        collectLocalNamesInElements(elements);
        for (NestedAssertion a : assertions) {
            collectLocalNamesInExp(a.exp());
        }
    }

    private void collectLocalNamesInElements(List<Element> elements) {
        for (Element e : elements) {
            switch (e) {
                case ClaferDecl c -> collectLocalNamesInElements(c.elements());
                case Constraint k -> collectLocalNamesInExp(k.exp());
                case RootBlock b -> b.constraints().forEach(k -> collectLocalNamesInExp(k.exp()));
                default -> {
                }
            }
        }
    }

    private void collectLocalNamesInExp(Exp e) {
        switch (e) {
            case Quantified q -> {
                for (Ir.Decl d : q.decls()) {
                    d.locals().forEach(l -> rawLocalNames.add(l.text()));
                    collectLocalNamesInExp(d.set());
                }
                collectLocalNamesInExp(q.body());
            }
            case Ir.FilteredAggregate a -> {
                rawLocalNames.add(a.local().text());
                collectLocalNamesInExp(a.domain());
                collectLocalNamesInExp(a.filter());
                collectLocalNamesInExp(a.body());
            }
            case Ir.Call c when c.isLet() -> {
                rawLocalNames.add(((NameExp) c.args().getFirst()).name());
                collectLocalNamesInExp(c.args().get(1));
                collectLocalNamesInExp(c.args().get(2));
            }
            default -> {
                List<Exp> children = new ArrayList<>();
                mapChildren(e, x -> {
                    children.add(x);
                    return x;
                });
                children.forEach(this::collectLocalNamesInExp);
            }
        }
    }

    private boolean localCollides(String candidate) {
        return AlloyNames.alloyReserved.contains(candidate)
                || AlloyNames.looksGenerated(candidate)
                || candidate.equals(AlloyLtl.rootIdent)
                || aliveNames.contains(candidate)
                || enumLiterals.contains(candidate);
    }

    private String safeLocal(String raw, Map<String, Local> locals) {
        if (!localCollides(raw)) {
            return raw;
        }
        Set<String> active = new HashSet<>();
        locals.values().forEach(l -> active.add(l.alloyName()));
        String prefix = AlloyNames.renamePrefix(raw);
        for (int n = 1; ; n++) {
            String candidate = prefix + n;
            if (!localCollides(candidate) && !rawLocalNames.contains(candidate) && !active.contains(candidate)) {
                return candidate;
            }
        }
    }

    private static List<String> uids(List<Element> elements) {
        List<String> out = new ArrayList<>();
        for (Element e : elements) {
            if (e instanceof ClaferDecl c) {
                out.add(c.name().text());
                out.addAll(uids(c.elements()));
            }
        }
        return out;
    }

    private void collect(List<Element> elements, String parent) {
        for (Element e : elements) {
            if (e instanceof ClaferDecl c) {
                decls.put(c.name().text(), c);
                parents.put(c.name().text(), parent == null ? AlloyLtl.rootIdent : parent);
                collect(c.elements(), c.name().text());
            }
        }
    }

    private void element(Element e, IClafer parent) {
        switch (e) {
            case ClaferDecl c -> {
                String uid = c.name().text();
                IReference ref = c.ref().map(x -> new IReference(x.isSet(), target(x.target().text()), null))
                        .orElse(null);
                // a reference to a set expression: the explicit IR has a reference to the common type and
                // its constraints first in the clafer, with the reference's span; the compiler's IR has
                // the expression, whose signatures the field's type names (refType)
                List<Element> elements = new ArrayList<>(c.elements());
                if (c.ref().isPresent()) {
                    SourceSpan refSpan = c.ref().get().span();
                    while (!elements.isEmpty() && elements.get(0) instanceof Constraint k && k.origin().isEmpty()
                            && k.span().equals(refSpan)) {
                        Exp target = referenceTarget(k.exp());
                        if (target == null) {
                            throw new Unsupported("the reference constraint " + ExplicitPrinter.print(k.exp()));
                        }
                        ref = new IReference(ref.isSet(), ref.target(), conv(target, r(uid), Map.of()));
                        elements.remove(0);
                    }
                }
                IClafer ic = new IClafer(r(uid), c.isAbstract(), c.superName().map(n -> r(n.text())).orElse(null), ref,
                        interval(c.card()), interval(c.groupCard()), parent.uid);
                uidMap.put(ic.uid, ic);
                parent.elements.add(ic);
                for (Element x : elements) {
                    element(x, ic);
                }
            }
            case Constraint k -> {
                Exp x = k.origin().map(o -> List.of("final", "finalref", "finaltarget").contains(o.construct()))
                        .orElse(false) ? rootJoins(k.exp(), Set.of()) : k.exp();
                parent.elements.add(new IConstraint(true, conv(x, parent.uid, Map.of()), k.origin()));
            }
            case RootBlock b -> b.constraints().forEach(k -> element(k, parent));
            case EnumDecl en -> throw new Unsupported("an enumeration in the core");
        }
    }

    /**
     * The compiler's finality constraints name the instances of a top-level
     * clafer as {@code root.x} ({@code Finality.siblings}), which the
     * explicit IR writes as {@code x}.
     */
    private Exp rootJoins(Exp e, Set<String> locals) {
        if (e instanceof NameExp n && !locals.contains(n.name())
                && AlloyLtl.rootIdent.equals(parents.get(n.name()))) {
            return new Join(n.span(), new NameExp(n.span(), AlloyLtl.rootIdent), n);
        }
        if (e instanceof Join j) {
            return new Join(j.span(), rootJoins(j.left(), locals), j.right());
        }
        if (e instanceof Ir.FilteredAggregate a) {
            Set<String> inner = new HashSet<>(locals);
            inner.add(a.local().text());
            return new Ir.FilteredAggregate(a.span(), a.product(), a.local(), rootJoins(a.domain(), locals),
                    rootJoins(a.filter(), inner), rootJoins(a.body(), inner));
        }
        if (e instanceof Quantified q) {
            Set<String> inner = new HashSet<>(locals);
            List<Ir.Decl> ds = new ArrayList<>();
            for (Ir.Decl d : q.decls()) {
                ds.add(new Ir.Decl(d.span(), d.disjoint(), d.locals(), rootJoins(d.set(), inner)));
                d.locals().forEach(l -> inner.add(l.text()));
            }
            return new Quantified(q.span(), q.quantifier(), ds, rootJoins(q.body(), inner));
        }
        return mapChildren(e, x -> rootJoins(x, locals));
    }

    /**
     * The set expression of a reference, from the constraint that
     * {@code ToIr} writes for it ({@code Resolver.referenceConstraints}):
     * {@code this.dref in e}; for numbers {@code this.dref = 1 || ...}, and
     * {@code !(this.dref = n)} for {@code integer -- n}.
     */
    private static Exp referenceTarget(Exp e) {
        if (e instanceof Binary b && b.op() == BinaryOp.IN && isThisDref(b.operands().get(0))) {
            return b.operands().get(1);
        }
        if (e instanceof Ir.Unary u && u.op() == Ir.UnaryOp.NOT && u.arg() instanceof Binary b
                && b.op() == BinaryOp.EQ && isThisDref(b.operands().get(0))) {
            return new Binary(e.span(), BinaryOp.DIFF, List.of(new NameExp(e.span(), "integer"), b.operands().get(1)));
        }
        return values(e);
    }

    private static Exp values(Exp e) {
        if (e instanceof Binary b && b.op() == BinaryOp.EQ && isThisDref(b.operands().get(0))) {
            return b.operands().get(1);
        }
        if (e instanceof Binary b && b.op() == BinaryOp.OR && b.operands().size() == 2) {
            Exp l = values(b.operands().get(0));
            Exp r = values(b.operands().get(1));
            return l == null || r == null ? null : new Binary(e.span(), BinaryOp.UNION, List.of(l, r));
        }
        return null;
    }

    private static boolean isThisDref(Exp e) {
        return e instanceof Ir.Dref d && d.left() instanceof Ir.This;
    }

    private String target(String t) {
        return AlloyLtl.isPrimitive(t) ? t : r(t);
    }

    private static Interval interval(Card c) {
        return new Interval(c.low(), c.isUnbounded() ? -1 : c.high());
    }

    // the types, by the UIDs of the core (before renaming)
    private String original(String alloyName) {
        for (Map.Entry<String, String> e : names.entrySet()) {
            if (e.getValue().equals(alloyName)) {
                return e.getKey();
            }
        }
        return alloyName;
    }

    private IType clafer(String uid) {
        return new TClafer(List.of(uid));
    }

    /**
     * The target type of the reference of the clafer (Alloy name), declared
     * or inherited.
     */
    private IType refTarget(String alloyName) {
        String uid = original(alloyName);
        Set<String> seen = new HashSet<>();
        while (uid != null && seen.add(uid)) {
            ClaferDecl c = decls.get(uid);
            if (c == null) {
                break;
            }
            if (c.ref().isPresent()) {
                String t = c.ref().get().target().text();
                return switch (t) {
                    case "int", "integer" -> TPrim.TInteger;
                    case "string" -> TPrim.TInteger;
                    case "real", "double", "decimal" -> throw new Unsupported("a reference to " + t);
                    default -> {
                        if (BitVec.isTypeName(t)) {
                            throw new Unsupported("a reference to bitvector type " + t + "; use --backend z3");
                        }
                        yield clafer(r(t));
                    }
                };
            }
            uid = c.superName().map(Ir.Name::text).orElse(null);
        }
        throw new Unsupported("dref of " + alloyName + ", which has no reference");
    }

    private String owner(String alloyName) {
        String uid = original(alloyName);
        Set<String> seen = new HashSet<>();
        while (uid != null && seen.add(uid)) {
            ClaferDecl c = decls.get(uid);
            if (c == null) {
                break;
            }
            if (c.ref().isPresent()) {
                return r(uid);
            }
            uid = c.superName().map(Ir.Name::text).orElse(null);
        }
        return alloyName;
    }

    private String parentOf(String alloyName) {
        String p = parents.get(original(alloyName));
        return p == null || p.equals(AlloyLtl.rootIdent) ? AlloyLtl.rootIdent : r(p);
    }

    /** Set alternatives are not an inheritance chain; keep each possible navigation source. */
    private static IType unionType(IType a, IType b) {
        if (a == null || a instanceof TClafer c && c.hi().isEmpty()) return b;
        if (b == null || b instanceof TClafer c && c.hi().isEmpty()) return a;
        if (a instanceof TMap m1 && b instanceof TMap m2) {
            return new TMap(unionType(m1.so(), m2.so()), unionType(m1.ta(), m2.ta()));
        }
        Set<IType> alternatives = new LinkedHashSet<>();
        alternatives.addAll(a instanceof TUnion u ? u.alternatives() : List.of(a));
        alternatives.addAll(b instanceof TUnion u ? u.alternatives() : List.of(b));
        return alternatives.size() == 1 ? alternatives.iterator().next() : new TUnion(List.copyOf(alternatives));
    }

    private List<String> superChain(String alloyName) {
        List<String> chain = new ArrayList<>();
        String uid = original(alloyName);
        Set<String> seen = new HashSet<>();
        while (uid != null && seen.add(uid)) {
            chain.add(r(uid));
            ClaferDecl d = decls.get(uid);
            uid = d == null ? null : d.superName().map(Ir.Name::text).orElse(null);
        }
        return chain;
    }

    private IType closureDomainType(IType relType) {
        IType dom = relType instanceof TMap m ? m.so() : relType;
        IType rng = relType instanceof TMap m ? m.ta() : relType;
        List<String> all = new ArrayList<>();
        all.addAll(objectTypes(dom));
        all.addAll(objectTypes(rng));
        if (all.isEmpty()) {
            return unionType(dom, rng);
        }
        List<List<String>> chains = all.stream().map(this::superChain).toList();
        for (String candidate : chains.getFirst()) {
            if (chains.stream().allMatch(ch -> ch.contains(candidate))) {
                return clafer(candidate);
            }
        }
        return unionType(dom, rng);
    }

    private PExp aliveSetExp(IType type, Exp x, SourceSpan s) {
        List<String> types = objectTypes(type);
        PExp acc = null;
        for (String u : types) {
            acc = union(acc, new PExp(clafer(u), x, s, new IClaferId(u, true, false)));
        }
        return acc != null ? acc : new PExp(new TClafer(List.of()), x, s, new IClaferId("noclafer", true, false));
    }

    private static List<String> objectTypes(IType type) {
        if (type instanceof TUnion u) return u.alternatives().stream()
                .flatMap(t -> objectTypes(t).stream()).distinct().toList();
        if (type instanceof TClafer c) return c.hi().isEmpty() ? List.of() : List.of(c.hi().getFirst());
        throw new Unsupported("navigation from an expression of type " + type);
    }

    /** Abstract extents include concrete children whose actual parents can have different types. */
    private IType parentType(String source) {
        IType target = null;
        for (ClaferDecl candidate : decls.values()) {
            if (candidate.isAbstract()) continue;
            String uid = candidate.name().text();
            Set<String> seen = new HashSet<>();
            while (uid != null && seen.add(uid)) {
                if (r(uid).equals(source)) {
                    target = unionType(target, clafer(parentOf(r(candidate.name().text()))));
                    break;
                }
                ClaferDecl d = decls.get(uid);
                uid = d == null ? null : d.superName().map(Ir.Name::text).orElse(null);
            }
        }
        return target == null ? clafer(parentOf(source)) : target;
    }

    private static PExp union(PExp a, PExp b) {
        return a == null ? b : new PExp(unionType(a.type(), b.type()), b.pid(), b.inPos(),
                new IFunExp("++", List.of(a, b)));
    }

    /**
     * The compiler's typed expression of an explicit expression in the
     * context of a clafer (Alloy name).
     */
    private PExp conv(Exp e, String ctx, Map<String, Local> locals) {
        return conv(e, ctx, locals, false);
    }

    private PExp conv(Exp e, String ctx, Map<String, Local> locals, boolean relation) {
        try {
            return convert(e, ctx, locals, relation);
        } catch (Unsupported failure) {
            throw failure.at(e.span());
        }
    }

    private PExp convert(Exp e, String ctx, Map<String, Local> locals, boolean relation) {
        SourceSpan s = e.span();
        return switch (e) {
            case Ir.This x -> new PExp(clafer(ctx), x, s, new IClaferId(AlloyLtl.thisIdent, true, false));
            case NameExp x -> relation && !x.name().equals("root") && !AlloyLtl.isPrimitive(x.name())
                    && decls.containsKey(x.name())
                    ? childRelation(x, x.name())
                    : name(x, x.name(), locals);
            // the compiler keeps a negative number as the negation of a literal, -(1)
            case Ir.IntLit x when x.value() < 0 -> new PExp(TPrim.TInteger, x, s, new IFunExp("-",
                    List.of(new PExp(TPrim.TInteger, x, s, new IInt(-x.value())))));
            case Ir.IntLit x -> new PExp(TPrim.TInteger, x, s, new IInt(x.value()));
            case Ir.StringLit x -> {
                Integer i = strings.get(x.text());
                if (i == null) {
                    i = strings.size();
                    strings.put(x.text(), i);
                }
                yield new PExp(TPrim.TInteger, x, s, new IInt(i));
            }
            case Ir.NoClafer x -> new PExp(new TClafer(List.of()), x, s, new IClaferId("noclafer", true, false));
            case Join x -> {
                if (relation) {
                    PExp l = conv(x.left(), ctx, locals, true);
                    PExp r = conv(x.right(), ctx, locals, true);
                    IType dom = l.type() instanceof TMap m ? m.so() : l.type();
                    IType rng = r.type() instanceof TMap m ? m.ta() : r.type();
                    yield new PExp(new TMap(dom, rng), x, s, new IFunExp(".", List.of(l, r)));
                }
                PExp l = conv(x.left(), ctx, locals, false);
                if (x.right() instanceof NameExp n && decls.containsKey(n.name())) {
                    String u = r(n.name());
                    // root.x: the compiler's x is a top-level name
                    boolean top = x.left() instanceof NameExp ln && ln.name().equals(AlloyLtl.rootIdent)
                            && !locals.containsKey(ln.name());
                    PExp r = new PExp(clafer(u), n, n.span(), new IClaferId(u, top, false));
                    yield new PExp(r.type(), x, s, new IFunExp(".", List.of(l, r)));
                }
                PExp r = conv(x.right(), ctx, locals, true);
                IType outType = r.type() instanceof TMap m ? m.ta() : r.type();
                yield new PExp(outType, x, s, new IFunExp(".", List.of(l, r)));
            }
            case Ir.Dref x -> {
                PExp l = conv(x.left(), ctx, locals, false);
                yield dref(x, l);
            }
            case Ir.ParentOf x -> {
                PExp l = conv(x.left(), ctx, locals, false);
                PExp result = null;
                for (String c : objectTypes(l.type())) {
                    IType t = parentType(c);
                    // Each typed navigation is adjusted to that declaration's complete parent relation.
                    result = union(result, new PExp(t, x, s, new IFunExp(".", List.of(l.withType(clafer(c)),
                            new PExp(t, x, s, new IClaferId(AlloyLtl.parentIdent, false, false))))));
                }
                yield result == null ? l : result;
            }
            case Ir.Unary x -> {
                if (x.op() == Ir.UnaryOp.INVERSE) {
                    PExp a = conv(x.arg(), ctx, locals, true);
                    IType dom = a.type() instanceof TMap m ? m.ta() : a.type();
                    IType rng = a.type() instanceof TMap m ? m.so() : a.type();
                    yield new PExp(new TMap(dom, rng), x, s, new IFunExp("~", List.of(a)));
                }
                if (x.op() == Ir.UnaryOp.CLOSURE) {
                    PExp a = conv(x.arg(), ctx, locals, true);
                    IType common = closureDomainType(a.type());
                    yield new PExp(new TMap(common, common), x, s, new IFunExp("^", List.of(a)));
                }
                if (x.op() == Ir.UnaryOp.REFLEXIVE_CLOSURE) {
                    PExp a = conv(x.arg(), ctx, locals, true);
                    IType common = closureDomainType(a.type());
                    IType relType = new TMap(common, common);
                    PExp tc = new PExp(relType, x, s, new IFunExp("^", List.of(a)));
                    PExp alive = aliveSetExp(common, x, s);
                    PExp iden = new PExp(relType, x, s, new IClaferId("iden", true, false));
                    PExp refl = new PExp(relType, x, s, new IFunExp("<:", List.of(alive, iden)));
                    yield new PExp(relType, x, s, new IFunExp("++", List.of(refl, tc)));
                }
                PExp a = conv(x.arg(), ctx, locals, false);
                yield switch (x.op()) {
                    case NOT -> new PExp(TPrim.TBoolean, x, s, new IFunExp("!", List.of(a)));
                    case CARD -> new PExp(TPrim.TInteger, x, s, new IFunExp("#", List.of(a)));
                    case MINUS -> new PExp(TPrim.TInteger, x, s, new IFunExp("-", List.of(a)));
                    case MAX -> new PExp(TPrim.TInteger, x, s, new IFunExp("max", List.of(a)));
                    case MIN -> new PExp(TPrim.TInteger, x, s, new IFunExp("min", List.of(a)));
                    case SUM -> new PExp(TPrim.TInteger, x, s, new IFunExp("sum", List.of(dref(x, a))));
                    case PRODUCT -> throw new Unsupported("the product operator", x.span());
                    default -> throw new Unsupported("the operator " + x.op().syntax().trim());
                };
            }
            case Binary x -> binary(x, ctx, locals, relation);
            case Ir.IfThenElse x -> {
                PExp c = conv(x.condition(), ctx, locals);
                PExp a = conv(x.then(), ctx, locals);
                PExp b = conv(x.otherwise(), ctx, locals);
                IType t = unionType(a.type(), b.type());
                yield new PExp(t, x, s, new IFunExp("ifthenelse", List.of(c, a, b)));
            }
            case Ir.FilteredAggregate a -> {
                PExp domain = conv(a.domain(), ctx, locals);
                Map<String, Local> inner = new HashMap<>(locals);
                String alloyLocal = safeLocal(a.local().text(), inner);
                inner.put(a.local().text(), new Local(domain.type(), alloyLocal));
                PExp local = new PExp(domain.type(), a, s, new IClaferId(alloyLocal, false, true));
                yield new PExp(TPrim.TInteger, a, s, new IFunExp(a.product() ? "$filteredProduct" : "$filteredSum",
                        List.of(local, domain, conv(a.filter(), ctx, inner), conv(a.body(), ctx, inner))));
            }
            case Quantified x -> {
                Map<String, Local> inner = new HashMap<>(locals);
                List<IDecl> ds = new ArrayList<>();
                for (Ir.Decl d : x.decls()) {
                    PExp set = conv(d.set(), ctx, inner);
                    List<String> alloyLocals = new ArrayList<>(d.locals().size());
                    for (Ir.Name l : d.locals()) {
                        String alloyLocal = safeLocal(l.text(), inner);
                        alloyLocals.add(alloyLocal);
                        inner.put(l.text(), new Local(set.type(), alloyLocal));
                    }
                    ds.add(new IDecl(d.disjoint(), alloyLocals, set));
                }
                yield new PExp(TPrim.TBoolean, x, s, new IDeclPExp(x.quantifier(), ds, conv(x.body(), ctx, inner)));
            }
            case Ir.QuantifiedSet x -> new PExp(TPrim.TBoolean, x, s,
                    new IDeclPExp(x.quantifier(), List.of(), conv(x.set(), ctx, locals)));
            case Ir.Temporal x -> new PExp(TPrim.TBoolean, x, s, new IFunExp(x.op().keyword(),
                    x.args().stream().map(a -> conv(a, ctx, locals)).toList()));
            case Ir.DecimalLit x -> throw new Unsupported("a decimal literal", x.span());
            case Ir.DoubleLit x -> throw new Unsupported("a real or double literal", x.span());
            case Ir.BitVecLit x -> throw new Unsupported("a bitvector literal; use --backend z3", x.span());
            case Ir.Call x -> {
                if (lowering.markers.contains(x.function())) yield conv(x.args().getFirst(), ctx, locals);
                if (BitVec.isIrCall(x.function())) {
                    throw new Unsupported("the bitvector operation " + x.function() + "; use --backend z3", x.span());
                }
                if (!x.isLet()) throw new Unsupported("the function " + x.function());
                String name = ((NameExp) x.args().getFirst()).name();
                PExp value = conv(x.args().get(1), ctx, locals);
                Map<String, Local> inner = new HashMap<>(locals);
                String alloyLocal = safeLocal(name, inner);
                inner.put(name, new Local(value.type(), alloyLocal));
                PExp body = conv(x.args().get(2), ctx, inner);
                yield new PExp(body.type(), x, s, new ILet(alloyLocal, value, body));
            }
            case Ir.RelationOf x -> {
                String u = r(x.clafer().text());
                if (x.isDref()) {
                    String owner = owner(u);
                    IType target = refTarget(u);
                    PExp drefRel = new PExp(new TMap(clafer(owner), target), x, s, new IClaferId("dref", true, false));
                    if (owner.equals(u)) {
                        yield drefRel;
                    }
                    PExp dom = new PExp(clafer(u), x, s, new IClaferId(u, true, false));
                    yield new PExp(new TMap(clafer(u), target), x, s, new IFunExp("<:", List.of(dom, drefRel)));
                }
                IType par = parentType(u);
                yield new PExp(new TMap(clafer(u), par), x, s,
                        new IFunExp("$parentRel", List.of(new PExp(clafer(u), x, s, new IClaferId(u, true, false)))));
            }
            case Ir.Cast x -> throw new Unsupported("a cast");
            case Ir.Connected x -> throw new Unsupported("connected");
            case Ir.ConstantSet x -> throw new Unsupported("a constant set");
            case Ir.Anchor x -> new PExp(TPrim.TBoolean, x, s,
                    new IFunExp(x.initially() ? "initially" : "finally", List.of(conv(x.body(), ctx, locals))));
            case Ir.Pattern x -> throw new Unsupported("a pattern in the core");
            case Ir.Transition x -> throw new Unsupported("a transition in the core");
        };
    }

    private PExp childRelation(Exp x, String n) {
        String u = r(n);
        return new PExp(new TMap(parentType(u), clafer(u)), x, x.span(), new IClaferId(u, false, false));
    }

    private PExp name(Exp x, String n, Map<String, Local> locals) {
        SourceSpan s = x.span();
        if (locals.containsKey(n)) {
            Local local = locals.get(n);
            return new PExp(local.type(), x, s, new IClaferId(local.alloyName(), false, true));
        }
        return switch (n) {
            case "root" -> new PExp(clafer(AlloyLtl.rootIdent), x, s, new IClaferId(n, true, false));
            case "int", "integer" -> new PExp(TPrim.TInteger, x, s, new IClaferId(n, true, false));
            case "string" -> new PExp(TPrim.TString, x, s, new IClaferId(n, true, false));
            default -> {
                String u = r(n);
                yield new PExp(clafer(u), x, s, new IClaferId(u, true, false));
            }
        };
    }

    private PExp dref(Exp x, PExp l) {
        List<String> types = objectTypes(l.type());
        if (types.isEmpty()) {
            throw new Unsupported("dref of an expression of type " + l.type());
        }
        PExp relation = null;
        IType target = null;
        Set<String> owners = new LinkedHashSet<>();
        // Relational image distributes over the owner relations. Joining the original
        // source set retains its head identities, including captures across temporal steps.
        for (String c : types) {
            IType ta = refTarget(c);
            target = unionType(target, ta);
            // Inherited references share one field; refined references retain their own owner.
            String owner = owner(c);
            if (owners.add(owner)) relation = union(relation,
                    new PExp(new TMap(clafer(owner), ta), x, x.span(), new IClaferId("dref", true, false)));
        }
        return new PExp(target, x, x.span(), new IFunExp(".", List.of(l, relation)));
    }

    private PExp binary(Binary x, String ctx, Map<String, Local> locals, boolean relation) {
        String op = switch (x.op()) {
            case ADD -> "+";
            case SUB -> "-";
            case MUL -> "*";
            case DIV -> "/";
            case MOD -> "%";
            case AND -> "&&";
            case OR -> "||";
            case IMPLIES -> lowering.guards.contains(x) ? "$guard" : "=>";
            case IFF -> "<=>";
            case XOR -> "xor";
            case LT -> "<";
            case LE -> "<=";
            case GT -> ">";
            case GE -> ">=";
            case EQ -> "=";
            case NE -> "!=";
            case IN -> "in";
            case NOT_IN -> "not in";
            case UNION -> "++";
            case DIFF -> "--";
            case INTER -> "**";
            case DOMAIN -> "<:";
            case RANGE -> ":>";
            case DECIMAL_MUL, DECIMAL_DIV -> throw new Unsupported("a decimal operator");
        };
        List<PExp> args;
        if (x.op() == BinaryOp.DOMAIN && x.operands().size() == 2) {
            args = List.of(conv(x.operands().get(0), ctx, locals, false), conv(x.operands().get(1), ctx, locals, relation));
        } else if (x.op() == BinaryOp.RANGE && x.operands().size() == 2) {
            args = List.of(conv(x.operands().get(0), ctx, locals, relation), conv(x.operands().get(1), ctx, locals, false));
        } else {
            args = x.operands().stream().map(a -> conv(a, ctx, locals, relation)).toList();
        }
        PExp acc = args.get(0);
        for (int i = 1; i < args.size(); i++) {
            PExp b = args.get(i);
            IType t = switch (x.op()) {
                case ADD, SUB, MUL, DIV, MOD -> TPrim.TInteger;
                case UNION -> unionType(acc.type(), b.type());
                case DOMAIN -> relation ? b.type() : acc.type();
                case DIFF, INTER, RANGE -> acc.type();
                default -> TPrim.TBoolean;
            };
            acc = new PExp(t, x, x.span(), new IFunExp(op, List.of(acc, b)));
        }
        return acc;
    }
}
