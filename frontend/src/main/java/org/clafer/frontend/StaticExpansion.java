package org.clafer.frontend;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import org.clafer.frontend.ConstEval.EvalException;
import org.clafer.frontend.ConstEval.IntVal;
import org.clafer.frontend.ConstEval.TypeVal;
import org.clafer.frontend.ConstEval.Value;
import org.clafer.frontend.Syntax.*;

/**
 * Compile-time elaboration pass that lowers:
 * <ul>
 * <li>size- and type-parameterized abstract clafers ({@code abstract Word<N>},
 *     {@code abstract Grid<H, W, T>}) via demand-driven monomorphization;</li>
 * <li>fixed-length indexed clafer sequences ({@code cell[9][9] : Cell}) into
 *     static scoped clafers ({@code cell_0_0 .. cell_8_8});</li>
 * <li>static index loops ({@code for i in lo..hi}) and static conditionals
 *     ({@code if cond ... else ...});</li>
 * <li>parameterized cardinalities ({@code members -> Golfer S}, {@code 0..N});</li>
 * <li>array indexing ({@code cell[r][c]}), inclusive slices ({@code cell[r][0..8]}),
 *     wildcards ({@code cell[*][c]}), and partial/full array references
 *     ({@code cell[r]}, {@code bit}), distributing relational join ({@code .})
 *     over slices into balanced union expressions.</li>
 * </ul>
 * <p>
 * Models that use none of these constructs are returned unchanged in O(n) time.
 * Because everything lowers to plain static Clafer {@link Syntax} before
 * {@link ModelChecks}, {@link Symbols}, {@link Resolver}, and {@link ToIr},
 * all backends (Choco, Z3, Alloy) and compiler outputs inherit zero-overhead
 * static structure automatically.
 */
final class StaticExpansion {

    static final int MAX_TEMPLATE_DEPTH = 64;
    static final int MAX_EXPANSION_ELEMENTS = 100_000;

    private static final Set<String> PrimitiveTypes = Set.of(
            "int", "integer", "string", "decimal", "double", "real");

    record Result(Model model, List<Diagnostic> diagnostics) {
    }

    private StaticExpansion() {
    }

    static Result expand(Model model) {
        if (!needsExpansion(model)) {
            return new Result(model, List.of());
        }
        Expander expander = new Expander();
        Model expanded = expander.run(model);
        expander.diagnostics.sort((a, b) -> a.span().line() != b.span().line()
                ? Integer.compare(a.span().line(), b.span().line())
                : Integer.compare(a.span().column(), b.span().column()));
        return new Result(expanded, List.copyOf(expander.diagnostics));
    }

    // ------------------------------------------------------------------
    // Fast-path check
    // ------------------------------------------------------------------

    static boolean needsExpansion(Model model) {
        for (Declaration d : model.declarations()) {
            if (d instanceof Element e && needsExpansion(e)) {
                return true;
            }
        }
        return false;
    }

    private static boolean needsExpansion(Element e) {
        return switch (e) {
            case ForLoop f -> true;
            case StaticIf s -> true;
            case Clafer c -> !c.typeParams().isEmpty()
                    || !c.dimensions().isEmpty()
                    || c.groupCard().filter(g -> g instanceof NCardExp).isPresent()
                    || c.card().filter(k -> k instanceof CardExp || k instanceof NCardExp).isPresent()
                    || c.superClafer().filter(s -> needsExpansion(s.exp())).isPresent()
                    || c.reference().filter(r -> needsExpansion(r.exp())).isPresent()
                    || c.init().filter(i -> needsExpansion(i.exp())).isPresent()
                    || c.transition().filter(t -> t.arrow().guard().filter(StaticExpansion::needsExpansion).isPresent()
                            || needsExpansion(t.exp())).isPresent()
                    || c.elements().map(es -> es.elements().stream().anyMatch(StaticExpansion::needsExpansion))
                            .orElse(false);
            case ClaferUse u -> u.card().filter(k -> k instanceof CardExp || k instanceof NCardExp).isPresent()
                    || u.elements().map(es -> es.elements().stream().anyMatch(StaticExpansion::needsExpansion))
                            .orElse(false);
            case Constraint c -> c.exps().stream().anyMatch(StaticExpansion::needsExpansion);
            case Assertion a -> a.exps().stream().anyMatch(StaticExpansion::needsExpansion);
            case Goal g -> g.exps().stream().anyMatch(StaticExpansion::needsExpansion);
        };
    }

    private static boolean needsExpansion(Exp e) {
        return switch (e) {
            case IndexExp i -> true;
            case TemplateApp t -> true;
            case TransitionExp t -> needsExpansion(t.from())
                    || t.arrow().guard().filter(StaticExpansion::needsExpansion).isPresent()
                    || needsExpansion(t.to());
            case Quantified q -> needsExpansion(q.decl().exp()) || needsExpansion(q.body());
            case IfThenElse i -> needsExpansion(i.condition()) || needsExpansion(i.then())
                    || needsExpansion(i.otherwise());
            case Let l -> needsExpansion(l.value()) || needsExpansion(l.body());
            case Pattern p -> p.exps().stream().anyMatch(StaticExpansion::needsExpansion)
                    || p.scope().map(s -> s.exps().stream().anyMatch(StaticExpansion::needsExpansion)).orElse(false);
            case Anchor a -> needsExpansion(a.exp());
            case Binary b -> needsExpansion(b.left()) || needsExpansion(b.right());
            case Unary u -> needsExpansion(u.exp());
            case QuantExp q -> needsExpansion(q.exp());
            case ClaferId c -> false;
            case Literal l -> false;
        };
    }

    // ------------------------------------------------------------------
    // Elaboration state & internal model
    // ------------------------------------------------------------------

    private record InstKey(String templateName, List<String> argKeys) {
    }

    private static final class TemplateDef {
        final Clafer decl;
        final ScopeNode owner;
        final List<String> paramNames;
        final Map<String, Value> capturedEnv;
        final List<ScopeNode> monomorphs = new ArrayList<>();

        TemplateDef(Clafer decl, ScopeNode owner, List<String> paramNames, Map<String, Value> capturedEnv) {
            this.decl = decl;
            this.owner = owner;
            this.paramNames = paramNames;
            this.capturedEnv = capturedEnv;
        }
    }

    private record IndexedInfo(String baseName, int[] dims, SourceSpan span, ScopeNode prototype) {
    }

    private static final class ScopeNode {
        final ScopeNode parent; // null for root model
        final String name;
        final SourceSpan span;
        // Header fields for clafer scopes (null/empty for root)
        boolean isAbstract;
        List<TempModifier> modifiers = List.of();
        Optional<GCard> groupCard = Optional.empty();
        Ident nameIdent;
        Optional<Super> superClafer = Optional.empty();
        Optional<Reference> reference = Optional.empty();
        Optional<Card> card = Optional.empty();
        Optional<Init> init = Optional.empty();
        Optional<ClaferTransition> transition = Optional.empty();
        boolean hadElementsBlock;
        SourceSpan elementsSpan;

        // Slots hold Declaration (EnumDecl/ClaferUse/Constraint/Assertion/Goal), ScopeNode (expanded Clafer),
        // or TemplateDef (spliced monomorphs) in declaration order.
        final List<Object> slots = new ArrayList<>();
        final Map<String, TemplateDef> templates = new LinkedHashMap<>();
        final Map<String, IndexedInfo> indexed = new LinkedHashMap<>();
        final Map<String, ScopeNode> children = new LinkedHashMap<>();
        final Set<String> usedNames = new HashSet<>();
        final Map<InstKey, ScopeNode> instantiations = new LinkedHashMap<>();

        // Linked after Phase 1 for Phase 2 type/member resolution
        ScopeNode superScope;
        ScopeNode refTargetScope;

        ScopeNode(ScopeNode parent, String name, SourceSpan span) {
            this.parent = parent;
            this.name = name;
            this.span = span;
        }
    }

    private record LookupHit(ScopeNode clafer, IndexedInfo indexed) {
    }

    private record PathResult(List<Exp> exps, ScopeNode elemScope) {
    }

    private static final class Expander {
        final List<Diagnostic> diagnostics = new ArrayList<>();
        ScopeNode root;
        int templateDepth = 0;
        int expandedCount = 0;

        Model run(Model model) {
            root = new ScopeNode(null, "", model.span());
            // Phase 1: register top-level names & templates, then expand declarations
            preRegisterScope(root, model.declarations(), Map.of());
            for (Declaration d : model.declarations()) {
                expandDeclaration(d, root, Map.of());
            }
            // Link super & reference scopes across all expanded ScopeNodes for Phase 2
            linkScopes(root);
            // Phase 2: lower IndexExp, slices, wildcards, and bare indexed clafer references,
            // and materialize final Syntax.Model
            List<Declaration> out = materializeRoot(root);
            return new Model(model.span(), out);
        }

        private void countExpansion(SourceSpan span, int delta) {
            expandedCount += delta;
            if (expandedCount > MAX_EXPANSION_ELEMENTS) {
                throw new EvalException(span, "Compile-time expansion exceeded the maximum limit of "
                        + MAX_EXPANSION_ELEMENTS + " generated elements");
            }
        }

        // ------------------------------------------------------------------
        // Phase 1: Pre-registration & Structural Expansion
        // ------------------------------------------------------------------

        private void preRegisterScope(ScopeNode scope, List<? extends Declaration> decls, Map<String, Value> env) {
            for (Declaration d : decls) {
                switch (d) {
                    case EnumDecl e -> {
                        scope.usedNames.add(e.name().text());
                        for (Ident lit : e.literals()) {
                            scope.usedNames.add(lit.text());
                        }
                    }
                    case Clafer c -> {
                        if (!c.typeParams().isEmpty()) {
                            registerTemplate(c, scope, env);
                        } else if (c.dimensions().isEmpty()) {
                            scope.usedNames.add(c.name().text());
                        }
                    }
                    default -> {
                    }
                }
            }
        }

        private TemplateDef registerTemplate(Clafer c, ScopeNode scope, Map<String, Value> env) {
            String name = c.name().text();
            TemplateDef existing = scope.templates.get(name);
            if (existing != null && existing.decl == c) {
                return existing;
            }
            if (!c.isAbstract()) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Only abstract clafers can declare compile-time parameters ('" + name + "')"));
            }
            if (!c.dimensions().isEmpty()) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Parameterized abstract clafer '" + name + "' cannot also declare array dimensions"));
            }
            List<String> paramNames = new ArrayList<>();
            Set<String> seen = new HashSet<>();
            for (Ident p : c.typeParams()) {
                if (ModelChecks.KeywordIdents.contains(p.text())) {
                    diagnostics.add(new Diagnostic(p.span(),
                            "Template parameter '" + p.text() + "' cannot be a reserved keyword"));
                } else if (!seen.add(p.text())) {
                    diagnostics.add(new Diagnostic(p.span(),
                            "Duplicate template parameter '" + p.text() + "' in '" + name + "'"));
                }
                paramNames.add(p.text());
            }
            if (existing != null) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Duplicate parameterized abstract clafer '" + name + "'"));
                return existing;
            }
            TemplateDef def = new TemplateDef(c, scope, List.copyOf(paramNames), Map.copyOf(env));
            scope.templates.put(name, def);
            scope.usedNames.add(name);
            return def;
        }

        private void expandDeclaration(Declaration d, ScopeNode scope, Map<String, Value> env) {
            switch (d) {
                case EnumDecl e -> scope.slots.add(e);
                case Element e -> expandElement(e, scope, env);
            }
        }

        private void expandElement(Element e, ScopeNode scope, Map<String, Value> env) {
            try {
                switch (e) {
                    case ForLoop f -> expandFor(f, scope, env);
                    case StaticIf s -> expandStaticIf(s, scope, env);
                    case Clafer c -> expandClafer(c, scope, env);
                    case ClaferUse u -> expandClaferUse(u, scope, env);
                    case Constraint c -> {
                        countExpansion(c.span(), 1);
                        List<Exp> exps = c.exps().stream().map(x -> substExp(x, scope, env)).toList();
                        scope.slots.add(new Constraint(c.span(), exps));
                    }
                    case Assertion a -> {
                        countExpansion(a.span(), 1);
                        List<Exp> exps = a.exps().stream().map(x -> substExp(x, scope, env)).toList();
                        scope.slots.add(new Assertion(a.span(), exps));
                    }
                    case Goal g -> {
                        countExpansion(g.span(), 1);
                        List<Exp> exps = g.exps().stream().map(x -> substExp(x, scope, env)).toList();
                        scope.slots.add(new Goal(g.span(), g.kind(), exps));
                    }
                }
            } catch (EvalException ex) {
                diagnostics.add(ex.diagnostic);
            }
        }

        private void expandFor(ForLoop f, ScopeNode scope, Map<String, Value> env) {
            String varName = f.var().text();
            if (ModelChecks.KeywordIdents.contains(varName)) {
                diagnostics.add(new Diagnostic(f.var().span(),
                        "Loop variable '" + varName + "' cannot be a reserved keyword"));
                return;
            }
            long lo = ConstEval.evalInt(f.low(), env, "Loop lower bound");
            long hi = ConstEval.evalInt(f.high(), env, "Loop upper bound");
            if (lo > hi) {
                return; // empty range: 0 iterations
            }
            long count = hi - lo + 1;
            if (count < 0 || count > MAX_EXPANSION_ELEMENTS) {
                throw new EvalException(f.span(), "Loop range " + lo + ".." + hi
                        + " exceeds the maximum limit of " + MAX_EXPANSION_ELEMENTS + " iterations");
            }
            for (long v = lo; v <= hi; v++) {
                Map<String, Value> inner = new HashMap<>(env);
                inner.put(varName, new IntVal(v));
                for (Element child : f.elements().elements()) {
                    expandElement(child, scope, inner);
                }
            }
        }

        private void expandStaticIf(StaticIf s, ScopeNode scope, Map<String, Value> env) {
            boolean taken = ConstEval.evalBool(s.condition(), env);
            Elements branch = taken ? s.thenElements() : s.elseElements().orElse(null);
            if (branch != null) {
                // Pre-register any templates declared directly in the taken branch
                preRegisterScope(scope, branch.elements(), env);
                for (Element child : branch.elements()) {
                    expandElement(child, scope, env);
                }
            }
        }

        private void expandClaferUse(ClaferUse u, ScopeNode scope, Map<String, Value> env) {
            countExpansion(u.span(), 1);
            Optional<Card> card = expandCard(u.card(), env);
            if (u.elements().isEmpty()) {
                scope.slots.add(new ClaferUse(u.span(), u.name(), card, Optional.empty()));
                return;
            }
            // Expand body inside a temporary child scope to handle loops/ifs inside `A { ... }
            String baseName = u.name().path().get(u.name().path().size() - 1).text();
            ScopeNode childScope = new ScopeNode(scope, baseName, u.span());
            childScope.superClafer = Optional.of(new Super(u.name().span(), new ClaferId(u.name().span(), u.name())));
            childScope.hadElementsBlock = true;
            childScope.elementsSpan = u.elements().get().span();
            preRegisterScope(childScope, u.elements().get().elements(), env);
            for (Element el : u.elements().get().elements()) {
                expandElement(el, childScope, env);
            }
            scope.children.putIfAbsent(baseName, childScope);
            scope.slots.add(new ExpandedClaferUse(u, card, childScope));
        }

        private record ExpandedClaferUse(ClaferUse use, Optional<Card> card, ScopeNode bodyScope) {
        }

        private void expandClafer(Clafer c, ScopeNode scope, Map<String, Value> env) {
            if (!c.typeParams().isEmpty()) {
                TemplateDef def = registerTemplate(c, scope, env);
                if (!scope.slots.contains(def)) {
                    scope.slots.add(def);
                }
                return;
            }
            if (!c.dimensions().isEmpty()) {
                expandIndexedClafer(c, scope, env);
                return;
            }
            countExpansion(c.span(), 1);
            ScopeNode node = buildClaferScope(c, c.name().text(), c.name().span(), scope, env, false);
            scope.usedNames.add(node.name);
            scope.children.putIfAbsent(node.name, node);
            scope.slots.add(node);
        }

        private void expandIndexedClafer(Clafer c, ScopeNode scope, Map<String, Value> env) {
            String baseName = c.name().text();
            if (c.isAbstract()) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Abstract clafer '" + baseName + "' cannot be declared as an indexed sequence;"
                                + " nest an indexed sequence inside an abstract clafer instead"));
                return;
            }
            if (scope.indexed.containsKey(baseName)) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Duplicate indexed clafer '" + baseName + "' in the same scope"));
                return;
            }
            int[] dims = new int[c.dimensions().size()];
            long total = 1;
            for (int d = 0; d < c.dimensions().size(); d++) {
                Exp dimExp = c.dimensions().get(d);
                long size = ConstEval.evalInt(dimExp, env, "Indexed sequence size");
                if (size < 0) {
                    diagnostics.add(new Diagnostic(dimExp.span(),
                            "Indexed sequence size must be non-negative, got " + size));
                    return;
                }
                if (size > MAX_EXPANSION_ELEMENTS) {
                    throw new EvalException(dimExp.span(),
                            "Indexed sequence size " + size + " exceeds maximum limit of " + MAX_EXPANSION_ELEMENTS);
                }
                dims[d] = (int) size;
                total = total * size;
                if (total > MAX_EXPANSION_ELEMENTS) {
                    throw new EvalException(c.span(),
                            "Indexed sequence '" + baseName + "' expands to more than " + MAX_EXPANSION_ELEMENTS
                                    + " elements");
                }
            }
            if (total == 0) {
                // Build a prototype scope (not emitted) so member/type lookup still works cleanly
                ScopeNode proto = buildClaferScope(c, baseName + "_0", c.name().span(), scope, env, true);
                scope.indexed.put(baseName, new IndexedInfo(baseName, dims, c.name().span(), proto));
                return;
            }
            countExpansion(c.span(), (int) total);
            int[] indices = new int[dims.length];
            ScopeNode firstNode = null;
            for (long n = 0; n < total; n++) {
                String elemName = indexedElementName(baseName, indices);
                if (!scope.usedNames.add(elemName)) {
                    diagnostics.add(new Diagnostic(c.name().span(),
                            "Expanded element '" + elemName + "' of indexed clafer '" + baseName
                                    + "' collides with another clafer in the same scope"));
                }
                ScopeNode node = buildClaferScope(c, elemName, c.name().span(), scope, env, false);
                if (firstNode == null) {
                    firstNode = node;
                }
                scope.children.putIfAbsent(elemName, node);
                scope.slots.add(node);
                incrementTuple(indices, dims);
            }
            scope.indexed.put(baseName, new IndexedInfo(baseName, dims, c.name().span(), firstNode));
        }

        private ScopeNode buildClaferScope(Clafer c, String name, SourceSpan nameSpan, ScopeNode parentScope,
                Map<String, Value> env, boolean isPrototype) {
            ScopeNode node = new ScopeNode(parentScope, name, c.span());
            node.isAbstract = c.isAbstract();
            node.modifiers = c.modifiers();
            node.groupCard = expandGCard(c.groupCard(), env);
            node.nameIdent = new Ident(nameSpan, name);
            node.superClafer = c.superClafer().map(s -> new Super(s.span(), substExp(s.exp(), parentScope, env)));
            node.reference = c.reference().map(r -> new Reference(r.span(), r.bag(), substExp(r.exp(), parentScope, env)));
            node.card = expandCard(c.card(), env);
            node.init = c.init().map(i -> new Init(i.span(), i.how(), substExp(i.exp(), parentScope, env)));
            node.transition = c.transition().map(t -> new ClaferTransition(t.span(),
                    new TransArrow(t.arrow().span(), t.arrow().sync(),
                            t.arrow().guard().map(g -> substExp(g, node, env))),
                    substExp(t.exp(), node, env)));
            if (c.elements().isPresent()) {
                node.hadElementsBlock = true;
                node.elementsSpan = c.elements().get().span();
                if (!isPrototype) {
                    preRegisterScope(node, c.elements().get().elements(), env);
                    for (Element el : c.elements().get().elements()) {
                        expandElement(el, node, env);
                    }
                }
            }
            return node;
        }

        private Optional<GCard> expandGCard(Optional<GCard> gcard, Map<String, Value> env) {
            if (gcard.isEmpty()) {
                return Optional.empty();
            }
            GCard g = gcard.get();
            if (g instanceof NCardExp ne) {
                return Optional.of(evalNCardExp(ne, env));
            }
            return gcard;
        }

        private Optional<Card> expandCard(Optional<Card> card, Map<String, Value> env) {
            if (card.isEmpty()) {
                return Optional.empty();
            }
            Card c = card.get();
            if (c instanceof CardExp ce) {
                long v = ConstEval.evalInt(ce.exp(), env, "Cardinality");
                if (v < 0) {
                    throw new EvalException(ce.span(), "Cardinality must be non-negative, got " + v);
                }
                return Optional.of(new CardNum(ce.span(), Long.toString(v)));
            }
            if (c instanceof NCardExp ne) {
                return Optional.of(evalNCardExp(ne, env));
            }
            return card;
        }

        private NCard evalNCardExp(NCardExp ne, Map<String, Value> env) {
            long lo = ConstEval.evalInt(ne.low(), env, "Cardinality lower bound");
            if (lo < 0) {
                throw new EvalException(ne.low().span(), "Cardinality lower bound must be non-negative, got " + lo);
            }
            if (ne.high().isEmpty()) {
                return new NCard(ne.span(), Long.toString(lo), Optional.empty());
            }
            long hi = ConstEval.evalInt(ne.high().get(), env, "Cardinality upper bound");
            if (hi < 0) {
                throw new EvalException(ne.high().get().span(),
                        "Cardinality upper bound must be non-negative, got " + hi);
            }
            if (lo > hi) {
                throw new EvalException(ne.span(),
                        "Cardinality lower bound " + lo + " exceeds upper bound " + hi);
            }
            return new NCard(ne.span(), Long.toString(lo), Optional.of(Long.toString(hi)));
        }

        // ------------------------------------------------------------------
        // Phase 1: Expression Env Substitution & Template Monomorphization
        // ------------------------------------------------------------------

        private Exp substExp(Exp exp, ScopeNode scope, Map<String, Value> env) {
            return switch (exp) {
                case ClaferId id -> {
                    if (id.name().path().size() == 1) {
                        String text = id.name().path().get(0).text();
                        Value bound = env.get(text);
                        if (bound != null) {
                            yield switch (bound) {
                                case IntVal iv -> ConstEval.toSyntaxInt(id.span(), iv.value());
                                case TypeVal tv -> withSpan(tv.exp(), id.span());
                            };
                        }
                        // Check if user wrote a parameterized template name without <...>
                        TemplateDef uninst = lookupTemplateLexical(scope, text);
                        if (uninst != null && lookupRegularLexical(scope, text) == null) {
                            diagnostics.add(new Diagnostic(id.span(),
                                    "Parameterized abstract clafer '" + text + "' requires "
                                            + uninst.paramNames.size() + " argument(s) in '<...>'"));
                        }
                    }
                    yield id;
                }
                case TemplateApp app -> instantiateTemplateApp(app, scope, env, null);
                case Binary b when b.op() == BinaryOp.Join -> {
                    Exp left = substExp(b.left(), scope, env);
                    // Right of '.' can be a member name (must NOT substitute bare param name),
                    // OR a nested template application like Outer<4>.Inner<2>
                    if (b.right() instanceof TemplateApp rightApp) {
                        ScopeNode leftScope = resolveStaticTargetScope(left, scope);
                        Exp right = instantiateTemplateApp(rightApp, scope, env, leftScope);
                        yield new Binary(b.span(), BinaryOp.Join, left, right);
                    }
                    if (b.right() instanceof ClaferId) {
                        yield new Binary(b.span(), BinaryOp.Join, left, b.right());
                    }
                    yield new Binary(b.span(), BinaryOp.Join, left, substExp(b.right(), scope, env));
                }
                case IndexExp ix -> {
                    Exp target = substExp(ix.target(), scope, env);
                    IndexArg arg = switch (ix.arg()) {
                        case IndexAll a -> a;
                        case IndexSingle s -> new IndexSingle(s.span(), substExp(s.index(), scope, env));
                        case IndexRange r -> new IndexRange(r.span(),
                                substExp(r.low(), scope, env), substExp(r.high(), scope, env));
                    };
                    yield new IndexExp(ix.span(), target, arg);
                }
                case Quantified q -> {
                    Exp dom = substExp(q.decl().exp(), scope, env);
                    Map<String, Value> inner = new HashMap<>(env);
                    for (Ident local : q.decl().locals()) {
                        inner.remove(local.text());
                    }
                    Exp body = substExp(q.body(), scope, inner);
                    yield new Quantified(q.span(), q.quant(), q.disj(),
                            new Decl(q.decl().span(), q.decl().locals(), dom), body);
                }
                case Let l -> {
                    Exp val = substExp(l.value(), scope, env);
                    Map<String, Value> inner = new HashMap<>(env);
                    inner.remove(l.local().text());
                    Exp body = substExp(l.body(), scope, inner);
                    yield new Let(l.span(), l.local(), val, body);
                }
                case TransitionExp t -> new TransitionExp(t.span(), substExp(t.from(), scope, env),
                        new TransArrow(t.arrow().span(), t.arrow().sync(),
                                t.arrow().guard().map(g -> substExp(g, scope, env))),
                        substExp(t.to(), scope, env));
                case IfThenElse i -> new IfThenElse(i.span(), substExp(i.condition(), scope, env),
                        substExp(i.then(), scope, env), substExp(i.otherwise(), scope, env));
                case Pattern p -> new Pattern(p.span(), p.kind(),
                        p.exps().stream().map(x -> substExp(x, scope, env)).toList(),
                        p.scope().map(s -> new PatternScope(s.span(), s.kind(),
                                s.exps().stream().map(x -> substExp(x, scope, env)).toList())));
                case Anchor a -> new Anchor(a.span(), a.initially(), substExp(a.exp(), scope, env));
                case Binary b -> new Binary(b.span(), b.op(),
                        substExp(b.left(), scope, env), substExp(b.right(), scope, env));
                case Unary u -> new Unary(u.span(), u.op(), substExp(u.exp(), scope, env));
                case QuantExp q -> new QuantExp(q.span(), q.quant(), substExp(q.exp(), scope, env));
                case Literal l -> l;
            };
        }

        private Exp instantiateTemplateApp(TemplateApp app, ScopeNode callScope, Map<String, Value> env,
                ScopeNode explicitOwner) {
            String name = app.name().path().get(app.name().path().size() - 1).text();
            TemplateDef def = explicitOwner != null
                    ? lookupTemplateOnScope(explicitOwner, name, Collections.newSetFromMap(new IdentityHashMap<>()))
                    : lookupTemplateLexical(callScope, name);
            if (def == null) {
                throw new EvalException(app.span(),
                        "'" + name + "' is not a parameterized abstract clafer");
            }
            if (app.args().size() != def.paramNames.size()) {
                throw new EvalException(app.span(),
                        "Parameterized abstract clafer '" + name + "' expects " + def.paramNames.size()
                                + " argument(s), got " + app.args().size());
            }
            List<Value> evalArgs = new ArrayList<>();
            List<String> argKeys = new ArrayList<>();
            for (Exp argExp : app.args()) {
                Optional<Long> intVal = ConstEval.tryEvalIntArg(argExp, env);
                if (intVal.isPresent()) {
                    long v = intVal.get();
                    evalArgs.add(new IntVal(v));
                    argKeys.add(v < 0 ? "m" + Long.toUnsignedString(-v) : Long.toString(v));
                } else {
                    Exp expandedArg = substExp(argExp, callScope, env);
                    String canonical = canonicalTypeKey(expandedArg);
                    evalArgs.add(new TypeVal(expandedArg, canonical));
                    argKeys.add(canonical);
                }
            }
            InstKey key = new InstKey(name, List.copyOf(argKeys));
            ScopeNode owner = def.owner;
            ScopeNode existing = owner.instantiations.get(key);
            if (existing != null) {
                return claferIdAt(app.name().span(), existing.name);
            }
            if (templateDepth >= MAX_TEMPLATE_DEPTH) {
                throw new EvalException(app.span(),
                        "Template instantiation depth limit (" + MAX_TEMPLATE_DEPTH
                                + ") exceeded while instantiating '" + name + "<" + String.join(", ", argKeys) + ">'");
            }
            String mangled = allocateMangledName(owner, name, argKeys);
            countExpansion(app.span(), 1);

            // Memoize BEFORE expanding body so self-referential templates like `next -> Node<N> ?` terminate cleanly
            ScopeNode instNode = new ScopeNode(owner, mangled, def.decl.span());
            instNode.isAbstract = true;
            instNode.modifiers = def.decl.modifiers();
            instNode.nameIdent = new Ident(def.decl.name().span(), mangled);
            owner.instantiations.put(key, instNode);
            owner.children.put(mangled, instNode);
            def.monomorphs.add(instNode);

            Map<String, Value> instEnv = new HashMap<>(def.capturedEnv);
            for (int i = 0; i < def.paramNames.size(); i++) {
                instEnv.put(def.paramNames.get(i), evalArgs.get(i));
            }
            templateDepth++;
            try {
                Clafer c = def.decl;
                instNode.groupCard = expandGCard(c.groupCard(), instEnv);
                instNode.superClafer = c.superClafer()
                        .map(s -> new Super(s.span(), substExp(s.exp(), owner, instEnv)));
                instNode.reference = c.reference()
                        .map(r -> new Reference(r.span(), r.bag(), substExp(r.exp(), owner, instEnv)));
                instNode.card = expandCard(c.card(), instEnv);
                instNode.init = c.init()
                        .map(i -> new Init(i.span(), i.how(), substExp(i.exp(), owner, instEnv)));
                instNode.transition = c.transition().map(t -> new ClaferTransition(t.span(),
                        new TransArrow(t.arrow().span(), t.arrow().sync(),
                                t.arrow().guard().map(g -> substExp(g, instNode, instEnv))),
                        substExp(t.exp(), instNode, instEnv)));
                if (c.elements().isPresent()) {
                    instNode.hadElementsBlock = true;
                    instNode.elementsSpan = c.elements().get().span();
                    preRegisterScope(instNode, c.elements().get().elements(), instEnv);
                    for (Element el : c.elements().get().elements()) {
                        expandElement(el, instNode, instEnv);
                    }
                }
            } finally {
                templateDepth--;
            }
            return claferIdAt(app.name().span(), mangled);
        }

        private static String allocateMangledName(ScopeNode owner, String base, List<String> argKeys) {
            StringBuilder sb = new StringBuilder(base);
            for (String key : argKeys) {
                sb.append('_').append(sanitizeIdentPart(key));
            }
            String candidate = sb.toString();
            if (owner.usedNames.add(candidate)) {
                return candidate;
            }
            for (int suffix = 1; ; suffix++) {
                String alt = candidate + "_" + suffix;
                if (owner.usedNames.add(alt)) {
                    return alt;
                }
            }
        }

        private static String sanitizeIdentPart(String raw) {
            StringBuilder sb = new StringBuilder();
            for (int i = 0; i < raw.length(); i++) {
                char ch = raw.charAt(i);
                if ((ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z') || (ch >= '0' && ch <= '9')) {
                    sb.append(ch);
                } else if (ch == '_') {
                    // Avoid generating '__' which triggers Clafer's UID warning
                    if (sb.length() > 0 && sb.charAt(sb.length() - 1) != '_') {
                        sb.append('_');
                    }
                } else if (sb.length() > 0 && sb.charAt(sb.length() - 1) != '_') {
                    sb.append('_');
                }
            }
            while (sb.length() > 0 && sb.charAt(sb.length() - 1) == '_') {
                sb.setLength(sb.length() - 1);
            }
            return sb.isEmpty() ? "T" : sb.toString();
        }

        private static String canonicalTypeKey(Exp exp) {
            return switch (exp) {
                case ClaferId id -> id.name().path().get(id.name().path().size() - 1).text();
                case Binary b when b.op() == BinaryOp.Join ->
                        canonicalTypeKey(b.left()) + "_" + canonicalTypeKey(b.right());
                default -> sanitizeIdentPart(SyntaxPrinter.print(exp).trim());
            };
        }

        private ScopeNode resolveStaticTargetScope(Exp exp, ScopeNode fromScope) {
            if (exp instanceof ClaferId id) {
                String text = id.name().path().get(id.name().path().size() - 1).text();
                for (ScopeNode s = fromScope; s != null; s = s.parent) {
                    ScopeNode found = s.children.get(text);
                    if (found != null) {
                        return found;
                    }
                }
                return null;
            }
            if (exp instanceof Binary b && b.op() == BinaryOp.Join && b.right() instanceof ClaferId rightId) {
                ScopeNode left = resolveStaticTargetScope(b.left(), fromScope);
                if (left == null) {
                    return null;
                }
                return left.children.get(rightId.name().path().get(rightId.name().path().size() - 1).text());
            }
            return null;
        }

        private TemplateDef lookupTemplateOnScope(ScopeNode scope, String name, Set<ScopeNode> visited) {
            if (scope == null || !visited.add(scope)) {
                return null;
            }
            TemplateDef def = scope.templates.get(name);
            if (def != null) {
                return def;
            }
            if (scope.superClafer.isPresent()) {
                ScopeNode sup = resolveStaticTargetScope(scope.superClafer.get().exp(),
                        scope.parent != null ? scope.parent : root);
                if (sup != null) {
                    return lookupTemplateOnScope(sup, name, visited);
                }
            }
            return null;
        }

        private TemplateDef lookupTemplateLexical(ScopeNode from, String name) {
            for (ScopeNode s = from; s != null; s = s.parent) {
                TemplateDef def = lookupTemplateOnScope(s, name, Collections.newSetFromMap(new IdentityHashMap<>()));
                if (def != null) {
                    return def;
                }
            }
            return null;
        }

        private ScopeNode lookupRegularLexical(ScopeNode from, String name) {
            for (ScopeNode s = from; s != null; s = s.parent) {
                ScopeNode c = s.children.get(name);
                if (c != null) {
                    return c;
                }
            }
            return null;
        }

        // ------------------------------------------------------------------
        // Phase 2: Scope Linking & Index / Slice Lowering
        // ------------------------------------------------------------------

        private void linkScopes(ScopeNode scope) {
            for (ScopeNode child : scope.children.values()) {
                linkHeader(child);
                linkScopes(child);
            }
            for (IndexedInfo info : scope.indexed.values()) {
                if (info.prototype() != null && !scope.children.containsValue(info.prototype())) {
                    linkHeader(info.prototype());
                    linkScopes(info.prototype());
                }
            }
            for (Object slot : scope.slots) {
                if (slot instanceof ExpandedClaferUse ecu) {
                    linkHeader(ecu.bodyScope());
                    linkScopes(ecu.bodyScope());
                }
            }
        }

        private void linkHeader(ScopeNode node) {
            if (node.superClafer.isPresent()) {
                node.superScope = resolveScopePath(node.superClafer.get().exp(), node.parent);
            }
            if (node.reference.isPresent()) {
                node.refTargetScope = resolveScopePath(node.reference.get().exp(), node.parent);
            }
        }

        private ScopeNode resolveScopePath(Exp exp, ScopeNode from) {
            List<String> segs = new ArrayList<>();
            if (!extractPath(exp, segs) || segs.isEmpty()) {
                return null;
            }
            String first = segs.get(0);
            if (PrimitiveTypes.contains(first)) {
                return null;
            }
            ScopeNode cur = null;
            // Lexical search upward, checking own children and inherited children
            for (ScopeNode s = from; s != null && cur == null; s = s.parent) {
                cur = lookupChildInScope(s, first, new HashSet<>());
            }
            if (cur == null) {
                cur = root.children.get(first);
            }
            for (int i = 1; i < segs.size() && cur != null; i++) {
                cur = lookupChildInScope(cur, segs.get(i), new HashSet<>());
            }
            return cur;
        }

        private static boolean extractPath(Exp exp, List<String> out) {
            if (exp instanceof ClaferId id) {
                out.add(id.name().path().get(id.name().path().size() - 1).text());
                return true;
            }
            if (exp instanceof Binary b && b.op() == BinaryOp.Join) {
                return extractPath(b.left(), out) && extractPath(b.right(), out);
            }
            return false;
        }

        private ScopeNode lookupChildInScope(ScopeNode scope, String name, Set<ScopeNode> visited) {
            if (scope == null || !visited.add(scope)) {
                return null;
            }
            ScopeNode direct = scope.children.get(name);
            if (direct != null) {
                return direct;
            }
            if (scope.superScope != null) {
                ScopeNode inherited = lookupChildInScope(scope.superScope, name, visited);
                if (inherited != null) {
                    return inherited;
                }
            }
            return null;
        }

        private LookupHit lookupMember(ScopeNode owner, String name) {
            if (owner == null) {
                return null;
            }
            LookupHit hit = lookupMemberHierarchy(owner, name, Collections.newSetFromMap(new IdentityHashMap<>()));
            if (hit != null) {
                return hit;
            }
            // Follow reference target chain (Clafer resolves target children after own/inherited children)
            ScopeNode refTarget = findRefTarget(owner, Collections.newSetFromMap(new IdentityHashMap<>()));
            if (refTarget != null) {
                return lookupMember(refTarget, name);
            }
            return null;
        }

        private LookupHit lookupMemberHierarchy(ScopeNode owner, String name, Set<ScopeNode> visited) {
            for (ScopeNode cur = owner; cur != null && visited.add(cur); cur = cur.superScope) {
                IndexedInfo idx = cur.indexed.get(name);
                if (idx != null) {
                    return new LookupHit(null, idx);
                }
                ScopeNode child = cur.children.get(name);
                if (child != null) {
                    return new LookupHit(child, null);
                }
            }
            return null;
        }

        private ScopeNode findRefTarget(ScopeNode owner, Set<ScopeNode> visited) {
            for (ScopeNode cur = owner; cur != null && visited.add(cur); cur = cur.superScope) {
                if (cur.refTargetScope != null) {
                    return cur.refTargetScope;
                }
            }
            return null;
        }

        private LookupHit lookupLexical(ScopeNode ctx, String name) {
            for (ScopeNode cur = ctx; cur != null; cur = cur.parent) {
                LookupHit hit = lookupMember(cur, name);
                if (hit != null) {
                    return hit;
                }
            }
            return null;
        }

        private List<Declaration> materializeRoot(ScopeNode rootScope) {
            List<Declaration> out = new ArrayList<>();
            for (Object slot : rootScope.slots) {
                materializeSlot(slot, rootScope, out);
            }
            return out;
        }

        private void materializeSlot(Object slot, ScopeNode ctx, List<? super Element> out) {
            switch (slot) {
                case EnumDecl e -> {
                    @SuppressWarnings("unchecked")
                    List<Declaration> decls = (List<Declaration>) out;
                    decls.add(e);
                }
                case TemplateDef td -> {
                    for (ScopeNode mono : td.monomorphs) {
                        out.add(materializeClafer(mono));
                    }
                }
                case ScopeNode child -> out.add(materializeClafer(child));
                case ExpandedClaferUse ecu -> {
                    List<Element> body = new ArrayList<>();
                    for (Object s : ecu.bodyScope().slots) {
                        materializeSlot(s, ecu.bodyScope(), body);
                    }
                    out.add(new ClaferUse(ecu.use().span(), ecu.use().name(), ecu.card(),
                            Optional.of(new Elements(ecu.bodyScope().elementsSpan, body))));
                }
                case ClaferUse u -> out.add(u);
                case Constraint c -> out.add(new Constraint(c.span(),
                        c.exps().stream().map(x -> lowerExp(x, ctx, Map.of())).toList()));
                case Assertion a -> out.add(new Assertion(a.span(),
                        a.exps().stream().map(x -> lowerExp(x, ctx, Map.of())).toList()));
                case Goal g -> out.add(new Goal(g.span(), g.kind(),
                        g.exps().stream().map(x -> lowerExp(x, ctx, Map.of())).toList()));
                default -> throw new IllegalStateException("Unexpected slot: " + slot);
            }
        }

        private Clafer materializeClafer(ScopeNode node) {
            ScopeNode headerCtx = node.parent != null ? node.parent : root;
            Optional<Reference> ref = node.reference.map(r -> new Reference(r.span(), r.bag(),
                    lowerExp(r.exp(), headerCtx, Map.of())));
            Optional<Init> init = node.init.map(i -> new Init(i.span(), i.how(),
                    lowerExp(i.exp(), headerCtx, Map.of())));
            Optional<ClaferTransition> trans = node.transition.map(t -> new ClaferTransition(t.span(),
                    new TransArrow(t.arrow().span(), t.arrow().sync(),
                            t.arrow().guard().map(g -> lowerExp(g, node, Map.of()))),
                    lowerExp(t.exp(), node, Map.of())));
            Optional<Elements> elements = Optional.empty();
            if (node.hadElementsBlock || !node.slots.isEmpty()) {
                List<Element> els = new ArrayList<>();
                for (Object slot : node.slots) {
                    materializeSlot(slot, node, els);
                }
                SourceSpan elSpan = node.elementsSpan != null ? node.elementsSpan : node.span;
                elements = Optional.of(new Elements(elSpan, els));
            }
            return new Clafer(node.span, node.isAbstract, node.modifiers, node.groupCard, node.nameIdent,
                    List.of(), List.of(), node.superClafer, ref, node.card, init, trans, elements);
        }

        private Exp lowerExp(Exp exp, ScopeNode ctx, Map<String, Optional<ScopeNode>> locals) {
            try {
                return collapsePath(lowerPath(exp, ctx, locals), exp.span());
            } catch (EvalException ex) {
                diagnostics.add(ex.diagnostic);
                return exp;
            }
        }

        private PathResult lowerPath(Exp exp, ScopeNode ctx, Map<String, Optional<ScopeNode>> locals) {
            if (exp instanceof IndexExp) {
                return lowerIndexChain(exp, ctx, locals);
            }
            if (exp instanceof Binary b && b.op() == BinaryOp.Join) {
                return lowerJoin(b, ctx, locals);
            }
            if (exp instanceof ClaferId id) {
                return lowerBareIdent(id, ctx, locals);
            }
            return switch (exp) {
                case Quantified q -> {
                    PathResult dom = lowerPath(q.decl().exp(), ctx, locals);
                    Exp domExp = collapsePath(dom, q.decl().exp().span());
                    Map<String, Optional<ScopeNode>> inner = new HashMap<>(locals);
                    Optional<ScopeNode> localType = Optional.ofNullable(dom.elemScope());
                    for (Ident local : q.decl().locals()) {
                        inner.put(local.text(), localType);
                    }
                    Exp body = lowerExp(q.body(), ctx, inner);
                    yield new PathResult(List.of(new Quantified(q.span(), q.quant(), q.disj(),
                            new Decl(q.decl().span(), q.decl().locals(), domExp), body)), null);
                }
                case Let l -> {
                    PathResult val = lowerPath(l.value(), ctx, locals);
                    Exp valExp = collapsePath(val, l.value().span());
                    Map<String, Optional<ScopeNode>> inner = new HashMap<>(locals);
                    inner.put(l.local().text(), Optional.ofNullable(val.elemScope()));
                    PathResult body = lowerPath(l.body(), ctx, inner);
                    yield new PathResult(List.of(new Let(l.span(), l.local(), valExp,
                            collapsePath(body, l.body().span()))), body.elemScope());
                }
                case TransitionExp t -> new PathResult(List.of(new TransitionExp(t.span(),
                        lowerExp(t.from(), ctx, locals),
                        new TransArrow(t.arrow().span(), t.arrow().sync(),
                                t.arrow().guard().map(g -> lowerExp(g, ctx, locals))),
                        lowerExp(t.to(), ctx, locals))), null);
                case IfThenElse i -> {
                    Exp cond = lowerExp(i.condition(), ctx, locals);
                    PathResult th = lowerPath(i.then(), ctx, locals);
                    PathResult el = lowerPath(i.otherwise(), ctx, locals);
                    yield new PathResult(List.of(new IfThenElse(i.span(), cond,
                            collapsePath(th, i.then().span()), collapsePath(el, i.otherwise().span()))),
                            commonScope(th.elemScope(), el.elemScope()));
                }
                case Pattern p -> new PathResult(List.of(new Pattern(p.span(), p.kind(),
                        p.exps().stream().map(x -> lowerExp(x, ctx, locals)).toList(),
                        p.scope().map(s -> new PatternScope(s.span(), s.kind(),
                                s.exps().stream().map(x -> lowerExp(x, ctx, locals)).toList())))), null);
                case Anchor a -> new PathResult(List.of(
                        new Anchor(a.span(), a.initially(), lowerExp(a.exp(), ctx, locals))), null);
                case Binary b -> {
                    PathResult l = lowerPath(b.left(), ctx, locals);
                    PathResult r = lowerPath(b.right(), ctx, locals);
                    ScopeNode inferred = (b.op() == BinaryOp.Union || b.op() == BinaryOp.UnionCom
                            || b.op() == BinaryOp.Difference || b.op() == BinaryOp.Intersection)
                            ? commonScope(l.elemScope(), r.elemScope()) : null;
                    yield new PathResult(List.of(new Binary(b.span(), b.op(), collapsePath(l, b.left().span()),
                            collapsePath(r, b.right().span()))), inferred);
                }
                case Unary u -> new PathResult(List.of(
                        new Unary(u.span(), u.op(), lowerExp(u.exp(), ctx, locals))), null);
                case QuantExp q -> new PathResult(List.of(
                        new QuantExp(q.span(), q.quant(), lowerExp(q.exp(), ctx, locals))), null);
                case Literal l -> new PathResult(List.of(l), null);
                case TemplateApp t -> {
                    diagnostics.add(new Diagnostic(t.span(), "Unresolved template application"));
                    yield new PathResult(List.of(t), null);
                }
                default -> throw new IllegalStateException();
            };
        }

        private static ScopeNode commonScope(ScopeNode a, ScopeNode b) {
            if (a == null) {
                return b;
            }
            if (b == null || a == b) {
                return a;
            }
            Set<ScopeNode> ancA = Collections.newSetFromMap(new IdentityHashMap<>());
            for (ScopeNode cur = a; cur != null && ancA.add(cur); cur = cur.superScope) {
                // collect
            }
            for (ScopeNode cur = b; cur != null; cur = cur.superScope) {
                if (ancA.contains(cur)) {
                    return cur;
                }
            }
            return a;
        }

        private PathResult lowerBareIdent(ClaferId id, ScopeNode ctx, Map<String, Optional<ScopeNode>> locals) {
            String text = id.name().path().get(id.name().path().size() - 1).text();
            if (id.name().path().size() == 1) {
                if (text.equals("this")) {
                    return new PathResult(List.of(id), ctx);
                }
                if (text.equals("parent")) {
                    return new PathResult(List.of(id), ctx != null ? ctx.parent : null);
                }
                if (text.equals("dref")) {
                    return new PathResult(List.of(id), ctx != null
                            ? findRefTarget(ctx, Collections.newSetFromMap(new IdentityHashMap<>())) : null);
                }
                if (text.equals("root") || text.equals("noclafer") || PrimitiveTypes.contains(text)) {
                    return new PathResult(List.of(id), null);
                }
                if (locals.containsKey(text)) {
                    return new PathResult(List.of(id), locals.get(text).orElse(null));
                }
            }
            LookupHit hit = lookupLexical(ctx, text);
            if (hit == null) {
                return new PathResult(List.of(id), null);
            }
            if (hit.indexed() != null) {
                IndexedInfo info = hit.indexed();
                List<String> names = expandSliceNames(info, List.of(), id.span());
                List<Exp> exps = new ArrayList<>(names.size());
                for (String n : names) {
                    exps.add(claferIdAt(id.span(), n));
                }
                return new PathResult(exps, info.prototype());
            }
            return new PathResult(List.of(id), hit.clafer());
        }

        private PathResult lowerJoin(Binary join, ScopeNode ctx, Map<String, Optional<ScopeNode>> locals) {
            PathResult left = lowerPath(join.left(), ctx, locals);
            if (join.right() instanceof ClaferId rightId) {
                String member = rightId.name().path().get(rightId.name().path().size() - 1).text();
                if (member.equals("dref")) {
                    ScopeNode nextScope = left.elemScope() != null
                            ? findRefTarget(left.elemScope(), Collections.newSetFromMap(new IdentityHashMap<>()))
                            : null;
                    if (left.exps().isEmpty()) {
                        return new PathResult(List.of(), nextScope);
                    }
                    List<Exp> out = new ArrayList<>(left.exps().size());
                    for (Exp l : left.exps()) {
                        out.add(new Binary(join.span(), BinaryOp.Join, l, rightId));
                    }
                    return new PathResult(out, nextScope);
                }
                if (member.equals("parent")) {
                    ScopeNode nextScope = left.elemScope() != null ? left.elemScope().parent : null;
                    if (left.exps().isEmpty()) {
                        return new PathResult(List.of(), nextScope);
                    }
                    List<Exp> out = new ArrayList<>(left.exps().size());
                    for (Exp l : left.exps()) {
                        out.add(new Binary(join.span(), BinaryOp.Join, l, rightId));
                    }
                    return new PathResult(out, nextScope);
                }
                LookupHit hit = left.elemScope() != null ? lookupMember(left.elemScope(), member) : null;
                if (hit != null && hit.indexed() != null) {
                    IndexedInfo info = hit.indexed();
                    if (left.exps().isEmpty()) {
                        return new PathResult(List.of(), info.prototype());
                    }
                    List<String> names = expandSliceNames(info, List.of(), rightId.span());
                    List<Exp> out = new ArrayList<>(left.exps().size() * names.size());
                    for (Exp l : left.exps()) {
                        for (String n : names) {
                            out.add(new Binary(join.span(), BinaryOp.Join, l, claferIdAt(rightId.span(), n)));
                        }
                    }
                    return new PathResult(out, info.prototype());
                }
                ScopeNode nextScope = hit != null ? hit.clafer() : null;
                if (left.exps().isEmpty()) {
                    return new PathResult(List.of(), nextScope);
                }
                List<Exp> out = new ArrayList<>(left.exps().size());
                for (Exp l : left.exps()) {
                    out.add(new Binary(join.span(), BinaryOp.Join, l, rightId));
                }
                return new PathResult(out, nextScope);
            }
            PathResult right = lowerPath(join.right(), ctx, locals);
            Exp lExp = collapsePath(left, join.left().span());
            Exp rExp = collapsePath(right, join.right().span());
            return new PathResult(List.of(new Binary(join.span(), BinaryOp.Join, lExp, rExp)), right.elemScope());
        }

        private PathResult lowerIndexChain(Exp exp, ScopeNode ctx, Map<String, Optional<ScopeNode>> locals) {
            List<IndexArg> args = new ArrayList<>();
            Exp base = exp;
            while (base instanceof IndexExp ix) {
                args.add(ix.arg());
                base = ix.target();
            }
            Collections.reverse(args);

            if (base instanceof ClaferId id) {
                String name = id.name().path().get(id.name().path().size() - 1).text();
                if (id.name().path().size() == 1 && locals.containsKey(name)) {
                    throw new EvalException(exp.span(), "'" + name + "' is a local variable, not an indexed clafer");
                }
                LookupHit hit = lookupLexical(ctx, name);
                if (hit == null || hit.indexed() == null) {
                    throw new EvalException(id.span(), "'" + name + "' is not an indexed clafer");
                }
                IndexedInfo info = hit.indexed();
                List<String> names = expandSliceNames(info, args, exp.span());
                List<Exp> out = new ArrayList<>(names.size());
                for (String n : names) {
                    out.add(claferIdAt(id.span(), n));
                }
                return new PathResult(out, info.prototype());
            }

            if (base instanceof Binary join && join.op() == BinaryOp.Join && join.right() instanceof ClaferId rightId) {
                String member = rightId.name().path().get(rightId.name().path().size() - 1).text();
                PathResult recv = lowerPath(join.left(), ctx, locals);
                if (recv.elemScope() != null) {
                    LookupHit hit = lookupMember(recv.elemScope(), member);
                    if (hit == null || hit.indexed() == null) {
                        throw new EvalException(rightId.span(),
                                "'" + member + "' in '" + recv.elemScope().name + "' is not an indexed clafer");
                    }
                    IndexedInfo info = hit.indexed();
                    if (recv.exps().isEmpty()) {
                        return new PathResult(List.of(), info.prototype());
                    }
                    List<String> names = expandSliceNames(info, args, exp.span());
                    List<Exp> out = new ArrayList<>(recv.exps().size() * names.size());
                    for (Exp r : recv.exps()) {
                        for (String n : names) {
                            out.add(new Binary(exp.span(), BinaryOp.Join, r, claferIdAt(rightId.span(), n)));
                        }
                    }
                    return new PathResult(out, info.prototype());
                }
                // Fallback when receiver scope could not be statically resolved (e.g., complex expression):
                // expand explicit indices/ranges without wildcard '*'
                List<String> names = expandUncheckedNames(member, args, exp.span());
                if (recv.exps().isEmpty()) {
                    return new PathResult(List.of(), null);
                }
                List<Exp> out = new ArrayList<>(recv.exps().size() * names.size());
                for (Exp r : recv.exps()) {
                    for (String n : names) {
                        out.add(new Binary(exp.span(), BinaryOp.Join, r, claferIdAt(rightId.span(), n)));
                    }
                }
                return new PathResult(out, null);
            }

            throw new EvalException(exp.span(), "Only indexed clafers can be subscripted with '[...]'");
        }

        private List<String> expandSliceNames(IndexedInfo info, List<IndexArg> args, SourceSpan span) {
            int[] dims = info.dims();
            if (args.size() > dims.length) {
                throw new EvalException(span, "Too many indices for indexed clafer '" + info.baseName()
                        + "': expected at most " + dims.length + ", got " + args.size());
            }
            List<int[]> ranges = new ArrayList<>(dims.length);
            long total = 1;
            for (int d = 0; d < dims.length; d++) {
                int size = dims[d];
                int lo;
                int hi;
                if (d >= args.size() || args.get(d) instanceof IndexAll) {
                    lo = 0;
                    hi = size - 1;
                } else if (args.get(d) instanceof IndexSingle single) {
                    long idx = ConstEval.evalInt(single.index(), Map.of(), "Array index");
                    if (idx < 0 || idx >= size) {
                        throw new EvalException(single.span(), "Index " + idx + " is out of bounds for indexed clafer '"
                                + info.baseName() + "' (dimension " + d + " has size " + size + ")");
                    }
                    lo = (int) idx;
                    hi = (int) idx;
                } else {
                    IndexRange r = (IndexRange) args.get(d);
                    long rLo = ConstEval.evalInt(r.low(), Map.of(), "Slice lower bound");
                    long rHi = ConstEval.evalInt(r.high(), Map.of(), "Slice upper bound");
                    if (rLo > rHi) {
                        return List.of(); // empty slice
                    }
                    if (rLo < 0 || rHi >= size) {
                        throw new EvalException(r.span(), "Slice " + rLo + ".." + rHi
                                + " is out of bounds for indexed clafer '" + info.baseName()
                                + "' (dimension " + d + " has size " + size + ")");
                    }
                    lo = (int) rLo;
                    hi = (int) rHi;
                }
                if (lo > hi) {
                    return List.of();
                }
                ranges.add(new int[]{lo, hi});
                total *= (hi - lo + 1L);
                if (total > MAX_EXPANSION_ELEMENTS) {
                    throw new EvalException(span, "Slice over '" + info.baseName() + "' exceeds maximum limit of "
                            + MAX_EXPANSION_ELEMENTS + " elements");
                }
            }
            List<String> out = new ArrayList<>((int) total);
            buildTupleNames(info.baseName(), ranges, 0, new int[dims.length], out);
            return out;
        }

        private List<String> expandUncheckedNames(String baseName, List<IndexArg> args, SourceSpan span) {
            List<int[]> ranges = new ArrayList<>(args.size());
            long total = 1;
            for (IndexArg arg : args) {
                if (arg instanceof IndexAll) {
                    throw new EvalException(arg.span(),
                            "Cannot determine dimension size for wildcard '*' on '" + baseName + "'");
                }
                if (arg instanceof IndexSingle single) {
                    long idx = ConstEval.evalInt(single.index(), Map.of(), "Array index");
                    if (idx < 0 || idx > Integer.MAX_VALUE) {
                        throw new EvalException(single.span(), "Index must be non-negative, got " + idx);
                    }
                    ranges.add(new int[]{(int) idx, (int) idx});
                } else {
                    IndexRange r = (IndexRange) arg;
                    long rLo = ConstEval.evalInt(r.low(), Map.of(), "Slice lower bound");
                    long rHi = ConstEval.evalInt(r.high(), Map.of(), "Slice upper bound");
                    if (rLo > rHi) {
                        return List.of();
                    }
                    if (rLo < 0 || rHi > Integer.MAX_VALUE) {
                        throw new EvalException(r.span(), "Slice bounds must be non-negative, got " + rLo + ".." + rHi);
                    }
                    ranges.add(new int[]{(int) rLo, (int) rHi});
                    total *= (rHi - rLo + 1L);
                    if (total > MAX_EXPANSION_ELEMENTS) {
                        throw new EvalException(span, "Slice exceeds maximum limit of " + MAX_EXPANSION_ELEMENTS);
                    }
                }
            }
            List<String> out = new ArrayList<>((int) total);
            buildTupleNames(baseName, ranges, 0, new int[ranges.size()], out);
            return out;
        }

        private static void buildTupleNames(String baseName, List<int[]> ranges, int depth, int[] cur,
                List<String> out) {
            if (depth == ranges.size()) {
                out.add(indexedElementName(baseName, cur));
                return;
            }
            int lo = ranges.get(depth)[0];
            int hi = ranges.get(depth)[1];
            for (int i = lo; i <= hi; i++) {
                cur[depth] = i;
                buildTupleNames(baseName, ranges, depth + 1, cur, out);
            }
        }

        private static String indexedElementName(String baseName, int[] indices) {
            StringBuilder sb = new StringBuilder(baseName);
            for (int idx : indices) {
                sb.append('_').append(idx);
            }
            return sb.toString();
        }

        private static void incrementTuple(int[] indices, int[] dims) {
            for (int d = dims.length - 1; d >= 0; d--) {
                indices[d]++;
                if (indices[d] < dims[d]) {
                    return;
                }
                indices[d] = 0;
            }
        }

        private static Exp collapsePath(PathResult result, SourceSpan span) {
            List<Exp> exps = result.exps();
            if (exps.isEmpty()) {
                return claferIdAt(span, "noclafer");
            }
            return balancedUnion(exps, 0, exps.size(), span);
        }

        /**
         * Builds a balanced binary tree of {@code ++} unions (O(log N) depth)
         * to prevent JVM stack overflow on large grid/buffer slices.
         */
        private static Exp balancedUnion(List<Exp> exps, int from, int to, SourceSpan span) {
            int len = to - from;
            if (len == 1) {
                return exps.get(from);
            }
            int mid = from + len / 2;
            Exp left = balancedUnion(exps, from, mid, span);
            Exp right = balancedUnion(exps, mid, to, span);
            return new Binary(span, BinaryOp.Union, left, right);
        }

        private static ClaferId claferIdAt(SourceSpan span, String name) {
            return new ClaferId(span, new Name(span, List.of(new Ident(span, name))));
        }

        private static Exp withSpan(Exp exp, SourceSpan span) {
            return switch (exp) {
                case ClaferId id -> new ClaferId(span, new Name(span,
                        id.name().path().stream().map(p -> new Ident(span, p.text())).toList()));
                case Binary b -> new Binary(span, b.op(), withSpan(b.left(), span), withSpan(b.right(), span));
                default -> exp;
            };
        }
    }
}
