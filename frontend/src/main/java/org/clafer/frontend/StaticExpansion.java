package org.clafer.frontend;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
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

    private record IndexedInfo(String baseName, int[] dims, SourceSpan span, ScopeNode owner, ScopeNode prototype) {
    }

    private record PendingClafer(Clafer decl, Map<String, Value> env) {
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
        final Map<String, PendingClafer> pendingClafers = new LinkedHashMap<>();
        final Set<String> usedNames = new HashSet<>();
        final Set<String> reservedNames = new HashSet<>();
        final Set<String> indexedElementNames = new HashSet<>();
        final Map<InstKey, ScopeNode> instantiations = new LinkedHashMap<>();

        // Lazily linked during Phase 2 with cycle guards so declaration order never matters
        ScopeNode superScope;
        boolean superLinked;
        boolean superLinking;
        ScopeNode refTargetScope;
        boolean refLinked;
        boolean refLinking;
        IndexedInfo indexedOrigin;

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
        final Map<Clafer, ScopeNode> preExpanded = new IdentityHashMap<>();
        final Set<Clafer> expandingClafers = Collections.newSetFromMap(new IdentityHashMap<>());
        final Set<String> nestedDeclaredNames = new HashSet<>();
        ScopeNode root;
        int templateDepth = 0;
        int expandedCount = 0;

        Model run(Model model) {
            root = new ScopeNode(null, "", model.span());
            collectNestedDeclaredNames(model.declarations(), false);
            // Phase 1: register top-level names & templates, then expand declarations
            preRegisterScope(root, model.declarations(), Map.of());
            for (Declaration d : model.declarations()) {
                expandDeclaration(d, root, Map.of());
            }
            // Phase 2: check inherited-scope name collisions, lazily link super/reference
            // scopes, lower IndexExp/slices/wildcards and bare indexed clafer references,
            // and materialize final Syntax.Model
            checkInheritedCollisions(root);
            List<Declaration> out = materializeRoot(root);
            return new Model(model.span(), out);
        }

        private void collectNestedDeclaredNames(List<? extends Declaration> decls, boolean nested) {
            for (Declaration d : decls) {
                switch (d) {
                    case Clafer c -> {
                        if (nested && c.typeParams().isEmpty() && c.dimensions().isEmpty()) {
                            nestedDeclaredNames.add(c.name().text());
                        }
                        c.elements().ifPresent(es -> collectNestedDeclaredNames(es.elements(), true));
                    }
                    case ClaferUse u -> {
                        if (nested) {
                            nestedDeclaredNames.add(u.name().path().get(u.name().path().size() - 1).text());
                        }
                        u.elements().ifPresent(es -> collectNestedDeclaredNames(es.elements(), true));
                    }
                    case ForLoop f -> collectNestedDeclaredNames(f.elements().elements(), nested);
                    case StaticIf s -> {
                        collectNestedDeclaredNames(s.thenElements().elements(), nested);
                        s.elseElements().ifPresent(el -> collectNestedDeclaredNames(el.elements(), nested));
                    }
                    default -> {
                    }
                }
            }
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
                            scope.pendingClafers.putIfAbsent(c.name().text(), new PendingClafer(c, env));
                        }
                    }
                    case ClaferUse u -> {
                        Name useName = u.name();
                        if (useName.path().size() == 1) {
                            Value bound = env.get(useName.path().get(0).text());
                            if (bound instanceof TypeVal tv && tv.exp() instanceof ClaferId cid) {
                                scope.usedNames.add(cid.name().path().get(cid.name().path().size() - 1).text());
                            } else if (bound == null) {
                                scope.usedNames.add(useName.path().get(0).text());
                            }
                        } else {
                            scope.usedNames.add(useName.path().get(useName.path().size() - 1).text());
                        }
                    }
                    case ForLoop f -> reserveElementNames(scope, f.elements().elements());
                    case StaticIf s -> reserveConditionalNames(scope, s);
                    default -> {
                    }
                }
            }
        }

        private void reserveConditionalNames(ScopeNode scope, StaticIf s) {
            reserveElementNames(scope, s.thenElements().elements());
            s.elseElements().ifPresent(el -> reserveElementNames(scope, el.elements()));
        }

        private void reserveElementNames(ScopeNode scope, List<Element> elements) {
            for (Element el : elements) {
                if (el instanceof Clafer c && c.typeParams().isEmpty() && c.dimensions().isEmpty()) {
                    scope.reservedNames.add(c.name().text());
                } else if (el instanceof ClaferUse u) {
                    scope.reservedNames.add(u.name().path().get(u.name().path().size() - 1).text());
                } else if (el instanceof ForLoop f) {
                    reserveElementNames(scope, f.elements().elements());
                } else if (el instanceof StaticIf nested) {
                    reserveConditionalNames(scope, nested);
                }
            }
        }

        private TemplateDef registerTemplate(Clafer c, ScopeNode scope, Map<String, Value> env) {
            String name = c.name().text();
            TemplateDef existing = scope.templates.get(name);
            if (existing != null && existing.decl == c) {
                return existing;
            }
            if (ModelChecks.KeywordIdents.contains(name)) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Parameterized abstract clafer '" + name + "' cannot be named after a reserved keyword"));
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
            // Overflow-safe check: hi - lo + 1 > MAX_EXPANSION_ELEMENTS iff hi - MAX_EXPANSION_ELEMENTS >= lo
            if (hi >= Long.MIN_VALUE + MAX_EXPANSION_ELEMENTS && hi - MAX_EXPANSION_ELEMENTS >= lo) {
                throw new EvalException(f.span(), "Loop range " + lo + ".." + hi
                        + " exceeds the maximum limit of " + MAX_EXPANSION_ELEMENTS + " iterations");
            }
            for (long v = lo; ; v++) {
                countExpansion(f.span(), 1);
                Map<String, Value> inner = new HashMap<>(env);
                inner.put(varName, new IntVal(v));
                for (Element child : f.elements().elements()) {
                    expandElement(child, scope, inner);
                }
                if (v == hi) {
                    break;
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
            Name useName = u.name();
            if (useName.path().size() == 1) {
                String raw = useName.path().get(0).text();
                Value bound = env.get(raw);
                if (bound instanceof IntVal iv) {
                    throw new EvalException(useName.span(),
                            "Clafer use '`" + raw + "' requires a clafer type, not integer " + iv.value());
                }
                if (bound instanceof TypeVal tv) {
                    if (tv.exp() instanceof ClaferId cid) {
                        SourceSpan nameSpan = useName.span();
                        useName = new Name(nameSpan,
                                cid.name().path().stream().map(p -> new Ident(nameSpan, p.text())).toList());
                    } else {
                        throw new EvalException(useName.span(),
                                "Clafer use '`" + raw + "' requires a single clafer name, got '"
                                        + tv.canonicalKey() + "'");
                    }
                }
            }
            Optional<Card> card = expandCard(u.card(), env);
            String baseName = useName.path().get(useName.path().size() - 1).text();
            scope.usedNames.add(baseName);
            ScopeNode childScope = new ScopeNode(scope, baseName, u.span());
            childScope.superClafer = Optional.of(new Super(useName.span(), new ClaferId(useName.span(), useName)));
            scope.children.putIfAbsent(baseName, childScope);
            if (u.elements().isEmpty()) {
                scope.slots.add(new ClaferUse(u.span(), useName, card, Optional.empty()));
                return;
            }
            // Expand body inside a child scope to handle loops/ifs inside `A { ... }
            childScope.hadElementsBlock = true;
            childScope.elementsSpan = u.elements().get().span();
            preRegisterScope(childScope, u.elements().get().elements(), env);
            for (Element el : u.elements().get().elements()) {
                expandElement(el, childScope, env);
            }
            ClaferUse updated = new ClaferUse(u.span(), useName, card, u.elements());
            scope.slots.add(new ExpandedClaferUse(updated, card, childScope));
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
            ScopeNode already = preExpanded.remove(c);
            if (already != null) {
                scope.slots.add(already);
                return;
            }
            if (scope.indexed.containsKey(c.name().text())) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Clafer '" + c.name().text() + "' collides with indexed clafer of the same name in the same scope"));
            }
            countExpansion(c.span(), 1);
            scope.pendingClafers.remove(c.name().text());
            ScopeNode node = buildClaferScope(c, c.name().text(), c.name().span(), scope, env, false);
            scope.usedNames.add(node.name);
            scope.children.putIfAbsent(node.name, node);
            scope.slots.add(node);
        }

        private ScopeNode expandPendingClafer(PendingClafer pc, ScopeNode scope) {
            Clafer c = pc.decl();
            String name = c.name().text();
            ScopeNode existing = scope.children.get(name);
            if (existing != null) {
                return existing;
            }
            if (!expandingClafers.add(c)) {
                return scope.children.get(name);
            }
            try {
                countExpansion(c.span(), 1);
                ScopeNode node = new ScopeNode(scope, name, c.span());
                node.nameIdent = new Ident(c.name().span(), name);
                scope.usedNames.add(name);
                scope.children.putIfAbsent(name, node);
                preExpanded.put(c, node);
                try {
                    populateClaferScope(node, c, name, c.name().span(), scope, pc.env(), false);
                } catch (EvalException ex) {
                    diagnostics.add(ex.diagnostic);
                }
                return node;
            } finally {
                expandingClafers.remove(c);
            }
        }

        private void expandIndexedClafer(Clafer c, ScopeNode scope, Map<String, Value> env) {
            String baseName = c.name().text();
            if (ModelChecks.KeywordIdents.contains(baseName)) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Indexed clafer '" + baseName + "' cannot be named after a reserved keyword"));
                return;
            }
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
            if (!scope.usedNames.add(baseName)) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Indexed clafer '" + baseName + "' collides with another declaration of the same name in the same scope"));
                return;
            }
            int[] dims = new int[c.dimensions().size()];
            boolean hasZero = false;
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
                if (size == 0) {
                    hasZero = true;
                }
            }
            long total = hasZero ? 0 : 1;
            if (!hasZero) {
                for (int size : dims) {
                    total = total * size;
                    if (total > MAX_EXPANSION_ELEMENTS) {
                        throw new EvalException(c.span(),
                                "Indexed sequence '" + baseName + "' expands to more than " + MAX_EXPANSION_ELEMENTS
                                        + " elements");
                    }
                }
            }
            if (total == 0) {
                // Build a structural prototype scope (not emitted) so member/bounds lookup works cleanly
                ScopeNode proto = buildClaferScope(c, baseName + "_0", c.name().span(), scope, env, true);
                scope.indexed.put(baseName, new IndexedInfo(baseName, dims, c.name().span(), scope, proto));
                return;
            }
            countExpansion(c.span(), (int) total);
            int[] indices = new int[dims.length];
            ScopeNode firstNode = null;
            List<ScopeNode> emittedNodes = new ArrayList<>((int) total);
            for (long n = 0; n < total; n++) {
                String elemName = indexedElementName(baseName, indices);
                if (!scope.usedNames.add(elemName)) {
                    diagnostics.add(new Diagnostic(c.name().span(),
                            "Expanded element '" + elemName + "' of indexed clafer '" + baseName
                                    + "' collides with another clafer in the same scope"));
                }
                scope.indexedElementNames.add(elemName);
                ScopeNode node = buildClaferScope(c, elemName, c.name().span(), scope, env, false);
                if (firstNode == null) {
                    firstNode = node;
                }
                emittedNodes.add(node);
                scope.children.putIfAbsent(elemName, node);
                scope.slots.add(node);
                incrementTuple(indices, dims);
            }
            IndexedInfo info = new IndexedInfo(baseName, dims, c.name().span(), scope, firstNode);
            for (ScopeNode emitted : emittedNodes) {
                emitted.indexedOrigin = info;
            }
            scope.indexed.put(baseName, info);
        }

        private ScopeNode buildClaferScope(Clafer c, String name, SourceSpan nameSpan, ScopeNode parentScope,
                Map<String, Value> env, boolean isPrototype) {
            ScopeNode node = new ScopeNode(parentScope, name, c.span());
            if (!isPrototype) {
                parentScope.children.putIfAbsent(name, node);
            }
            populateClaferScope(node, c, name, nameSpan, parentScope, env, isPrototype);
            return node;
        }

        private void populateClaferScope(ScopeNode node, Clafer c, String name, SourceSpan nameSpan,
                ScopeNode parentScope, Map<String, Value> env, boolean isPrototype) {
            node.isAbstract = c.isAbstract();
            node.modifiers = c.modifiers();
            node.nameIdent = new Ident(nameSpan, name);
            node.groupCard = expandGCard(c.groupCard(), env);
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
                } else {
                    expandPrototypeStructure(node, c.elements().get().elements(), env);
                }
            }
        }

        private void expandPrototypeStructure(ScopeNode proto, List<Element> elements, Map<String, Value> env) {
            preRegisterScope(proto, elements, env);
            for (Element el : elements) {
                try {
                    switch (el) {
                        case Clafer child -> {
                            if (!child.typeParams().isEmpty()) {
                                registerTemplate(child, proto, env);
                            } else if (!child.dimensions().isEmpty()) {
                                expandIndexedPrototype(child, proto, env);
                            } else {
                                ScopeNode n = buildClaferScope(child, child.name().text(), child.name().span(),
                                        proto, env, true);
                                proto.children.putIfAbsent(n.name, n);
                            }
                        }
                        case StaticIf s -> {
                            boolean taken = ConstEval.evalBool(s.condition(), env);
                            Elements branch = taken ? s.thenElements() : s.elseElements().orElse(null);
                            if (branch != null) {
                                expandPrototypeStructure(proto, branch.elements(), env);
                            }
                        }
                        case ClaferUse u -> {
                            Name useName = u.name();
                            if (useName.path().size() == 1) {
                                Value bound = env.get(useName.path().get(0).text());
                                if (bound instanceof TypeVal tv && tv.exp() instanceof ClaferId cid) {
                                    SourceSpan nameSpan = useName.span();
                                    useName = new Name(nameSpan,
                                            cid.name().path().stream().map(p -> new Ident(nameSpan, p.text())).toList());
                                }
                            }
                            String baseName = useName.path().get(useName.path().size() - 1).text();
                            ScopeNode childScope = new ScopeNode(proto, baseName, u.span());
                            childScope.superClafer = Optional.of(new Super(useName.span(),
                                    new ClaferId(useName.span(), useName)));
                            proto.children.putIfAbsent(baseName, childScope);
                            if (u.elements().isPresent()) {
                                expandPrototypeStructure(childScope, u.elements().get().elements(), env);
                            }
                        }
                        default -> {
                        }
                    }
                } catch (EvalException ex) {
                    diagnostics.add(ex.diagnostic);
                }
            }
        }

        private void expandIndexedPrototype(Clafer c, ScopeNode proto, Map<String, Value> env) {
            String baseName = c.name().text();
            int[] dims = new int[c.dimensions().size()];
            for (int d = 0; d < c.dimensions().size(); d++) {
                long size = ConstEval.evalInt(c.dimensions().get(d), env, "Indexed sequence size");
                if (size < 0 || size > MAX_EXPANSION_ELEMENTS) {
                    return;
                }
                dims[d] = (int) size;
            }
            ScopeNode childProto = buildClaferScope(c, baseName + "_0", c.name().span(), proto, env, true);
            proto.indexed.put(baseName, new IndexedInfo(baseName, dims, c.name().span(), proto, childProto));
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
            List<String> keyParts = new ArrayList<>();
            List<String> mangledParts = new ArrayList<>();
            for (Exp argExp : app.args()) {
                Optional<Long> intVal = ConstEval.tryEvalIntArg(argExp, env);
                if (intVal.isPresent()) {
                    long v = intVal.get();
                    evalArgs.add(new IntVal(v));
                    keyParts.add("I:" + v);
                    mangledParts.add(v < 0 ? "m" + Long.toUnsignedString(-v) : Long.toString(v));
                } else {
                    Exp selected = ConstEval.resolveStaticIfArg(argExp, env);
                    Exp expandedArg = substExp(selected, callScope, env);
                    String display = SyntaxPrinter.print(expandedArg).trim();
                    evalArgs.add(new TypeVal(expandedArg, display));
                    keyParts.add("T:" + display);
                    mangledParts.add(mangledTypePart(expandedArg));
                }
            }
            InstKey key = new InstKey(name, List.copyOf(keyParts));
            ScopeNode owner = def.owner;
            ScopeNode existing = owner.instantiations.get(key);
            if (existing != null) {
                return monomorphRef(app.name().span(), owner, existing.name, callScope, explicitOwner);
            }
            if (templateDepth >= MAX_TEMPLATE_DEPTH) {
                throw new EvalException(app.span(),
                        "Template instantiation depth limit (" + MAX_TEMPLATE_DEPTH
                                + ") exceeded while instantiating '" + name + "<" + String.join(", ", mangledParts) + ">'");
            }
            String mangled = allocateMangledName(owner, name, mangledParts, callScope);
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
                instNode.groupCard = expandGCard(c.groupCard(), def.capturedEnv);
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
            return monomorphRef(app.name().span(), owner, mangled, callScope, explicitOwner);
        }

        private String allocateMangledName(ScopeNode owner, String base, List<String> mangledParts,
                ScopeNode callScope) {
            Set<String> blocked = new HashSet<>(owner.reservedNames);
            collectInheritedNames(owner, blocked);
            collectCallScopeBlockedNames(callScope, owner, blocked);
            if (owner == root) {
                blocked.addAll(nestedDeclaredNames);
            }
            StringBuilder sb = new StringBuilder(base);
            for (String part : mangledParts) {
                if (!sb.isEmpty() && sb.charAt(sb.length() - 1) != '_') {
                    sb.append('_');
                }
                sb.append(sanitizeIdentPart(part));
            }
            String candidate = sb.toString();
            if (!blocked.contains(candidate) && owner.usedNames.add(candidate)) {
                return candidate;
            }
            String sep = (!candidate.isEmpty() && candidate.charAt(candidate.length() - 1) == '_') ? "" : "_";
            for (int suffix = 1; ; suffix++) {
                String alt = candidate + sep + suffix;
                if (!blocked.contains(alt) && owner.usedNames.add(alt)) {
                    return alt;
                }
            }
        }

        private void collectInheritedNames(ScopeNode scope, Set<String> out) {
            if (scope == null || scope.superClafer.isEmpty()) {
                return;
            }
            Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
            visited.add(scope);
            ScopeNode cur = resolveStaticTargetScope(scope.superClafer.get().exp(),
                    scope.parent != null ? scope.parent : root);
            while (cur != null && visited.add(cur)) {
                out.addAll(cur.usedNames);
                out.addAll(cur.reservedNames);
                out.addAll(cur.children.keySet());
                out.addAll(cur.templates.keySet());
                cur = cur.superClafer.isPresent()
                        ? resolveStaticTargetScope(cur.superClafer.get().exp(),
                                cur.parent != null ? cur.parent : root)
                        : null;
            }
        }

        private void collectCallScopeBlockedNames(ScopeNode callScope, ScopeNode owner, Set<String> out) {
            for (ScopeNode s = callScope; s != null && s != owner; s = s.parent) {
                out.addAll(s.usedNames);
                out.addAll(s.reservedNames);
                out.addAll(s.children.keySet());
                if (s.superClafer.isPresent()) {
                    Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
                    visited.add(s);
                    ScopeNode sup = resolveStaticTargetScope(s.superClafer.get().exp(),
                            s.parent != null ? s.parent : root);
                    while (sup != null && sup != owner && visited.add(sup)) {
                        out.addAll(sup.usedNames);
                        out.addAll(sup.reservedNames);
                        out.addAll(sup.children.keySet());
                        sup = sup.superClafer.isPresent()
                                ? resolveStaticTargetScope(sup.superClafer.get().exp(),
                                        sup.parent != null ? sup.parent : root)
                                : null;
                    }
                }
            }
        }

        private boolean isShadowedBetween(ScopeNode callScope, ScopeNode owner, String name) {
            for (ScopeNode s = callScope; s != null && s != owner; s = s.parent) {
                if (s.usedNames.contains(name) || s.reservedNames.contains(name) || s.children.containsKey(name)) {
                    return true;
                }
                if (s.superClafer.isPresent()) {
                    Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
                    visited.add(s);
                    ScopeNode sup = resolveStaticTargetScope(s.superClafer.get().exp(),
                            s.parent != null ? s.parent : root);
                    while (sup != null && sup != owner && visited.add(sup)) {
                        if (sup.usedNames.contains(name) || sup.reservedNames.contains(name)
                                || sup.children.containsKey(name)) {
                            return true;
                        }
                        sup = sup.superClafer.isPresent()
                                ? resolveStaticTargetScope(sup.superClafer.get().exp(),
                                        sup.parent != null ? sup.parent : root)
                                : null;
                    }
                }
            }
            return false;
        }

        private Exp monomorphRef(SourceSpan span, ScopeNode owner, String mangled, ScopeNode callScope,
                ScopeNode explicitOwner) {
            if (explicitOwner != null || owner == root || !isShadowedBetween(callScope, owner, mangled)) {
                return claferIdAt(span, mangled);
            }
            return qualifiedClaferIdAt(span, owner, mangled);
        }

        private Exp qualifiedClaferIdAt(SourceSpan span, ScopeNode owner, String member) {
            List<String> chain = new ArrayList<>();
            for (ScopeNode cur = owner; cur != null && cur != root; cur = cur.parent) {
                chain.add(cur.name);
            }
            if (chain.isEmpty()) {
                return claferIdAt(span, member);
            }
            Collections.reverse(chain);
            Exp acc = claferIdAt(span, chain.get(0));
            for (int i = 1; i < chain.size(); i++) {
                acc = new Binary(span, BinaryOp.Join, acc, claferIdAt(span, chain.get(i)));
            }
            return new Binary(span, BinaryOp.Join, acc, claferIdAt(span, member));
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

        private static String mangledTypePart(Exp exp) {
            return switch (exp) {
                case ClaferId id -> id.name().path().get(id.name().path().size() - 1).text();
                case Binary b when b.op() == BinaryOp.Join ->
                        mangledTypePart(b.left()) + "_" + mangledTypePart(b.right());
                default -> sanitizeIdentPart(SyntaxPrinter.print(exp).trim());
            };
        }

        private ScopeNode resolveStaticTargetScope(Exp exp, ScopeNode fromScope) {
            if (exp instanceof IndexExp) {
                List<IndexArg> args = new ArrayList<>();
                Exp base = exp;
                while (base instanceof IndexExp ix) {
                    args.add(ix.arg());
                    base = ix.target();
                }
                Collections.reverse(args);
                if (base instanceof ClaferId id) {
                    String text = id.name().path().get(id.name().path().size() - 1).text();
                    for (ScopeNode s = fromScope; s != null; s = s.parent) {
                        ScopeNode elem = resolveStaticIndexedScope(s, text, args,
                                Collections.newSetFromMap(new IdentityHashMap<>()));
                        if (elem != null) {
                            return elem;
                        }
                    }
                    return null;
                }
                if (base instanceof Binary b && b.op() == BinaryOp.Join && b.right() instanceof ClaferId rightId) {
                    ScopeNode left = resolveStaticTargetScope(b.left(), fromScope);
                    if (left == null) {
                        return null;
                    }
                    String text = rightId.name().path().get(rightId.name().path().size() - 1).text();
                    return resolveStaticIndexedScope(left, text, args,
                            Collections.newSetFromMap(new IdentityHashMap<>()));
                }
                return null;
            }
            if (exp instanceof ClaferId id) {
                String text = id.name().path().get(id.name().path().size() - 1).text();
                for (ScopeNode s = fromScope; s != null; s = s.parent) {
                    ScopeNode found = lookupStaticChild(s, text, Collections.newSetFromMap(new IdentityHashMap<>()));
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
                return lookupStaticChild(left,
                        rightId.name().path().get(rightId.name().path().size() - 1).text(),
                        Collections.newSetFromMap(new IdentityHashMap<>()));
            }
            return null;
        }

        private ScopeNode resolveStaticIndexedScope(ScopeNode scope, String baseName, List<IndexArg> args,
                Set<ScopeNode> visited) {
            if (scope == null || !visited.add(scope)) {
                return null;
            }
            IndexedInfo info = scope.indexed.get(baseName);
            if (info != null) {
                if (args.size() == info.dims().length) {
                    int[] indices = new int[args.size()];
                    boolean exact = true;
                    for (int i = 0; i < args.size(); i++) {
                        if (args.get(i) instanceof IndexSingle single) {
                            try {
                                long idx = ConstEval.evalInt(single.index(), Map.of(), "Array index");
                                if (idx < 0 || idx >= info.dims()[i]) {
                                    exact = false;
                                    break;
                                }
                                indices[i] = (int) idx;
                            } catch (EvalException ex) {
                                exact = false;
                                break;
                            }
                        } else {
                            exact = false;
                            break;
                        }
                    }
                    if (exact) {
                        ScopeNode elem = scope.children.get(indexedElementName(baseName, indices));
                        if (elem != null) {
                            return elem;
                        }
                    }
                }
                return info.prototype();
            }
            if (scope.superClafer.isPresent()) {
                ScopeNode sup = resolveStaticTargetScope(scope.superClafer.get().exp(),
                        scope.parent != null ? scope.parent : root);
                if (sup != null) {
                    return resolveStaticIndexedScope(sup, baseName, args, visited);
                }
            }
            return null;
        }

        private ScopeNode lookupStaticChild(ScopeNode scope, String name, Set<ScopeNode> visited) {
            if (scope == null || !visited.add(scope)) {
                return null;
            }
            ScopeNode direct = scope.children.get(name);
            if (direct != null) {
                return direct;
            }
            PendingClafer pc = scope.pendingClafers.remove(name);
            if (pc != null) {
                return expandPendingClafer(pc, scope);
            }
            if (scope.superClafer.isPresent()) {
                ScopeNode sup = resolveStaticTargetScope(scope.superClafer.get().exp(),
                        scope.parent != null ? scope.parent : root);
                if (sup != null) {
                    return lookupStaticChild(sup, name, visited);
                }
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

        private TemplateDef lookupTemplateOnScopePhase2(ScopeNode scope, String name, Set<ScopeNode> visited) {
            for (ScopeNode cur = scope; cur != null && visited.add(cur); cur = superScopeOf(cur)) {
                TemplateDef def = cur.templates.get(name);
                if (def != null) {
                    return def;
                }
            }
            return null;
        }

        private TemplateDef lookupTemplateLexicalPhase2(ScopeNode from, String name) {
            for (ScopeNode s = from; s != null; s = s.parent) {
                TemplateDef def = lookupTemplateOnScopePhase2(s, name,
                        Collections.newSetFromMap(new IdentityHashMap<>()));
                if (def != null) {
                    return def;
                }
            }
            return null;
        }

        // ------------------------------------------------------------------
        // Phase 2: Inherited Collision Hygiene, Lazy Scope Linking & Lowering
        // ------------------------------------------------------------------

        private void checkInheritedCollisions(ScopeNode scope) {
            if (scope.superClafer.isPresent()) {
                Map<String, String> inheritedOwner = new HashMap<>();
                Map<String, String> inheritedIndexedElemOwner = new HashMap<>();
                Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
                visited.add(scope);
                for (ScopeNode sup = superScopeOf(scope); sup != null && visited.add(sup); sup = superScopeOf(sup)) {
                    for (String childName : sup.children.keySet()) {
                        inheritedOwner.putIfAbsent(childName, sup.name);
                    }
                    for (String elemName : sup.indexedElementNames) {
                        inheritedIndexedElemOwner.putIfAbsent(elemName, sup.name);
                    }
                }
                if (!inheritedOwner.isEmpty()) {
                    for (IndexedInfo info : scope.indexed.values()) {
                        int[] dims = info.dims();
                        long total = 1;
                        for (int d : dims) {
                            total *= d;
                        }
                        if (total == 0) {
                            continue;
                        }
                        int[] indices = new int[dims.length];
                        for (long n = 0; n < total; n++) {
                            String elemName = indexedElementName(info.baseName(), indices);
                            String supName = inheritedOwner.get(elemName);
                            if (supName != null) {
                                diagnostics.add(new Diagnostic(info.span(),
                                        "Expanded element '" + elemName + "' of indexed clafer '" + info.baseName()
                                                + "' collides with inherited clafer in '" + supName + "'"));
                                break;
                            }
                            incrementTuple(indices, dims);
                        }
                    }
                }
                if (!inheritedIndexedElemOwner.isEmpty()) {
                    for (Object slot : scope.slots) {
                        if (slot instanceof ScopeNode child && !scope.indexedElementNames.contains(child.name)) {
                            String supName = inheritedIndexedElemOwner.get(child.name);
                            if (supName != null) {
                                diagnostics.add(new Diagnostic(child.nameIdent != null ? child.nameIdent.span() : child.span,
                                        "Clafer '" + child.name + "' collides with expanded element of inherited"
                                                + " indexed clafer in '" + supName + "'"));
                            }
                        } else if (slot instanceof ClaferUse u) {
                            String useName = u.name().path().get(u.name().path().size() - 1).text();
                            String supName = inheritedIndexedElemOwner.get(useName);
                            if (supName != null) {
                                diagnostics.add(new Diagnostic(u.name().span(),
                                        "Clafer use '`" + useName + "' collides with expanded element of inherited"
                                                + " indexed clafer in '" + supName + "'"));
                            }
                        } else if (slot instanceof ExpandedClaferUse ecu) {
                            String useName = ecu.use().name().path().get(ecu.use().name().path().size() - 1).text();
                            String supName = inheritedIndexedElemOwner.get(useName);
                            if (supName != null) {
                                diagnostics.add(new Diagnostic(ecu.use().name().span(),
                                        "Clafer use '`" + useName + "' collides with expanded element of inherited"
                                                + " indexed clafer in '" + supName + "'"));
                            }
                        }
                    }
                }
            }
            for (Object slot : scope.slots) {
                if (slot instanceof ScopeNode child) {
                    checkInheritedCollisions(child);
                } else if (slot instanceof TemplateDef td) {
                    for (ScopeNode mono : td.monomorphs) {
                        checkInheritedCollisions(mono);
                    }
                } else if (slot instanceof ExpandedClaferUse ecu) {
                    checkInheritedCollisions(ecu.bodyScope());
                }
            }
        }

        private ScopeNode superScopeOf(ScopeNode node) {
            if (node == null) {
                return null;
            }
            if (node.superLinked) {
                return node.superScope;
            }
            if (node.superLinking) {
                return null;
            }
            node.superLinking = true;
            try {
                if (node.superClafer.isPresent()) {
                    node.superScope = resolveScopePath(node.superClafer.get().exp(),
                            node.parent != null ? node.parent : root, node);
                }
            } finally {
                node.superLinking = false;
                node.superLinked = true;
            }
            return node.superScope;
        }

        private ScopeNode refTargetScopeOf(ScopeNode node) {
            if (node == null) {
                return null;
            }
            if (node.refLinked) {
                return node.refTargetScope;
            }
            if (node.refLinking) {
                return null;
            }
            node.refLinking = true;
            try {
                if (node.reference.isPresent()) {
                    node.refTargetScope = resolveScopePath(node.reference.get().exp(),
                            node.parent != null ? node.parent : root, null);
                }
            } finally {
                node.refLinking = false;
                node.refLinked = true;
            }
            return node.refTargetScope;
        }

        private ScopeNode resolveScopePath(Exp exp, ScopeNode from, ScopeNode skipSelf) {
            if (exp instanceof IndexExp) {
                List<IndexArg> args = new ArrayList<>();
                Exp base = exp;
                while (base instanceof IndexExp ix) {
                    args.add(ix.arg());
                    base = ix.target();
                }
                Collections.reverse(args);
                if (base instanceof ClaferId id) {
                    String name = id.name().path().get(id.name().path().size() - 1).text();
                    for (ScopeNode s = from; s != null; s = s.parent) {
                        ScopeNode elem = resolvePhase2IndexedScope(s, name, args,
                                Collections.newSetFromMap(new IdentityHashMap<>()), skipSelf);
                        if (elem != null) {
                            return elem;
                        }
                    }
                    return null;
                }
                if (base instanceof Binary b && b.op() == BinaryOp.Join && b.right() instanceof ClaferId rightId) {
                    ScopeNode left = resolveScopePath(b.left(), from, null);
                    if (left == null) {
                        return null;
                    }
                    String member = rightId.name().path().get(rightId.name().path().size() - 1).text();
                    return resolvePhase2IndexedScope(left, member, args,
                            Collections.newSetFromMap(new IdentityHashMap<>()), skipSelf);
                }
                return resolveScopePath(base, from, skipSelf);
            }
            if (exp instanceof ClaferId id) {
                String name = id.name().path().get(id.name().path().size() - 1).text();
                if (PrimitiveTypes.contains(name) || name.equals("root") || name.equals("noclafer")) {
                    return null;
                }
                if (name.equals("this")) {
                    return from;
                }
                if (name.equals("parent")) {
                    return from != null ? from.parent : null;
                }
                for (ScopeNode s = from; s != null; s = s.parent) {
                    LookupHit hit = lookupMemberHierarchy(s, name,
                            Collections.newSetFromMap(new IdentityHashMap<>()), skipSelf);
                    if (hit != null) {
                        return hit.indexed() != null ? hit.indexed().prototype() : hit.clafer();
                    }
                }
                return null;
            }
            if (exp instanceof Binary b && b.op() == BinaryOp.Join && b.right() instanceof ClaferId rightId) {
                ScopeNode left = resolveScopePath(b.left(), from, null);
                if (left == null) {
                    return null;
                }
                String member = rightId.name().path().get(rightId.name().path().size() - 1).text();
                if (member.equals("dref")) {
                    return findRefTarget(left, Collections.newSetFromMap(new IdentityHashMap<>()));
                }
                if (member.equals("parent")) {
                    return left.parent;
                }
                LookupHit hit = lookupMember(left, member, skipSelf);
                return hit != null ? (hit.indexed() != null ? hit.indexed().prototype() : hit.clafer()) : null;
            }
            if (exp instanceof Binary b && (b.op() == BinaryOp.Union || b.op() == BinaryOp.UnionCom
                    || b.op() == BinaryOp.Difference || b.op() == BinaryOp.Intersection
                    || b.op() == BinaryOp.IntersectionDeprecated)) {
                ScopeNode left = resolveScopePath(b.left(), from, skipSelf);
                if (b.op() == BinaryOp.Difference) {
                    return left;
                }
                ScopeNode right = resolveScopePath(b.right(), from, skipSelf);
                return commonScope(left, right);
            }
            return null;
        }

        private ScopeNode resolvePhase2IndexedScope(ScopeNode scope, String baseName, List<IndexArg> args,
                Set<ScopeNode> visited, ScopeNode skipSelf) {
            for (ScopeNode cur = scope; cur != null && visited.add(cur); cur = superScopeOf(cur)) {
                IndexedInfo info = cur.indexed.get(baseName);
                if (info != null) {
                    if (args.size() == info.dims().length) {
                        int[] indices = new int[args.size()];
                        boolean exact = true;
                        for (int i = 0; i < args.size(); i++) {
                            if (args.get(i) instanceof IndexSingle single) {
                                try {
                                    long idx = ConstEval.evalInt(single.index(), Map.of(), "Array index");
                                    if (idx < 0 || idx >= info.dims()[i]) {
                                        exact = false;
                                        break;
                                    }
                                    indices[i] = (int) idx;
                                } catch (EvalException ex) {
                                    exact = false;
                                    break;
                                }
                            } else {
                                exact = false;
                                break;
                            }
                        }
                        if (exact) {
                            ScopeNode elem = cur.children.get(indexedElementName(baseName, indices));
                            if (elem != null && elem != skipSelf) {
                                return elem;
                            }
                        }
                    }
                    return info.prototype();
                }
            }
            ScopeNode refTarget = findRefTarget(scope, Collections.newSetFromMap(new IdentityHashMap<>()));
            if (refTarget != null) {
                return resolvePhase2IndexedScope(refTarget, baseName, args, visited, skipSelf);
            }
            return null;
        }

        private LookupHit lookupMember(ScopeNode owner, String name) {
            return lookupMember(owner, name, null);
        }

        private LookupHit lookupMember(ScopeNode owner, String name, ScopeNode skipSelf) {
            if (owner == null) {
                return null;
            }
            LookupHit hit = lookupMemberHierarchy(owner, name,
                    Collections.newSetFromMap(new IdentityHashMap<>()), skipSelf);
            if (hit != null) {
                return hit;
            }
            // Follow reference target chain (Clafer resolves target children after own/inherited children)
            ScopeNode refTarget = findRefTarget(owner, Collections.newSetFromMap(new IdentityHashMap<>()));
            if (refTarget != null) {
                return lookupMember(refTarget, name, skipSelf);
            }
            return null;
        }

        private LookupHit lookupMemberHierarchy(ScopeNode owner, String name, Set<ScopeNode> visited,
                ScopeNode skipSelf) {
            for (ScopeNode cur = owner; cur != null && visited.add(cur); cur = superScopeOf(cur)) {
                IndexedInfo idx = cur.indexed.get(name);
                if (idx != null) {
                    return new LookupHit(null, idx);
                }
                ScopeNode child = cur.children.get(name);
                if (child != null && child != skipSelf) {
                    return new LookupHit(child, null);
                }
            }
            return null;
        }

        private LookupHit lookupDescendants(ScopeNode owner, String name) {
            if (owner == null || owner == root) {
                return null;
            }
            Deque<ScopeNode> queue = new ArrayDeque<>();
            Set<ScopeNode> queued = Collections.newSetFromMap(new IdentityHashMap<>());
            enqueueHierarchyChildren(owner, queue, queued);
            while (!queue.isEmpty()) {
                ScopeNode cur = queue.poll();
                LookupHit hit = lookupMemberHierarchy(cur, name,
                        Collections.newSetFromMap(new IdentityHashMap<>()), null);
                if (hit != null) {
                    return hit;
                }
                enqueueHierarchyChildren(cur, queue, queued);
            }
            return null;
        }

        private void enqueueHierarchyChildren(ScopeNode owner, Deque<ScopeNode> queue, Set<ScopeNode> queued) {
            Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
            for (ScopeNode cur = owner; cur != null && visited.add(cur); cur = superScopeOf(cur)) {
                for (ScopeNode child : cur.children.values()) {
                    if (queued.add(child)) {
                        queue.add(child);
                    }
                }
            }
        }

        private ScopeNode findRefTarget(ScopeNode owner, Set<ScopeNode> visited) {
            for (ScopeNode cur = owner; cur != null && visited.add(cur); cur = superScopeOf(cur)) {
                ScopeNode target = refTargetScopeOf(cur);
                if (target != null) {
                    return target;
                }
            }
            return null;
        }

        /**
         * Resolves a bare identifier matching Clafer's {@link Resolver#resolveName} order:
         * (1) direct/inherited members and descendants of {@code ctx};
         * (2) direct/inherited members of enclosing ancestors up to {@code root}
         *     (without following ancestors' reference targets);
         * (3) children of {@code ctx}'s own reference target.
         */
        private LookupHit lookupLexical(ScopeNode ctx, String name) {
            if (ctx != null) {
                LookupHit own = lookupMemberHierarchy(ctx, name,
                        Collections.newSetFromMap(new IdentityHashMap<>()), null);
                if (own != null) {
                    return own;
                }
                LookupHit desc = lookupDescendants(ctx, name);
                if (desc != null) {
                    return desc;
                }
                for (ScopeNode anc = ctx.parent; anc != null; anc = anc.parent) {
                    LookupHit hit = lookupMemberHierarchy(anc, name,
                            Collections.newSetFromMap(new IdentityHashMap<>()), null);
                    if (hit != null) {
                        return hit;
                    }
                }
                if (ctx != root) {
                    ScopeNode refTarget = findRefTarget(ctx, Collections.newSetFromMap(new IdentityHashMap<>()));
                    if (refTarget != null) {
                        return lookupMember(refTarget, name);
                    }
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
                    checkClaferUseNotUninstantiatedTemplate(ecu.use(), ctx, ecu.bodyScope());
                    List<Element> body = new ArrayList<>();
                    for (Object s : ecu.bodyScope().slots) {
                        materializeSlot(s, ecu.bodyScope(), body);
                    }
                    out.add(new ClaferUse(ecu.use().span(), ecu.use().name(), ecu.card(),
                            Optional.of(new Elements(ecu.bodyScope().elementsSpan, body))));
                }
                case ClaferUse u -> {
                    checkClaferUseNotUninstantiatedTemplate(u, ctx,
                            ctx.children.get(u.name().path().get(u.name().path().size() - 1).text()));
                    out.add(u);
                }
                case Constraint c -> out.add(new Constraint(c.span(),
                        c.exps().stream().map(x -> lowerExp(x, ctx, Map.of())).toList()));
                case Assertion a -> out.add(new Assertion(a.span(),
                        a.exps().stream().map(x -> lowerExp(x, ctx, Map.of())).toList()));
                case Goal g -> out.add(new Goal(g.span(), g.kind(),
                        g.exps().stream().map(x -> lowerExp(x, ctx, Map.of())).toList()));
                default -> throw new IllegalStateException("Unexpected slot: " + slot);
            }
        }

        private void checkClaferUseNotUninstantiatedTemplate(ClaferUse u, ScopeNode ctx, ScopeNode skipSelf) {
            if (u.name().path().size() != 1) {
                return;
            }
            String text = u.name().path().get(0).text();
            if (resolveScopePath(new ClaferId(u.name().span(), u.name()), ctx, skipSelf) != null) {
                return;
            }
            TemplateDef uninst = lookupTemplateLexicalPhase2(ctx, text);
            if (uninst != null) {
                diagnostics.add(new Diagnostic(u.name().span(),
                        "Parameterized abstract clafer '" + text + "' requires "
                                + uninst.paramNames.size() + " argument(s) in '<...>'"));
            }
        }

        private Clafer materializeClafer(ScopeNode node) {
            ScopeNode headerCtx = node.parent != null ? node.parent : root;
            Optional<Super> sup = node.superClafer.map(s -> new Super(s.span(),
                    lowerExp(s.exp(), headerCtx, Map.of())));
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
                    List.of(), List.of(), sup, ref, node.card, init, trans, elements);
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
                    if (b.op() == BinaryOp.Union || b.op() == BinaryOp.UnionCom) {
                        if (l.exps().isEmpty()) {
                            yield r;
                        }
                        if (r.exps().isEmpty()) {
                            yield l;
                        }
                        if (l.elemScope() != null && r.elemScope() != null && (l.elemScope() == r.elemScope()
                                || (l.elemScope().indexedOrigin != null
                                        && l.elemScope().indexedOrigin == r.elemScope().indexedOrigin))) {
                            long sum = (long) l.exps().size() + r.exps().size();
                            if (sum > MAX_EXPANSION_ELEMENTS) {
                                throw new EvalException(b.span(),
                                        "Union of slices exceeds maximum limit of " + MAX_EXPANSION_ELEMENTS
                                                + " elements");
                            }
                            List<Exp> combined = new ArrayList<>((int) sum);
                            combined.addAll(l.exps());
                            combined.addAll(r.exps());
                            ScopeNode mergedScope = l.elemScope() == r.elemScope()
                                    ? l.elemScope() : l.elemScope().indexedOrigin.prototype();
                            yield new PathResult(combined, mergedScope);
                        }
                    }
                    ScopeNode inferred = switch (b.op()) {
                        case Difference -> l.elemScope();
                        case Union, UnionCom, Intersection, IntersectionDeprecated ->
                                commonScope(l.elemScope(), r.elemScope());
                        default -> null;
                    };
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

        private ScopeNode commonScope(ScopeNode a, ScopeNode b) {
            if (a == null) {
                return b;
            }
            if (b == null || a == b) {
                return a;
            }
            Set<ScopeNode> ancA = Collections.newSetFromMap(new IdentityHashMap<>());
            for (ScopeNode cur = a; cur != null && ancA.add(cur); cur = superScopeOf(cur)) {
                // collect
            }
            for (ScopeNode cur = b; cur != null; cur = superScopeOf(cur)) {
                if (ancA.contains(cur)) {
                    return cur;
                }
            }
            return null;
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
                if (id.name().path().size() == 1) {
                    TemplateDef uninst = lookupTemplateLexicalPhase2(ctx, text);
                    if (uninst != null) {
                        diagnostics.add(new Diagnostic(id.span(),
                                "Parameterized abstract clafer '" + text + "' requires "
                                        + uninst.paramNames.size() + " argument(s) in '<...>'"));
                    }
                }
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
                if (hit == null && left.elemScope() != null) {
                    TemplateDef uninst = lookupTemplateOnScopePhase2(left.elemScope(), member,
                            Collections.newSetFromMap(new IdentityHashMap<>()));
                    if (uninst != null) {
                        diagnostics.add(new Diagnostic(rightId.span(),
                                "Parameterized abstract clafer '" + member + "' requires "
                                        + uninst.paramNames.size() + " argument(s) in '<...>'"));
                    }
                }
                if (hit != null && hit.indexed() != null) {
                    IndexedInfo info = hit.indexed();
                    if (left.exps().isEmpty()) {
                        return new PathResult(List.of(), info.prototype());
                    }
                    List<String> names = expandSliceNames(info, List.of(), rightId.span());
                    long prod = (long) left.exps().size() * names.size();
                    if (prod > MAX_EXPANSION_ELEMENTS) {
                        throw new EvalException(join.span(),
                                "Expanded join over '" + member + "' exceeds maximum limit of "
                                        + MAX_EXPANSION_ELEMENTS + " elements");
                    }
                    if (prod > 0) {
                        countExpansion(join.span(), (int) prod);
                    }
                    List<Exp> out = new ArrayList<>((int) prod);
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
                ScopeNode elemScope = names.size() == 1
                        ? info.owner().children.getOrDefault(names.get(0), info.prototype())
                        : info.prototype();
                return new PathResult(out, elemScope);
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
                    List<String> names = expandSliceNames(info, args, exp.span());
                    ScopeNode elemScope = names.size() == 1
                            ? info.owner().children.getOrDefault(names.get(0), info.prototype())
                            : info.prototype();
                    if (recv.exps().isEmpty() || names.isEmpty()) {
                        return new PathResult(List.of(), elemScope);
                    }
                    long prod = (long) recv.exps().size() * names.size();
                    if (prod > MAX_EXPANSION_ELEMENTS) {
                        throw new EvalException(exp.span(),
                                "Expanded slice over '" + member + "' exceeds maximum limit of "
                                        + MAX_EXPANSION_ELEMENTS + " elements");
                    }
                    countExpansion(exp.span(), (int) prod);
                    List<Exp> out = new ArrayList<>((int) prod);
                    for (Exp r : recv.exps()) {
                        for (String n : names) {
                            out.add(new Binary(exp.span(), BinaryOp.Join, r, claferIdAt(rightId.span(), n)));
                        }
                    }
                    return new PathResult(out, elemScope);
                }
                // Fallback when receiver scope could not be statically resolved (e.g., complex expression):
                // expand explicit indices/ranges without wildcard '*'
                List<String> names = expandUncheckedNames(member, args, exp.span());
                if (recv.exps().isEmpty() || names.isEmpty()) {
                    return new PathResult(List.of(), null);
                }
                long prod = (long) recv.exps().size() * names.size();
                if (prod > MAX_EXPANSION_ELEMENTS) {
                    throw new EvalException(exp.span(),
                            "Expanded slice over '" + member + "' exceeds maximum limit of "
                                    + MAX_EXPANSION_ELEMENTS + " elements");
                }
                countExpansion(exp.span(), (int) prod);
                List<Exp> out = new ArrayList<>((int) prod);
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
            boolean empty = false;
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
                        empty = true;
                        continue;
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
                    empty = true;
                    continue;
                }
                ranges.add(new int[]{lo, hi});
            }
            if (empty) {
                return List.of();
            }
            long total = 1;
            for (int[] range : ranges) {
                total *= (range[1] - range[0] + 1L);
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
            boolean empty = false;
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
                    if (!empty) {
                        ranges.add(new int[]{(int) idx, (int) idx});
                    }
                } else {
                    IndexRange r = (IndexRange) arg;
                    long rLo = ConstEval.evalInt(r.low(), Map.of(), "Slice lower bound");
                    long rHi = ConstEval.evalInt(r.high(), Map.of(), "Slice upper bound");
                    if (rLo > rHi) {
                        empty = true;
                        continue;
                    }
                    if (rLo < 0 || rHi > Integer.MAX_VALUE) {
                        throw new EvalException(r.span(), "Slice bounds must be non-negative, got " + rLo + ".." + rHi);
                    }
                    if (!empty) {
                        ranges.add(new int[]{(int) rLo, (int) rHi});
                        total *= (rHi - rLo + 1L);
                        if (total > MAX_EXPANSION_ELEMENTS) {
                            throw new EvalException(span, "Slice exceeds maximum limit of " + MAX_EXPANSION_ELEMENTS);
                        }
                    }
                }
            }
            if (empty) {
                return List.of();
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
