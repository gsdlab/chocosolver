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

    private static boolean isPrimitiveType(String name) {
        return PrimitiveTypes.contains(name) || BitVec.isTypeName(name);
    }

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
            case IndexFold f -> true;
            case TemplateApp t -> true;
            case TransitionExp t -> needsExpansion(t.from())
                    || t.arrow().guard().filter(StaticExpansion::needsExpansion).isPresent()
                    || needsExpansion(t.to());
            case Quantified q -> needsExpansion(q.decl().exp()) || needsExpansion(q.body());
            case IfThenElse i -> needsExpansion(i.condition()) || needsExpansion(i.then())
                    || needsExpansion(i.otherwise());
            case Let l -> needsExpansion(l.value()) || needsExpansion(l.body());
            case FilteredAggregate a -> needsExpansion(a.domain()) || needsExpansion(a.filter())
                    || needsExpansion(a.body());
            case Pattern p -> p.exps().stream().anyMatch(StaticExpansion::needsExpansion)
                    || p.scope().map(s -> s.exps().stream().anyMatch(StaticExpansion::needsExpansion)).orElse(false);
            case Anchor a -> needsExpansion(a.exp());
            case Binary b -> needsExpansion(b.left()) || needsExpansion(b.right());
            case Unary u -> needsExpansion(u.exp());
            case QuantExp q -> needsExpansion(q.exp());
            case Call c -> c.args().stream().anyMatch(StaticExpansion::needsExpansion);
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
        boolean expanded;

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
        final boolean emitted;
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
        String templateOriginName;
        TemplateDef prototypeSuperTemplate;

        // Slots hold Declaration (EnumDecl/ClaferUse/Constraint/Assertion/Goal), ScopeNode (expanded Clafer),
        // or TemplateDef (spliced monomorphs) in declaration order.
        final List<Object> slots = new ArrayList<>();
        final Map<String, TemplateDef> templates = new LinkedHashMap<>();
        final Map<String, IndexedInfo> indexed = new LinkedHashMap<>();
        final Map<String, ScopeNode> children = new LinkedHashMap<>();
        final Map<String, PendingClafer> pendingClafers = new LinkedHashMap<>();
        final Map<String, PendingClafer> pendingIndexed = new LinkedHashMap<>();
        final Map<Clafer, ScopeNode> preExpanded = new IdentityHashMap<>();
        final Map<Clafer, List<ScopeNode>> preExpandedIndexed = new IdentityHashMap<>();
        final Set<Clafer> expandingClafers = Collections.newSetFromMap(new IdentityHashMap<>());
        final Set<String> usedNames = new HashSet<>();
        final Set<String> reservedNames = new HashSet<>();
        final Set<String> reservedIndexedBases = new HashSet<>();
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

        ScopeNode(ScopeNode parent, String name, SourceSpan span, boolean emitted) {
            this.parent = parent;
            this.name = name;
            this.span = span;
            this.emitted = emitted;
        }
    }

    private record LookupHit(ScopeNode clafer, IndexedInfo indexed) {
    }

    private record LocalBinding(ScopeNode elemScope, String primType, boolean alwaysEmpty,
            ScopeNode drefScope, String drefPrim) {
    }

    private record PathResult(List<Exp> exps, ScopeNode elemScope, String primType, boolean fromSlice,
            boolean alwaysEmpty, ScopeNode drefScope, String drefPrim) {
        PathResult(List<Exp> exps, ScopeNode elemScope) {
            this(exps, elemScope, null, false, exps.isEmpty(), null, null);
        }

        PathResult(List<Exp> exps, ScopeNode elemScope, String primType) {
            this(exps, elemScope, primType, false, exps.isEmpty(), null, null);
        }

        PathResult(List<Exp> exps, ScopeNode elemScope, String primType, boolean fromSlice) {
            this(exps, elemScope, primType, fromSlice, exps.isEmpty(), null, null);
        }

        PathResult withFromSlice(boolean slice) {
            return slice == fromSlice ? this
                    : new PathResult(exps, elemScope, primType, slice, alwaysEmpty, drefScope, drefPrim);
        }
    }

    private static final class Expander {
        final List<Diagnostic> diagnostics = new ArrayList<>();
        final List<ScopeNode> allScopes = new ArrayList<>();
        final Set<String> nestedDeclaredNames = new HashSet<>();
        final Set<String> nestedIndexedBases = new HashSet<>();
        final Map<String, List<Clafer>> rawSubtypesBySuperName = new HashMap<>();
        ScopeNode root;
        int templateDepth = 0;
        int expandedCount = 0;

        Model run(Model model) {
            root = new ScopeNode(null, "", model.span(), true);
            collectStaticModelMetadata(model.declarations(), false);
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

        private void collectStaticModelMetadata(List<? extends Declaration> decls, boolean nested) {
            for (Declaration d : decls) {
                switch (d) {
                    case Clafer c -> {
                        if (nested && c.typeParams().isEmpty()) {
                            nestedDeclaredNames.add(c.name().text());
                            if (!c.dimensions().isEmpty()) {
                                nestedIndexedBases.add(c.name().text());
                            }
                        }
                        if (c.superClafer().isPresent()) {
                            String supName = extractSuperBaseName(c.superClafer().get().exp());
                            if (supName != null) {
                                rawSubtypesBySuperName.computeIfAbsent(supName, k -> new ArrayList<>()).add(c);
                            }
                        }
                        c.elements().ifPresent(es -> collectStaticModelMetadata(es.elements(), true));
                    }
                    case ClaferUse u -> {
                        if (nested) {
                            nestedDeclaredNames.add(u.name().path().get(u.name().path().size() - 1).text());
                        }
                        u.elements().ifPresent(es -> collectStaticModelMetadata(es.elements(), true));
                    }
                    case ForLoop f -> collectStaticModelMetadata(f.elements().elements(), nested);
                    case StaticIf s -> {
                        collectStaticModelMetadata(s.thenElements().elements(), nested);
                        s.elseElements().ifPresent(el -> collectStaticModelMetadata(el.elements(), nested));
                    }
                    default -> {
                    }
                }
            }
        }

        private static String extractSuperBaseName(Exp exp) {
            return switch (exp) {
                case ClaferId id -> id.name().path().get(id.name().path().size() - 1).text();
                case TemplateApp app -> app.name().path().get(app.name().path().size() - 1).text();
                case Binary b when b.op() == BinaryOp.Join -> extractSuperBaseName(b.right());
                case IndexExp ix -> extractSuperBaseName(ix.target());
                default -> null;
            };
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
                            registerTemplate(c, scope, env, true);
                        } else if (c.dimensions().isEmpty()) {
                            scope.usedNames.add(c.name().text());
                            scope.pendingClafers.putIfAbsent(c.name().text(), new PendingClafer(c, env));
                        } else {
                            scope.reservedNames.add(c.name().text());
                            scope.pendingIndexed.putIfAbsent(c.name().text(), new PendingClafer(c, env));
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
                if (el instanceof Clafer c && c.typeParams().isEmpty()) {
                    scope.reservedNames.add(c.name().text());
                    if (!c.dimensions().isEmpty()) {
                        scope.reservedIndexedBases.add(c.name().text());
                    }
                } else if (el instanceof ClaferUse u) {
                    scope.reservedNames.add(u.name().path().get(u.name().path().size() - 1).text());
                } else if (el instanceof ForLoop f) {
                    reserveElementNames(scope, f.elements().elements());
                } else if (el instanceof StaticIf nested) {
                    reserveConditionalNames(scope, nested);
                }
            }
        }

        private TemplateDef registerTemplate(Clafer c, ScopeNode scope, Map<String, Value> env, boolean fromPreRegister) {
            String name = c.name().text();
            TemplateDef existing = scope.templates.get(name);
            if (fromPreRegister) {
                if (existing != null) {
                    return existing;
                }
            } else {
                if (existing != null && existing.decl == c && !existing.expanded) {
                    existing.expanded = true;
                    return existing;
                }
                if (existing != null) {
                    diagnostics.add(new Diagnostic(c.name().span(),
                            "Duplicate parameterized abstract clafer '" + name + "'"));
                    return existing;
                }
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
            TemplateDef def = new TemplateDef(c, scope, List.copyOf(paramNames), Map.copyOf(env));
            def.expanded = !fromPreRegister;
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
            ScopeNode childScope = new ScopeNode(scope, baseName, u.span(), true);
            allScopes.add(childScope);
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
                TemplateDef def = registerTemplate(c, scope, env, false);
                if (def != null && !scope.slots.contains(def)) {
                    scope.slots.add(def);
                }
                return;
            }
            if (!c.dimensions().isEmpty()) {
                expandIndexedClafer(c, scope, env);
                return;
            }
            ScopeNode already = scope.preExpanded.remove(c);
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
            ScopeNode node = buildClaferScope(c, c.name().text(), c.name().span(), scope, env);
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
            if (!scope.expandingClafers.add(c)) {
                return scope.children.get(name);
            }
            try {
                countExpansion(c.span(), 1);
                ScopeNode node = new ScopeNode(scope, name, c.span(), true);
                node.nameIdent = new Ident(c.name().span(), name);
                allScopes.add(node);
                scope.usedNames.add(name);
                scope.children.putIfAbsent(name, node);
                scope.preExpanded.put(c, node);
                try {
                    populateClaferScope(node, c, name, c.name().span(), scope, pc.env());
                } catch (EvalException ex) {
                    diagnostics.add(ex.diagnostic);
                }
                return node;
            } finally {
                scope.expandingClafers.remove(c);
            }
        }

        private IndexedInfo expandPendingIndexed(PendingClafer pc, ScopeNode scope) {
            Clafer c = pc.decl();
            String baseName = c.name().text();
            IndexedInfo existing = scope.indexed.get(baseName);
            if (existing != null) {
                return existing;
            }
            if (!scope.expandingClafers.add(c)) {
                return scope.indexed.get(baseName);
            }
            try {
                scope.pendingIndexed.remove(baseName);
                List<ScopeNode> deferred = new ArrayList<>();
                try {
                    expandIndexedClaferInternal(c, scope, pc.env(), deferred);
                } catch (EvalException ex) {
                    diagnostics.add(ex.diagnostic);
                }
                scope.preExpandedIndexed.put(c, deferred);
                return scope.indexed.get(baseName);
            } finally {
                scope.expandingClafers.remove(c);
            }
        }

        private void expandIndexedClafer(Clafer c, ScopeNode scope, Map<String, Value> env) {
            List<ScopeNode> already = scope.preExpandedIndexed.remove(c);
            if (already != null) {
                scope.slots.addAll(already);
                return;
            }
            scope.pendingIndexed.remove(c.name().text());
            expandIndexedClaferInternal(c, scope, env, null);
        }

        private void expandIndexedClaferInternal(Clafer c, ScopeNode scope, Map<String, Value> env,
                List<ScopeNode> deferredOut) {
            String baseName = c.name().text();
            if (ModelChecks.KeywordIdents.contains(baseName)) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Indexed clafer '" + baseName + "' cannot be named after a reserved keyword"));
                return;
            }
            if (c.isAbstract()) {
                diagnostics.add(new Diagnostic(c.name().span(),
                        "Abstract clafer '" + baseName + "' cannot be declared as an indexed sequence;"
                                + " nest an indexed sequence inside an abstract clafer instead,"
                                + " or add a space before '[' if you meant a constraint"));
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
                long size;
                try {
                    size = ConstEval.evalInt(dimExp, env, "Indexed sequence size");
                } catch (EvalException ex) {
                    throw new EvalException(ex.diagnostic.span(),
                            ex.diagnostic.message() + "; add a space before '[' if you meant a constraint");
                }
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
                // Zero-length array: build a lightweight non-emitted prototype WITHOUT calling
                // substExp / instantiateTemplateApp (zero_dim_no_request in IndexedSequence.lean).
                ScopeNode proto = buildZeroLengthPrototype(c, indexedElementName(baseName, new int[]{0}),
                        c.name().span(), scope, env);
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
                ScopeNode node = buildClaferScope(c, elemName, c.name().span(), scope, env);
                if (firstNode == null) {
                    firstNode = node;
                }
                emittedNodes.add(node);
                scope.children.putIfAbsent(elemName, node);
                if (deferredOut != null) {
                    deferredOut.add(node);
                } else {
                    scope.slots.add(node);
                }
                incrementTuple(indices, dims);
            }
            IndexedInfo info = new IndexedInfo(baseName, dims, c.name().span(), scope, firstNode);
            for (ScopeNode emitted : emittedNodes) {
                emitted.indexedOrigin = info;
            }
            scope.indexed.put(baseName, info);
        }

        private ScopeNode buildClaferScope(Clafer c, String name, SourceSpan nameSpan, ScopeNode parentScope,
                Map<String, Value> env) {
            ScopeNode node = new ScopeNode(parentScope, name, c.span(), true);
            allScopes.add(node);
            parentScope.children.putIfAbsent(name, node);
            populateClaferScope(node, c, name, nameSpan, parentScope, env);
            return node;
        }

        private void populateClaferScope(ScopeNode node, Clafer c, String name, SourceSpan nameSpan,
                ScopeNode parentScope, Map<String, Value> env) {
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
                preRegisterScope(node, c.elements().get().elements(), env);
                for (Element el : c.elements().get().elements()) {
                    expandElement(el, node, env);
                }
            }
        }

        /**
         * Builds a non-emitted structural prototype for a zero-length indexed clafer without
         * instantiating any template applications in superClafer, reference, init, or transition.
         */
        private ScopeNode buildZeroLengthPrototype(Clafer c, String name, SourceSpan nameSpan,
                ScopeNode parentScope, Map<String, Value> env) {
            ScopeNode proto = new ScopeNode(parentScope, name, c.span(), false);
            proto.isAbstract = c.isAbstract();
            proto.modifiers = c.modifiers();
            proto.nameIdent = new Ident(nameSpan, name);
            if (c.superClafer().isPresent()) {
                Super s = c.superClafer().get();
                Optional<Exp> pureSuper = substEnvNoInstantiate(s.exp(), env);
                if (pureSuper.isPresent()) {
                    proto.superClafer = Optional.of(new Super(s.span(), pureSuper.get()));
                } else {
                    proto.prototypeSuperTemplate = findUninstantiatedTemplateDef(s.exp(), parentScope);
                }
            }
            if (c.reference().isPresent()) {
                Reference r = c.reference().get();
                Optional<Exp> pureRef = substEnvNoInstantiate(r.exp(), env);
                if (pureRef.isPresent()) {
                    proto.reference = Optional.of(new Reference(r.span(), r.bag(), pureRef.get()));
                }
            }
            if (c.elements().isPresent()) {
                proto.hadElementsBlock = true;
                proto.elementsSpan = c.elements().get().span();
                expandPrototypeStructure(proto, c.elements().get().elements(), env);
            }
            return proto;
        }

        private Optional<Exp> substEnvNoInstantiate(Exp exp, Map<String, Value> env) {
            return switch (exp) {
                case TemplateApp t -> Optional.empty();
                case ClaferId id -> {
                    if (id.name().path().size() == 1) {
                        Value bound = env.get(id.name().path().get(0).text());
                        if (bound instanceof IntVal iv) {
                            yield Optional.of(ConstEval.toSyntaxInt(id.span(), iv.value()));
                        }
                        if (bound instanceof TypeVal tv) {
                            yield Optional.of(withSpan(tv.exp(), id.span()));
                        }
                    }
                    yield Optional.of(id);
                }
                case Binary b when b.op() == BinaryOp.Join -> {
                    if (b.right() instanceof TemplateApp) {
                        yield Optional.empty();
                    }
                    Optional<Exp> left = substEnvNoInstantiate(b.left(), env);
                    if (left.isEmpty()) {
                        yield Optional.empty();
                    }
                    if (b.right() instanceof ClaferId) {
                        yield Optional.of(new Binary(b.span(), BinaryOp.Join, left.get(), b.right()));
                    }
                    Optional<Exp> right = substEnvNoInstantiate(b.right(), env);
                    yield right.map(r -> new Binary(b.span(), BinaryOp.Join, left.get(), r));
                }
                case Binary b -> {
                    Optional<Exp> left = substEnvNoInstantiate(b.left(), env);
                    Optional<Exp> right = substEnvNoInstantiate(b.right(), env);
                    yield left.isPresent() && right.isPresent()
                            ? Optional.of(new Binary(b.span(), b.op(), left.get(), right.get()))
                            : Optional.empty();
                }
                case Unary u -> substEnvNoInstantiate(u.exp(), env).map(x -> new Unary(u.span(), u.op(), x));
                case IndexExp ix -> {
                    Optional<Exp> target = substEnvNoInstantiate(ix.target(), env);
                    if (target.isEmpty()) {
                        yield Optional.empty();
                    }
                    yield switch (ix.arg()) {
                        case IndexAll a -> Optional.of(new IndexExp(ix.span(), target.get(), a));
                        case IndexSingle s -> substEnvNoInstantiate(s.index(), env)
                                .map(i -> new IndexExp(ix.span(), target.get(), new IndexSingle(s.span(), i)));
                        case IndexRange r -> {
                            Optional<Exp> lo = substEnvNoInstantiate(r.low(), env);
                            Optional<Exp> hi = substEnvNoInstantiate(r.high(), env);
                            yield lo.isPresent() && hi.isPresent()
                                    ? Optional.of(new IndexExp(ix.span(), target.get(),
                                            new IndexRange(r.span(), lo.get(), hi.get())))
                                    : Optional.empty();
                        }
                    };
                }
                case IfThenElse ite -> {
                    try {
                        boolean taken = ConstEval.evalBool(ite.condition(), env);
                        yield substEnvNoInstantiate(taken ? ite.then() : ite.otherwise(), env);
                    } catch (EvalException ex) {
                        yield Optional.empty();
                    }
                }
                case Literal l -> Optional.of(l);
                default -> Optional.empty();
            };
        }

        private TemplateDef findUninstantiatedTemplateDef(Exp exp, ScopeNode scope) {
            if (exp instanceof TemplateApp app) {
                String name = app.name().path().get(app.name().path().size() - 1).text();
                return lookupTemplateLexical(scope, name);
            }
            if (exp instanceof Binary b && b.op() == BinaryOp.Join && b.right() instanceof TemplateApp rightApp) {
                ScopeNode leftScope = resolveStaticTargetScope(b.left(), scope);
                if (leftScope != null) {
                    String name = rightApp.name().path().get(rightApp.name().path().size() - 1).text();
                    return lookupTemplateOnScope(leftScope, name, Collections.newSetFromMap(new IdentityHashMap<>()));
                }
            }
            return null;
        }

        private void expandPrototypeStructure(ScopeNode proto, List<Element> elements, Map<String, Value> env) {
            preRegisterScope(proto, elements, env);
            for (Element el : elements) {
                try {
                    switch (el) {
                        case Clafer child -> {
                            if (!child.typeParams().isEmpty()) {
                                registerTemplate(child, proto, env, true);
                            } else if (!child.dimensions().isEmpty()) {
                                expandIndexedPrototype(child, proto, env);
                            } else {
                                ScopeNode n = buildZeroLengthPrototype(child, child.name().text(), child.name().span(),
                                        proto, env);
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
                            ScopeNode childScope = new ScopeNode(proto, baseName, u.span(), false);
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
            ScopeNode childProto = buildZeroLengthPrototype(c, indexedElementName(baseName, new int[]{0}),
                    c.name().span(), proto, env);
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
            return substExp(exp, scope, env, true);
        }

        private Exp substExp(Exp exp, ScopeNode scope, Map<String, Value> env, boolean foldIntConst) {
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
                    Exp left = substExp(b.left(), scope, env, true);
                    // Right of '.' can be a member name (must NOT substitute bare param name),
                    // OR a nested template application like Outer<4>.Inner<2>
                    if (b.right() instanceof TemplateApp rightApp) {
                        ScopeNode leftScope = resolveStaticTargetScope(left, scope);
                        Exp right = instantiateTemplateApp(rightApp, scope, env, leftScope);
                        Exp qualLeft = (left instanceof ClaferId cid && cid.name().path().size() == 1
                                && leftScope != null && leftScope.parent != null && leftScope.parent != root)
                                ? qualifiedScopeExp(left.span(), leftScope)
                                : left;
                        yield new Binary(b.span(), BinaryOp.Join, qualLeft, right);
                    }
                    if (b.right() instanceof ClaferId) {
                        yield left == b.left() ? b : new Binary(b.span(), BinaryOp.Join, left, b.right());
                    }
                    Exp right = substExp(b.right(), scope, env, true);
                    yield (left == b.left() && right == b.right()) ? b
                            : new Binary(b.span(), BinaryOp.Join, left, right);
                }
                case IndexExp ix -> {
                    Exp target = substExp(ix.target(), scope, env, true);
                    IndexArg arg = switch (ix.arg()) {
                        case IndexAll a -> a;
                        case IndexSingle s -> new IndexSingle(s.span(), substExp(s.index(), scope, env, true));
                        case IndexRange r -> new IndexRange(r.span(),
                                substExp(r.low(), scope, env, true), substExp(r.high(), scope, env, true));
                    };
                    yield new IndexExp(ix.span(), target, arg);
                }
                case Quantified q -> {
                    Exp dom = substExp(q.decl().exp(), scope, env, true);
                    Map<String, Value> inner = new HashMap<>(env);
                    for (Ident local : q.decl().locals()) {
                        inner.remove(local.text());
                    }
                    Exp body = substExp(q.body(), scope, inner, true);
                    yield new Quantified(q.span(), q.quant(), q.disj(),
                            new Decl(q.decl().span(), q.decl().locals(), dom), body);
                }
                case IndexFold f -> {
                    long lo = ConstEval.evalInt(f.low(), env, "Index fold lower bound");
                    long hi = ConstEval.evalInt(f.high(), env, "Index fold upper bound");
                    if (lo > hi) {
                        Exp zero = new Literal(f.span(), LiteralKind.Int, "0");
                        yield f.kind() == IndexFoldKind.Sum ? zero
                                : new Binary(f.span(), f.kind() == IndexFoldKind.All ? BinaryOp.Eq : BinaryOp.Neq,
                                        zero, zero);
                    }
                    if (hi >= Long.MIN_VALUE + MAX_EXPANSION_ELEMENTS && hi - MAX_EXPANSION_ELEMENTS >= lo) {
                        throw new EvalException(f.span(), "Index fold range exceeds the maximum limit of "
                                + MAX_EXPANSION_ELEMENTS + " iterations");
                    }
                    List<Exp> terms = new ArrayList<>();
                    for (long value = lo; ; value++) {
                        countExpansion(f.span(), 1);
                        Map<String, Value> inner = new HashMap<>(env);
                        inner.put(f.local().text(), new IntVal(value));
                        Exp term = substExp(f.body(), scope, inner, true);
                        // Preserve scalar/Boolean coercion even for a one-element range.
                        terms.add(f.kind() == IndexFoldKind.Sum
                                ? new Binary(f.span(), BinaryOp.Add, term, new Literal(f.span(), LiteralKind.Int, "0"))
                                : new Unary(f.span(), UnaryOp.Neg, new Unary(f.span(), UnaryOp.Neg, term)));
                        if (value == hi) break;
                    }
                    BinaryOp op = switch (f.kind()) {
                        case Some -> BinaryOp.Or;
                        case All -> BinaryOp.And;
                        case Sum -> BinaryOp.Add;
                    };
                    yield balancedFold(terms, 0, terms.size(), op, f.span());
                }
                case Let l -> {
                    Exp val = substExp(l.value(), scope, env, true);
                    Map<String, Value> inner = new HashMap<>(env);
                    inner.remove(l.local().text());
                    Exp body = substExp(l.body(), scope, inner, foldIntConst);
                    yield new Let(l.span(), l.local(), val, body);
                }
                case FilteredAggregate a -> {
                    Exp dom = substExp(a.domain(), scope, env, true);
                    Map<String, Value> inner = new HashMap<>(env);
                    inner.remove(a.local().text());
                    yield new FilteredAggregate(a.span(), a.product(), a.local(), dom,
                            substExp(a.filter(), scope, inner, true), substExp(a.body(), scope, inner, true));
                }
                case TransitionExp t -> new TransitionExp(t.span(), substExp(t.from(), scope, env, true),
                        new TransArrow(t.arrow().span(), t.arrow().sync(),
                                t.arrow().guard().map(g -> substExp(g, scope, env, true))),
                        substExp(t.to(), scope, env, true));
                case IfThenElse i -> new IfThenElse(i.span(), substExp(i.condition(), scope, env, true),
                        substExp(i.then(), scope, env, foldIntConst),
                        substExp(i.otherwise(), scope, env, foldIntConst));
                case Pattern p -> new Pattern(p.span(), p.kind(),
                        p.exps().stream().map(x -> substExp(x, scope, env, true)).toList(),
                        p.scope().map(s -> new PatternScope(s.span(), s.kind(),
                                s.exps().stream().map(x -> substExp(x, scope, env, true)).toList())));
                case Anchor a -> new Anchor(a.span(), a.initially(), substExp(a.exp(), scope, env, true));
                case Binary b -> {
                    Exp left = substExp(b.left(), scope, env, foldIntConst);
                    Exp right = substExp(b.right(), scope, env, foldIntConst);
                    if (left == b.left() && right == b.right()) {
                        yield b;
                    }
                    if (foldIntConst && !env.isEmpty()) {
                        Exp folded = tryFoldStaticIntBinary(b.span(), b.op(), left, right);
                        if (folded != null) {
                            yield folded;
                        }
                    }
                    yield new Binary(b.span(), b.op(), left, right);
                }
                case Unary u -> {
                    Exp inner = substExp(u.exp(), scope, env, foldIntConst);
                    if (inner == u.exp()) {
                        yield u;
                    }
                    if (foldIntConst && !env.isEmpty() && u.op() == UnaryOp.Minus) {
                        java.math.BigInteger v = tryEvalFoldableInt(inner, new int[1]);
                        if (v != null && fitsInSignedFoldRange(v.negate())) {
                            yield bigIntToSyntaxExp(u.span(), v.negate());
                        }
                    }
                    yield new Unary(u.span(), u.op(), inner);
                }
                case QuantExp q -> {
                    Exp inner = substExp(q.exp(), scope, env, true);
                    yield inner == q.exp() ? q : new QuantExp(q.span(), q.quant(), inner);
                }
                case Call c -> {
                    // Explicit bv<N>(...) narrowing casts treat out-of-range integer arithmetic
                    // expressions as modular conversions, whereas raw out-of-range literals are
                    // rejected by Resolver. Keep their direct argument unfolded.
                    boolean argFold = !(c.args().size() == 1
                            && BitVec.parseWidth(c.function().text()).isPresent());
                    yield new Call(c.span(), c.function(),
                            c.args().stream().map(x -> substExp(x, scope, env, argFold)).toList());
                }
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
                    Exp canonicalArg = canonicalizeTypeArg(expandedArg, callScope);
                    String display = SyntaxPrinter.print(canonicalArg).trim();
                    evalArgs.add(new TypeVal(canonicalArg, display));
                    keyParts.add("T:" + display);
                    mangledParts.add(mangledTypePart(canonicalArg));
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
            ScopeNode instNode = new ScopeNode(owner, mangled, def.decl.span(), true);
            instNode.isAbstract = true;
            instNode.modifiers = def.decl.modifiers();
            instNode.nameIdent = new Ident(def.decl.name().span(), mangled);
            instNode.templateOriginName = name;
            allScopes.add(instNode);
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

        private Exp canonicalizeTypeArg(Exp exp, ScopeNode callScope) {
            if (exp instanceof IndexExp) {
                List<IndexArg> rawArgs = new ArrayList<>();
                Exp base = exp;
                while (base instanceof IndexExp ix) {
                    rawArgs.add(ix.arg());
                    base = ix.target();
                }
                Collections.reverse(rawArgs);
                List<IndexArg> canonArgs = canonicalizeIndexArgs(rawArgs);
                if (base instanceof ClaferId id && id.name().path().size() == 1) {
                    String name = id.name().path().get(0).text();
                    IndexedLookup hit = lookupStaticIndexedLexical(callScope, name);
                    if (hit != null) {
                        List<String> elemNames = expandSliceNames(hit.info(), canonArgs, exp.span());
                        if (!elemNames.isEmpty() && hit.info().owner().emitted) {
                            List<Exp> out = new ArrayList<>(elemNames.size());
                            for (String n : elemNames) {
                                out.add(qualifiedClaferIdAt(exp.span(), hit.accessOwner(), n));
                            }
                            return balancedUnion(out, 0, out.size(), exp.span());
                        }
                        Exp qualBase = qualifiedClaferIdAt(id.span(), hit.accessOwner(), name);
                        return rebuildIndexChain(qualBase, canonArgs, exp.span());
                    }
                    return rebuildIndexChain(base, canonArgs, exp.span());
                }
                if (base instanceof Binary join && join.op() == BinaryOp.Join && join.right() instanceof ClaferId rightId) {
                    Exp leftCanon = canonicalizeTypeArg(join.left(), callScope);
                    String member = rightId.name().path().get(rightId.name().path().size() - 1).text();
                    ScopeNode leftScope = resolveStaticTargetScope(leftCanon, callScope);
                    if (leftScope != null) {
                        IndexedInfo info = lookupStaticIndexedOnScope(leftScope, member,
                                Collections.newSetFromMap(new IdentityHashMap<>()));
                        if (info != null) {
                            List<String> elemNames = expandSliceNames(info, canonArgs, exp.span());
                            if (!elemNames.isEmpty() && info.owner().emitted) {
                                List<Exp> leftBranches = flattenUnionBranches(leftCanon);
                                long prod = (long) leftBranches.size() * elemNames.size();
                                if (prod > MAX_EXPANSION_ELEMENTS) {
                                    throw new EvalException(exp.span(),
                                            "Expanded type argument over '" + member + "' exceeds maximum limit of "
                                                    + MAX_EXPANSION_ELEMENTS + " elements");
                                }
                                List<Exp> out = new ArrayList<>((int) prod);
                                for (Exp lb : leftBranches) {
                                    for (String n : elemNames) {
                                        out.add(new Binary(exp.span(), BinaryOp.Join, lb, claferIdAt(rightId.span(), n)));
                                    }
                                }
                                return balancedUnion(out, 0, out.size(), exp.span());
                            }
                        }
                    }
                    return rebuildIndexChain(new Binary(join.span(), BinaryOp.Join, leftCanon, rightId),
                            canonArgs, exp.span());
                }
                return rebuildIndexChain(canonicalizeTypeArg(base, callScope), canonArgs, exp.span());
            }
            if (exp instanceof ClaferId id && id.name().path().size() == 1) {
                String name = id.name().path().get(0).text();
                if (isPrimitiveType(name) || name.equals("clafer") || name.equals("noclafer")
                        || name.equals("root") || name.equals("this") || name.equals("parent")) {
                    return id;
                }
                for (ScopeNode s = callScope; s != null; s = s.parent) {
                    ScopeNode direct = s.children.get(name);
                    if (direct != null) {
                        return qualifiedClaferIdAt(id.span(), s, direct.name);
                    }
                    PendingClafer pc = s.pendingClafers.get(name);
                    if (pc != null) {
                        return qualifiedClaferIdAt(id.span(), s, pc.decl().name().text());
                    }
                    IndexedInfo idx = s.indexed.get(name);
                    if (idx == null) {
                        PendingClafer pidx = s.pendingIndexed.get(name);
                        if (pidx != null) {
                            idx = expandPendingIndexed(pidx, s);
                        }
                    }
                    if (idx != null) {
                        List<String> elemNames = expandSliceNames(idx, List.of(), id.span());
                        if (!elemNames.isEmpty() && idx.owner().emitted) {
                            List<Exp> out = new ArrayList<>(elemNames.size());
                            for (String n : elemNames) {
                                out.add(qualifiedClaferIdAt(id.span(), s, n));
                            }
                            return balancedUnion(out, 0, out.size(), id.span());
                        }
                        return qualifiedClaferIdAt(id.span(), s, name);
                    }
                    // Inherited member on s's super chain
                    Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
                    visited.add(s);
                    for (ScopeNode sup = resolveStaticSuperScope(s); sup != null && visited.add(sup);
                            sup = resolveStaticSuperScope(sup)) {
                        ScopeNode supChild = sup.children.get(name);
                        if (supChild != null) {
                            ScopeNode qualOwner = supChild.isAbstract ? sup : s;
                            return qualifiedClaferIdAt(id.span(), qualOwner, supChild.name);
                        }
                        PendingClafer supPc = sup.pendingClafers.get(name);
                        if (supPc != null) {
                            ScopeNode qualOwner = supPc.decl().isAbstract() ? sup : s;
                            return qualifiedClaferIdAt(id.span(), qualOwner, supPc.decl().name().text());
                        }
                        IndexedInfo supIdx = sup.indexed.get(name);
                        if (supIdx == null) {
                            PendingClafer supPidx = sup.pendingIndexed.get(name);
                            if (supPidx != null) {
                                supIdx = expandPendingIndexed(supPidx, sup);
                            }
                        }
                        if (supIdx != null) {
                            List<String> elemNames = expandSliceNames(supIdx, List.of(), id.span());
                            if (!elemNames.isEmpty() && supIdx.owner().emitted) {
                                List<Exp> out = new ArrayList<>(elemNames.size());
                                for (String n : elemNames) {
                                    out.add(qualifiedClaferIdAt(id.span(), s, n));
                                }
                                return balancedUnion(out, 0, out.size(), id.span());
                            }
                            return qualifiedClaferIdAt(id.span(), s, name);
                        }
                    }
                }
                return id;
            }
            if (exp instanceof Binary b) {
                if (b.op() == BinaryOp.Join) {
                    Exp left = canonicalizeTypeArg(b.left(), callScope);
                    if (b.right() instanceof ClaferId rightId) {
                        List<Exp> branches = flattenUnionBranches(left);
                        if (branches.size() > 1) {
                            List<Exp> out = new ArrayList<>(branches.size());
                            for (Exp br : branches) {
                                out.add(new Binary(b.span(), BinaryOp.Join, br, rightId));
                            }
                            return balancedUnion(out, 0, out.size(), b.span());
                        }
                        return new Binary(b.span(), BinaryOp.Join, left, rightId);
                    }
                    return new Binary(b.span(), BinaryOp.Join, left, b.right());
                }
                if (b.op() == BinaryOp.Union || b.op() == BinaryOp.UnionCom
                        || b.op() == BinaryOp.Difference || b.op() == BinaryOp.Intersection
                        || b.op() == BinaryOp.IntersectionDeprecated || b.op() == BinaryOp.BitAnd
                        || b.op() == BinaryOp.Domain || b.op() == BinaryOp.Range) {
                    return new Binary(b.span(), b.op(),
                            canonicalizeTypeArg(b.left(), callScope),
                            canonicalizeTypeArg(b.right(), callScope));
                }
            }
            return exp;
        }

        private record IndexedLookup(IndexedInfo info, ScopeNode accessOwner) {
        }

        private IndexedLookup lookupStaticIndexedLexical(ScopeNode fromScope, String name) {
            for (ScopeNode s = fromScope; s != null; s = s.parent) {
                IndexedInfo direct = lookupStaticIndexedOnScope(s, name,
                        Collections.newSetFromMap(new IdentityHashMap<>()));
                if (direct != null) {
                    return new IndexedLookup(direct, s);
                }
            }
            return null;
        }

        private IndexedInfo lookupStaticIndexedOnScope(ScopeNode scope, String name, Set<ScopeNode> visited) {
            if (scope == null || !visited.add(scope)) {
                return null;
            }
            IndexedInfo info = scope.indexed.get(name);
            if (info != null) {
                return info;
            }
            PendingClafer pidx = scope.pendingIndexed.get(name);
            if (pidx != null) {
                return expandPendingIndexed(pidx, scope);
            }
            ScopeNode sup = resolveStaticSuperScope(scope);
            if (sup != null) {
                return lookupStaticIndexedOnScope(sup, name, visited);
            }
            return null;
        }

        private List<IndexArg> canonicalizeIndexArgs(List<IndexArg> rawArgs) {
            List<IndexArg> out = new ArrayList<>(rawArgs.size());
            for (IndexArg arg : rawArgs) {
                out.add(switch (arg) {
                    case IndexAll a -> a;
                    case IndexSingle s -> {
                        long v = ConstEval.evalInt(s.index(), Map.of(), "Array index");
                        yield new IndexSingle(s.span(), ConstEval.toSyntaxInt(s.index().span(), v));
                    }
                    case IndexRange r -> {
                        long lo = ConstEval.evalInt(r.low(), Map.of(), "Slice lower bound");
                        long hi = ConstEval.evalInt(r.high(), Map.of(), "Slice upper bound");
                        yield new IndexRange(r.span(),
                                ConstEval.toSyntaxInt(r.low().span(), lo),
                                ConstEval.toSyntaxInt(r.high().span(), hi));
                    }
                });
            }
            return out;
        }

        private static Exp rebuildIndexChain(Exp base, List<IndexArg> args, SourceSpan span) {
            Exp cur = base;
            for (IndexArg arg : args) {
                cur = new IndexExp(span, cur, arg);
            }
            return cur;
        }

        private static List<Exp> flattenUnionBranches(Exp exp) {
            List<Exp> out = new ArrayList<>();
            collectUnionBranches(exp, out);
            return out;
        }

        private static void collectUnionBranches(Exp exp, List<Exp> out) {
            if (exp instanceof Binary b && (b.op() == BinaryOp.Union || b.op() == BinaryOp.UnionCom)) {
                collectUnionBranches(b.left(), out);
                collectUnionBranches(b.right(), out);
            } else {
                out.add(exp);
            }
        }

        private String allocateMangledName(ScopeNode owner, String base, List<String> mangledParts,
                ScopeNode callScope) {
            Set<String> blocked = new HashSet<>(owner.reservedNames);
            Set<ScopeNode> subtypeScopes = Collections.newSetFromMap(new IdentityHashMap<>());
            collectInheritedNames(owner, blocked);
            collectSubtypeAndDescendantNames(owner, blocked, subtypeScopes);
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
            if (!isNameBlocked(candidate, owner, blocked, subtypeScopes) && owner.usedNames.add(candidate)) {
                return candidate;
            }
            String sep = (!candidate.isEmpty() && candidate.charAt(candidate.length() - 1) == '_') ? "" : "_";
            for (int suffix = 1; ; suffix++) {
                String alt = candidate + sep + suffix;
                if (!isNameBlocked(alt, owner, blocked, subtypeScopes) && owner.usedNames.add(alt)) {
                    return alt;
                }
            }
        }

        private boolean isNameBlocked(String candidate, ScopeNode owner, Set<String> blocked,
                Set<ScopeNode> subtypeScopes) {
            if (blocked.contains(candidate)) {
                return true;
            }
            if (isReservedByIndexed(owner, candidate)) {
                return true;
            }
            for (ScopeNode sub : subtypeScopes) {
                if (isReservedByIndexed(sub, candidate)) {
                    return true;
                }
            }
            if (owner == root) {
                for (String nestedBase : nestedIndexedBases) {
                    if (matchesIndexedBasePattern(nestedBase, candidate)) {
                        return true;
                    }
                }
            }
            return false;
        }

        private boolean isReservedByIndexed(ScopeNode scope, String candidate) {
            for (PendingClafer pc : scope.pendingIndexed.values()) {
                if (matchesPendingIndexedElement(pc, candidate)) {
                    return true;
                }
            }
            for (String base : scope.reservedIndexedBases) {
                if (matchesIndexedBasePattern(base, candidate)) {
                    return true;
                }
            }
            return false;
        }

        private static boolean matchesPendingIndexedElement(PendingClafer pc, String candidate) {
            String baseName = pc.decl().name().text();
            String prefix = (!baseName.isEmpty() && baseName.charAt(baseName.length() - 1) == '_')
                    ? baseName : baseName + "_";
            if (!candidate.startsWith(prefix)) {
                return false;
            }
            String tail = candidate.substring(prefix.length());
            String[] parts = tail.split("_", -1);
            List<Exp> dimExps = pc.decl().dimensions();
            if (parts.length != dimExps.size()) {
                return false;
            }
            for (int i = 0; i < parts.length; i++) {
                long idx;
                try {
                    if (parts[i].isEmpty() || !Character.isDigit(parts[i].charAt(0))) {
                        return false;
                    }
                    idx = Long.parseLong(parts[i]);
                } catch (NumberFormatException e) {
                    return false;
                }
                if (idx < 0) {
                    return false;
                }
                try {
                    long dim = ConstEval.evalInt(dimExps.get(i), pc.env(), "Indexed sequence size");
                    if (dim <= 0 || idx >= dim) {
                        return false;
                    }
                } catch (EvalException ex) {
                    // Dimension cannot be evaluated yet; conservatively treat matching index as reserved
                }
            }
            return true;
        }

        private static boolean matchesIndexedBasePattern(String baseName, String candidate) {
            String prefix = (!baseName.isEmpty() && baseName.charAt(baseName.length() - 1) == '_')
                    ? baseName : baseName + "_";
            if (!candidate.startsWith(prefix) || candidate.length() == prefix.length()) {
                return false;
            }
            String tail = candidate.substring(prefix.length());
            String[] parts = tail.split("_", -1);
            for (String part : parts) {
                if (part.isEmpty()) {
                    return false;
                }
                for (int i = 0; i < part.length(); i++) {
                    if (!Character.isDigit(part.charAt(i))) {
                        return false;
                    }
                }
            }
            return true;
        }

        private void collectSubtypeAndDescendantNames(ScopeNode owner, Set<String> out,
                Set<ScopeNode> subtypeScopes) {
            if (owner == null || owner == root) {
                return;
            }
            // 1. Check all already-created ScopeNodes that are descendants or transitive subtypes of owner
            for (ScopeNode s : allScopes) {
                if (s == owner) {
                    continue;
                }
                if (isDescendantOf(s, owner) || isTransitiveStaticSubtypeOf(s, owner)) {
                    subtypeScopes.add(s);
                    out.addAll(s.usedNames);
                    out.addAll(s.reservedNames);
                    out.addAll(s.children.keySet());
                    out.addAll(s.templates.keySet());
                }
            }
            // 2. Also inspect raw AST subtypes (not yet expanded) so forward-order monomorphization
            //    on a base clafer avoids names declared in its subtypes (BidirectionalHygienicExpansion)
            Deque<String> superNames = new ArrayDeque<>();
            Set<String> seenSuperNames = new HashSet<>();
            if (seenSuperNames.add(owner.name)) {
                superNames.add(owner.name);
            }
            if (owner.templateOriginName != null && seenSuperNames.add(owner.templateOriginName)) {
                superNames.add(owner.templateOriginName);
            }
            Set<Clafer> visitedRaw = Collections.newSetFromMap(new IdentityHashMap<>());
            while (!superNames.isEmpty()) {
                String supName = superNames.poll();
                List<Clafer> subs = rawSubtypesBySuperName.get(supName);
                if (subs == null) {
                    continue;
                }
                for (Clafer sub : subs) {
                    if (!visitedRaw.add(sub)) {
                        continue;
                    }
                    sub.elements().ifPresent(es -> collectRawMemberNames(es.elements(), out));
                    String subName = sub.name().text();
                    if (seenSuperNames.add(subName)) {
                        superNames.add(subName);
                    }
                }
            }
        }

        private void collectRawMemberNames(List<Element> elements, Set<String> out) {
            for (Element el : elements) {
                switch (el) {
                    case Clafer c -> {
                        out.add(c.name().text());
                        c.elements().ifPresent(es -> collectRawMemberNames(es.elements(), out));
                    }
                    case ClaferUse u -> {
                        out.add(u.name().path().get(u.name().path().size() - 1).text());
                        u.elements().ifPresent(es -> collectRawMemberNames(es.elements(), out));
                    }
                    case ForLoop f -> collectRawMemberNames(f.elements().elements(), out);
                    case StaticIf s -> {
                        collectRawMemberNames(s.thenElements().elements(), out);
                        s.elseElements().ifPresent(es -> collectRawMemberNames(es.elements(), out));
                    }
                    default -> {
                    }
                }
            }
        }

        private static boolean isDescendantOf(ScopeNode node, ScopeNode ancestor) {
            for (ScopeNode cur = node.parent; cur != null; cur = cur.parent) {
                if (cur == ancestor) {
                    return true;
                }
            }
            return false;
        }

        private boolean isTransitiveStaticSubtypeOf(ScopeNode node, ScopeNode target) {
            Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
            visited.add(node);
            for (ScopeNode cur = resolveStaticSuperScope(node); cur != null && visited.add(cur);
                    cur = resolveStaticSuperScope(cur)) {
                if (cur == target) {
                    return true;
                }
            }
            return false;
        }

        private ScopeNode resolveStaticSuperScope(ScopeNode node) {
            if (node == null || node.superClafer.isEmpty()) {
                return null;
            }
            return resolveStaticSuperExp(node.superClafer.get().exp(),
                    node.parent != null ? node.parent : root, node);
        }

        private ScopeNode resolveStaticSuperExp(Exp exp, ScopeNode from, ScopeNode self) {
            if (exp instanceof ClaferId id && id.name().path().size() == 1) {
                String name = id.name().path().get(0).text();
                if (isPrimitiveType(name) || name.equals("clafer")
                        || name.equals("root") || name.equals("noclafer")) {
                    return null;
                }
                // Match Symbols.superByName: nearest abstract child in from/superChain, then global unique abstract
                Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
                for (ScopeNode cur = from; cur != null && visited.add(cur); cur = resolveStaticSuperScope(cur)) {
                    ScopeNode found = lookupStaticAbstractChildDirect(cur, name, self);
                    if (found != null) {
                        return found;
                    }
                }
                ScopeNode topDirect = lookupStaticAbstractChildDirect(root, name, self);
                if (topDirect != null) {
                    return topDirect;
                }
                ScopeNode unique = null;
                for (ScopeNode s : allScopes) {
                    if (s.isAbstract && s != self && s.name.equals(name)) {
                        if (unique != null && unique != s) {
                            return null;
                        }
                        unique = s;
                    }
                }
                return unique;
            }
            ScopeNode target = resolveStaticTargetScope(exp, from);
            return target != null && target != self && target.isAbstract ? target : null;
        }

        private ScopeNode lookupStaticAbstractChildDirect(ScopeNode scope, String name, ScopeNode self) {
            ScopeNode direct = scope.children.get(name);
            if (direct != null && direct != self && direct.isAbstract) {
                return direct;
            }
            PendingClafer pc = scope.pendingClafers.get(name);
            if (pc != null && pc.decl().isAbstract()) {
                scope.pendingClafers.remove(name);
                ScopeNode expanded = expandPendingClafer(pc, scope);
                if (expanded != null && expanded != self && expanded.isAbstract) {
                    return expanded;
                }
            }
            return null;
        }

        private void collectInheritedNames(ScopeNode scope, Set<String> out) {
            if (scope == null || scope.superClafer.isEmpty()) {
                return;
            }
            Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
            visited.add(scope);
            ScopeNode cur = resolveStaticSuperScope(scope);
            while (cur != null && visited.add(cur)) {
                out.addAll(cur.usedNames);
                out.addAll(cur.reservedNames);
                out.addAll(cur.children.keySet());
                out.addAll(cur.templates.keySet());
                cur = resolveStaticSuperScope(cur);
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
                    ScopeNode sup = resolveStaticSuperScope(s);
                    while (sup != null && sup != owner && visited.add(sup)) {
                        out.addAll(sup.usedNames);
                        out.addAll(sup.reservedNames);
                        out.addAll(sup.children.keySet());
                        sup = resolveStaticSuperScope(sup);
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
                    ScopeNode sup = resolveStaticSuperScope(s);
                    while (sup != null && sup != owner && visited.add(sup)) {
                        if (sup.usedNames.contains(name) || sup.reservedNames.contains(name)
                                || sup.children.containsKey(name)) {
                            return true;
                        }
                        sup = resolveStaticSuperScope(sup);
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
                ScopeNode sup = resolveStaticSuperScope(scope);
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
                ScopeNode sup = resolveStaticSuperScope(scope);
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
                ScopeNode sup = resolveStaticSuperScope(scope);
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
                    node.superScope = resolveSuperScope(node.superClafer.get().exp(),
                            node.parent != null ? node.parent : root, node);
                }
            } finally {
                node.superLinking = false;
                node.superLinked = true;
            }
            return node.superScope;
        }

        /**
         * Resolves a super-clafer expression matching {@link Symbols}'s
         * {@code superByName}/{@code superByPath}: only abstract clafers can be supers,
         * preventing a concrete local clafer from shadowing an abstract super, and
         * supporting global unique nested abstract supers.
         */
        private ScopeNode resolveSuperScope(Exp exp, ScopeNode from, ScopeNode self) {
            if (exp instanceof ClaferId id && id.name().path().size() == 1) {
                String name = id.name().path().get(0).text();
                if (isPrimitiveType(name) || name.equals("clafer")
                        || name.equals("root") || name.equals("noclafer")) {
                    return null;
                }
                // 1. Nearest abstract child in lexical parent or its superChain
                if (from != null && from != root) {
                    Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
                    for (ScopeNode cur = from; cur != null && visited.add(cur); cur = superScopeOf(cur)) {
                        ScopeNode child = cur.children.get(name);
                        if (child != null && child != self && child.isAbstract) {
                            return child;
                        }
                    }
                }
                // 2. Global unique abstract clafer anywhere in the model
                ScopeNode unique = null;
                for (ScopeNode s : allScopes) {
                    if (s.isAbstract && s != self && s.name.equals(name)) {
                        if (unique != null && unique != s) {
                            return null;
                        }
                        unique = s;
                    }
                }
                return unique;
            }
            ScopeNode target = resolveScopePath(exp, from, self);
            return target != null && target != self && target.isAbstract ? target : null;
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
                    LookupHit global = lookupGlobalUnique(name, true, skipSelf);
                    if (global == null) {
                        global = lookupGlobalUnique(name, false, skipSelf);
                    }
                    if (global != null && global.indexed() != null) {
                        return resolvePhase2IndexedScope(global.indexed().owner(), name, args,
                                Collections.newSetFromMap(new IdentityHashMap<>()), skipSelf);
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
                if (isPrimitiveType(name) || name.equals("root") || name.equals("noclafer")) {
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
                // Global unique lookup matching Symbols.resolveFirst (abstract trees first, then concrete trees)
                LookupHit global = lookupGlobalUnique(name, true, skipSelf);
                if (global == null) {
                    global = lookupGlobalUnique(name, false, skipSelf);
                }
                if (global != null) {
                    return global.indexed() != null ? global.indexed().prototype() : global.clafer();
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
                    || b.op() == BinaryOp.IntersectionDeprecated || b.op() == BinaryOp.BitAnd)) {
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
                for (IndexedInfo info : cur.indexed.values()) {
                    if (info.prototype() != null && queued.add(info.prototype())) {
                        queue.add(info.prototype());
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
         * (2) enclosing non-root ancestors and their descendants (sibling containers);
         * (3) children of {@code ctx}'s own reference target;
         * (4) global unique lookup in top-level abstract trees, then concrete trees.
         */
        private LookupHit lookupLexical(ScopeNode ctx, String name) {
            if (ctx != null && ctx != root) {
                LookupHit own = lookupMemberHierarchy(ctx, name,
                        Collections.newSetFromMap(new IdentityHashMap<>()), null);
                if (own != null) {
                    return own;
                }
                LookupHit desc = lookupDescendants(ctx, name);
                if (desc != null) {
                    return desc;
                }
                for (ScopeNode anc = ctx.parent; anc != null && anc != root; anc = anc.parent) {
                    LookupHit hit = lookupMemberHierarchy(anc, name,
                            Collections.newSetFromMap(new IdentityHashMap<>()), null);
                    if (hit != null) {
                        return hit;
                    }
                }
                LookupHit ancDesc = lookupAncestorDescendantsUnique(ctx, name);
                if (ancDesc != null) {
                    return ancDesc;
                }
                ScopeNode refTarget = findRefTarget(ctx, Collections.newSetFromMap(new IdentityHashMap<>()));
                if (refTarget != null) {
                    LookupHit targetHit = lookupMember(refTarget, name);
                    if (targetHit != null) {
                        return targetHit;
                    }
                }
            } else if (ctx == root) {
                LookupHit top = lookupMemberHierarchy(root, name,
                        Collections.newSetFromMap(new IdentityHashMap<>()), null);
                if (top != null) {
                    return top;
                }
            }
            LookupHit absGlobal = lookupGlobalUnique(name, true, null);
            if (absGlobal != null) {
                return absGlobal;
            }
            return lookupGlobalUnique(name, false, null);
        }

        private LookupHit lookupAncestorDescendantsUnique(ScopeNode ctx, String name) {
            LookupHit unique = null;
            Set<Object> seenTargets = Collections.newSetFromMap(new IdentityHashMap<>());
            for (ScopeNode anc = ctx.parent; anc != null && anc != root; anc = anc.parent) {
                Deque<ScopeNode> queue = new ArrayDeque<>();
                Set<ScopeNode> queued = Collections.newSetFromMap(new IdentityHashMap<>());
                enqueueHierarchyChildren(anc, queue, queued);
                while (!queue.isEmpty()) {
                    ScopeNode cur = queue.poll();
                    LookupHit hit = lookupMemberHierarchy(cur, name,
                            Collections.newSetFromMap(new IdentityHashMap<>()), null);
                    if (hit != null) {
                        Object target = hit.indexed() != null ? hit.indexed() : hit.clafer();
                        if (seenTargets.add(target)) {
                            if (unique != null) {
                                return null;
                            }
                            unique = hit;
                        }
                    }
                    enqueueHierarchyChildren(cur, queue, queued);
                }
            }
            return unique;
        }

        private LookupHit lookupGlobalUnique(String name, boolean abstractTrees, ScopeNode skipSelf) {
            LookupHit unique = null;
            Set<Object> seenTargets = Collections.newSetFromMap(new IdentityHashMap<>());
            Deque<ScopeNode> queue = new ArrayDeque<>();
            Set<ScopeNode> queued = Collections.newSetFromMap(new IdentityHashMap<>());
            if (!abstractTrees) {
                IndexedInfo topIdx = root.indexed.get(name);
                if (topIdx != null) {
                    seenTargets.add(topIdx);
                    unique = new LookupHit(null, topIdx);
                }
                for (IndexedInfo info : root.indexed.values()) {
                    if (info.prototype() != null && !info.prototype().emitted && queued.add(info.prototype())) {
                        queue.add(info.prototype());
                    }
                }
            }
            for (ScopeNode top : root.children.values()) {
                if (top.isAbstract != abstractTrees) {
                    continue;
                }
                if (top != skipSelf && top.name.equals(name) && seenTargets.add(top)) {
                    if (unique != null) {
                        return null;
                    }
                    unique = new LookupHit(top, null);
                }
                if (queued.add(top)) {
                    queue.add(top);
                }
            }
            while (!queue.isEmpty()) {
                ScopeNode cur = queue.poll();
                LookupHit hit = lookupMemberHierarchy(cur, name,
                        Collections.newSetFromMap(new IdentityHashMap<>()), skipSelf);
                if (hit != null) {
                    Object target = hit.indexed() != null ? hit.indexed() : hit.clafer();
                    if (seenTargets.add(target)) {
                        if (unique != null) {
                            return null;
                        }
                        unique = hit;
                    }
                }
                enqueueHierarchyChildren(cur, queue, queued);
            }
            return unique;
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
                    lowerRefTarget(r.exp(), headerCtx)));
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

        private Exp lowerRefTarget(Exp exp, ScopeNode ctx) {
            try {
                PathResult res = lowerPath(exp, ctx, Map.of());
                if (!res.exps().isEmpty()) {
                    return collapsePath(res, exp.span());
                }
                if (res.primType() != null) {
                    Exp emptyPrim = emptyPrimitiveSet(exp.span(), res.primType());
                    if (emptyPrim != null) {
                        return emptyPrim;
                    }
                }
                if (res.elemScope() != null) {
                    ScopeNode targetType = findEmittedRefTargetType(res.elemScope());
                    if (targetType != null) {
                        Exp ref1 = qualifiedScopeExp(exp.span(), targetType);
                        Exp ref2 = qualifiedScopeExp(exp.span(), targetType);
                        return new Binary(exp.span(), BinaryOp.Difference, ref1, ref2);
                    }
                }
                diagnostics.add(new Diagnostic(exp.span(),
                        "Empty slice reference target has no superclafer or instantiated element to determine its target type"));
                return claferIdAt(exp.span(), "noclafer");
            } catch (EvalException ex) {
                diagnostics.add(ex.diagnostic);
                return exp;
            }
        }

        private ScopeNode findEmittedRefTargetType(ScopeNode elemScope) {
            if (elemScope.emitted && elemScope.isAbstract) {
                return elemScope;
            }
            Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
            visited.add(elemScope);
            for (ScopeNode sup = superScopeOf(elemScope); sup != null && visited.add(sup); sup = superScopeOf(sup)) {
                if (sup.emitted) {
                    return sup;
                }
            }
            return elemScope.emitted ? elemScope : null;
        }

        private Exp qualifiedScopeExp(SourceSpan span, ScopeNode node) {
            return qualifiedClaferIdAt(span, node.parent != null ? node.parent : root, node.name);
        }

        private Exp lowerExp(Exp exp, ScopeNode ctx, Map<String, LocalBinding> locals) {
            try {
                return collapsePath(lowerPath(exp, ctx, locals), exp.span());
            } catch (EvalException ex) {
                diagnostics.add(ex.diagnostic);
                return exp;
            }
        }

        private PathResult lowerPath(Exp exp, ScopeNode ctx, Map<String, LocalBinding> locals) {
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
                    Exp domExp = dom.exps().isEmpty()
                            ? claferIdAt(q.decl().exp().span(), "noclafer")
                            : collapsePath(dom, q.decl().exp().span());
                    Map<String, LocalBinding> inner = new HashMap<>(locals);
                    LocalBinding localBinding = new LocalBinding(dom.elemScope(), dom.primType(),
                            dom.alwaysEmpty(), dom.drefScope(), dom.drefPrim());
                    for (Ident local : q.decl().locals()) {
                        inner.put(local.text(), localBinding);
                    }
                    Exp body = lowerExp(q.body(), ctx, inner);
                    yield new PathResult(List.of(new Quantified(q.span(), q.quant(), q.disj(),
                            new Decl(q.decl().span(), q.decl().locals(), domExp), body)), null);
                }
                case Let l -> {
                    PathResult val = lowerPath(l.value(), ctx, locals);
                    Exp valExp = collapsePath(val, l.value().span());
                    Map<String, LocalBinding> inner = new HashMap<>(locals);
                    inner.put(l.local().text(), new LocalBinding(val.elemScope(), val.primType(),
                            val.alwaysEmpty(), val.drefScope(), val.drefPrim()));
                    PathResult body = lowerPath(l.body(), ctx, inner);
                    if (val.exps().isEmpty()) {
                        yield body;
                    }
                    yield new PathResult(List.of(new Let(l.span(), l.local(), valExp,
                            collapsePath(body, l.body().span()))), body.elemScope(), body.primType(),
                            false, body.alwaysEmpty(), body.drefScope(), body.drefPrim());
                }
                case FilteredAggregate a -> {
                    PathResult dom = lowerPath(a.domain(), ctx, locals);
                    // Keep an empty, typed object domain when its declaration is
                    // available. Folding it to an untyped literal here bypasses
                    // the resolver's body/filter checks and loses real/decimal sorts.
                    Exp domain = collapsePath(dom, a.domain().span());
                    ScopeNode emptyType = dom.exps().isEmpty() && dom.elemScope() != null && dom.elemScope().emitted
                            ? dom.elemScope() : null;
                    if (emptyType != null) {
                        Exp type = qualifiedScopeExp(a.domain().span(), emptyType);
                        domain = new Binary(a.domain().span(), BinaryOp.Difference, type, type);
                    }
                    Map<String, LocalBinding> inner = new HashMap<>(locals);
                    inner.put(a.local().text(), new LocalBinding(dom.elemScope(), dom.primType(),
                            emptyType == null && dom.alwaysEmpty(), dom.drefScope(), dom.drefPrim()));
                    PathResult body = lowerPath(a.body(), ctx, inner);
                    String prim = effectivePrimOf(body);
                    if (dom.exps().isEmpty() && emptyType == null) {
                        // An empty selection folds to the identity: 0 for sum, 1 for product.
                        Exp identity = emptyAggregateIdentity(a.span(), a.product() ? UnaryOp.Product : UnaryOp.Sum, prim);
                        yield new PathResult(List.of(identity == null
                                ? ConstEval.toSyntaxInt(a.span(), a.product() ? 1 : 0) : identity), null, prim);
                    }
                    yield new PathResult(List.of(new FilteredAggregate(a.span(), a.product(), a.local(),
                            domain, lowerExp(a.filter(), ctx, inner),
                            collapseEmptyAsPrim(body, a.body().span()))), null, prim);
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
                    Exp thExp = collapseEmptyAgainstPrim(th, el.primType(), i.then().span());
                    Exp elExp = collapseEmptyAgainstPrim(el, th.primType(), i.otherwise().span());
                    ScopeNode cs = sameLogicalSlotFamily(th.elemScope(), el.elemScope())
                            ? mergedLogicalScope(th.elemScope(), el.elemScope())
                            : commonScope(th.elemScope(), el.elemScope());
                    ScopeNode ds = cs == null ? commonDrefScope(th, el) : null;
                    String dp = cs == null && ds == null ? commonDrefPrim(th, el) : null;
                    yield new PathResult(List.of(new IfThenElse(i.span(), cond, thExp, elExp)),
                            cs, commonPrimType(th.primType(), el.primType()), false,
                            th.alwaysEmpty() && el.alwaysEmpty(), ds, dp);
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
                        boolean mergedFromSlice = l.fromSlice() || r.fromSlice();
                        if (l.exps().isEmpty() && r.exps().isEmpty()) {
                            ScopeNode cs = commonScope(l.elemScope(), r.elemScope());
                            ScopeNode ds = cs == null ? commonDrefScope(l, r) : null;
                            String dp = cs == null && ds == null ? commonDrefPrim(l, r) : null;
                            yield new PathResult(List.of(), cs,
                                    commonPrimType(l.primType(), r.primType()), mergedFromSlice, true, ds, dp);
                        }
                        if (l.exps().isEmpty()) {
                            yield r.withFromSlice(mergedFromSlice);
                        }
                        if (r.exps().isEmpty()) {
                            yield l.withFromSlice(mergedFromSlice);
                        }
                        boolean sameClaferFamily = l.elemScope() != null && r.elemScope() != null
                                && sameLogicalSlotFamily(l.elemScope(), r.elemScope());
                        boolean sameSlicePrim = mergedFromSlice && l.elemScope() == null && r.elemScope() == null
                                && l.primType() != null && l.primType().equals(r.primType());
                        if (sameClaferFamily || sameSlicePrim) {
                            long sum = (long) l.exps().size() + r.exps().size();
                            if (sum > MAX_EXPANSION_ELEMENTS) {
                                throw new EvalException(b.span(),
                                        "Union of slices exceeds maximum limit of " + MAX_EXPANSION_ELEMENTS
                                                + " elements");
                            }
                            // Syntactic union operands retain their occurrences for aggregates,
                            // whether written as individual indices, slices, or let-bound values.
                            List<Exp> combined = new ArrayList<>((int) sum);
                            combined.addAll(l.exps());
                            combined.addAll(r.exps());
                            ScopeNode mergedScope = sameClaferFamily
                                    ? mergedLogicalScope(l.elemScope(), r.elemScope()) : null;
                            String mergedPrim = sameSlicePrim ? l.primType() : null;
                            yield new PathResult(combined, mergedScope, mergedPrim, mergedFromSlice);
                        }
                    }
                    // On bitvectors '&' is bitwise; otherwise it is the deprecated set intersection.
                    BinaryOp op = b.op() != BinaryOp.BitAnd ? b.op()
                            : isBitVecPrim(effectivePrimOf(l)) || isBitVecPrim(effectivePrimOf(r))
                                    ? BinaryOp.BitAnd : BinaryOp.IntersectionDeprecated;
                    ScopeNode inferred = switch (op) {
                        case Difference -> l.elemScope();
                        case Union, UnionCom, Intersection, IntersectionDeprecated ->
                                commonScope(l.elemScope(), r.elemScope());
                        default -> null;
                    };
                    ScopeNode inferredDrefScope = switch (op) {
                        case Difference -> inferred == null ? l.drefScope() : null;
                        case Union, UnionCom, Intersection, IntersectionDeprecated ->
                                inferred == null ? commonDrefScope(l, r) : null;
                        default -> null;
                    };
                    String inferredDrefPrim = switch (op) {
                        case Difference -> inferred == null && inferredDrefScope == null ? l.drefPrim() : null;
                        case Union, UnionCom, Intersection, IntersectionDeprecated ->
                                inferred == null && inferredDrefScope == null ? commonDrefPrim(l, r) : null;
                        default -> null;
                    };
                    String inferredPrim = switch (op) {
                        case Difference -> l.primType();
                        case Union, UnionCom, Intersection, IntersectionDeprecated ->
                                commonPrimType(l.primType(), r.primType());
                        case Add, Sub, Mul, Div, Rem, BitAnd, BitOr, BitXor, Shl, AShr, LShr ->
                                commonPrimType(effectivePrimOf(l), effectivePrimOf(r));
                        default -> null;
                    };
                    boolean inferredEmpty = switch (op) {
                        case Difference -> l.alwaysEmpty();
                        case Intersection, IntersectionDeprecated -> l.alwaysEmpty() || r.alwaysEmpty();
                        case Union, UnionCom -> l.alwaysEmpty() && r.alwaysEmpty();
                        default -> false;
                    };
                    Exp lExp;
                    Exp rExp;
                    if (op == BinaryOp.Eq || op == BinaryOp.Neq
                            || op == BinaryOp.In || op == BinaryOp.NotIn
                            || op == BinaryOp.Difference || op == BinaryOp.Intersection
                            || op == BinaryOp.IntersectionDeprecated) {
                        lExp = collapseEmptyAgainstPrim(l, r.primType(), b.left().span());
                        rExp = collapseEmptyAgainstPrim(r, l.primType(), b.right().span());
                    } else if (op == BinaryOp.Lt || op == BinaryOp.Lte
                            || op == BinaryOp.Gt || op == BinaryOp.Gte
                            || op == BinaryOp.Add || op == BinaryOp.Sub
                            || op == BinaryOp.Mul || op == BinaryOp.Div
                            || op == BinaryOp.Rem || op == BinaryOp.BitAnd
                            || op == BinaryOp.BitOr || op == BinaryOp.BitXor
                            || op == BinaryOp.Shl || op == BinaryOp.AShr || op == BinaryOp.LShr) {
                        lExp = collapseEmptyAsPrim(l, b.left().span());
                        rExp = collapseEmptyAsPrim(r, b.right().span());
                    } else {
                        lExp = collapsePath(l, b.left().span());
                        rExp = collapsePath(r, b.right().span());
                    }
                    yield new PathResult(List.of(new Binary(b.span(), b.op(), lExp, rExp)), inferred, inferredPrim,
                            false, inferredEmpty, inferredDrefScope, inferredDrefPrim);
                }
                case Unary u -> {
                    PathResult arg = lowerPath(u.exp(), ctx, locals);
                    if (arg.exps().isEmpty()) {
                        if (u.op() == UnaryOp.Sum || u.op() == UnaryOp.Product) {
                            String prim = effectivePrimOf(arg);
                            Exp neutral = emptyAggregateIdentity(u.span(), u.op(), prim);
                            if (neutral != null) {
                                yield new PathResult(List.of(neutral), null, prim);
                            }
                        } else if (u.op() == UnaryOp.GMin || u.op() == UnaryOp.GMax) {
                            String prim = effectivePrimOf(arg);
                            if (isNumericPrim(prim) || isBitVecPrim(prim)) {
                                Exp emptySet = emptyPrimitiveSet(u.exp().span(), prim);
                                if (emptySet != null) {
                                    yield new PathResult(List.of(new Unary(u.span(), u.op(), emptySet)), null, prim);
                                }
                            }
                        }
                    }
                    String resultPrim = switch (u.op()) {
                        case Card -> "integer";
                        case Minus, BitNot, GMin, GMax, Sum, Product -> effectivePrimOf(arg);
                        default -> null;
                    };
                    Exp argExp = u.op() == UnaryOp.Minus || u.op() == UnaryOp.BitNot
                            ? collapseEmptyAsPrim(arg, u.exp().span())
                            : collapsePath(arg, u.exp().span());
                    yield new PathResult(List.of(new Unary(u.span(), u.op(), argExp)),
                            null, resultPrim);
                }
                case QuantExp q -> new PathResult(List.of(
                        new QuantExp(q.span(), q.quant(), lowerExp(q.exp(), ctx, locals))), null);
                case Literal l -> new PathResult(List.of(l), null, literalPrimType(l));
                case Call c -> {
                    List<Exp> args = new ArrayList<>(c.args().size());
                    List<String> prims = new ArrayList<>(c.args().size());
                    for (Exp a : c.args()) {
                        PathResult arg = lowerPath(a, ctx, locals);
                        prims.add(effectivePrimOf(arg));
                        args.add(collapseEmptyAsPrim(arg, a.span()));
                    }
                    yield new PathResult(List.of(new Call(c.span(), c.function(), args)), null,
                            callPrimType(c.function().text(), args, prims));
                }
                case TemplateApp t -> {
                    diagnostics.add(new Diagnostic(t.span(), "Unresolved template application"));
                    yield new PathResult(List.of(t), null);
                }
                default -> throw new IllegalStateException();
            };
        }

        private ScopeNode directRefScopeOf(PathResult pr) {
            if (pr.elemScope() != null) {
                return findRefTarget(pr.elemScope(), Collections.newSetFromMap(new IdentityHashMap<>()));
            }
            return pr.drefScope();
        }

        private String directRefPrimOf(PathResult pr) {
            if (pr.elemScope() != null) {
                return findDirectPrimitiveRefType(pr.elemScope());
            }
            return pr.drefPrim();
        }

        private String effectivePrimOf(PathResult pr) {
            if (pr.primType() != null) {
                return pr.primType();
            }
            if (pr.elemScope() != null) {
                return findEffectivePrimitiveType(pr.elemScope());
            }
            if (pr.drefScope() != null) {
                return findEffectivePrimitiveType(pr.drefScope());
            }
            return pr.drefPrim();
        }

        private ScopeNode commonDrefScope(PathResult l, PathResult r) {
            ScopeNode ls = directRefScopeOf(l);
            ScopeNode rs = directRefScopeOf(r);
            return ls != null && rs != null ? commonScope(ls, rs) : null;
        }

        private String commonDrefPrim(PathResult l, PathResult r) {
            String lp = directRefPrimOf(l);
            String rp = directRefPrimOf(r);
            return lp != null && rp != null ? commonPrimType(lp, rp) : null;
        }

        private Exp collapseEmptyAgainstPrim(PathResult side, String peerPrim, SourceSpan span) {
            if (side.exps().isEmpty() && side.primType() == null && peerPrim != null) {
                String eff = effectivePrimOf(side);
                if (eff != null) {
                    Exp emptyPrim = emptyPrimitiveSet(span, eff);
                    if (emptyPrim != null) {
                        return emptyPrim;
                    }
                }
            }
            return collapsePath(side, span);
        }

        private Exp collapseEmptyAsPrim(PathResult side, SourceSpan span) {
            if (side.exps().isEmpty() && side.primType() == null) {
                String eff = effectivePrimOf(side);
                if (eff != null) {
                    Exp emptyPrim = emptyPrimitiveSet(span, eff);
                    if (emptyPrim != null) {
                        return emptyPrim;
                    }
                }
            }
            return collapsePath(side, span);
        }

        private static boolean sameLogicalSlotFamily(ScopeNode a, ScopeNode b) {
            if (a == b) {
                return true;
            }
            if (a == null || b == null) {
                return false;
            }
            if (a.indexedOrigin != null && a.indexedOrigin == b.indexedOrigin) {
                return true;
            }
            return a.name.equals(b.name) && a.parent != null && b.parent != null
                    && sameLogicalSlotFamily(a.parent, b.parent);
        }

        private static ScopeNode mergedLogicalScope(ScopeNode a, ScopeNode b) {
            if (a == b) {
                return a;
            }
            if (a.indexedOrigin != null && a.indexedOrigin == b.indexedOrigin) {
                return a.indexedOrigin.prototype();
            }
            ScopeNode mergedParent = mergedLogicalScope(a.parent, b.parent);
            if (mergedParent != null) {
                ScopeNode child = mergedParent.children.get(a.name);
                if (child != null) {
                    return child;
                }
            }
            return a;
        }

        private String findDirectPrimitiveRefType(ScopeNode scope) {
            if (scope == null) {
                return null;
            }
            Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
            for (ScopeNode cur = scope; cur != null && visited.add(cur); cur = superScopeOf(cur)) {
                if (cur.reference.isPresent()) {
                    return extractPrimitiveRefType(cur.reference.get().exp());
                }
                if (cur.prototypeSuperTemplate != null) {
                    String fromTmpl = findDirectPrimitiveRefTypeFromTemplate(cur.prototypeSuperTemplate,
                            Collections.newSetFromMap(new IdentityHashMap<>()));
                    if (fromTmpl != null) {
                        return fromTmpl;
                    }
                }
            }
            return null;
        }

        private String findDirectPrimitiveRefTypeFromTemplate(TemplateDef def, Set<TemplateDef> visited) {
            if (def == null || !visited.add(def)) {
                return null;
            }
            Clafer c = def.decl;
            if (c.reference().isPresent()) {
                return extractPrimitiveRefType(c.reference().get().exp());
            }
            if (c.superClafer().isPresent()) {
                Exp supExp = c.superClafer().get().exp();
                String primSuper = extractPrimitiveRefType(supExp);
                if (primSuper != null) {
                    return primSuper;
                }
                TemplateDef supTmpl = findUninstantiatedTemplateDef(supExp, def.owner);
                if (supTmpl != null) {
                    return findDirectPrimitiveRefTypeFromTemplate(supTmpl, visited);
                }
                ScopeNode supScope = resolveSuperScope(supExp, def.owner, null);
                if (supScope != null) {
                    return findDirectPrimitiveRefType(supScope);
                }
            }
            return null;
        }

        private String findEffectivePrimitiveType(ScopeNode scope) {
            if (scope == null) {
                return null;
            }
            Set<ScopeNode> visited = Collections.newSetFromMap(new IdentityHashMap<>());
            ScopeNode cur = scope;
            while (cur != null && visited.add(cur)) {
                String direct = findDirectPrimitiveRefType(cur);
                if (direct != null) {
                    return direct;
                }
                cur = findRefTarget(cur, Collections.newSetFromMap(new IdentityHashMap<>()));
            }
            return null;
        }

        private String findChildPrimitiveTypeInTemplate(TemplateDef def, String member, Set<TemplateDef> visited) {
            if (def == null || !visited.add(def)) {
                return null;
            }
            if (def.decl.elements().isPresent()) {
                for (Element el : def.decl.elements().get().elements()) {
                    if (el instanceof Clafer child && child.name().text().equals(member)) {
                        if (child.reference().isPresent()) {
                            return extractPrimitiveRefType(child.reference().get().exp());
                        }
                        if (child.superClafer().isPresent()) {
                            String primSuper = extractPrimitiveRefType(child.superClafer().get().exp());
                            if (primSuper != null) {
                                return primSuper;
                            }
                            ScopeNode sup = resolveSuperScope(child.superClafer().get().exp(), def.owner, null);
                            if (sup != null) {
                                return findEffectivePrimitiveType(sup);
                            }
                        }
                    }
                }
            }
            if (def.decl.superClafer().isPresent()) {
                TemplateDef supTmpl = findUninstantiatedTemplateDef(def.decl.superClafer().get().exp(), def.owner);
                if (supTmpl != null) {
                    return findChildPrimitiveTypeInTemplate(supTmpl, member, visited);
                }
            }
            return null;
        }

        private static String extractPrimitiveRefType(Exp exp) {
            return switch (exp) {
                case Literal l -> literalPrimType(l);
                case Call c when BitVec.isTypeName(c.function().text()) -> c.function().text();
                case Unary u when u.op() == UnaryOp.Minus -> extractPrimitiveRefType(u.exp());
                case ClaferId id -> {
                    String name = id.name().path().get(id.name().path().size() - 1).text();
                    yield switch (name) {
                        case "int", "integer" -> "integer";
                        case "decimal", "double", "real", "string" -> name;
                        default -> isBitVecPrim(name) ? name : null;
                    };
                }
                case Binary b when b.op() == BinaryOp.Union || b.op() == BinaryOp.UnionCom
                        || b.op() == BinaryOp.Difference || b.op() == BinaryOp.Intersection
                        || b.op() == BinaryOp.IntersectionDeprecated
                        || b.op() == BinaryOp.Add || b.op() == BinaryOp.Sub
                        || b.op() == BinaryOp.BitAnd
                        || b.op() == BinaryOp.Mul || b.op() == BinaryOp.Div || b.op() == BinaryOp.Rem ->
                        commonPrimType(extractPrimitiveRefType(b.left()), extractPrimitiveRefType(b.right()));
                default -> null;
            };
        }

        private static String literalPrimType(Literal l) {
            return switch (l.kind()) {
                case Int -> "integer";
                case Real -> "decimal";
                case Double -> "double";
                case Str -> "string";
            };
        }

        private static String commonPrimType(String a, String b) {
            if (a == null) {
                return b;
            }
            if (b == null || a.equals(b)) {
                return a;
            }
            if (a.equals("string") || b.equals("string")) {
                return null;
            }
            if (isBitVecPrim(a) || isBitVecPrim(b)) {
                // Integer literals take the width of the bitvector operand.
                return a.equals("integer") ? b : b.equals("integer") ? a : null;
            }
            if ((a.equals("decimal") && b.equals("integer")) || (a.equals("integer") && b.equals("decimal"))) {
                return "decimal";
            }
            if ((a.equals("double") && b.equals("integer")) || (a.equals("integer") && b.equals("double"))) {
                return "double";
            }
            if (isNumericPrim(a) && isNumericPrim(b)) {
                return "real";
            }
            return null;
        }

        private static boolean isBitVecPrim(String p) {
            return BitVec.isTypeName(p);
        }

        /** The primitive type a bitvector call returns, or null for a Boolean or unknown one. */
        private static String callPrimType(String function, List<Exp> args, List<String> prims) {
            if (BitVec.isTypeName(function)) {
                return function;
            }
            String name = BitVec.canonicalCall(function);
            if (BitVec.isComparisonCall(name)) {
                return null;
            }
            try {
                return switch (name) {
                    case "toUInt", "toSInt" -> "integer";
                    case "extract" -> args.size() != 3 ? null : bitVecPrim(Math.addExact(1, Math.subtractExact(
                            ConstEval.evalInt(args.get(1), Map.of()), ConstEval.evalInt(args.get(2), Map.of()))));
                    case "zext", "sext" -> args.size() != 2 ? null
                            : bitVecPrim(ConstEval.evalInt(args.get(1), Map.of()));
                    case "bvconcat" -> {
                        long width = 0;
                        for (String prim : prims) {
                            if (!isBitVecPrim(prim)) {
                                yield null;
                            }
                            width += BitVec.parseWidth(prim).getAsInt();
                        }
                        yield bitVecPrim(width);
                    }
                    default -> prims.stream().filter(StaticExpansion.Expander::isBitVecPrim).findFirst().orElse(null);
                };
            } catch (EvalException | ArithmeticException e) {
                return null; // The resolver reports invalid arguments.
            }
        }

        private static String bitVecPrim(long width) {
            return width >= 1 && width <= BitVec.MAX_WIDTH ? BitVec.typeName((int) width) : null;
        }

        private static Exp bitVecLiteral(SourceSpan span, String primType, String value) {
            return new Call(span, new Ident(span, primType), List.of(new Literal(span, LiteralKind.Int, value)));
        }

        private static boolean isNumericPrim(String p) {
            return "integer".equals(p) || "int".equals(p) || "decimal".equals(p)
                    || "double".equals(p) || "real".equals(p);
        }

        private static Exp emptyPrimitiveSet(SourceSpan span, String primType) {
            if (primType == null) {
                return null;
            }
            return switch (primType) {
                case "integer", "int", "real" -> new Binary(span, BinaryOp.Difference,
                        new Literal(span, LiteralKind.Int, "0"),
                        new Literal(span, LiteralKind.Int, "0"));
                case "decimal" -> new Binary(span, BinaryOp.Difference,
                        new Literal(span, LiteralKind.Real, "0.0"),
                        new Literal(span, LiteralKind.Real, "0.0"));
                case "double" -> new Binary(span, BinaryOp.Difference,
                        new Literal(span, LiteralKind.Double, "0.0e0"),
                        new Literal(span, LiteralKind.Double, "0.0e0"));
                case "string" -> new Binary(span, BinaryOp.Difference,
                        new Literal(span, LiteralKind.Str, "\"\""),
                        new Literal(span, LiteralKind.Str, "\"\""));
                default -> isBitVecPrim(primType) ? new Binary(span, BinaryOp.Difference,
                        bitVecLiteral(span, primType, "0"), bitVecLiteral(span, primType, "0")) : null;
            };
        }

        private static Exp emptyAggregateIdentity(SourceSpan span, UnaryOp op, String primType) {
            if (primType == null) {
                return null;
            }
            if (op == UnaryOp.Sum) {
                return switch (primType) {
                    case "integer", "int", "real" -> new Literal(span, LiteralKind.Int, "0");
                    case "decimal" -> new Literal(span, LiteralKind.Real, "0.0");
                    case "double" -> new Literal(span, LiteralKind.Double, "0.0e0");
                    default -> isBitVecPrim(primType) ? bitVecLiteral(span, primType, "0") : null;
                };
            }
            if (op == UnaryOp.Product) {
                return switch (primType) {
                    case "integer", "int", "real" -> new Literal(span, LiteralKind.Int, "1");
                    case "double" -> new Literal(span, LiteralKind.Double, "1.0e0");
                    default -> isBitVecPrim(primType) ? bitVecLiteral(span, primType, "1") : null;
                };
            }
            return null;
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

        private PathResult lowerBareIdent(ClaferId id, ScopeNode ctx, Map<String, LocalBinding> locals) {
            String text = id.name().path().get(id.name().path().size() - 1).text();
            if (id.name().path().size() == 1) {
                if (text.equals("this")) {
                    return new PathResult(List.of(id), ctx);
                }
                if (text.equals("parent")) {
                    return new PathResult(List.of(id), ctx != null ? ctx.parent : null);
                }
                if (text.equals("dref")) {
                    ScopeNode refTarget = ctx != null
                            ? findRefTarget(ctx, Collections.newSetFromMap(new IdentityHashMap<>())) : null;
                    String prim = refTarget == null && ctx != null ? findDirectPrimitiveRefType(ctx) : null;
                    return new PathResult(List.of(id), refTarget, prim);
                }
                if (text.equals("root") || text.equals("noclafer") || isPrimitiveType(text)) {
                    String prim = isPrimitiveType(text)
                            ? (text.equals("int") ? "integer" : text) : null;
                    return new PathResult(List.of(id), null, prim);
                }
                if (locals.containsKey(text)) {
                    LocalBinding binding = locals.get(text);
                    if (binding.alwaysEmpty()) {
                        return new PathResult(List.of(), binding.elemScope(), binding.primType(), true, true,
                                binding.drefScope(), binding.drefPrim());
                    }
                    return new PathResult(List.of(id), binding.elemScope(), binding.primType(), false, false,
                            binding.drefScope(), binding.drefPrim());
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
                if (!info.owner().emitted || names.isEmpty()) {
                    return new PathResult(List.of(), info.prototype(), null, true);
                }
                List<Exp> exps = new ArrayList<>(names.size());
                for (String n : names) {
                    exps.add(claferIdAt(id.span(), n));
                }
                return new PathResult(exps, info.prototype(), null, true);
            }
            if (!hit.clafer().emitted) {
                return new PathResult(List.of(), hit.clafer(), null, true);
            }
            return new PathResult(List.of(id), hit.clafer());
        }

        private PathResult lowerJoin(Binary join, ScopeNode ctx, Map<String, LocalBinding> locals) {
            PathResult left = lowerPath(join.left(), ctx, locals);
            if (join.right() instanceof ClaferId rightId) {
                String member = rightId.name().path().get(rightId.name().path().size() - 1).text();
                if (member.equals("dref")) {
                    ScopeNode nextScope = directRefScopeOf(left);
                    String nextPrim = nextScope == null ? directRefPrimOf(left) : null;
                    if (left.alwaysEmpty()
                            && (left.exps().isEmpty() || nextScope != null || nextPrim != null)) {
                        return emptyAfterReceiver(left, nextScope, nextPrim, left.fromSlice(), join.span());
                    }
                    List<Exp> out = new ArrayList<>(left.exps().size());
                    for (Exp l : left.exps()) {
                        out.add(new Binary(join.span(), BinaryOp.Join, l, rightId));
                    }
                    return new PathResult(out, nextScope, nextPrim, left.fromSlice());
                }
                if (member.equals("parent")) {
                    ScopeNode nextScope = left.elemScope() != null ? left.elemScope().parent : null;
                    if (left.alwaysEmpty()) {
                        return emptyAfterReceiver(left, nextScope, null, left.fromSlice(), join.span());
                    }
                    List<Exp> out = new ArrayList<>(left.exps().size());
                    for (Exp l : left.exps()) {
                        out.add(new Binary(join.span(), BinaryOp.Join, l, rightId));
                    }
                    return new PathResult(out, nextScope, null, left.fromSlice());
                }
                ScopeNode memberBase = left.elemScope() != null ? left.elemScope() : left.drefScope();
                LookupHit hit = memberBase != null ? lookupMember(memberBase, member) : null;
                if (hit == null && memberBase != null) {
                    TemplateDef uninst = lookupTemplateOnScopePhase2(memberBase, member,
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
                        return new PathResult(List.of(), info.prototype(), null, true);
                    }
                    List<String> names = expandSliceNames(info, List.of(), rightId.span());
                    if (!info.owner().emitted || names.isEmpty()) {
                        return emptyAfterReceiver(left, info.prototype(), true, join.span());
                    }
                    long prod = (long) left.exps().size() * names.size();
                    if (prod > MAX_EXPANSION_ELEMENTS) {
                        throw new EvalException(join.span(),
                                "Expanded join over '" + member + "' exceeds maximum limit of "
                                        + MAX_EXPANSION_ELEMENTS + " elements");
                    }
                    countExpansion(join.span(), (int) prod);
                    List<Exp> out = new ArrayList<>((int) prod);
                    for (Exp l : left.exps()) {
                        for (String n : names) {
                            out.add(new Binary(join.span(), BinaryOp.Join, l, claferIdAt(rightId.span(), n)));
                        }
                    }
                    return new PathResult(out, info.prototype(), null, true);
                }
                ScopeNode nextScope = hit != null ? hit.clafer() : null;
                String fallbackPrim = null;
                if (nextScope == null && left.exps().isEmpty() && memberBase != null
                        && memberBase.prototypeSuperTemplate != null) {
                    fallbackPrim = findChildPrimitiveTypeInTemplate(memberBase.prototypeSuperTemplate, member,
                            Collections.newSetFromMap(new IdentityHashMap<>()));
                }
                if (left.alwaysEmpty()
                        && (left.exps().isEmpty() || nextScope != null || fallbackPrim != null)) {
                    return emptyAfterReceiver(left, nextScope, fallbackPrim, left.fromSlice(), join.span());
                }
                List<Exp> out = new ArrayList<>(left.exps().size());
                for (Exp l : left.exps()) {
                    out.add(new Binary(join.span(), BinaryOp.Join, l, rightId));
                }
                return new PathResult(out, nextScope, null, left.fromSlice());
            }
            PathResult right = lowerPath(join.right(), ctx, locals);
            Exp lExp = collapsePath(left, join.left().span());
            Exp rExp = collapsePath(right, join.right().span());
            return new PathResult(List.of(new Binary(join.span(), BinaryOp.Join, lExp, rExp)),
                    right.elemScope(), right.primType());
        }

        /** An empty selection still evaluates its receiver under strict definedness. */
        private PathResult emptyAfterReceiver(PathResult receiver, ScopeNode elemScope,
                boolean slice, SourceSpan span) {
            return emptyAfterReceiver(receiver, elemScope, null, slice, span);
        }

        private PathResult emptyAfterReceiver(PathResult receiver, ScopeNode elemScope,
                String resultPrim, boolean slice, SourceSpan span) {
            if (receiver.exps().isEmpty()) {
                return new PathResult(List.of(), elemScope, resultPrim, slice);
            }
            ScopeNode target = elemScope == null ? null : findEmittedRefTargetType(elemScope);
            String prim = resultPrim != null ? resultPrim
                    : target == null ? findEffectivePrimitiveType(elemScope) : null;
            Exp empty = target == root ? claferIdAt(span, "noclafer") : target == null
                    ? collapsePath(new PathResult(List.of(), null, prim), span)
                    : new Binary(span, BinaryOp.Difference,
                            qualifiedScopeExp(span, target), qualifiedScopeExp(span, target));
            Exp condition = receiverProbe(collapsePath(receiver, span));
            Exp guarded = new IfThenElse(span, condition, empty, empty);
            return new PathResult(List.of(guarded), elemScope,
                    resultPrim, slice, true, null, null);
        }

        private Exp receiverProbe(Exp value) {
            // A conditional may select unrelated generated slot types. Probe
            // each branch before combining them so no common slot supertype is
            // needed merely to preserve strict condition/branch definedness.
            if (value instanceof IfThenElse conditional) {
                return new IfThenElse(value.span(), conditional.condition(),
                        receiverProbe(conditional.then()), receiverProbe(conditional.otherwise()));
            }
            return new QuantExp(value.span(), Quant.Some, value);
        }

        private static boolean isSliceArgs(List<IndexArg> args, int rank) {
            if (args.size() < rank) {
                return true;
            }
            for (IndexArg arg : args) {
                if (!(arg instanceof IndexSingle)) {
                    return true;
                }
            }
            return false;
        }

        private PathResult lowerIndexChain(Exp exp, ScopeNode ctx, Map<String, LocalBinding> locals) {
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
                    throw new EvalException(exp.span(), "'" + name
                            + "' is a local variable, not an indexed clafer;"
                            + " add a space before '[' if you meant a constraint");
                }
                LookupHit hit = lookupLexical(ctx, name);
                if (hit == null || hit.indexed() == null) {
                    throw new EvalException(id.span(), "'" + name
                            + "' is not an indexed clafer; add a space before '[' if you meant a constraint");
                }
                IndexedInfo info = hit.indexed();
                boolean slice = isSliceArgs(args, info.dims().length);
                List<String> names = expandSliceNames(info, args, exp.span());
                if (!info.owner().emitted || names.isEmpty()) {
                    return new PathResult(List.of(), info.prototype(), null, slice);
                }
                List<Exp> out = new ArrayList<>(names.size());
                for (String n : names) {
                    out.add(claferIdAt(id.span(), n));
                }
                ScopeNode elemScope = names.size() == 1
                        ? info.owner().children.getOrDefault(names.get(0), info.prototype())
                        : info.prototype();
                return new PathResult(out, elemScope, null, slice);
            }

            if (base instanceof Binary join && join.op() == BinaryOp.Join && join.right() instanceof ClaferId rightId) {
                String member = rightId.name().path().get(rightId.name().path().size() - 1).text();
                PathResult recv = lowerPath(join.left(), ctx, locals);
                ScopeNode recvBase = recv.elemScope() != null ? recv.elemScope() : recv.drefScope();
                if (recvBase != null) {
                    LookupHit hit = lookupMember(recvBase, member);
                    if (hit == null || hit.indexed() == null) {
                        throw new EvalException(rightId.span(),
                                "'" + member + "' in '" + recvBase.name
                                        + "' is not an indexed clafer;"
                                        + " add a space before '[' if you meant a constraint");
                    }
                    IndexedInfo info = hit.indexed();
                    boolean slice = recv.fromSlice() || isSliceArgs(args, info.dims().length);
                    List<String> names = expandSliceNames(info, args, exp.span());
                    ScopeNode elemScope = names.size() == 1
                            ? info.owner().children.getOrDefault(names.get(0), info.prototype())
                            : info.prototype();
                    if (recv.exps().isEmpty() || !info.owner().emitted || names.isEmpty()) {
                        return emptyAfterReceiver(recv, elemScope, slice, exp.span());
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
                    return new PathResult(out, elemScope, null, slice);
                }
                // Fallback when receiver scope could not be statically resolved (e.g., complex expression):
                // expand explicit indices/ranges without wildcard '*'
                boolean slice = recv.fromSlice() || args.stream().anyMatch(a -> !(a instanceof IndexSingle));
                List<String> names = expandUncheckedNames(member, args, exp.span());
                if (recv.exps().isEmpty() || names.isEmpty()) {
                    return emptyAfterReceiver(recv, null, slice, exp.span());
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
                return new PathResult(out, null, null, slice);
            }

            throw new EvalException(exp.span(),
                    "Only indexed clafers can be subscripted with '[...]';"
                            + " add a space before '[' if you meant a constraint");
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
                if (!sb.isEmpty() && sb.charAt(sb.length() - 1) != '_') {
                    sb.append('_');
                }
                sb.append(idx);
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
                if (result.primType() != null) {
                    Exp emptyPrim = emptyPrimitiveSet(span, result.primType());
                    if (emptyPrim != null) {
                        return emptyPrim;
                    }
                }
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

        private static Exp balancedFold(List<Exp> terms, int from, int to, BinaryOp op, SourceSpan span) {
            if (to - from == 1) return terms.get(from);
            int mid = (from + to) >>> 1;
            return new Binary(span, op, balancedFold(terms, from, mid, op, span),
                    balancedFold(terms, mid, to, op, span));
        }

        private static ClaferId claferIdAt(SourceSpan span, String name) {
            return new ClaferId(span, new Name(span, List.of(new Ident(span, name))));
        }

        private static final int MAX_FOLD_INT_BITS = 256;
        private static final int MAX_FOLD_NODES = 64;
        private static final java.math.BigInteger MAX_SIGNED_FOLD = java.math.BigInteger.valueOf(Long.MAX_VALUE);
        private static final java.math.BigInteger MIN_SIGNED_FOLD = MAX_SIGNED_FOLD.negate();

        /**
         * Only emit folded literals whose magnitude fits in signed 64-bit {@code long}
         * ({@code -Long.MAX_VALUE..Long.MAX_VALUE}), so {@code Resolver} always accepts the
         * resulting literal in unbounded {@code integer} contexts too.
         */
        private static boolean fitsInSignedFoldRange(java.math.BigInteger value) {
            return value.compareTo(MIN_SIGNED_FOLD) >= 0 && value.compareTo(MAX_SIGNED_FOLD) <= 0;
        }

        private static Exp tryFoldStaticIntBinary(SourceSpan span, BinaryOp op, Exp left, Exp right) {
            if (op != BinaryOp.Add && op != BinaryOp.Sub && op != BinaryOp.Mul
                    && op != BinaryOp.Div && op != BinaryOp.Rem) {
                return null;
            }
            int[] visits = new int[1];
            java.math.BigInteger l = tryEvalFoldableInt(left, visits);
            if (l == null) {
                return null;
            }
            java.math.BigInteger r = tryEvalFoldableInt(right, visits);
            if (r == null) {
                return null;
            }
            java.math.BigInteger result = switch (op) {
                case Add -> l.add(r);
                case Sub -> l.subtract(r);
                case Mul -> l.multiply(r);
                case Div -> r.signum() == 0 ? null : l.divide(r);
                case Rem -> r.signum() == 0 ? null : l.remainder(r);
                default -> null;
            };
            if (result == null || !fitsInSignedFoldRange(result)) {
                return null;
            }
            return bigIntToSyntaxExp(span, result);
        }

        private static java.math.BigInteger tryEvalFoldableInt(Exp exp, int[] visits) {
            if (++visits[0] > MAX_FOLD_NODES) {
                return null;
            }
            return switch (exp) {
                case Literal l -> {
                    if (l.kind() != LiteralKind.Int) {
                        yield null;
                    }
                    try {
                        java.math.BigInteger v = BitVec.parseIntegerLiteral(l.text());
                        yield v.bitLength() <= MAX_FOLD_INT_BITS ? v : null;
                    } catch (NumberFormatException e) {
                        yield null;
                    }
                }
                case Unary u when u.op() == UnaryOp.Minus -> {
                    java.math.BigInteger v = tryEvalFoldableInt(u.exp(), visits);
                    yield v != null && v.bitLength() <= MAX_FOLD_INT_BITS ? v.negate() : null;
                }
                case Binary b when b.op() == BinaryOp.Add || b.op() == BinaryOp.Sub
                        || b.op() == BinaryOp.Mul || b.op() == BinaryOp.Div || b.op() == BinaryOp.Rem -> {
                    java.math.BigInteger l = tryEvalFoldableInt(b.left(), visits);
                    if (l == null) {
                        yield null;
                    }
                    java.math.BigInteger r = tryEvalFoldableInt(b.right(), visits);
                    if (r == null) {
                        yield null;
                    }
                    java.math.BigInteger res = switch (b.op()) {
                        case Add -> l.add(r);
                        case Sub -> l.subtract(r);
                        case Mul -> l.multiply(r);
                        case Div -> r.signum() == 0 ? null : l.divide(r);
                        case Rem -> r.signum() == 0 ? null : l.remainder(r);
                        default -> null;
                    };
                    yield res != null && res.bitLength() <= MAX_FOLD_INT_BITS ? res : null;
                }
                default -> null;
            };
        }

        private static Exp bigIntToSyntaxExp(SourceSpan span, java.math.BigInteger value) {
            if (value.signum() < 0) {
                return new Unary(span, UnaryOp.Minus,
                        new Literal(span, LiteralKind.Int, value.negate().toString()));
            }
            return new Literal(span, LiteralKind.Int, value.toString());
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
