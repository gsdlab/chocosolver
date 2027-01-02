package org.clafer.frontend;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.OptionalInt;
import java.util.Set;
import java.util.function.UnaryOperator;
import org.clafer.frontend.Symbols.ClaferSymbol;
import org.clafer.frontend.Symbols.Interval;

/**
 * Step 10: the names and types of the expressions of a model, resolved as the
 * compiler resolves them. Each constraint, objective, assertion, initial
 * value and set-expression reference goes through the compiler's stages, each
 * a port of its function of the same name:
 * <ol>
 * <li>the desugarer ({@code Desugarer.hs}: {@code desugarExp},
 * {@code desugarPath}, {@code desugarLet});</li>
 * <li>the name resolver ({@code ResolverName.hs});</li>
 * <li>the type checker ({@code ResolverType.hs}, {@code TypeSystem.hs}),
 * which tries the alternatives of each node in the compiler's order and keeps
 * the first that type checks;</li>
 * <li>the root's rewrites ({@code ResolverRoot.hs}), in static models;</li>
 * <li>the expression of the explicit model ({@code ChocoModel.hs}:
 * {@code rewrite}, {@code genConstraintExp}).</li>
 * </ol>
 * The stages work on a mirror of the compiler's intermediate expressions
 * ({@link P}, {@link E}), since the rules are written against their shape.
 * The first error of an expression is the compiler's, at its position; the
 * other expressions are still resolved.
 */
final class Resolver {

    // ======================================================================
    // Types (TypeSystem.hs)
    // ======================================================================
    sealed interface Type permits Prim, TBitVec, TClafer, TMap, TUnion, TRel {
    }

    record TRel(Type dom, Type rng) implements Type {
    }

    enum Prim implements Type {
        TBoolean, TString, TInteger, TReal, TDouble, TDecimal
    }

    record TBitVec(int width) implements Type {
    }

    record TClafer(List<String> hi) implements Type {

        TClafer {
            hi = List.copyOf(hi);
        }
    }

    record TMap(Type so, Type ta) implements Type {
    }

    record TUnion(List<Type> un) implements Type {

        TUnion {
            un = List.copyOf(un);
        }
    }

    private static final String RootIdent = "root";
    private static final String BaseClafer = "clafer";
    private static final String NoClaferIdent = "noclafer";
    private static final TClafer RootT = new TClafer(List.of(RootIdent));
    private static final TClafer ClaferT = new TClafer(List.of(BaseClafer));
    private static final TClafer NoClaferT = new TClafer(List.of(NoClaferIdent));

    private static final Set<String> SpecialNames = Set.of("this", "parent", "dref", "root", "children", "noclafer");
    private static final Set<String> PrimitiveTypes = Set.of("string", "int", "integer", "decimal", "double", "real");

    private static boolean isPrimitiveType(String name) {
        return PrimitiveTypes.contains(name) || BitVec.isTypeName(name);
    }
    private static final Set<String> LogBinOps = Set.of("<=>", "=>", "||", "xor", "&&", "U", "W", "since", "triggered");
    private static final Set<String> LtlBinOps = Set.of("W", "U", "since", "triggered");
    private static final Set<String> LtlUnOps = Set.of("X", "G", "F", "initially", "finally", "previous", "once",
            "historically");
    private static final Set<String> SetBinOps = Set.of("++", "--", "**", "<:", ":>", ".");
    private static final Set<String> RelationalOps = Set.of("inverse", "closure", "rclosure");

    private static boolean isRelationalOp(String op) {
        return RelationalOps.contains(op);
    }
    private static final Set<String> TransitionOps = Set.of("-->", "-[]->", "-->>", "-[]->>");
    private static final List<String> PatternKinds = List.of("never", "sometime", "lonce", "always", "precede", "follow");
    private static final List<String> PatternScopes = List.of("", "before", "after", "between", "after until");
    private static final Set<String> PatternOps = patternOps();

    private static Set<String> patternOps() {
        Set<String> ops = new LinkedHashSet<>();
        for (String k : PatternKinds) {
            for (String s : PatternScopes) {
                ops.add(patternOp(k, s));
            }
        }
        return Set.copyOf(ops);
    }

    private static String patternOp(String kind, String scope) {
        return scope.isEmpty() ? kind : kind + " " + scope;
    }

    private static boolean isRichTemporal(String op) {
        return PatternOps.contains(op) || TransitionOps.contains(op);
    }

    static String show(Type t) {
        return switch (t) {
            case Prim p -> p.name();
            case TBitVec b -> BitVec.typeName(b.width());
            case TClafer c -> "TClafer {_hi = [" + String.join(",", c.hi().stream().map(s -> "\"" + s + "\"").toList())
                    + "]}";
            case TMap m -> "TMap {_so = " + show(m.so()) + ", _ta = " + show(m.ta()) + "}";
            case TUnion u -> "TUnion {_un = [" + String.join(",", u.un().stream().map(Resolver::show).toList()) + "]}";
            case TRel r -> show(r.dom()) + " -> " + show(r.rng());
        };
    }

    private static TBitVec unwrapBitVec(Type t) {
        return switch (t) {
            case TBitVec b -> b;
            case TMap m -> unwrapBitVec(m.ta());
            case TUnion u -> {
                TBitVec common = null;
                for (Type member : u.un()) {
                    TBitVec b = unwrapBitVec(member);
                    if (b == null || (common != null && common.width() != b.width())) {
                        yield null;
                    }
                    common = b;
                }
                yield common;
            }
            default -> null;
        };
    }

    private static String showType(P p) {
        return p.type() == null ? "unknown type" : show(p.type());
    }

    private static boolean numeric(Type t) {
        return switch (t) {
            case Prim p -> p == Prim.TInteger || p == Prim.TDecimal || p == Prim.TReal || p == Prim.TDouble;
            case TMap m -> numeric(m.ta());
            case TUnion u -> u.un().stream().anyMatch(Resolver::numeric);
            default -> false;
        };
    }

    private static boolean allNumeric(Type t) {
        return switch (t) {
            case TMap m -> allNumeric(m.ta());
            case TUnion u -> u.un().stream().allMatch(Resolver::allNumeric);
            default -> numeric(t);
        };
    }

    private static boolean is(Type t, Prim p) {
        return switch (t) {
            case Prim q -> q == p;
            case TMap m -> is(m.ta(), p);
            case TUnion u -> u.un().stream().anyMatch(x -> is(x, p));
            default -> false;
        };
    }

    private static boolean isTBoolean(Type t) {
        return is(t, Prim.TBoolean);
    }

    private static List<String> unionType(Type t) {
        return switch (t) {
            case Prim p -> List.of(switch (p) {
                case TString -> "string";
                case TReal -> "real";
                case TDecimal -> "decimal";
                case TDouble -> "double";
                case TInteger -> "integer";
                case TBoolean -> "boolean";
            });
            case TBitVec b -> List.of(BitVec.typeName(b.width()));
            case TClafer c -> c.hi();
            case TUnion u -> u.un().stream().flatMap(x -> unionType(x).stream()).toList();
            case TMap m -> unionType(m.ta());
            case TRel r -> List.of();
        };
    }

    private static Type fromUnionType(List<String> u) {
        List<String> n = nub(u);
        if (n.size() == 1) {
            String single = n.get(0);
            OptionalInt bvWidth = BitVec.parseWidth(single);
            if (bvWidth.isPresent()) {
                return new TBitVec(bvWidth.getAsInt());
            }
            switch (single) {
                case "string":
                    return Prim.TString;
                case "integer", "int":
                    return Prim.TInteger;
                case "decimal":
                    return Prim.TDecimal;
                case "double":
                    return Prim.TDouble;
                case "real":
                    return Prim.TReal;
                default:
                    break;
            }
        }
        return n.isEmpty() ? null : new TClafer(n);
    }

    private static <T> List<T> nub(List<T> xs) {
        return List.copyOf(new LinkedHashSet<>(xs));
    }

    /**
     * The union of two types ({@code +++}).
     */
    static Type union(Type t1, Type t2) {
        if (t1.equals(NoClaferT)) {
            return t2;
        }
        if (t2.equals(NoClaferT)) {
            return t1;
        }
        if (t1 instanceof Prim p1 && t2 instanceof Prim p2) {
            if (p1 == p2 && p1 != Prim.TBoolean || p1 == Prim.TBoolean && p2 == Prim.TBoolean) {
                return t1;
            }
            // a set of numbers of two kinds, e.g., 1, 2.5e0, has their common kind
            if (numeric(p1) && numeric(p2)) {
                return primMeet(p1, p2);
            }
        }
        if (t1 instanceof TBitVec b1 && t2 instanceof TBitVec b2 && b1.width() == b2.width()) {
            return t1;
        }
        if (t1 instanceof TRel r1 && t2 instanceof TRel r2) {
            return new TRel(union(r1.dom(), r2.dom()), union(r1.rng(), r2.rng()));
        }
        if (t1 instanceof TClafer c1 && t2 instanceof TClafer c2) {
            if (t1.equals(t2)) {
                return t1;
            }
            List<String> u = new ArrayList<>(c1.hi());
            u.addAll(c2.hi());
            return new TClafer(nub(u));
        }
        if (t1 instanceof TMap m1 && t2 instanceof TMap m2) {
            return new TMap(union(m1.so(), m2.so()), union(m1.ta(), m2.ta()));
        }
        if (t1 instanceof TMap m1) {
            return union(m1.ta(), t2);
        }
        if (t2 instanceof TMap m2) {
            return union(t1, m2.ta());
        }
        if (t1 instanceof TUnion u1 && t2 instanceof TUnion u2) {
            List<Type> u = new ArrayList<>(u1.un());
            u.addAll(u2.un());
            return collapse(new TUnion(nub(u)));
        }
        if (t1 instanceof TUnion u1) {
            List<Type> u = new ArrayList<>(u1.un());
            u.add(t2);
            return collapse(new TUnion(nub(u)));
        }
        if (t2 instanceof TUnion u2) {
            List<Type> u = new ArrayList<>();
            u.add(t1);
            u.addAll(u2.un());
            return collapse(new TUnion(nub(u)));
        }
        return t1.equals(t2) ? t1 : new TUnion(List.of(t1, t2));
    }

    private static boolean compatibleUnion(Type left, Type right) {
        if (left instanceof TRel r1 && right instanceof TRel r2) {
            return compatibleUnion(r1.dom(), r2.dom()) && compatibleUnion(r1.rng(), r2.rng());
        }
        if (left instanceof TRel || right instanceof TRel) return false;
        if (left.equals(NoClaferT) || right.equals(NoClaferT)) return true;
        if (left instanceof TMap map) return compatibleUnion(map.ta(), right);
        if (right instanceof TMap map) return compatibleUnion(left, map.ta());
        if (left instanceof TUnion union) return union.un().stream().allMatch(t -> compatibleUnion(t, right));
        if (right instanceof TUnion union) return union.un().stream().allMatch(t -> compatibleUnion(left, t));
        if (left instanceof TClafer && right instanceof TClafer) return true;
        return left instanceof Prim a && right instanceof Prim b && (a == b || numeric(a) && numeric(b));
    }

    private static Type collapse(TUnion u) {
        return u.un().size() == 1 ? u.un().get(0) : u;
    }

    /**
     * The common type of two primitives, as {@code intersection} and
     * {@code getIfThenElseType} have it, or null.
     */
    private static Prim primMeet(Prim a, Prim b) {
        if (a == b) {
            return a;
        }
        Set<Prim> s = Set.of(a, b);
        if (s.contains(Prim.TBoolean) || s.contains(Prim.TString)) {
            return null;
        }
        if (s.equals(Set.of(Prim.TDecimal, Prim.TInteger))) {
            return Prim.TDecimal;
        }
        if (s.equals(Set.of(Prim.TDouble, Prim.TInteger))) {
            return Prim.TDouble;
        }
        // with real, or decimal with double
        return Prim.TReal;
    }

    private Optional<Type> intersection(Type t1, Type t2) {
        if (t1 instanceof Prim a && t2 instanceof Prim b) {
            return Optional.ofNullable(primMeet(a, b));
        }
        if (t1 instanceof TBitVec a && t2 instanceof TBitVec b) {
            return a.width() == b.width() ? Optional.of(a) : Optional.empty();
        }
        if (t1 instanceof TRel r1 && t2 instanceof TRel r2) {
            Optional<Type> d = intersection(r1.dom(), r2.dom());
            Optional<Type> r = intersection(r1.rng(), r2.rng());
            return d.isPresent() && r.isPresent() ? Optional.of(new TRel(d.get(), r.get())) : Optional.empty();
        }
        if (t1 instanceof TRel || t2 instanceof TRel) {
            return Optional.empty();
        }
        if (t2.equals(ClaferT)) {
            return Optional.of(t1);
        }
        if (t1.equals(ClaferT)) {
            return Optional.of(t2);
        }
        if (t1.equals(NoClaferT) && (t2 instanceof TClafer || t2 instanceof TUnion)) {
            return Optional.of(t1);
        }
        if (t2.equals(NoClaferT) && (t1 instanceof TClafer || t1 instanceof TUnion)) {
            return Optional.of(t2);
        }
        if (t1 instanceof TUnion u1 && t2 instanceof TClafer) {
            return unionOf(u1.un().stream().map(t -> intersection(t2, t)).toList());
        }
        if (t1 instanceof TClafer && t2 instanceof TUnion u2) {
            return unionOf(u2.un().stream().map(t -> intersection(t1, t)).toList());
        }
        if (t1 instanceof TClafer c1 && t2 instanceof TClafer c2) {
            if (c1.hi().equals(c2.hi())) {
                return Optional.of(t1);
            }
            List<List<String>> h1 = c1.hi().stream().map(this::hierarchyUids).toList();
            List<List<String>> h2 = c2.hi().stream().map(this::hierarchyUids).toList();
            List<String> common = new ArrayList<>();
            for (List<String> u1 : h1) {
                for (List<String> u2 : h2) {
                    if (u2.contains(u1.get(0))) {
                        common.add(u1.get(0));
                    } else if (u1.contains(u2.get(0))) {
                        common.add(u2.get(0));
                    }
                }
            }
            return Optional.ofNullable(fromUnionType(common));
        }
        if (t1 instanceof TMap m1 && t2 instanceof TMap m2) {
            return intersection(m1.ta(), m2.ta());
        }
        if (t1 instanceof TMap m1) {
            Optional<Type> coerced = intersection(m1.ta(), t2);
            return coerced.equals(Optional.of(m1.ta())) ? coerced : Optional.empty();
        }
        if (t2 instanceof TMap m2) {
            Optional<Type> coerced = intersection(t1, m2.ta());
            return coerced.equals(Optional.of(m2.ta())) ? coerced : Optional.empty();
        }
        return Optional.empty();
    }

    private static Optional<Type> unionOf(List<Optional<Type>> ts) {
        List<Type> present = ts.stream().flatMap(Optional::stream).toList();
        return present.isEmpty() ? Optional.empty()
                : present.size() == 1 ? Optional.of(present.get(0)) : Optional.of(new TUnion(present));
    }

    private Optional<Type> ifThenElseType(Type t1, Type t2) {
        if (t1 instanceof Prim a && t2 instanceof Prim b) {
            return Optional.ofNullable(primMeet(a, b));
        }
        if (t1 instanceof TBitVec a && t2 instanceof TBitVec b) {
            return a.width() == b.width() ? Optional.of(a) : Optional.empty();
        }
        if (t1 instanceof TRel r1 && t2 instanceof TRel r2) {
            Optional<Type> d = ifThenElseType(r1.dom(), r2.dom());
            Optional<Type> r = ifThenElseType(r1.rng(), r2.rng());
            return d.isPresent() && r.isPresent() ? Optional.of(new TRel(d.get(), r.get())) : Optional.empty();
        }
        if (t1 instanceof TRel || t2 instanceof TRel) {
            return Optional.empty();
        }
        if (t1.equals(NoClaferT) && (t2 instanceof TClafer || t2 instanceof TUnion)) {
            return Optional.of(t2);
        }
        if (t2.equals(NoClaferT) && (t1 instanceof TClafer || t1 instanceof TUnion)) {
            return Optional.of(t1);
        }
        if (t1 instanceof TUnion u1) {
            return combineAll(u1.un().stream().map(t -> ifThenElseType(t, t2)).toList());
        }
        if (t2 instanceof TUnion u2) {
            return combineAll(u2.un().stream().map(t -> ifThenElseType(t1, t)).toList());
        }
        if (t1 instanceof TMap m1) {
            return ifThenElseType(m1.ta(), t2);
        }
        if (t2 instanceof TMap m2) {
            return ifThenElseType(t1, m2.ta());
        }
        if (t1 instanceof TClafer c1 && t2 instanceof TClafer c2) {
            if (c1.hi().equals(c2.hi())) {
                return Optional.of(t1);
            }
            List<String> ut = new ArrayList<>();
            for (String a : c1.hi()) {
                for (String b : c2.hi()) {
                    List<String> x = new ArrayList<>(hierarchyUids(a));
                    List<String> y = new ArrayList<>(hierarchyUids(b));
                    java.util.Collections.reverse(x);
                    java.util.Collections.reverse(y);
                    String acc = null;
                    for (int i = 0; i < Math.min(x.size(), y.size()); i++) {
                        if (!x.get(i).equals(y.get(i))) {
                            break;
                        }
                        acc = x.get(i);
                    }
                    if (acc != null) {
                        ut.add(acc);
                    }
                }
            }
            return Optional.ofNullable(fromUnionType(ut));
        }
        return Optional.empty();
    }

    private static Optional<Type> combineAll(List<Optional<Type>> ts) {
        if (ts.isEmpty() || ts.stream().anyMatch(Optional::isEmpty)) {
            return Optional.empty();
        }
        Type acc = ts.get(ts.size() - 1).get();
        for (int i = ts.size() - 2; i >= 0; i--) {
            acc = union(ts.get(i).get(), acc);
        }
        return Optional.of(acc);
    }

    private static Type coerce(Type a, Type b) {
        if (a instanceof TMap m) {
            return coerce(m.ta(), b);
        }
        if (b instanceof TMap m) {
            return coerce(a, m.ta());
        }
        if (a instanceof TUnion u) {
            return coerce(foldCoerce(u.un()), b);
        }
        if (b instanceof TUnion u) {
            return coerce(a, foldCoerce(u.un()));
        }
        if (a instanceof Prim p && b instanceof Prim q) {
            Prim r = primMeet(p, q);
            if (r != null) {
                return r;
            }
        }
        throw new IllegalStateException("TypeSystem.coerce: Cannot coerce not numeric: " + show(a) + " and " + show(b));
    }

    private static Type foldCoerce(List<Type> ts) {
        Type acc = ts.get(ts.size() - 1);
        for (int i = ts.size() - 2; i >= 0; i--) {
            acc = coerce(ts.get(i), acc);
        }
        return acc;
    }

    // ======================================================================
    // The clafers, as the compiler's IClafer after inheritance
    // ======================================================================
    static final class C {

        final String uid;
        final String ident;
        final String parentUid;
        final boolean isAbstract;
        final String superUid;
        final List<String> refIds;
        final List<C> children = new ArrayList<>();
        final ClaferSymbol symbol;
        final Interval card;
        Type refType;
        boolean refTyped;

        C(String uid, String ident, String parentUid, boolean isAbstract, String superUid, List<String> refIds,
                ClaferSymbol symbol, Interval card) {
            this.uid = uid;
            this.ident = ident;
            this.parentUid = parentUid;
            this.isAbstract = isAbstract;
            this.superUid = superUid;
            this.refIds = refIds;
            this.symbol = symbol;
            this.card = card;
        }

        boolean isTopLevel() {
            return parentUid.equals(RootIdent) || parentUid.equals(BaseClafer);
        }

        boolean isRootChild() {
            return parentUid.equals(RootIdent) && !isAbstract;
        }

        @Override
        public String toString() {
            return uid;
        }
    }

    private final Map<String, C> uidMap = new HashMap<>();
    private final Map<ClaferSymbol, C> bySymbol = new IdentityHashMap<>();
    // the clafers of the model, without the primitive ones, whose names a clafer may have
    private final Map<String, C> modelClafers = new HashMap<>();
    private final List<C> topLevel = new ArrayList<>();
    private final Map<String, List<Node>> aClafersIndex;
    private final Map<String, List<Node>> cClafersIndex;
    private final C root;
    private final boolean dynamic;
    private final boolean captureLets;
    private final long decimalScale;
    private final Map<C, Env> elementEnvs = new IdentityHashMap<>();
    private final Map<C, List<C>> superHierarchies = new IdentityHashMap<>();
    private final Map<C, Map<String, Node>> subIndexes = new IdentityHashMap<>();
    private final Map<C, Map<String, List<Node>>> ancLayers = new IdentityHashMap<>();
    private Map<String, ParentKind> parentKinds;
    final List<Diagnostic> diagnostics = new ArrayList<>();
    /**
     * The constraints, assertions and transitions after {@code ResolverRoot},
     * the compiler's {@code IEConstraint}s, which the scope analysis reads.
     */
    final List<P> constraints = new ArrayList<>();
    // Model JSON needs the typed expressions before conversion to the explicit IR.
    boolean exportExpressions;
    final Map<Syntax.Node, P> exportedExpressions = new IdentityHashMap<>();

    private P export(Syntax.Node source, P expression) {
        if (exportExpressions) exportedExpressions.put(source, expression);
        return expression;
    }

    P exportedReference(ClaferSymbol symbol) { return referenceExp(of(symbol)); }

    /**
     * The errors of the per-instance initializers of the abstract clafers
     * whose values may have more than one element
     * ({@code InitializerChecks.unsupportedInitialValues}), which the
     * compiler gives only for a model without other errors.
     */
    final List<Diagnostic> initialValueErrors = new ArrayList<>();

    Resolver(Symbols.Result symbols, Syntax.Model model, Optional<Integer> decimalDigits) {
        this(symbols, model, decimalDigits, false);
    }

    Resolver(Symbols.Result symbols, Syntax.Model model, Optional<Integer> decimalDigits, boolean captureLets) {
        this.captureLets = captureLets;
        root = prim(RootIdent, null);
        root.refTyped = true;
        prim(BaseClafer, null);
        prim("integer", "decimal");
        prim("int", "decimal");
        prim("string", null);
        prim("decimal", "real");
        prim("double", "real");
        prim("real", null);
        prim("boolean", null);
        for (ClaferSymbol s : symbols.all()) {
            String parent = s.parent().map(ClaferSymbol::uid).orElse(s.isAbstract() ? BaseClafer : RootIdent);
            C c = new C(s.uid(), transIdent(s.name()), parent, s.isAbstract(),
                    s.superClafer().map(ClaferSymbol::uid).orElse(null), s.referenceIds, s, s.card());
            uidMap.putIfAbsent(c.uid, c);
            modelClafers.putIfAbsent(c.uid, c);
            bySymbol.put(s, c);
        }
        for (ClaferSymbol s : symbols.all()) {
            C c = bySymbol.get(s);
            for (ClaferSymbol child : s.children()) {
                c.children.add(bySymbol.get(child));
            }
        }
        for (ClaferSymbol s : symbols.topLevel()) {
            if (s.isTopLevel()) {
                topLevel.add(bySymbol.get(s));
            }
        }
        root.children.addAll(topLevel);
        aClafersIndex = indexByIdent(bfs(topLevel.stream().filter(c -> c.isAbstract).map(c -> new Node(c, List.of(c))).toList()));
        cClafersIndex = indexByIdent(bfs(topLevel.stream().filter(c -> !c.isAbstract).map(c -> new Node(c, List.of(c))).toList()));
        dynamic = isDynamic(symbols, model);
        decimalScale = decimalDigits.map(Integer::longValue).orElseGet(() -> maxFractionalDigits(model));
    }

    /**
     * @return whether the model is temporal: it has a temporal operator or
     * modifier
     */
    boolean isDynamic() {
        return dynamic;
    }

    /**
     * @return the number of fractional digits of decimals:
     * {@code --decimal-digits}, or the most of a decimal literal
     */
    long decimalScale() {
        return decimalScale;
    }

    /**
     * @return whether a clafer refers to decimals ({@code -> decimal})
     */
    boolean refersToDecimal() {
        return uidMap.values().stream().anyMatch(c -> c.symbol != null && c.refIds.contains("decimal"));
    }

    private C prim(String uid, String superUid) {
        C c = new C(uid, uid, "", false, superUid, List.of(), null, Interval.One);
        c.refTyped = true;
        uidMap.put(uid, c);
        return c;
    }

    private static String transIdent(String s) {
        return s.equals("ref") ? "dref" : s;
    }

    C of(ClaferSymbol s) {
        return s == null ? root : bySymbol.get(s);
    }

    /**
     * @return the clafer of the model with the UID, not a primitive one
     */
    C clafer(String uid) {
        return modelClafers.get(uid);
    }

    C find(String uid) {
        C c = uidMap.get(uid);
        if (c == null && BitVec.isTypeName(uid)) {
            c = prim(uid, null);
        }
        return c;
    }

    private List<String> getSuper(C c) {
        return c.superUid == null ? List.of() : List.of(c.superUid);
    }

    private List<String> getReference(C c) {
        return c.refIds;
    }

    private List<String> getSuperAndReference(C c) {
        List<String> s = new ArrayList<>(getSuper(c));
        s.addAll(getReference(c));
        return s;
    }

    /**
     * The clafer and its supers ({@code findHierarchy}), or its supers and
     * reference targets, ending at a clafer already on the path.
     */
    private List<C> findHierarchy(java.util.function.Function<C, List<String>> sFun, C c) {
        List<C> out = new ArrayList<>();
        hierarchy(sFun, new ArrayList<>(), c, out);
        return out;
    }

    private void hierarchy(java.util.function.Function<C, List<String>> sFun, List<String> path, C c, List<C> out) {
        out.add(c);
        if (path.contains(c.uid)) {
            return;
        }
        List<String> sups = sFun.apply(c);
        if (sups.isEmpty()) {
            return;
        }
        List<String> path2 = new ArrayList<>(path);
        path2.add(c.uid);
        for (String s : sups) {
            C x = find(s);
            if (x != null) {
                hierarchy(sFun, path2, x, out);
            }
        }
    }

    private List<C> superHierarchy(C c) {
        return superHierarchies.computeIfAbsent(c, x -> x.superUid == null ? List.of(x) : findHierarchy(this::getSuper, x));
    }

    /**
     * The UIDs of the hierarchy of a clafer ({@code hierarchyMap _uid}); a
     * missing clafer fails the alternative.
     */
    private List<String> hierarchyUids(String uid) {
        C c = find(uid);
        if (c == null) {
            throw Drop.It;
        }
        List<C> h = superHierarchy(c);
        if (h.size() == 1) {
            return List.of(h.get(0).uid);
        }
        return h.stream().map(x -> x.uid).toList();
    }

    // ======================================================================
    // The compiler's intermediate expressions
    // ======================================================================
    enum Bind {
        NONE, LOCAL, CAPTURED, GLOBAL
    }

    record P(Type type, SourceSpan span, E exp) {

        P withType(Type t) {
            return new P(t, span, exp);
        }

        P withExp(E e) {
            return new P(type, span, e);
        }
    }

    sealed interface E permits Id, Fun, Q, FoldE, LetE, IntE, BigIntE, BitVecE, DoubleE, DecimalE, StrE, RelOfE {
    }

    record RelOfE(boolean isDref, String claferUid) implements E {
    }

    record Id(String mod, String id, boolean top, Bind bind, String bound) implements E {
    }

    record Fun(String op, List<P> args) implements E {

        Fun {
            args = List.copyOf(args);
        }
    }

    record Q(Ir.Quantifier quant, List<D> decls, P body) implements E {

        Q {
            decls = List.copyOf(decls);
        }
    }

    record D(boolean disj, List<String> locals, P body) {

        D {
            locals = List.copyOf(locals);
        }
    }

    record FoldE(boolean product, String local, P domain, P filter, P body) implements E {}

    record LetE(String local, P value, P body, boolean formula) implements E {
        LetE(String local, P value, P body) { this(local, value, body, false); }
    }

    record IntE(long value) implements E {
    }

    record BigIntE(BigInteger value) implements E {
    }

    record BitVecE(int width, BigInteger value) implements E {
    }

    record DoubleE(double value) implements E {
    }

    record DecimalE(String text) implements E {
    }

    record StrE(String text) implements E {
    }

    private static Id id(String name, boolean top, Bind bind, String bound) {
        return new Id("", name, top, bind, bound);
    }

    private static P pexp(SourceSpan span, E e) {
        return new P(null, span, e);
    }

    private static Fun join(P l, P r) {
        return new Fun(".", List.of(l, r));
    }

    private static boolean isId(P p, String name) {
        return p.exp() instanceof Id i && i.id().equals(name);
    }

    /**
     * An error of the compiler, which ends the expression.
     */
    static final class Abort extends RuntimeException {

        final Diagnostic diagnostic;

        Abort(SourceSpan span, String message) {
            super(message, null, false, false);
            this.diagnostic = new Diagnostic(span, message);
        }
    }

    /**
     * {@code fail} in the type checker's list of alternatives: the
     * alternative is dropped.
     */
    static final class Drop extends RuntimeException {

        static final Drop It = new Drop();

        private Drop() {
            super(null, null, false, false);
        }
    }

    private static String showExp(E e) {
        return switch (e) {
            case Id i -> "IClaferId {_modName = \"" + i.mod() + "\", _sident = \"" + i.id() + "\"}";
            case Fun f -> "IFunExp {_op = \"" + f.op() + "\"}";
            case FoldE a -> (a.product() ? "product " : "sum ") + a.local();
            case LetE l -> "let " + l.local();
            case Q q -> "IDeclPExp {_quant = " + q.quant() + "}";
            case IntE i -> "IInt " + i.value();
            case BigIntE i -> "IInt " + i.value();
            case BitVecE b -> BitVec.typeName(b.width()) + "(" + BitVec.formatHex(b.value(), b.width()) + ")";
            case DoubleE d -> "IDouble " + d.value();
            case DecimalE d -> "IDecimal \"" + d.text() + "\"";
            case StrE s -> "IStr " + s.text();
            case RelOfE r -> (r.isDref() ? "dref(" : "parent(") + r.claferUid() + ")";
        };
    }

    // ======================================================================
    // The desugarer (Desugarer.hs)
    // ======================================================================
    P desugarExp(Syntax.Exp x) {
        // a qualified name A\b is at its last name, as in the compiler
        SourceSpan span = x instanceof Syntax.ClaferId c ? c.name().path().get(c.name().path().size() - 1).span()
                : x.span();
        return pexp(span, desugarExpPrime(x));
    }

    private E desugarExpPrime(Syntax.Exp x) {
        return switch (x) {
            case Syntax.FilteredAggregate a -> new FoldE(a.product(), transIdent(a.local().text()),
                    desugarExp(a.domain()), desugarPath(desugarExp(a.filter())),
                    pexp(a.body().span(), new Fun("+", List.of(desugarExp(a.body()), pexp(a.body().span(), new IntE(0))))));
            case Syntax.Quantified q -> {
                List<String> locals = q.decl().locals().stream().map(l -> transIdent(l.text())).toList();
                D decl = new D(q.disj(), locals, desugarExp(q.decl().exp()));
                yield new Q(quant(q.quant()), List.of(decl), desugarPath(desugarExp(q.body())));
            }
            case Syntax.IfThenElse i -> dop("ifthenelse", List.of(i.condition(), i.then(), i.otherwise()));
            case Syntax.Binary b -> dop(binOp(b.op()), List.of(b.left(), b.right()));
            case Syntax.Unary u -> dop(unOp(u.op()), List.of(u.exp()));
            case Syntax.Anchor a -> dop(a.initially() ? "initially" : "finally", List.of(a.exp()));
            case Syntax.QuantExp q -> new Q(quant(q.quant()), List.of(), desugarExp(q.exp()));
            case Syntax.ClaferId c -> desugarName(c.name());
            case Syntax.Call c -> new Fun(BitVec.canonicalCall(c.function().text()),
                    c.args().stream().map(this::desugarExp).toList());
            case Syntax.Literal l -> switch (l.kind()) {
                case Int -> {
                    BigInteger v;
                    try {
                        v = BitVec.parseIntegerLiteral(l.text());
                    } catch (NumberFormatException e) {
                        throw new Abort(l.span(), "Invalid integer literal: " + l.text());
                    }
                    if (v.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) >= 0
                            && v.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) <= 0) {
                        yield new IntE(v.longValueExact());
                    }
                    yield new BigIntE(v);
                }
                case Double -> new DoubleE(Double.parseDouble(l.text()));
                case Real -> new DecimalE(l.text());
                case Str -> new StrE(l.text());
            };
            case Syntax.TransitionExp t -> desugarTransition(t.span(), t.from(), t.arrow(), t.to());
            case Syntax.Let l -> captureLets
                    ? new LetE(transIdent(l.local().text()), desugarExp(l.value()), desugarExp(l.body()))
                    : desugarExpPrime(substName(l.local().text(), l.value(), l.body()));
            case Syntax.Pattern p -> {
                List<Syntax.Exp> args = new ArrayList<>(p.exps());
                String scope = "";
                if (p.scope().isPresent()) {
                    scope = switch (p.scope().get().kind()) {
                        case Before -> "before";
                        case After -> "after";
                        case BetweenAnd -> "between";
                        case AfterUntil -> "after until";
                    };
                    args.addAll(p.scope().get().exps());
                }
                String kind = switch (p.kind()) {
                    case Never -> "never";
                    case Sometime -> "sometime";
                    case LessOrOnce -> "lonce";
                    case Always -> "always";
                    case Precede -> "precede";
                    case Follow -> "follow";
                };
                yield dop(patternOp(kind, scope), args);
            }
            case Syntax.IndexExp i -> throw new Abort(i.span(), "Unexpanded index expression");
            case Syntax.IndexFold f -> throw new Abort(f.span(), "Unexpanded index fold");
            case Syntax.TemplateApp t -> throw new Abort(t.span(), "Unexpanded template application");
        };
    }

    private static Ir.Quantifier quant(Syntax.Quant q) {
        return switch (q) {
            case All -> Ir.Quantifier.ALL;
            case No, Not -> Ir.Quantifier.NO;
            case Lone -> Ir.Quantifier.LONE;
            case One -> Ir.Quantifier.ONE;
            case Some -> Ir.Quantifier.SOME;
        };
    }

    private static String binOp(Syntax.BinaryOp op) {
        return switch (op) {
            case LtlU, Until -> "U";
            case LtlW, WeakUntil -> "W";
            case UnionCom -> "++";
            case IntersectionDeprecated -> "**";
            case Rem -> "%";
            default -> op.syntax();
        };
    }

    private static String unOp(Syntax.UnaryOp op) {
        return switch (op) {
            case LtlF, Eventually -> "F";
            case LtlG, Globally -> "G";
            case LtlX, Next -> "X";
            default -> op.syntax();
        };
    }

    private static Id desugarName(Syntax.Name name) {
        List<Syntax.Ident> path = name.path();
        StringBuilder mod = new StringBuilder();
        for (int i = 0; i < path.size() - 1; i++) {
            mod.append(transIdent(path.get(i).text())).append('\\');
        }
        return new Id(mod.toString(), transIdent(path.get(path.size() - 1).text()), true, Bind.NONE, null);
    }

    private E dop(String op, List<Syntax.Exp> exps) {
        List<P> mapped = exps.stream().map(this::desugarExp).toList();
        if (op.equals("ifthenelse")) {
            return new Fun(op, List.of(desugarPath(mapped.get(0)), mapped.get(1), mapped.get(2)));
        }
        boolean trans = op.equals("!") || LogBinOps.contains(op) || LtlUnOps.contains(op) || isRichTemporal(op);
        return new Fun(op, trans ? mapped.stream().map(this::desugarPath).toList() : mapped);
    }

    private E desugarTransition(SourceSpan span, Syntax.Exp e1, Syntax.TransArrow arrow, Syntax.Exp e2) {
        List<Syntax.Exp> args = new ArrayList<>();
        args.add(e1);
        arrow.guard().ifPresent(args::add);
        args.add(e2);
        if (arrow.sync() && !isThis(e1)) {
            args.add(thisAt(span));
        }
        String op = arrow.guard().isPresent() ? (arrow.sync() ? "-[]->>" : "-[]->") : (arrow.sync() ? "-->>" : "-->");
        return dop(op, args);
    }

    static Syntax.ClaferId thisAt(SourceSpan span) {
        return new Syntax.ClaferId(span, new Syntax.Name(span, List.of(new Syntax.Ident(span, "this"))));
    }

    private static boolean isThis(Syntax.Exp e) {
        return switch (e) {
            case Syntax.ClaferId c -> c.name().path().size() == 1 && transIdent(c.name().path().get(0).text()).equals("this");
            case Syntax.QuantExp q -> q.quant() == Syntax.Quant.Some && isThis(q.exp());
            default -> false;
        };
    }

    private P desugarPath(P p) {
        E result;
        if (p.exp() instanceof LetE l) {
            result = new LetE(l.local(), l.value(), l.body(), true);
        } else if (isSetExp(p.exp())) {
            // A captured name can denote a Boolean. Delay implicit presence
            // coercion until its lexical type is known; explicit 'some' stays a quantifier.
            result = captureLets ? new Fun("$presence", List.of(p))
                    : new Q(Ir.Quantifier.SOME, List.of(), pexp(p.span(), p.exp()));
        } else if (p.exp() instanceof Fun f && f.op().equals("!") && f.args().size() == 1
                && f.args().get(0).exp() instanceof Q q && q.quant() == Ir.Quantifier.SOME && q.decls().isEmpty()) {
            result = new Q(Ir.Quantifier.NO, List.of(), q.body());
        } else {
            result = p.exp();
        }
        // Keep child.parent navigation: it filters out parents whose child set is empty.
        // Names and effective cardinalities are not resolved at this stage (#148).
        return new P(p.type(), p.span(), result);
    }

    private static boolean isSetExp(E e) {
        return e instanceof Id || e instanceof Fun f && (SetBinOps.contains(f.op()) || isRelationalOp(f.op()));
    }

    // ----------------------------------------------------------------------
    // let (desugarLet, substName)
    // ----------------------------------------------------------------------
    private static Syntax.Exp substName(String v, Syntax.Exp e, Syntax.Exp body) {
        Set<String> namesOfE = namesIn(e);
        return new Object() {
            Syntax.Exp go(Syntax.Exp x) {
                return switch (x) {
                    case Syntax.ClaferId c when c.name().path().size() == 1 && c.name().path().get(0).text().equals(v) -> e;
                    case Syntax.Binary b when binOp(b.op()).equals(".") && b.right() instanceof Syntax.ClaferId ->
                        new Syntax.Binary(b.span(), b.op(), go(b.left()), b.right());
                    case Syntax.Quantified q -> {
                        Bound b = bound(q.decl().locals(), q.body());
                        yield new Syntax.Quantified(q.span(), q.quant(), q.disj(),
                                new Syntax.Decl(q.decl().span(), b.locals, go(q.decl().exp())), b.body);
                    }
                    case Syntax.FilteredAggregate a -> {
                        Bound b = bound(List.of(a.local()), new Syntax.IfThenElse(a.span(), a.filter(), a.body(), a.body()));
                        Syntax.IfThenElse pair = (Syntax.IfThenElse) b.body;
                        yield new Syntax.FilteredAggregate(a.span(), a.product(), b.locals.getFirst(), go(a.domain()),
                                pair.condition(), pair.then());
                    }
                    case Syntax.Let l -> {
                        Bound b = bound(List.of(l.local()), l.body());
                        yield new Syntax.Let(l.span(), b.locals.get(0), go(l.value()), b.body);
                    }
                    default -> mapChildren(x, this::go);
                };
            }

            Bound bound(List<Syntax.Ident> ls, Syntax.Exp b) {
                if (ls.stream().anyMatch(l -> l.text().equals(v)) || !namesIn(b).contains(v)) {
                    return new Bound(ls, b);
                }
                Set<String> taken = new java.util.HashSet<>(namesOfE);
                taken.addAll(namesIn(b));
                ls.forEach(l -> taken.add(l.text()));
                List<Syntax.Ident> renamed = new ArrayList<>();
                for (Syntax.Ident l : ls) {
                    if (namesOfE.contains(l.text())) {
                        int k = 1;
                        while (taken.contains(l.text() + "_" + k)) {
                            k++;
                        }
                        renamed.add(new Syntax.Ident(l.span(), l.text() + "_" + k));
                    } else {
                        renamed.add(l);
                    }
                }
                Syntax.Exp b2 = b;
                for (int i = ls.size() - 1; i >= 0; i--) {
                    Syntax.Ident old = ls.get(i);
                    Syntax.Ident neu = renamed.get(i);
                    if (!old.equals(neu)) {
                        b2 = substName(old.text(), new Syntax.ClaferId(neu.span(),
                                new Syntax.Name(neu.span(), List.of(neu))), b2);
                    }
                }
                return new Bound(renamed, go(b2));
            }
        }.go(body);
    }

    private record Bound(List<Syntax.Ident> locals, Syntax.Exp body) {
    }

    private static Set<String> namesIn(Syntax.Exp x) {
        Set<String> names = new java.util.HashSet<>();
        collectNames(x, names);
        return names;
    }

    private static void collectNames(Syntax.Exp x, Set<String> names) {
        switch (x) {
            case Syntax.ClaferId c -> c.name().path().forEach(i -> names.add(i.text()));
            case Syntax.Quantified q -> q.decl().locals().forEach(i -> names.add(i.text()));
            case Syntax.Let l -> names.add(l.local().text());
            case Syntax.FilteredAggregate a -> names.add(a.local().text());
            default -> {
            }
        }
        mapChildren(x, c -> {
            collectNames(c, names);
            return c;
        });
    }

    /**
     * The expression with the function applied to each expression in it.
     */
    static Syntax.Exp mapChildren(Syntax.Exp x, UnaryOperator<Syntax.Exp> f) {
        return switch (x) {
            case Syntax.IndexFold i -> new Syntax.IndexFold(i.span(), i.kind(), i.local(),
                    f.apply(i.low()), f.apply(i.high()), f.apply(i.body()));
            case Syntax.TransitionExp t -> new Syntax.TransitionExp(t.span(), f.apply(t.from()),
                    new Syntax.TransArrow(t.arrow().span(), t.arrow().sync(), t.arrow().guard().map(f)), f.apply(t.to()));
            case Syntax.Quantified q -> new Syntax.Quantified(q.span(), q.quant(), q.disj(),
                    new Syntax.Decl(q.decl().span(), q.decl().locals(), f.apply(q.decl().exp())), f.apply(q.body()));
            case Syntax.IfThenElse i -> new Syntax.IfThenElse(i.span(), f.apply(i.condition()), f.apply(i.then()),
                    f.apply(i.otherwise()));
            case Syntax.FilteredAggregate a -> new Syntax.FilteredAggregate(a.span(), a.product(), a.local(),
                    f.apply(a.domain()), f.apply(a.filter()), f.apply(a.body()));
            case Syntax.Let l -> new Syntax.Let(l.span(), l.local(), f.apply(l.value()), f.apply(l.body()));
            case Syntax.Pattern p -> new Syntax.Pattern(p.span(), p.kind(), p.exps().stream().map(f).toList(),
                    p.scope().map(s -> new Syntax.PatternScope(s.span(), s.kind(), s.exps().stream().map(f).toList())));
            case Syntax.Anchor a -> new Syntax.Anchor(a.span(), a.initially(), f.apply(a.exp()));
            case Syntax.Binary b -> new Syntax.Binary(b.span(), b.op(), f.apply(b.left()), f.apply(b.right()));
            case Syntax.Unary u -> new Syntax.Unary(u.span(), u.op(), f.apply(u.exp()));
            case Syntax.QuantExp q -> new Syntax.QuantExp(q.span(), q.quant(), f.apply(q.exp()));
            case Syntax.IndexExp ix -> new Syntax.IndexExp(ix.span(), f.apply(ix.target()), switch (ix.arg()) {
                case Syntax.IndexAll a -> a;
                case Syntax.IndexSingle s -> new Syntax.IndexSingle(s.span(), f.apply(s.index()));
                case Syntax.IndexRange r -> new Syntax.IndexRange(r.span(), f.apply(r.low()), f.apply(r.high()));
            });
            case Syntax.TemplateApp t -> new Syntax.TemplateApp(t.span(), t.name(),
                    t.args().stream().map(f).toList());
            case Syntax.Call c -> new Syntax.Call(c.span(), c.function(), c.args().stream().map(f).toList());
            case Syntax.ClaferId c -> c;
            case Syntax.Literal l -> l;
        };
    }

    // ======================================================================
    // The name resolver (ResolverName.hs)
    // ======================================================================
    record Node(C clafer, List<C> path) {
    }

    private record Binding(List<String> names, List<C> path, Type type, Bind kind, P value) {
    }

    private record AncChain(C clafer, List<C> resPath, AncChain parent) {
    }

    private record Env(C context, C subOwner, AncChain anc, List<Binding> bindings, List<C> resPath,
            Env parentEnv) {

        Env withPath(C context, List<C> resPath) {
            return new Env(context, subOwner, anc, bindings, resPath, parentEnv);
        }

        Env bind(List<String> names, List<C> path, Type type, Bind kind) {
            return bind(names, path, type, kind, null);
        }

        Env bind(List<String> names, List<C> path, Type type, Bind kind, P value) {
            List<Binding> b = new ArrayList<>();
            b.add(new Binding(names, path, type, kind, value));
            b.addAll(bindings);
            return new Env(context, subOwner, anc, b, resPath, parentEnv);
        }
    }

    private static final Env DefaultEnv = new Env(null, null, null, List.of(), List.of(), null);

    private enum How {
        Special, TypeSpecial, Binding, CapturedBinding, Subclafers, Reference, TargetChild, Ancestor, AbsClafer, TopClafer
    }

    private record Resolution(How how, String id, List<C> path) {
    }

    private record Nav(P pexp, List<C> path) {
    }

    /**
     * The environment of the elements of a clafer, or of the model.
     */
    private Env elementEnv(C c) {
        if (c == root) {
            return DefaultEnv;
        }
        Env cached = elementEnvs.get(c);
        if (cached != null) {
            return cached;
        }
        Env env = c.isTopLevel() ? DefaultEnv : elementEnv(find(c.parentUid));
        List<C> resPath = cons(c, env.resPath());
        AncChain anc = env.resPath().isEmpty() ? null : new AncChain(env.resPath().get(0), env.resPath(), env.anc());
        Env result = new Env(c, c, anc, List.of(), resPath, env);
        elementEnvs.put(c, result);
        return result;
    }

    private Map<String, Node> subIndex(C c) {
        if (c == null) {
            return Map.of();
        }
        return subIndexes.computeIfAbsent(c, owner -> {
            if (allInhChildren(owner).isEmpty()) {
                return Map.of();
            }
            List<Node> all = bfs(List.of(new Node(owner, List.of(owner))));
            Map<String, Node> first = new HashMap<>(all.size());
            for (int i = 1; i < all.size(); i++) {
                Node n = all.get(i);
                first.putIfAbsent(n.clafer().ident, n);
            }
            return first;
        });
    }

    private Map<String, List<Node>> ancLayer(C c, List<C> resPath) {
        return ancLayers.computeIfAbsent(c, owner -> indexByIdent(bfs(List.of(new Node(owner, resPath)))));
    }

    private static Map<String, List<Node>> indexByIdent(List<Node> nodes) {
        if (nodes.isEmpty()) {
            return Map.of();
        }
        Map<String, List<Node>> index = new HashMap<>(nodes.size());
        Map<String, Set<Node>> seen = null;
        for (Node n : nodes) {
            String key = n.clafer().ident;
            List<Node> bucket = index.get(key);
            if (bucket == null) {
                bucket = new ArrayList<>(1);
                bucket.add(n);
                index.put(key, bucket);
            } else if (bucket.size() < 8) {
                if (!bucket.contains(n)) {
                    bucket.add(n);
                }
            } else {
                if (seen == null) {
                    seen = new HashMap<>();
                }
                List<Node> existing = bucket;
                Set<Node> set = seen.computeIfAbsent(key, k -> new java.util.HashSet<>(existing));
                if (set.add(n)) {
                    bucket.add(n);
                }
            }
        }
        return index;
    }

    private static <T> List<T> cons(T x, List<T> xs) {
        List<T> l = new ArrayList<>(xs.size() + 1);
        l.add(x);
        l.addAll(xs);
        return List.copyOf(l);
    }

    private List<Node> bfs(List<Node> seeds) {
        List<Node> out = new ArrayList<>();
        List<Node> level = seeds;
        while (!level.isEmpty()) {
            List<Node> next = new ArrayList<>();
            for (Node n : level) {
                out.add(n);
                int repeats = 0;
                for (C x : n.path()) {
                    if (x == n.clafer() && ++repeats > 1) {
                        break;
                    }
                }
                if (repeats > 1) {
                    continue;
                }
                for (C child : allInhChildren(n.clafer())) {
                    next.add(new Node(child, cons(child, n.path())));
                }
            }
            level = next;
        }
        return out;
    }

    private List<C> allInhChildren(C c) {
        if (c.superUid == null) {
            return c.children;
        }
        List<C> out = new ArrayList<>();
        for (C x : superHierarchy(c)) {
            out.addAll(x.children);
        }
        return out;
    }

    private List<C> allChildren(C c) {
        List<C> out = new ArrayList<>();
        for (C x : findHierarchy(this::getSuperAndReference, c)) {
            out.addAll(x.children);
        }
        return out;
    }

    /**
     * The names of an expression, resolved in an environment.
     */
    private P resolvePExp(Env env, P pexp) {
        return switch (pexp.exp()) {
            case FoldE a -> {
                Nav nav = resolveNav(env, a.domain(), true);
                P domain = resolveTPExp(typeContext(env), nav.pexp()).getFirst();
                if (!(domain.type() instanceof TClafer)) throw new Abort(a.domain().span(),
                        "A filtered aggregate domain must be a set of clafer instances");
                Env inner = env.bind(List.of(a.local()), nav.path(), domain.type(), Bind.LOCAL);
                yield pexp.withExp(new FoldE(a.product(), a.local(), domain,
                        resolvePExp(inner, a.filter()), resolvePExp(inner, a.body())));
            }
            case LetE l -> {
                // Resolve the RHS before extending the lexical environment. Retain its
                // first type (head sets stay heads); uses may still navigate/dereference it.
                P value = resolveTPExp(typeContext(env), resolvePExp(env, l.value())).getFirst();
                Env body = env.bind(List.of(l.local()), bindingPath(value.type()), value.type(), Bind.CAPTURED, value);
                yield pexp.withExp(new LetE(l.local(), value, resolvePExp(body, l.body()), l.formula()));
            }
            case Q q -> {
                Env env2 = env;
                List<D> decls = new ArrayList<>();
                for (D d : q.decls()) {
                    Nav nav = resolveNav(env2, d.body(), true);
                    Type type = captureLets ? resolveTPExp(typeContext(env2), nav.pexp()).getFirst().type() : null;
                    env2 = env2.bind(d.locals(), nav.path(), type, Bind.LOCAL);
                    decls.add(new D(d.disj(), d.locals(), nav.pexp()));
                }
                yield pexp.withExp(new Q(q.quant(), decls, resolvePExp(env2, q.body())));
            }
            case Fun f when f.op().equals(".") -> resolveNav(env, pexp, true).pexp();
            case Fun f when isRelationalOp(f.op()) -> resolveRelExp(env, pexp, List.of(), List.of()).pexp();
            case Fun f -> pexp.withExp(new Fun(f.op(), f.args().stream().map(a -> resolvePExp(env, a)).toList()));
            case Id i -> resolveNav(env, pexp, true).pexp();
            case RelOfE r -> pexp;
            default -> pexp;
        };
    }

    private Ctx typeContext(Env env) {
        List<Map.Entry<String, Type>> locals = new ArrayList<>();
        for (Binding b : env.bindings()) for (String local : b.names()) locals.add(Map.entry(local,
                b.type() != null ? b.type() : b.path().isEmpty() ? RootT
                        : fromUnionType(List.of(b.path().getFirst().uid))));
        Map<String, BoundVal> lets = Map.of();
        for (int i = env.bindings().size() - 1; i >= 0; i--) {
            Binding b = env.bindings().get(i);
            if (b.kind() == Bind.CAPTURED && b.value() != null) {
                Map<String, BoundVal> next = new HashMap<>(lets);
                for (String local : b.names()) {
                    next.put(local, new BoundVal(b.value(), lets));
                }
                lets = Map.copyOf(next);
            }
        }
        return new Ctx(env.context() == null ? root : env.context(), null, locals, lets);
    }

    private List<C> bindingPath(Type type) {
        List<String> types = unionType(type).stream().filter(uid -> find(uid) != null).toList();
        if (types.isEmpty()) return List.of();
        String common = hierarchyUids(types.getFirst()).stream()
                .filter(uid -> types.stream().allMatch(t -> hierarchyUids(t).contains(uid))).findFirst().orElse(null);
        List<C> path = new ArrayList<>();
        for (C c = common == null ? null : find(common); c != null && c != root && !c.uid.equals(BaseClafer);
                c = find(c.parentUid)) path.add(c);
        return List.copyOf(path);
    }

    private Nav resolveNav(Env env, P pexp0, boolean isFirst) {
        SourceSpan pos = pexp0.span();
        E x = pexp0.exp();
        if (x instanceof LetE || x instanceof Fun f && (f.op().equals("++") || f.op().equals("ifthenelse"))) {
            // The navigation context of a union or conditional is its common type, not one operand's.
            P resolved = resolvePExp(env, pexp0);
            return new Nav(resolved, bindingPath(resolveTPExp(typeContext(env), resolved).getFirst().type()));
        }
        if (x instanceof Fun f && f.op().equals(".") && f.args().size() == 2) {
            P pexp1 = f.args().get(0);
            P pexp2 = f.args().get(1);
            if (fromNoClafer(pexp1)) {
                return new Nav(pexp0.withExp(noClaferIExp()), List.of());
            }
            Nav n1 = resolveNav(env, pexp1, true);
            P pexp1r = n1.pexp();
            List<C> path1 = n1.path();
            if (isRelExpr(pexp2)) {
                RelNav rn = resolveRelExp(env, pexp2, path1, List.of());
                return new Nav(pexp0.withExp(join(pexp1r, rn.pexp())), bindingPath(rn.rng()));
            }
            Nav n2 = resolveNav(env.withPath(path1.isEmpty() ? null : path1.get(0), path1), pexp2, false);
            P pexp2r = n2.pexp();
            if (pexp2r.exp() instanceof Fun g && g.op().equals(".") && g.args().size() == 2) {
                P l = g.args().get(0);
                P r = g.args().get(1);
                if (isId(l, "dref") && endsWithDref(pexp1r)) {
                    return new Nav(pexp0.withExp(join(pexp1r, r)), n2.path());
                }
                if (isId(l, "dref")) {
                    P pexp0r = pexp0.withExp(join(pexp1r, l));
                    return new Nav(pexp2.withExp(join(pexp0r, r)), n2.path());
                }
                return new Nav(pexp0.withExp(join(pexp1r, pexp2r)), n2.path());
            }
            if (isId(pexp2r, "parent") && !path1.isEmpty() && path1.get(0).isRootChild() && isSingleInstance(pexp1r)) {
                return new Nav(pexp0.withExp(rootIExp()), List.of());
            }
            return new Nav(pexp0.withExp(join(pexp1r, pexp2r)), n2.path());
        }
        if (x instanceof Fun f && f.args().size() == 2 && (f.op().equals("**") || f.op().equals("--"))) {
            Nav l = resolveNav(env, f.args().get(0), true);
            Nav r = resolveNav(env, f.args().get(1), true);
            return new Nav(pexp0.withExp(new Fun(f.op(), List.of(l.pexp(), r.pexp()))),
                    f.op().equals("**") ? r.path() : l.path());
        }
        if (x instanceof Id i) {
            String id = i.id();
            if (id.equals(RootIdent)) {
                return new Nav(pexp0, List.of());
            }
            if (id.equals(NoClaferIdent)) {
                return new Nav(pexp0.withExp(noClaferIExp()), List.of());
            }
            if (id.equals(BaseClafer) && isFirst) {
                return new Nav(pexp0.withExp(id(BaseClafer, true, Bind.GLOBAL, BaseClafer)), List.of());
            }
            if (isFirst) {
                Resolution r = resolveName(pos, env, id);
                recordUse(pos, r);
                Nav n = mkPath(pos, env, r);
                return new Nav(pexp0.withExp(n.pexp().exp()), derefPath(id, n.path()));
            }
            Resolution r = env.resPath().isEmpty() ? resolveTopLevelName(pos, env, id) : resolveImmName(pos, env, id);
            recordUse(pos, r);
            Nav n = mkPathPrime(pos, i.mod(), r);
            return new Nav(pexp0.withExp(n.pexp().exp()), derefPath(id, n.path()));
        }
        throw new Abort(pos, "Cannot resolve nav of " + showExp(x));
    }

    // ------------------------------------------------------------------
    // Relational operators: inverse(r), closure(r), rclosure(r)
    // ------------------------------------------------------------------
    private record RelNav(P pexp, Type dom, Type rng) {
    }

    private static boolean isRelExpr(P p) {
        if (p.exp() instanceof RelOfE) {
            return true;
        }
        if (p.exp() instanceof Fun f) {
            if (isRelationalOp(f.op())) {
                return true;
            }
            if (f.args().size() == 2 && Set.of("++", "--", "**", "<:", ":>").contains(f.op())) {
                return isRelExpr(f.args().get(0)) || isRelExpr(f.args().get(1));
            }
        }
        return false;
    }

    private void recordClaferUse(SourceSpan pos, C c) {
        if (pos != null && c != null && c.symbol != null) {
            nameUses.put(pos, c.symbol);
        }
    }

    private Type relClaferType(C c) {
        if (c.uid.equals(RootIdent)) {
            return RootT;
        }
        if (c.uid.equals(BaseClafer)) {
            return ClaferT;
        }
        return new TClafer(List.of(c.uid));
    }

    private Type effectiveRefType(C c) {
        for (C h : superHierarchy(c)) {
            if (refType(h) != null) {
                P p = referenceExp(h);
                if (p != null && p.type() != null && !isTBoolean(p.type())) {
                    return p.type();
                }
            }
        }
        return null;
    }

    private C refDeclaringOwner(C c) {
        for (C h : superHierarchy(c)) {
            if (h.symbol != null && h.symbol.reference().isPresent()) {
                return h;
            }
        }
        return null;
    }

    private static boolean isObjectType(Type t) {
        return switch (t) {
            case TClafer c -> !c.hi().isEmpty() && c.hi().stream()
                    .noneMatch(u -> u.equals(RootIdent) || u.equals(BaseClafer) || u.equals(NoClaferIdent));
            case TUnion u -> !u.un().isEmpty() && u.un().stream().allMatch(Resolver::isObjectType);
            default -> false;
        };
    }

    private String showUserType(Type t) {
        return switch (t) {
            case Prim p -> switch (p) {
                case TInteger -> "integer";
                case TString -> "string";
                case TDecimal -> "decimal";
                case TDouble -> "double";
                case TReal -> "real";
                case TBoolean -> "boolean";
            };
            case TBitVec b -> BitVec.typeName(b.width());
            case TClafer c -> c.hi().stream().map(u -> {
                C cl = find(u);
                return cl != null ? cl.ident : u;
            }).distinct().collect(java.util.stream.Collectors.joining(" ++ "));
            case TUnion u -> u.un().stream().map(this::showUserType)
                    .distinct().collect(java.util.stream.Collectors.joining(" ++ "));
            case TMap m -> showUserType(m.ta());
            case TRel r -> showUserType(r.dom()) + " -> " + showUserType(r.rng());
        };
    }

    private Type commonObjectSuper(Type a, Type b) {
        if (!isObjectType(a) || !isObjectType(b)) {
            return null;
        }
        List<String> all = new ArrayList<>();
        all.addAll(unionType(a));
        all.addAll(unionType(b));
        if (all.isEmpty()) {
            return null;
        }
        List<List<String>> hierarchies = new ArrayList<>();
        for (String u : all) {
            C c = find(u);
            if (c == null || c == root || c.uid.equals(BaseClafer)) {
                return null;
            }
            List<String> h = superHierarchy(c).stream()
                    .map(x -> x.uid)
                    .filter(uid -> !uid.equals(RootIdent) && !uid.equals(BaseClafer))
                    .toList();
            if (h.isEmpty()) {
                return null;
            }
            hierarchies.add(h);
        }
        for (String candidate : hierarchies.get(0)) {
            if (hierarchies.stream().allMatch(h -> h.contains(candidate))) {
                return relClaferType(find(candidate));
            }
        }
        return null;
    }

    private List<C> findOwnedChildren(C owner, String ident) {
        List<C> found = new ArrayList<>();
        for (C h : superHierarchy(owner)) {
            for (C ch : h.children) {
                if (ch.ident.equals(ident)) {
                    found.add(ch);
                }
            }
            if (!found.isEmpty()) {
                return found;
            }
        }
        return found;
    }

    private boolean typeMatchesHint(Type t, List<C> hint) {
        if (hint.isEmpty()) {
            return true;
        }
        C h = hint.get(0);
        if (intersection(t, relClaferType(h)).isPresent()) {
            return true;
        }
        Type ref = effectiveRefType(h);
        return ref != null && isObjectType(ref) && intersection(t, ref).isPresent();
    }

    private RelNav relOfChild(C child, SourceSpan span) {
        C parent = find(child.parentUid);
        if (parent == null || child.isTopLevel()) {
            throw new Abort(span, "'" + child.ident + "' is a top-level clafer, not a binary relation");
        }
        Type dom = relClaferType(parent);
        Type ref = effectiveRefType(child);
        if (ref != null) {
            if (!isObjectType(ref)) {
                throw new Abort(span, "Relational operator cannot be applied to primitive reference '"
                        + child.ident + " -> " + showUserType(ref) + "'; both domain and range must be clafers");
            }
            P childId = pexp(span, id(child.uid, false, Bind.GLOBAL, child.uid));
            P drefRel = pexp(span, new RelOfE(true, child.uid));
            return new RelNav(pexp(span, join(childId, drefRel)), dom, ref);
        }
        P childId = pexp(span, id(child.uid, false, Bind.GLOBAL, child.uid));
        return new RelNav(childId, dom, relClaferType(child));
    }

    private RelNav relOfDref(C c, SourceSpan span) {
        Type ref = effectiveRefType(c);
        if (ref == null) {
            throw new Abort(span, "'" + c.ident + "' is not a reference clafer");
        }
        if (!isObjectType(ref)) {
            throw new Abort(span, "Relational operator cannot be applied to primitive reference '"
                    + c.ident + " -> " + showUserType(ref) + "'; both domain and range must be clafers");
        }
        return new RelNav(pexp(span, new RelOfE(true, c.uid)), relClaferType(c), ref);
    }

    private List<C> concreteSubclafers(C c) {
        if (!c.isAbstract) {
            return List.of(c);
        }
        List<C> out = new ArrayList<>();
        for (C cand : modelClafers.values()) {
            if (!cand.isAbstract && superHierarchy(cand).contains(c)) {
                out.add(cand);
            }
        }
        return out;
    }

    private RelNav relOfParent(C c, SourceSpan span) {
        if (!c.isAbstract) {
            if (c.isTopLevel()) {
                throw new Abort(span, "'" + c.ident + "' is a top-level clafer and has no parent relation");
            }
            C parent = find(c.parentUid);
            return new RelNav(pexp(span, new RelOfE(false, c.uid)), relClaferType(c), relClaferType(parent));
        }
        List<C> nestedSubs = concreteSubclafers(c).stream().filter(s -> !s.isTopLevel()).toList();
        if (nestedSubs.isEmpty()) {
            throw new Abort(span, "'" + c.ident + "' has no nested concrete subclafers with a parent relation");
        }
        P acc = null;
        Type dom = null;
        Type rng = null;
        for (C sub : nestedSubs) {
            P rel = pexp(span, new RelOfE(false, sub.uid));
            Type subDom = relClaferType(sub);
            Type subRng = relClaferType(find(sub.parentUid));
            acc = acc == null ? rel : pexp(span, new Fun("++", List.of(acc, rel)));
            dom = dom == null ? subDom : union(dom, subDom);
            rng = rng == null ? subRng : union(rng, subRng);
        }
        return new RelNav(acc, dom, rng);
    }

    private record ClaferPath(C target, boolean pureContainment, List<Map.Entry<SourceSpan, C>> uses) {
    }

    private Optional<ClaferPath> tryResolveClaferPath(Env env, P p) {
        if (p.exp() instanceof Id i) {
            if (SpecialNames.contains(i.id()) || isPrimitiveType(i.id())
                    || env.bindings().stream().anyMatch(b -> b.names().contains(i.id()))) {
                return Optional.empty();
            }
            // Prefer top-level or lexically enclosing/child clafer
            List<C> matches = new ArrayList<>();
            for (C top : topLevel) {
                if (top.ident.equals(i.id())) {
                    matches.add(top);
                }
            }
            if (matches.size() == 1) {
                C c = matches.get(0);
                return Optional.of(new ClaferPath(c, true, List.of(Map.entry(p.span(), c))));
            }
            if (env.context() != null && env.context() != root) {
                for (C anc = env.context(); anc != null && anc != root; anc = find(anc.parentUid)) {
                    List<C> ch = findOwnedChildren(anc, i.id());
                    if (ch.size() == 1) {
                        C c = ch.get(0);
                        return Optional.of(new ClaferPath(c, true, List.of(Map.entry(p.span(), c))));
                    }
                    if (anc.ident.equals(i.id())) {
                        return Optional.of(new ClaferPath(anc, true, List.of(Map.entry(p.span(), anc))));
                    }
                }
            }
            List<C> all = modelClafers.values().stream().filter(c -> c.ident.equals(i.id())).toList();
            if (all.size() == 1) {
                C c = all.get(0);
                return Optional.of(new ClaferPath(c, true, List.of(Map.entry(p.span(), c))));
            }
            return Optional.empty();
        }
        if (p.exp() instanceof Fun f && f.op().equals(".") && f.args().size() == 2
                && f.args().get(1).exp() instanceof Id ri) {
            Optional<ClaferPath> left = tryResolveClaferPath(env, f.args().get(0));
            if (left.isEmpty()) {
                return Optional.empty();
            }
            C owner = left.get().target();
            List<C> ch = findOwnedChildren(owner, ri.id());
            if (ch.size() != 1) {
                return Optional.empty();
            }
            C child = ch.get(0);
            List<Map.Entry<SourceSpan, C>> uses = new ArrayList<>(left.get().uses());
            uses.add(Map.entry(f.args().get(1).span(), child));
            boolean pure = left.get().pureContainment() && effectiveRefType(owner) == null;
            return Optional.of(new ClaferPath(child, pure, uses));
        }
        return Optional.empty();
    }

    private RelNav resolveRelExp(Env env, P p, List<C> expectedDom, List<C> expectedRng) {
        SourceSpan pos = p.span();
        E x = p.exp();
        if (x instanceof Fun f && isRelationalOp(f.op())) {
            String op = f.op();
            if (f.args().size() != 1) {
                String hint = f.args().size() > 1 ? "; use '++' for relation union, not ','" : "";
                throw new Abort(pos, "'" + op + "' requires 1 argument, got " + f.args().size() + hint);
            }
            P arg = f.args().get(0);
            if (op.equals("inverse")) {
                RelNav inner = resolveRelExp(env, arg, expectedRng, expectedDom);
                return new RelNav(p.withExp(new Fun("inverse", List.of(inner.pexp()))), inner.rng(), inner.dom());
            }
            RelNav inner = resolveRelExp(env, arg, expectedDom, expectedRng);
            Type common = commonObjectSuper(inner.dom(), inner.rng());
            if (common == null) {
                throw new Abort(pos, "'" + op + "' requires compatible domain and range types, got '"
                        + showUserType(inner.dom()) + " -> " + showUserType(inner.rng()) + "'");
            }
            return new RelNav(p.withExp(new Fun(op, List.of(inner.pexp()))), common, common);
        }
        if (x instanceof Fun f && f.args().size() == 2 && Set.of("++", "--", "**").contains(f.op())) {
            RelNav a = resolveRelExp(env, f.args().get(0), expectedDom, expectedRng);
            RelNav b = resolveRelExp(env, f.args().get(1), expectedDom, expectedRng);
            if (f.op().equals("++")) {
                Type dom = commonObjectSuper(a.dom(), b.dom());
                Type rng = commonObjectSuper(a.rng(), b.rng());
                if (dom == null || rng == null) {
                    throw new Abort(pos, "Relation union '++' requires compatible domain and range types, got '"
                            + showUserType(a.dom()) + " -> " + showUserType(a.rng()) + "' and '"
                            + showUserType(b.dom()) + " -> " + showUserType(b.rng()) + "'");
                }
                return new RelNav(p.withExp(new Fun("++", List.of(a.pexp(), b.pexp()))), dom, rng);
            }
            Optional<Type> dom = intersection(a.dom(), b.dom());
            Optional<Type> rng = intersection(a.rng(), b.rng());
            if (dom.isEmpty() || rng.isEmpty()) {
                throw new Abort(pos, "Relation '" + f.op() + "' requires compatible domain and range types, got '"
                        + showUserType(a.dom()) + " -> " + showUserType(a.rng()) + "' and '"
                        + showUserType(b.dom()) + " -> " + showUserType(b.rng()) + "'");
            }
            Type outDom = f.op().equals("--") ? a.dom() : dom.get();
            Type outRng = f.op().equals("--") ? a.rng() : rng.get();
            return new RelNav(p.withExp(new Fun(f.op(), List.of(a.pexp(), b.pexp()))), outDom, outRng);
        }
        if (x instanceof Fun f && f.args().size() == 2 && f.op().equals("<:")) {
            P domArg = f.args().get(0);
            if (domArg.exp() instanceof Fun inner && (inner.op().equals("<:") || inner.op().equals(":>"))) {
                throw new Abort(domArg.span(), "Domain restriction '<:' requires a set on the left, not '"
                        + inner.op() + "'; '++', '--', and '**' bind tighter than '<:' and ':>', "
                        + "so parenthesize like '(A <: r1) ++ (B <: r2)'");
            }
            P domSet = resolvePExp(env, domArg);
            RelNav r = resolveRelExp(env, f.args().get(1), expectedDom, expectedRng);
            return new RelNav(p.withExp(new Fun("<:", List.of(domSet, r.pexp()))), r.dom(), r.rng());
        }
        if (x instanceof Fun f && f.args().size() == 2 && f.op().equals(":>")) {
            P rngArg = f.args().get(1);
            if (rngArg.exp() instanceof Fun inner && (inner.op().equals("<:") || inner.op().equals(":>"))) {
                throw new Abort(rngArg.span(), "Range restriction ':>' requires a set on the right, not '"
                        + inner.op() + "'; '++', '--', and '**' bind tighter than '<:' and ':>', "
                        + "so parenthesize like '(r1 :> A) ++ (r2 :> B)'");
            }
            RelNav r = resolveRelExp(env, f.args().get(0), expectedDom, expectedRng);
            P rngSet = resolvePExp(env, rngArg);
            return new RelNav(p.withExp(new Fun(":>", List.of(r.pexp(), rngSet))), r.dom(), r.rng());
        }
        if (x instanceof Fun f && f.args().size() == 2 && f.op().equals(".")) {
            P lhs = f.args().get(0);
            P rhs = f.args().get(1);
            if (rhs.exp() instanceof Id ri && (ri.id().equals("dref") || ri.id().equals("parent"))) {
                Optional<ClaferPath> ownerOpt = tryResolveClaferPath(env, lhs);
                if (ownerOpt.isPresent()) {
                    ownerOpt.get().uses().forEach(u -> recordClaferUse(u.getKey(), u.getValue()));
                    C target = ownerOpt.get().target();
                    return ri.id().equals("dref") ? relOfDref(target, pos) : relOfParent(target, pos);
                }
            }
            if (rhs.exp() instanceof Id ri && !SpecialNames.contains(ri.id())) {
                Optional<ClaferPath> ownerOpt = tryResolveClaferPath(env, lhs);
                if (ownerOpt.isPresent()) {
                    C owner = ownerOpt.get().target();
                    boolean ownerIsTopSingle = lhs.exp() instanceof Id && owner.isTopLevel();
                    boolean ownerIsPureNested = !(lhs.exp() instanceof Id) && ownerOpt.get().pureContainment()
                            && effectiveRefType(owner) == null
                            && (expectedDom.isEmpty() || !ownerOpt.get().uses().get(0).getValue().equals(expectedDom.get(0)));
                    if (ownerIsTopSingle || ownerIsPureNested) {
                        List<C> ch = findOwnedChildren(owner, ri.id());
                        if (ch.size() == 1) {
                            ownerOpt.get().uses().forEach(u -> recordClaferUse(u.getKey(), u.getValue()));
                            C child = ch.get(0);
                            recordClaferUse(rhs.span(), child);
                            RelNav base = relOfChild(child, pos);
                            if (!owner.uid.equals(child.parentUid)) {
                                P domExpr = instancesOf(lhs.span(), owner);
                                return new RelNav(p.withExp(new Fun("<:", List.of(domExpr, base.pexp()))),
                                        relClaferType(owner), base.rng());
                            }
                            return base;
                        }
                        if (ownerIsTopSingle) {
                            throw new Abort(rhs.span(), "'" + ri.id() + "' is not a child of '" + owner.ident + "'");
                        }
                    }
                }
            }
            RelNav r1 = resolveRelExp(env, lhs, expectedDom, List.of());
            RelNav r2 = resolveRelExp(env, rhs, bindingPath(r1.rng()), expectedRng);
            if (intersection(r1.rng(), r2.dom()).isEmpty()) {
                throw new Abort(pos, "Cannot compose relations '" + showUserType(r1.dom()) + " -> "
                        + showUserType(r1.rng()) + "' and '" + showUserType(r2.dom()) + " -> "
                        + showUserType(r2.rng()) + "'");
            }
            return new RelNav(p.withExp(join(r1.pexp(), r2.pexp())), r1.dom(), r2.rng());
        }
        if (x instanceof Id i) {
            String name = i.id();
            if (name.equals("dref")) {
                C target = null;
                if (!expectedDom.isEmpty() && effectiveRefType(expectedDom.get(0)) != null) {
                    target = refDeclaringOwner(expectedDom.get(0));
                } else if (!expectedRng.isEmpty() && effectiveRefType(expectedRng.get(0)) != null) {
                    target = refDeclaringOwner(expectedRng.get(0));
                } else if (env.context() != null && env.context() != root && effectiveRefType(env.context()) != null) {
                    target = refDeclaringOwner(env.context());
                }
                if (target == null) {
                    throw new Abort(pos, "Cannot determine which reference clafer 'dref' refers to; qualify it as 'Clafer.dref'");
                }
                return relOfDref(target, pos);
            }
            if (name.equals("parent")) {
                C target = !expectedDom.isEmpty() ? expectedDom.get(0)
                        : env.context() != null && env.context() != root ? env.context() : null;
                if (target == null) {
                    throw new Abort(pos, "Cannot determine which clafer 'parent' refers to; qualify it as 'Child.parent'");
                }
                return relOfParent(target, pos);
            }
            if (SpecialNames.contains(name) || isPrimitiveType(name)) {
                throw new Abort(pos, "'" + name + "' is not a binary relation");
            }
            // Priority 1: child of expectedDom (or of its reference target)
            if (!expectedDom.isEmpty()) {
                C domC = expectedDom.get(0);
                List<C> direct = findOwnedChildren(domC, name);
                if (direct.isEmpty()) {
                    Type domRef = effectiveRefType(domC);
                    if (domRef != null && isObjectType(domRef)) {
                        for (String u : unionType(domRef)) {
                            C rc = find(u);
                            if (rc != null) {
                                direct = findOwnedChildren(rc, name);
                                if (!direct.isEmpty()) {
                                    break;
                                }
                            }
                        }
                    }
                }
                if (direct.size() == 1) {
                    C child = direct.get(0);
                    recordClaferUse(pos, child);
                    return relOfChild(child, pos);
                }
            }
            // Priority 2: child of lexical enclosing context (or ancestor)
            if (env.context() != null && env.context() != root) {
                for (C anc = env.context(); anc != null && anc != root; anc = find(anc.parentUid)) {
                    List<C> ch = findOwnedChildren(anc, name);
                    if (ch.size() == 1) {
                        C child = ch.get(0);
                        Type ref = effectiveRefType(child);
                        if (ref != null && !isObjectType(ref)) {
                            recordClaferUse(pos, child);
                            return relOfChild(child, pos); // triggers clear primitive-ref error
                        }
                        Type d = relClaferType(find(child.parentUid));
                        Type r = ref != null ? ref : relClaferType(child);
                        if (typeMatchesHint(d, expectedDom) && typeMatchesHint(r, expectedRng)) {
                            recordClaferUse(pos, child);
                            return relOfChild(child, pos);
                        }
                    }
                }
            }
            // Priority 3: global search across all non-top-level clafers named `name`
            List<C> compatible = new ArrayList<>();
            List<C> primMatches = new ArrayList<>();
            List<C> otherChildren = new ArrayList<>();
            for (C cand : modelClafers.values()) {
                if (!cand.ident.equals(name) || cand.isTopLevel()) {
                    continue;
                }
                C par = find(cand.parentUid);
                if (par == null) {
                    continue;
                }
                Type d = relClaferType(par);
                Type ref = effectiveRefType(cand);
                if (ref != null && !isObjectType(ref)) {
                    if (typeMatchesHint(d, expectedDom)) {
                        primMatches.add(cand);
                    }
                    continue;
                }
                Type r = ref != null ? ref : relClaferType(cand);
                if (typeMatchesHint(d, expectedDom) && typeMatchesHint(r, expectedRng)) {
                    compatible.add(cand);
                } else {
                    otherChildren.add(cand);
                }
            }
            if (compatible.size() == 1) {
                C child = compatible.get(0);
                recordClaferUse(pos, child);
                return relOfChild(child, pos);
            }
            if (compatible.size() > 1) {
                String examples = compatible.stream()
                        .map(c -> find(c.parentUid).ident + "." + c.ident)
                        .distinct().sorted().collect(java.util.stream.Collectors.joining(", "));
                throw new Abort(pos, "Relation '" + name + "' is ambiguous; qualify it with its owner clafer ("
                        + examples + ")");
            }
            if (!primMatches.isEmpty()) {
                C child = primMatches.get(0);
                recordClaferUse(pos, child);
                return relOfChild(child, pos); // emits clear primitive-ref error
            }
            for (C top : topLevel) {
                if (top.ident.equals(name)) {
                    Type ref = effectiveRefType(top);
                    if (ref != null && isObjectType(ref)) {
                        throw new Abort(pos, "'" + name + "' is a top-level clafer, not a binary relation; use '"
                                + name + ".dref' for its reference relation");
                    }
                    if (ref != null) {
                        throw new Abort(pos, "Relational operator cannot be applied to primitive reference '"
                                + name + " -> " + showUserType(ref) + "'; both domain and range must be clafers");
                    }
                    throw new Abort(pos, "'" + name + "' is a top-level clafer, not a binary relation");
                }
            }
            if (otherChildren.size() == 1) {
                C child = otherChildren.get(0);
                recordClaferUse(pos, child);
                return relOfChild(child, pos);
            }
            if (otherChildren.size() > 1) {
                String examples = otherChildren.stream()
                        .map(c -> find(c.parentUid).ident + "." + c.ident)
                        .distinct().sorted().collect(java.util.stream.Collectors.joining(", "));
                throw new Abort(pos, "Relation '" + name + "' is ambiguous; qualify it with its owner clafer ("
                        + examples + ")");
            }
            if (env.bindings().stream().anyMatch(b -> b.names().contains(name))) {
                throw new Abort(pos, "'" + name + "' is not a binary relation");
            }
            throw new Abort(pos, "Relation '" + name + "' is not defined");
        }
        throw new Abort(pos, "Relational operator requires a binary relation");
    }

    /**
     * The clafer that each written name resolves to, by the span of the name,
     * for the language server: the names of clafers, not the special names,
     * the primitive types or the locals.
     */
    final Map<SourceSpan, ClaferSymbol> nameUses = new java.util.LinkedHashMap<>();

    private void recordUse(SourceSpan pos, Resolution r) {
        switch (r.how()) {
            case Subclafers, Ancestor, Reference, TargetChild, AbsClafer, TopClafer -> {
                C c = uidMap.get(r.id());
                if (c != null && c.symbol != null) {
                    nameUses.put(pos, c.symbol);
                }
            }
            default -> {
            }
        }
    }

    private static boolean isSingleInstance(P p) {
        return p.exp() instanceof Id i && (i.id().equals("this") || i.bind() == Bind.LOCAL);
    }

    private static Id rootIExp() {
        return id(RootIdent, true, Bind.GLOBAL, RootIdent);
    }

    private static Id noClaferIExp() {
        return id(NoClaferIdent, true, Bind.GLOBAL, NoClaferIdent);
    }

    private static boolean fromNoClafer(P p) {
        if (p.exp() instanceof Fun f && f.op().equals(".") && f.args().size() == 2) {
            return fromNoClafer(f.args().get(0));
        }
        return isId(p, NoClaferIdent);
    }

    private static boolean endsWithDref(P p) {
        if (p.exp() instanceof Id i) {
            return i.id().equals("dref");
        }
        return p.exp() instanceof Fun f && f.op().equals(".") && f.args().size() == 2 && endsWithDref(f.args().get(1));
    }

    private List<C> derefPath(String id, List<C> path) {
        if (id.equals("dref") && !path.isEmpty()) {
            for (C h : findHierarchy(this::getSuper, path.get(0))) {
                List<String> r = getReference(h);
                if (!r.isEmpty()) {
                    if (r.size() == 1 && find(r.get(0)) != null) {
                        return cons(find(r.get(0)), path);
                    }
                    break;
                }
            }
        }
        return path;
    }

    private static Bind bindKind(C c) {
        return c == null ? Bind.NONE : Bind.GLOBAL;
    }

    private static String bound(C c) {
        return c == null ? null : c.uid;
    }

    private Nav mkPath(SourceSpan pos, Env env, Resolution r) {
        List<C> path = r.path();
        String id = r.id();
        E exp = switch (r.how()) {
            case Binding -> id(id, true, Bind.LOCAL, id);
            case CapturedBinding -> id(id, true, Bind.CAPTURED, id);
            case Special -> switch (id) {
                case "this" -> id("this", true, bindKind(env.context()), bound(env.context()));
                case "parent" -> path.isEmpty() && env.context() != null && env.context().isRootChild() ? rootIExp()
                        : toNav(pos, env, List.of(new Tuple("parent", path.isEmpty() ? null : path.get(0))));
                case "dref" -> toNav(pos, env, List.of(new Tuple("dref", head(pos, path))));
                case "root" -> rootIExp();
                case "noclafer" -> noClaferIExp();
                case "children" -> toNav(pos, env, List.of(new Tuple(id, head(pos, path))));
                default -> throw new IllegalStateException(id);
            };
            case TypeSpecial -> id(id, true, Bind.GLOBAL, id);
            case Subclafers -> {
                List<Tuple> t = tuples(reverse(path));
                yield toNav(pos, env, t.subList(1, t.size()));
            }
            case Ancestor -> toNavPrime(pos, adjustAncestor(env.context(), tuples(reverse(env.resPath())),
                    tuples(reverse(path))));
            case Reference, AbsClafer, TopClafer -> toNavPrime(pos, tuples(reverse(path)));
            case TargetChild -> toNav(pos, env, List.of(new Tuple("dref", env.context()), new Tuple(id, path.get(0))));
        };
        return new Nav(pexp(pos, exp), path);
    }

    private static C head(SourceSpan pos, List<C> path) {
        if (path.isEmpty()) {
            throw new Abort(pos, "Prelude.head: empty list");
        }
        return path.get(0);
    }

    private record Tuple(String id, C clafer) {
    }

    private static List<Tuple> tuples(List<C> path) {
        return path.stream().map(c -> new Tuple(c.uid, c)).toList();
    }

    private static <T> List<T> reverse(List<T> xs) {
        List<T> r = new ArrayList<>(xs);
        java.util.Collections.reverse(r);
        return r;
    }

    private static E toNav(SourceSpan pos, Env env, List<Tuple> tuplePath) {
        E exp = id("this", true, bindKind(env.context()), bound(env.context()));
        for (Tuple t : tuplePath) {
            exp = join(pexp(pos, exp), pexp(pos, id(t.id(), false, bindKind(t.clafer()), bound(t.clafer()))));
        }
        return exp;
    }

    private static E toNavPrime(SourceSpan pos, List<Tuple> tuplePath) {
        List<E> ids = tuplePath.stream().map(t -> (E) id(t.id(), t.clafer() != null && t.clafer().isTopLevel(),
                bindKind(t.clafer()), bound(t.clafer()))).toList();
        E exp = ids.get(0);
        for (int i = 1; i < ids.size(); i++) {
            exp = join(pexp(pos, exp), pexp(pos, ids.get(i)));
        }
        return exp;
    }

    private static List<Tuple> adjustAncestor(C ctx, List<Tuple> cPath, List<Tuple> rPath) {
        int prefix = 0;
        while (prefix < cPath.size() && prefix < rPath.size() && cPath.get(prefix).id().equals(rPath.get(prefix).id())) {
            prefix++;
        }
        List<Tuple> out = new ArrayList<>();
        out.add(new Tuple("this", ctx));
        for (Tuple t : cPath.subList(prefix, cPath.size())) {
            out.add(new Tuple("parent", t.clafer()));
        }
        out.addAll(rPath.subList(prefix, rPath.size()));
        return out;
    }

    private Nav mkPathPrime(SourceSpan pos, String mod, Resolution r) {
        List<C> path = r.path();
        if (r.how() == How.Reference) {
            List<C> rev = reverse(path);
            List<Tuple> t = List.of(new Tuple("dref", rev.get(0)), new Tuple(r.id(), rev.get(1)));
            return new Nav(pexp(pos, toNavPrime(pos, t)), path);
        }
        C c = path.isEmpty() ? null : path.get(0);
        return new Nav(pexp(pos, new Id(mod, r.id(), c != null && c.isTopLevel(), bindKind(c), bound(c))), path);
    }

    private Resolution resolveTopLevelName(SourceSpan pos, Env env, String id) {
        List<C> found = topLevel.stream().filter(c -> c.ident.equals(id)).toList();
        if (found.size() == 1) {
            return new Resolution(How.TopClafer, found.get(0).uid, found);
        }
        throw resolveNone(pos, env, id);
    }

    private Resolution resolveName(SourceSpan pos, Env env, String id) {
        Resolution r = resolveSpecial(env, id);
        if (r == null) {
            r = resolveBind(env, id);
        }
        if (r == null && env.context() != null) {
            r = findFirst(id, subIndex(env.subOwner())).map(u -> new Resolution(How.Subclafers, u.uid, u.path)).orElse(null);
        }
        if (r == null && env.context() != null) {
            r = findUnique(pos, id, env.anc()).map(u -> new Resolution(How.Ancestor, u.uid, u.path)).orElse(null);
        }
        if (r == null && env.context() != null && !env.context().refIds.isEmpty()) {
            List<C> targetChildren = new ArrayList<>(allChildren(env.context()));
            for (C inh : allInhChildren(env.context())) {
                targetChildren.remove(inh);
            }
            r = resolveChildren(pos, env, id, targetChildren, How.TargetChild);
        }
        if (r == null) {
            r = findUnique(pos, id, aClafersIndex).map(u -> new Resolution(How.AbsClafer, u.uid, u.path)).orElse(null);
        }
        if (r == null) {
            r = findUnique(pos, id, cClafersIndex).map(u -> new Resolution(How.TopClafer, u.uid, u.path)).orElse(null);
        }
        if (r == null) {
            throw resolveNone(pos, env, id);
        }
        return r;
    }

    private Resolution resolveImmName(SourceSpan pos, Env env, String id) {
        Resolution r = resolveSpecial(env, id);
        if (r == null) {
            r = resolveChildren(pos, env, id, allInhChildren(env.context()), How.Subclafers);
        }
        if (r == null) {
            r = resolveChildren(pos, env, id, allChildren(env.context()), How.Reference);
        }
        if (r == null) {
            throw resolveNone(pos, env, id);
        }
        return r;
    }

    private static Abort resolveNone(SourceSpan pos, Env env, String id) {
        return new Abort(pos, "Name resolver: '" + id + "' not found within paths:"
                + showPath(env.resPath().stream().map(c -> c.uid).toList())
                + "in context of '\"" + (env.context() == null ? "none" : env.context().uid) + "\"'");
    }

    private static Resolution resolveSpecial(Env env, String id) {
        if (id.equals("parent")) {
            List<C> rp = env.resPath();
            return new Resolution(How.Special, id, rp.isEmpty() ? List.of() : rp.subList(1, rp.size()));
        }
        if (SpecialNames.contains(id)) {
            return new Resolution(How.Special, id, env.resPath());
        }
        if (isPrimitiveType(id)) {
            return new Resolution(How.TypeSpecial, id, List.of());
        }
        return null;
    }

    private static Resolution resolveBind(Env env, String id) {
        for (Binding b : env.bindings()) {
            if (b.names().contains(id)) {
                return new Resolution(b.kind() == Bind.CAPTURED ? How.CapturedBinding : How.Binding, id, b.path());
            }
        }
        return null;
    }

    private Resolution resolveChildren(SourceSpan pos, Env env, String id, List<C> children, How how) {
        if (env.context() == null) {
            return null;
        }
        List<Node> nodes = children.stream().map(x -> new Node(x, List.of(x, env.context()))).toList();
        return findUnique(pos, id, nodes).map(u -> new Resolution(how, u.uid, u.path)).orElse(null);
    }

    private record Found(String uid, List<C> path) {
    }

    private static Optional<Found> findUnique(SourceSpan pos, String x, List<Node> xs) {
        List<Node> found = nub(xs).stream().filter(n -> n.clafer().ident.equals(x)).toList();
        return checkUnique(pos, x, found);
    }

    private static Optional<Found> findUnique(SourceSpan pos, String x, Map<String, List<Node>> index) {
        List<Node> found = index.get(x);
        return found == null ? Optional.empty() : checkUnique(pos, x, found);
    }

    private Optional<Found> findUnique(SourceSpan pos, String x, AncChain anc) {
        if (anc == null) {
            return Optional.empty();
        }
        List<Node> found = null;
        List<Node> merged = null;
        Set<Node> seen = null;
        for (AncChain cur = anc; cur != null; cur = cur.parent()) {
            List<Node> hit = ancLayer(cur.clafer(), cur.resPath()).get(x);
            if (hit == null) {
                continue;
            }
            if (found == null) {
                found = hit;
            } else if (merged == null && found.size() == 1 && hit.size() == 1 && found.get(0).equals(hit.get(0))) {
                continue;
            } else {
                if (merged == null) {
                    merged = new ArrayList<>(found.size() + hit.size());
                    merged.addAll(found);
                }
                for (Node n : hit) {
                    if (merged.size() < 8) {
                        if (!merged.contains(n)) {
                            merged.add(n);
                        }
                    } else {
                        if (seen == null) {
                            seen = new java.util.HashSet<>(merged);
                        }
                        if (seen.add(n)) {
                            merged.add(n);
                        }
                    }
                }
                found = merged;
            }
        }
        return found == null ? Optional.empty() : checkUnique(pos, x, found);
    }

    private static Optional<Found> checkUnique(SourceSpan pos, String x, List<Node> found) {
        if (found.isEmpty()) {
            return Optional.empty();
        }
        if (found.size() == 1) {
            return Optional.of(new Found(found.get(0).clafer().uid, found.get(0).path()));
        }
        List<List<String>> paths = found.stream().map(n -> n.path().stream().map(c -> c.uid).toList()).toList();
        boolean conflict = paths.get(0).subList(1, paths.get(0).size()).equals(paths.get(1).subList(1, paths.get(1).size()));
        StringBuilder msg = new StringBuilder("clafer \"" + x + "\" ");
        msg.append(conflict ? "cannot be defined because the name should be unique in the same namespace.\n"
                : "is not unique. ");
        msg.append("Available paths:\n");
        paths.forEach(p -> msg.append(showPath(p)));
        throw new Abort(pos, msg.toString());
    }

    private static Optional<Found> findFirst(String x, Map<String, Node> index) {
        Node n = index.get(x);
        return n == null ? Optional.empty() : Optional.of(new Found(n.clafer().uid, n.path()));
    }

    private static String showPath(List<String> xs) {
        return String.join(".", reverse(xs)) + "\n";
    }

    // ======================================================================
    // The type checker (ResolverType.hs)
    // ======================================================================
    private record BoundVal(P value, Map<String, BoundVal> env) {
    }

    private record Ctx(C curThis, Type curPath, List<Map.Entry<String, Type>> decls,
            Map<String, BoundVal> letValues, boolean refTarget, boolean inRelation) {

        Ctx(C curThis, Type curPath, List<Map.Entry<String, Type>> decls) {
            this(curThis, curPath, decls, Map.of(), false, false);
        }

        Ctx(C curThis, Type curPath, List<Map.Entry<String, Type>> decls, Map<String, BoundVal> letValues) {
            this(curThis, curPath, decls, letValues, false, false);
        }

        static Ctx referenceTarget(C curThis) {
            return new Ctx(curThis, null, List.of(), Map.of(), true, false);
        }

        Ctx withPath(Type t) {
            return new Ctx(curThis, t, decls, letValues, refTarget, inRelation);
        }

        Ctx withRelation(boolean rel) {
            return new Ctx(curThis, curPath, decls, letValues, refTarget, rel);
        }

        Ctx withDecls(List<Map.Entry<String, Type>> extra) {
            List<Map.Entry<String, Type>> d = new ArrayList<>(extra);
            d.addAll(decls);
            return new Ctx(curThis, curPath, d, letValues, refTarget, inRelation);
        }

        Ctx withLet(String local, P value) {
            List<Map.Entry<String, Type>> d = new ArrayList<>(decls.size() + 1);
            d.add(Map.entry(local, value.type()));
            d.addAll(decls);
            Map<String, BoundVal> lets = new HashMap<>(letValues);
            lets.put(local, new BoundVal(value, letValues));
            return new Ctx(curThis, curPath, d, Map.copyOf(lets), refTarget, inRelation);
        }
    }

    /**
     * An alternative: a typed expression, or an error.
     */
    private record Alt(P ok, Abort err) {

        static Alt ok(P p) {
            return new Alt(p, null);
        }

        static Alt err(SourceSpan span, String message) {
            return new Alt(null, new Abort(span, message));
        }
    }

    private Type typeOfUid(Ctx cx, String uid) {
        for (Map.Entry<String, Type> d : cx.decls()) {
            if (d.getKey().equals(uid)) {
                return d.getValue();
            }
        }
        return new TClafer(List.of(uid));
    }

    private Type getTClafer(C c) {
        if (c.uid.equals(RootIdent)) {
            return RootT;
        }
        if (c.uid.equals(BaseClafer)) {
            return ClaferT;
        }
        List<C> h = superHierarchy(c);
        return new TClafer(h.size() == 1 ? List.of(h.get(0).uid) : h.stream().map(x -> x.uid).toList());
    }

    private Type getTClaferByUid(String uid) {
        if (uid.equals(NoClaferIdent)) {
            return NoClaferT;
        }
        C c = find(uid);
        return c == null ? null : getTClafer(c);
    }

    private Type getDrefTMapByUid(String uid) {
        if (uid.equals(RootIdent) || uid.equals(BaseClafer) || uid.equals(NoClaferIdent)) {
            return null;
        }
        C c = find(uid);
        if (c == null) {
            return null;
        }
        Type ref = refType(c);
        return ref == null ? null : new TMap(getTClafer(c), ref);
    }

    private List<Type> getTMaps(Type t) {
        return switch (t) {
            case TClafer c -> c.hi().stream().map(this::getDrefTMapByUid).filter(x -> x != null).toList();
            case TMap m -> getTMaps(m.ta());
            case TUnion u -> u.un().stream().flatMap(x -> getTMaps(x).stream()).toList();
            default -> List.of();
        };
    }

    private List<Type> getTClafers(Type t) {
        return switch (t) {
            case TClafer c -> c.hi().stream().map(this::getTClaferByUid).filter(x -> x != null).toList();
            case TMap m -> getTClafers(m.ta());
            case TUnion u -> u.un().stream().flatMap(x -> getTClafers(x).stream()).toList();
            default -> List.of();
        };
    }

    private Type addHierarchy(Type t) {
        return switch (t) {
            case TClafer c when c.hi().size() == 1 -> {
                C x = find(c.hi().get(0));
                yield new TClafer(findHierarchy(this::getSuper, x).stream().map(y -> y.uid).toList());
            }
            case TMap m -> new TMap(addHierarchy(m.so()), addHierarchy(m.ta()));
            case TUnion u -> new TUnion(u.un().stream().map(this::addHierarchy).toList());
            case TRel r -> new TRel(addHierarchy(r.dom()), addHierarchy(r.rng()));
            default -> t;
        };
    }

    private boolean isChild(String child, String parent) {
        C c = find(child);
        if (c == null) {
            return false;
        }
        if (parent.equals(c.parentUid)) {
            return true;
        }
        List<String> h = hierarchyUids(parent);
        for (String s : h.subList(1, h.size())) {
            if (isChild(child, s)) {
                return true;
            }
        }
        return false;
    }

    private static String str(Type t) {
        List<String> u = unionType(t);
        return u.size() == 1 ? u.get(0) : "[" + String.join(",", u) + "]";
    }

    /**
     * Key identifying alternatives that behave identically in enclosing
     * type-checking and ranking rules.
     */
    private record AltKey(Type type, boolean refNav) {
    }

    /**
     * Reference targets also filter out dereferenced object endpoints and
     * choose the fewest inserted dereferences.
     */
    private record RefAltKey(Type type, boolean refNav, boolean hasRefDref) {
    }

    private record TypeResolution(List<P> alternatives, Abort error) {
    }

    private static final class TypeResolutionSession {
        final Map<Ctx, Map<P, TypeResolution>> expressions = new IdentityHashMap<>();
        final Map<Ctx, Map<P, Ctx>> letContexts = new IdentityHashMap<>();
    }

    private TypeResolutionSession typeResolutionSession;

    private Ctx letContext(Ctx parent, P expression, LetE binding) {
        // Ordinary and contextual resolution revisit the same captured binding.
        // Reuse its context only within the same parent environment and raw node.
        return typeResolutionSession.letContexts
                .computeIfAbsent(parent, ignored -> new IdentityHashMap<>())
                .computeIfAbsent(expression, ignored -> parent.withLet(binding.local(), binding.value()));
    }

    /**
     * {@code resolveTPExp}: the alternatives that type check, or the first
     * error. Equivalent alternatives (same type and ranking properties) are
     * collapsed to the first derivation so Cartesian products in enclosing
     * operators cannot grow exponentially (#313).
     */
    private List<P> resolveTPExp(Ctx cx, P p) {
        boolean outermost = typeResolutionSession == null;
        if (outermost) {
            typeResolutionSession = new TypeResolutionSession();
        }
        try {
            Map<P, TypeResolution> memo = typeResolutionSession.expressions
                    .computeIfAbsent(cx, ignored -> new IdentityHashMap<>());
            TypeResolution result = memo.get(p);
            if (result == null) {
                try {
                    result = new TypeResolution(resolveTPExpUncached(cx, p), null);
                } catch (Abort error) {
                    result = new TypeResolution(List.of(), error);
                }
                memo.put(p, result);
            }
            if (result.error() != null) {
                throw result.error();
            }
            return result.alternatives();
        } finally {
            // Do not retain trees between expressions or reuse results across
            // later resolution phases that may have updated declaration types.
            if (outermost) {
                typeResolutionSession = null;
            }
        }
    }

    private List<P> resolveTPExpUncached(Ctx cx, P p) {
        List<Alt> alts = resolveTPExpPrime(cx, p);
        List<P> ok = deduplicateAlternatives(cx, alts);
        if (!ok.isEmpty()) {
            return ok;
        }
        for (Alt a : alts) {
            if (a.err() != null) {
                throw a.err();
            }
        }
        throw new Abort(p.span(), "No results but no errors for " + showExp(p.exp()));
    }

    private List<P> deduplicateAlternatives(Ctx cx, List<Alt> alts) {
        P first = null;
        int secondIndex = -1;
        for (int i = 0; i < alts.size(); i++) {
            P ok = alts.get(i).ok();
            if (ok != null) {
                if (first == null) {
                    first = ok;
                } else {
                    secondIndex = i;
                    break;
                }
            }
        }
        if (first == null) {
            return List.of();
        }
        if (secondIndex < 0) {
            return List.of(first);
        }
        List<P> out = new ArrayList<>();
        out.add(first);
        if (cx.refTarget()) {
            Map<RefAltKey, Integer> bestDeref = new HashMap<>();
            bestDeref.put(refAltKey(first), dereferenceCount(first));
            for (int i = secondIndex; i < alts.size(); i++) {
                P ok = alts.get(i).ok();
                if (ok == null) {
                    continue;
                }
                RefAltKey key = refAltKey(ok);
                int derefs = dereferenceCount(ok);
                Integer prev = bestDeref.get(key);
                if (prev == null || derefs < prev) {
                    bestDeref.put(key, derefs);
                    out.add(ok);
                }
            }
        } else {
            Set<AltKey> seen = new java.util.HashSet<>();
            seen.add(altKey(first));
            for (int i = secondIndex; i < alts.size(); i++) {
                P ok = alts.get(i).ok();
                if (ok != null && seen.add(altKey(ok))) {
                    out.add(ok);
                }
            }
        }
        return out;
    }

    private AltKey altKey(P p) {
        return new AltKey(p.type(), p.type() instanceof TClafer && isReferenceNav(p));
    }

    private RefAltKey refAltKey(P p) {
        return new RefAltKey(p.type(), p.type() instanceof TClafer && isReferenceNav(p), hasRefDref(p));
    }

    private static boolean hasRefDref(P p) {
        return switch (p.exp()) {
            case Id i -> i.id().equals("dref");
            case Fun f when f.args().size() == 2 && f.op().equals(".") -> hasRefDref(f.args().get(1));
            case Fun f when f.args().size() == 2 && Set.of("++", "--", "**").contains(f.op()) ->
                hasRefDref(f.args().get(0)) || hasRefDref(f.args().get(1));
            default -> false;
        };
    }

    private List<Alt> liftError(Ctx cx, P p, java.util.function.Function<P, List<Alt>> k) {
        List<P> ps;
        try {
            ps = resolveTPExp(cx, p);
        } catch (Abort e) {
            return List.of(new Alt(null, e));
        }
        List<Alt> out = new ArrayList<>();
        for (P x : ps) {
            out.addAll(k.apply(x));
        }
        return out;
    }

    private List<Alt> resolveTPExpPrime(Ctx cx, P p) {
        if (cx.inRelation()) {
            return resolveRelTExp(cx, p);
        }
        if (p.exp() instanceof Id i) {
            return resolveId(cx, p, i);
        }
        if (p.exp() instanceof Fun f && f.op().equals(".") && f.args().size() == 2) {
            boolean relRight = isRelExpr(f.args().get(1));
            List<Alt> out = new ArrayList<>();
            for (P arg1 : resolveTPExp(cx, f.args().get(0))) {
                // Implicit presence is an alternative of a navigable set, but a
                // Boolean cannot itself be navigated. In particular, treating
                // (some path).parent as an empty clafer type creates spurious
                // alternatives at every ancestor in a nested feature model.
                if (isTBoolean(arg1.type())) {
                    out.add(Alt.err(p.span(), "Cannot navigate from a Boolean expression"));
                    continue;
                }
                List<Alt> results;
                if (relRight) {
                    Ctx relCtx = cx.withPath(null).withRelation(true);
                    results = liftError(relCtx, f.args().get(1), arg2 -> {
                        if (!(arg2.type() instanceof TRel rel)) {
                            return List.of(Alt.err(f.args().get(1).span(), "Expected a binary relation"));
                        }
                        if (intersection(arg1.type(), rel.dom()).isEmpty()) {
                            return List.of(Alt.err(p.span(), "Cannot join '" + showUserType(arg1.type())
                                    + "' with relation '" + showUserType(rel) + "'"));
                        }
                        return List.of(Alt.ok(new P(rel.rng(), p.span(), join(arg1, arg2))));
                    });
                } else {
                    Ctx inner = cx.withPath(arg1.type());
                    results = liftError(inner, f.args().get(1), arg2 -> {
                        Type t = switch (arg2.type()) {
                            case TClafer c -> c;
                            case TMap m -> m.ta();
                            default -> null;
                        };
                        if (t == null) {
                            return List.of();
                        }
                        return List.of(Alt.ok(new P(t, p.span(), join(arg1, arg2))));
                    });
                }
                for (Alt r : results) {
                    if (r.err() != null) {
                        out.add(r);
                    } else {
                        out.add(r);
                        out.addAll(addDref(cx, r.ok()));
                        out.add(addSome(r.ok()));
                    }
                }
            }
            return out;
        }
        return resolveTExp(cx, p);
    }

    private List<Alt> resolveRelTExp(Ctx cx, P p) {
        SourceSpan pos = p.span();
        E e = p.exp();
        if (e instanceof Id i) {
            C c = find(i.id());
            if (c == null || c.isTopLevel()) {
                return List.of(Alt.err(pos, "'" + i.id() + "' is not a binary relation"));
            }
            C par = find(c.parentUid);
            return List.of(typed(p, new TRel(relClaferType(par), relClaferType(c)), i));
        }
        if (e instanceof RelOfE r) {
            C c = find(r.claferUid());
            if (c == null) {
                return List.of(Alt.err(pos, "Unknown clafer '" + r.claferUid() + "'"));
            }
            Type rng = r.isDref() ? effectiveRefType(c) : relClaferType(find(c.parentUid));
            if (rng == null) {
                return List.of(Alt.err(pos, "'" + c.ident + "' has no " + (r.isDref() ? "reference" : "parent") + " relation"));
            }
            return List.of(typed(p, new TRel(relClaferType(c), rng), r));
        }
        if (e instanceof Fun f && isRelationalOp(f.op())) {
            return resolveRelUnary(cx, p, f);
        }
        if (e instanceof Fun f && f.args().size() == 2 && f.op().equals(".")) {
            Ctx relCtx = cx.withPath(null).withRelation(true);
            List<Alt> out = new ArrayList<>();
            for (P a1 : resolveTPExp(relCtx, f.args().get(0))) {
                for (P a2 : resolveTPExp(relCtx, f.args().get(1))) {
                    if (!(a1.type() instanceof TRel r1) || !(a2.type() instanceof TRel r2)) {
                        out.add(Alt.err(pos, "Relation composition requires binary relations"));
                        continue;
                    }
                    if (intersection(r1.rng(), r2.dom()).isEmpty()) {
                        out.add(Alt.err(pos, "Cannot compose relations '" + showUserType(r1)
                                + "' and '" + showUserType(r2) + "'"));
                        continue;
                    }
                    out.add(typed(p, new TRel(r1.dom(), r2.rng()), join(a1, a2)));
                }
            }
            return out;
        }
        if (e instanceof Fun f && f.args().size() == 2 && f.op().equals("<:")) {
            P domArg = f.args().get(0);
            if (domArg.exp() instanceof Fun inner && (inner.op().equals("<:") || inner.op().equals(":>"))) {
                return List.of(Alt.err(domArg.span(), "Domain restriction '<:' requires a set on the left, not '"
                        + inner.op() + "'; '++', '--', and '**' bind tighter than '<:' and ':>', "
                        + "so parenthesize like '(A <: r1) ++ (B <: r2)'"));
            }
            Ctx setCtx = cx.withPath(null).withRelation(false);
            Ctx relCtx = cx.withPath(null).withRelation(true);
            List<Alt> out = new ArrayList<>();
            List<P> doms = resolveTPExp(setCtx, domArg).stream()
                    .filter(a -> !isTBoolean(a.type())).toList();
            if (doms.isEmpty()) {
                return List.of(Alt.err(domArg.span(), "Domain restriction '<:' requires a set on the left"));
            }
            for (P dom : doms) {
                for (P rel : resolveTPExp(relCtx, f.args().get(1))) {
                    if (!(rel.type() instanceof TRel r)) {
                        out.add(Alt.err(rel.span(), "Domain restriction '<:' requires a binary relation on the right"));
                        continue;
                    }
                    if (intersection(dom.type(), r.dom()).isEmpty()) {
                        out.add(Alt.err(pos, "Cannot restrict domain '" + showUserType(r.dom())
                                + "' by '" + showUserType(dom.type()) + "'"));
                        continue;
                    }
                    out.add(typed(p, r, new Fun("<:", List.of(dom, rel))));
                }
            }
            return out;
        }
        if (e instanceof Fun f && f.args().size() == 2 && f.op().equals(":>")) {
            P rngArg = f.args().get(1);
            if (rngArg.exp() instanceof Fun inner && (inner.op().equals("<:") || inner.op().equals(":>"))) {
                return List.of(Alt.err(rngArg.span(), "Range restriction ':>' requires a set on the right, not '"
                        + inner.op() + "'; '++', '--', and '**' bind tighter than '<:' and ':>', "
                        + "so parenthesize like '(r1 :> A) ++ (r2 :> B)'"));
            }
            Ctx setCtx = cx.withPath(null).withRelation(false);
            Ctx relCtx = cx.withPath(null).withRelation(true);
            List<Alt> out = new ArrayList<>();
            List<P> rngs = resolveTPExp(setCtx, rngArg).stream()
                    .filter(a -> !isTBoolean(a.type())).toList();
            if (rngs.isEmpty()) {
                return List.of(Alt.err(rngArg.span(), "Range restriction ':>' requires a set on the right"));
            }
            for (P rel : resolveTPExp(relCtx, f.args().get(0))) {
                for (P rng : rngs) {
                    if (!(rel.type() instanceof TRel r)) {
                        out.add(Alt.err(rel.span(), "Range restriction ':>' requires a binary relation on the left"));
                        continue;
                    }
                    if (intersection(r.rng(), rng.type()).isEmpty()) {
                        out.add(Alt.err(pos, "Cannot restrict range '" + showUserType(r.rng())
                                + "' by '" + showUserType(rng.type()) + "'"));
                        continue;
                    }
                    out.add(typed(p, r, new Fun(":>", List.of(rel, rng))));
                }
            }
            return out;
        }
        if (e instanceof Fun f && f.args().size() == 2 && Set.of("++", "--", "**").contains(f.op())) {
            Ctx relCtx = cx.withPath(null).withRelation(true);
            List<Alt> out = new ArrayList<>();
            for (P a1 : resolveTPExp(relCtx, f.args().get(0))) {
                for (P a2 : resolveTPExp(relCtx, f.args().get(1))) {
                    if (!(a1.type() instanceof TRel r1) || !(a2.type() instanceof TRel r2)) {
                        out.add(Alt.err(pos, "Relation '" + f.op() + "' requires binary relations"));
                        continue;
                    }
                    if (f.op().equals("++")) {
                        Type d = commonObjectSuper(r1.dom(), r2.dom());
                        Type r = commonObjectSuper(r1.rng(), r2.rng());
                        if (d == null || r == null) {
                            out.add(Alt.err(pos, "Relation union '++' requires compatible domain and range types"));
                            continue;
                        }
                        out.add(typed(p, new TRel(d, r), new Fun("++", List.of(a1, a2))));
                    } else {
                        Optional<Type> d = intersection(r1.dom(), r2.dom());
                        Optional<Type> r = intersection(r1.rng(), r2.rng());
                        if (d.isEmpty() || r.isEmpty()) {
                            out.add(Alt.err(pos, "Relation '" + f.op() + "' requires compatible domain and range types"));
                            continue;
                        }
                        Type outT = f.op().equals("--") ? r1 : new TRel(d.get(), r.get());
                        out.add(typed(p, outT, new Fun(f.op(), List.of(a1, a2))));
                    }
                }
            }
            return out;
        }
        return List.of(Alt.err(pos, "Expected a binary relation"));
    }

    private List<Alt> resolveRelUnary(Ctx cx, P p, Fun f) {
        SourceSpan pos = p.span();
        String op = f.op();
        if (f.args().size() != 1) {
            return List.of(Alt.err(pos, "'" + op + "' requires 1 argument, got " + f.args().size()));
        }
        Ctx relCtx = cx.withPath(null).withRelation(true);
        List<Alt> out = new ArrayList<>();
        for (P arg : resolveTPExp(relCtx, f.args().get(0))) {
            if (!(arg.type() instanceof TRel rel)) {
                out.add(Alt.err(pos, "'" + op + "' requires a binary relation, got '" + showUserType(arg.type()) + "'"));
                continue;
            }
            if (op.equals("inverse")) {
                out.add(typed(p, new TRel(rel.rng(), rel.dom()), new Fun("inverse", List.of(arg))));
            } else {
                Type common = commonObjectSuper(rel.dom(), rel.rng());
                if (common == null) {
                    out.add(Alt.err(pos, "'" + op + "' requires compatible domain and range types, got '"
                            + showUserType(rel) + "'"));
                    continue;
                }
                out.add(typed(p, new TRel(common, common), new Fun(op, List.of(arg))));
            }
        }
        return out;
    }

    private List<Alt> resolveId(Ctx cx, P p, Id i) {
        SourceSpan pos = p.span();
        switch (i.id()) {
            case "dref" -> {
                if (cx.curPath() == null) {
                    return List.of(Alt.err(pos, "Cannot deref at the start of a path"));
                }
                List<Type> ts = new ArrayList<>();
                for (Type t : getTClafers(cx.curPath())) {
                    ts.addAll(getTMaps(t));
                }
                if (ts.isEmpty()) {
                    return List.of(Alt.err(pos, "Cannot deref from type '" + str(cx.curPath()) + "'"));
                }
                return List.of(Alt.ok(p.withType(ts.get(0))));
            }
            case "parent" -> {
                if (cx.curPath() == null) {
                    return List.of(Alt.err(pos, "Cannot parent at the start of a path"));
                }
                List<String> parents = new ArrayList<>();
                for (String u : unionType(cx.curPath())) {
                    C c = find(u);
                    if (c != null) {
                        parents.add(c.parentUid);
                    }
                }
                Type t = fromUnionType(parents);
                if (t == null) {
                    return List.of(Alt.err(pos, "Cannot parent from root"));
                }
                return List.of(Alt.ok(p.withType(t)));
            }
            case "integer", "int" -> {
                return List.of(Alt.ok(p.withType(Prim.TInteger)));
            }
            case "string" -> {
                return List.of(Alt.ok(p.withType(Prim.TString)));
            }
            case "double" -> {
                return List.of(Alt.ok(p.withType(Prim.TDouble)));
            }
            case "real" -> {
                return List.of(Alt.ok(p.withType(Prim.TReal)));
            }
            case "decimal" -> {
                return List.of(Alt.ok(p.withType(Prim.TDecimal)));
            }
            case NoClaferIdent -> {
                return List.of(Alt.ok(p.withType(NoClaferT)));
            }
            case BaseClafer -> {
                return List.of(Alt.ok(p.withType(ClaferT)));
            }
            case "this" -> {
                P result = p.withType(new TClafer(List.of(cx.curThis().uid)));
                List<Alt> out = new ArrayList<>();
                out.add(Alt.ok(result));
                out.addAll(addDref(cx, result));
                return out;
            }
            default -> {
                OptionalInt bvWidth = BitVec.parseWidth(i.id());
                if (bvWidth.isPresent()) {
                    return List.of(Alt.ok(p.withType(new TBitVec(bvWidth.getAsInt()))));
                }
                if (cx.curPath() != null) {
                    boolean child = false;
                    try {
                        for (String u : unionType(cx.curPath())) {
                            child |= isChild(i.id(), u);
                        }
                    } catch (Drop d) {
                        return List.of();
                    }
                    String parentId = str(cx.curPath());
                    if (!child && !parentId.equals(RootIdent)) {
                        return List.of(Alt.err(pos, "'" + i.id() + "' is not a child of type '" + parentId + "'"));
                    }
                }
                P result = p.withType(cx.curPath() != null ? new TClafer(List.of(i.id())) : typeOfUid(cx, i.id()));
                List<Alt> out = new ArrayList<>();
                out.add(Alt.ok(result));
                if (i.top()) {
                    out.addAll(addDref(cx, result));
                    out.add(addSome(result));
                }
                return out;
            }
        }
    }

    private List<Alt> addDref(Ctx cx, P pexp) {
        Set<List<String>> seen = new java.util.HashSet<>();
        seen.add(unionType(pexp.type()));
        return addDref(cx, pexp, seen);
    }

    private List<Alt> addDref(Ctx cx, P pexp, Set<List<String>> seen) {
        Ctx inner = cx.withPath(pexp.type());
        List<Alt> derefs = resolveId(inner, pexp(pexp.span(), id("dref", false, Bind.NONE, null)),
                id("dref", false, Bind.NONE, null));
        List<Alt> out = new ArrayList<>();
        for (Alt d : derefs) {
            if (d.ok() == null) {
                continue;
            }
            P result = new P(d.ok().type(), pexp.span(), join(pexp, d.ok()));
            out.add(Alt.ok(result));
            if (seen.add(unionType(result.type()))) {
                out.addAll(addDref(cx, result, seen));
            }
        }
        return out;
    }

    private static Alt addSome(P pexp) {
        return Alt.ok(new P(Prim.TBoolean, pexp.span(), new Q(Ir.Quantifier.SOME, List.of(), pexp)));
    }

    private static Alt typed(P p, Type t, E e) {
        return Alt.ok(new P(t, p.span(), e));
    }

    private List<Alt> resolveTExp(Ctx cx, P p) {
        SourceSpan pos = p.span();
        E e = p.exp();
        switch (e) {
            case FoldE a -> {
                Ctx inner = cx.withDecls(List.of(Map.entry(a.local(), a.domain().type())));
                List<P> filters = resolveTPExp(inner, a.filter()).stream().filter(x -> isTBoolean(x.type())).toList();
                List<P> bodies = resolveTPExp(inner, a.body()).stream().filter(x ->
                        x.type() == Prim.TInteger || x.type() == Prim.TDecimal || x.type() == Prim.TReal
                                || x.type() instanceof TBitVec).toList();
                if (filters.isEmpty()) return List.of(Alt.err(a.filter().span(), "A filtered aggregate requires a Boolean filter"));
                if (bodies.isEmpty()) return List.of(Alt.err(a.body().span(),
                        "A filtered aggregate requires an integer, decimal, real, or bitvector body"));
                return bodies.stream().map(body -> typed(p, body.type(), new FoldE(a.product(), a.local(), a.domain(),
                        filters.getFirst(), body))).toList();
            }
            case Fun f when f.op().equals("!") && f.args().size() == 1
                    && f.args().getFirst().exp() instanceof Fun a && a.op().equals("$presence") -> {
                return liftError(cx, f.args().getFirst(), body -> List.of(typed(p, Prim.TBoolean,
                        body.exp() instanceof Q q && q.quant() == Ir.Quantifier.SOME && q.decls().isEmpty()
                        ? new Q(Ir.Quantifier.NO, List.of(), q.body()) : new Fun("!", List.of(body)))));
            }
            case Fun f when f.op().equals("$presence") -> {
                // A set and its implicit `some` alternative coerce to the same
                // presence expression. Keep the first identical derivation before
                // Boolean operators form Cartesian products: otherwise n shorthand
                // feature tests can produce 2^n copies of the same typed tree.
                return liftError(cx, f.args().getFirst(), body -> List.of(isTBoolean(body.type())
                        ? Alt.ok(body) : addSome(body))).stream().distinct().toList();
            }
            case LetE l -> {
                Ctx bodyContext = letContext(cx, p, l);
                return liftError(bodyContext, l.body(), body -> {
                    P result = l.formula() && !isTBoolean(body.type()) ? addSome(body).ok() : body;
                    return List.of(typed(p, result.type(), new LetE(l.local(), l.value(), result, l.formula())));
                });
            }
            case IntE x -> {
                return List.of(typed(p, Prim.TInteger, e));
            }
            case BigIntE x -> {
                return List.of(typed(p, Prim.TInteger, e));
            }
            case BitVecE x -> {
                return List.of(typed(p, new TBitVec(x.width()), e));
            }
            case DoubleE x -> {
                return List.of(typed(p, Prim.TDouble, e));
            }
            case DecimalE x -> {
                return List.of(typed(p, Prim.TDecimal, e));
            }
            case StrE x -> {
                return List.of(typed(p, Prim.TString, e));
            }
            case Fun f when isRichTemporal(f.op()) -> {
                List<List<P>> resolvedArgs = new ArrayList<>(f.args().size());
                for (P arg : f.args()) {
                    resolvedArgs.add(resolveTPExp(cx, arg));
                }
                List<P> chosen = new ArrayList<>(resolvedArgs.size());
                for (List<P> alts : resolvedArgs) {
                    P boolAlt = null;
                    for (P a : alts) {
                        if (isTBoolean(a.type())) {
                            boolAlt = a;
                            break;
                        }
                    }
                    if (boolAlt == null) {
                        List<P> firsts = resolvedArgs.stream().map(List::getFirst).toList();
                        return List.of(Alt.err(pos, "Function '" + f.op() + "' cannot be performed on "
                                + String.join(", ", firsts.stream().map(Resolver::showType).toList())));
                    }
                    chosen.add(boolAlt);
                }
                return List.of(typed(p, Prim.TBoolean, new Fun(f.op(), chosen)));
            }
            case Fun f when BitVec.isIrCall(f.op()) -> {
                return resolveBitVecCall(cx, p, f);
            }
            case Fun f when isRelationalOp(f.op()) -> {
                return resolveRelUnary(cx, p, f);
            }
            case RelOfE r -> {
                return resolveRelTExp(cx.withRelation(true), p);
            }
            case Fun f when f.args().size() == 1 -> {
                return unary(cx, p, f);
            }
            case Fun f when f.op().equals("++") && f.args().size() == 2 -> {
                // A plain clafer also resolves to its implicit `some` Boolean.
                // Union accepts sets, not those presence alternatives. Keeping
                // them builds 2^n mixed Boolean/set trees for n union operands,
                // even though the enclosing set operation cannot use them.
                P rawLeft = f.args().get(0);
                P rawRight = f.args().get(1);
                List<P> left = null;
                List<P> right = null;
                Abort leftErr = null;
                Abort rightErr = null;
                try {
                    left = resolveTPExp(cx, rawLeft).stream()
                            .filter(a -> !isTBoolean(a.type())).toList();
                } catch (Abort ex) {
                    leftErr = ex;
                }
                try {
                    right = resolveTPExp(cx, rawRight).stream()
                            .filter(a -> !isTBoolean(a.type())).toList();
                } catch (Abort ex) {
                    rightErr = ex;
                }
                if (leftErr != null && rightErr != null) {
                    throw leftErr;
                }
                List<Alt> unions = new ArrayList<>();
                List<Alt> bvErrors = new ArrayList<>();
                if (leftErr != null || rightErr != null) {
                    boolean coerceLeft = leftErr != null;
                    List<P> known = coerceLeft ? right : left;
                    P rawUnknown = coerceLeft ? rawLeft : rawRight;
                    List<Integer> widths = bitVecWidths(known);
                    if (widths.isEmpty()) {
                        throw coerceLeft ? leftErr : rightErr;
                    }
                    for (int w : widths) {
                        Coerced c = resolveCoercedToBitVec(cx, rawUnknown, w, "++", false);
                        if (c.error() != null) {
                            bvErrors.add(Alt.err(c.spanOr(rawUnknown.span()), c.error()));
                            continue;
                        }
                        for (P k : known) {
                            TBitVec bvk = unwrapBitVec(k.type());
                            if (bvk != null && bvk.width() == w) {
                                List<P> pair = coerceLeft ? List.of(c.expr(), k) : List.of(k, c.expr());
                                unions.add(typed(p, new TBitVec(w), new Fun("++", pair)));
                            }
                        }
                    }
                    if (unions.isEmpty() && !bvErrors.isEmpty()) {
                        return prioritizeBvErrors(bvErrors);
                    }
                    if (unions.isEmpty()) {
                        throw coerceLeft ? leftErr : rightErr;
                    }
                    return unions;
                }
                if (left.isEmpty() || right.isEmpty()) {
                    return List.of(Alt.err(pos, "Set union requires non-Boolean operands"));
                }
                for (P a1 : left) {
                    for (P a2 : right) {
                        TBitVec bv1 = unwrapBitVec(a1.type());
                        TBitVec bv2 = unwrapBitVec(a2.type());
                        if (bv1 != null || bv2 != null) {
                            int w = bv1 != null ? bv1.width() : bv2.width();
                            Coerced c1 = bv1 != null
                                    ? coerceToBitVec(a1, w, "++")
                                    : coerceOrResolveBitVec(cx, rawLeft, a1, w, "++", false);
                            Coerced c2 = bv2 != null
                                    ? coerceToBitVec(a2, w, "++")
                                    : coerceOrResolveBitVec(cx, rawRight, a2, w, "++", false);
                            if (c1.error() != null) {
                                bvErrors.add(Alt.err(c1.spanOr(a1.span()), c1.error()));
                            } else if (c2.error() != null) {
                                bvErrors.add(Alt.err(c2.spanOr(a2.span()), c2.error()));
                            } else {
                                unions.add(typed(p, new TBitVec(w), new Fun("++", List.of(c1.expr(), c2.expr()))));
                            }
                            continue;
                        }
                        // Coercion alternatives must agree on collection kind. A mixed
                        // object/value union can otherwise hide a partial implicit dereference.
                        if (compatibleUnion(a1.type(), a2.type())) {
                            unions.add(typed(p, union(a1.type(), a2.type()), new Fun("++", List.of(a1, a2))));
                        }
                    }
                }
                if (unions.isEmpty() && !bvErrors.isEmpty()) {
                    return prioritizeBvErrors(bvErrors);
                }
                if (unions.isEmpty()) {
                    return List.of(Alt.err(pos, "Set union requires compatible object or primitive operands"));
                }
                List<Alt> sorted = new ArrayList<>(unions);
                sorted.sort(java.util.Comparator.comparing((Alt a) -> isTBoolean(a.ok().type()))
                        .thenComparingInt(a -> nub(unionType(a.ok().type()).stream().map(this::topmost).toList()).size()));
                return sorted;
            }
            case Fun f when f.args().size() == 2 -> {
                return binary(cx, p, f);
            }
            case Fun f when f.op().equals("ifthenelse") && f.args().size() == 3 -> {
                List<P> conds = resolveTPExp(cx, f.args().get(0));
                P rawThen = f.args().get(1);
                P rawElse = f.args().get(2);
                List<P> thens = null;
                List<P> elses = null;
                Abort thenErr = null;
                Abort elseErr = null;
                try {
                    thens = resolveTPExp(cx, rawThen);
                } catch (Abort ex) {
                    thenErr = ex;
                }
                try {
                    elses = resolveTPExp(cx, rawElse);
                } catch (Abort ex) {
                    elseErr = ex;
                }
                if (thenErr != null && elseErr != null) {
                    throw thenErr;
                }
                List<Alt> out = new ArrayList<>();
                List<Alt> bvErrors = new ArrayList<>();
                if (thenErr != null || elseErr != null) {
                    boolean coerceThen = thenErr != null;
                    List<P> known = coerceThen ? elses : thens;
                    P rawUnknown = coerceThen ? rawThen : rawElse;
                    List<Integer> widths = bitVecWidths(known);
                    if (widths.isEmpty()) {
                        throw coerceThen ? thenErr : elseErr;
                    }
                    for (P a1 : conds) {
                        if (!isTBoolean(a1.type())) {
                            out.add(Alt.err(pos, "The type of condition in 'if/then/else' must be 'TBoolean', insted it is "
                                    + showType(a1)));
                            continue;
                        }
                        for (int w : widths) {
                            Coerced c = resolveCoercedToBitVec(cx, rawUnknown, w, "if/then/else", false);
                            if (c.error() != null) {
                                bvErrors.add(Alt.err(c.spanOr(rawUnknown.span()), c.error()));
                                continue;
                            }
                            for (P k : known) {
                                TBitVec bvk = unwrapBitVec(k.type());
                                if (bvk != null && bvk.width() == w) {
                                    List<P> args = coerceThen
                                            ? List.of(a1, c.expr(), k)
                                            : List.of(a1, k, c.expr());
                                    out.add(typed(p, new TBitVec(w), new Fun(f.op(), args)));
                                }
                            }
                        }
                    }
                    if (out.stream().noneMatch(a -> a.ok() != null) && !bvErrors.isEmpty()) {
                        return prioritizeBvErrors(bvErrors);
                    }
                    return out;
                }
                for (P a1 : conds) {
                    if (!isTBoolean(a1.type())) {
                        out.add(Alt.err(pos, "The type of condition in 'if/then/else' must be 'TBoolean', insted it is "
                                + showType(a1)));
                        continue;
                    }
                    for (P a2 : thens) {
                        for (P a3 : elses) {
                            TBitVec bv2 = unwrapBitVec(a2.type());
                            TBitVec bv3 = unwrapBitVec(a3.type());
                            if (bv2 != null || bv3 != null) {
                                int w = bv2 != null ? bv2.width() : bv3.width();
                                Coerced c2 = bv2 != null
                                        ? coerceToBitVec(a2, w, "if/then/else")
                                        : coerceOrResolveBitVec(cx, rawThen, a2, w, "if/then/else", false);
                                Coerced c3 = bv3 != null
                                        ? coerceToBitVec(a3, w, "if/then/else")
                                        : coerceOrResolveBitVec(cx, rawElse, a3, w, "if/then/else", false);
                                if (c2.error() != null) {
                                    bvErrors.add(Alt.err(c2.spanOr(a2.span()), c2.error()));
                                } else if (c3.error() != null) {
                                    bvErrors.add(Alt.err(c3.spanOr(a3.span()), c3.error()));
                                } else {
                                    out.add(typed(p, new TBitVec(w), new Fun(f.op(), List.of(a1, c2.expr(), c3.expr()))));
                                }
                                continue;
                            }
                            Optional<Type> it;
                            try {
                                it = ifThenElseType(a2.type(), a3.type());
                            } catch (Drop d) {
                                continue;
                            }
                            if (it.isEmpty()) {
                                out.add(Alt.err(pos, "Function 'if/then/else' cannot be performed on \nif\n" + showType(a1)
                                        + "\nthen\n" + showType(a2) + "\nelse\n" + showType(a3)));
                                continue;
                            }
                            out.add(typed(p, it.get(), new Fun(f.op(), List.of(a1, a2, a3))));
                        }
                    }
                }
                if (out.stream().noneMatch(a -> a.ok() != null) && !bvErrors.isEmpty()) {
                    return prioritizeBvErrors(bvErrors);
                }
                return out;
            }
            case Q q when q.decls().isEmpty() -> {
                return liftError(cx, q.body(), body -> isTBoolean(body.type())
                        ? List.of(Alt.err(pos, "The type of body of a quantified expression without local declarations"
                                + " must not be 'TBoolean'"))
                        : List.of(typed(p, Prim.TBoolean, new Q(q.quant(), List.of(), body))));
            }
            case Q q -> {
                List<Alt> out = new ArrayList<>();
                declAlternatives(cx, p, q, 0, new ArrayList<>(), out);
                return out;
            }
            default -> {
                return List.of();
            }
        }
    }

    private boolean declAlternatives(Ctx cx, P p, Q q, int i, List<D> done, List<Alt> out) {
        SourceSpan pos = p.span();
        if (i == q.decls().size()) {
            List<Map.Entry<String, Type>> extra = new ArrayList<>();
            for (D d : done) {
                for (String l : d.locals()) {
                    extra.add(Map.entry(l, d.body().type()));
                }
            }
            // Each declaration alternative creates a fresh scope that cannot
            // be reused by another attempt. Keep its derived let/navigation
            // contexts in the same short-lived session, while preserving the
            // enclosing expression's cached successes and failures.
            TypeResolutionSession parentSession = typeResolutionSession;
            typeResolutionSession = new TypeResolutionSession();
            try {
                for (Alt a : liftError(cx.withDecls(extra), q.body(), body -> isTBoolean(body.type())
                        ? List.of(typed(p, Prim.TBoolean, new Q(q.quant(), done, body)))
                        : List.of(Alt.err(pos, "The type of body of a quantified expression with local declarations must be"
                                + " 'TBoolean', instead it is\n" + showType(body))))) {
                    out.add(a);
                    if (a.ok() != null) {
                        return true;
                    }
                }
                return false;
            } finally {
                typeResolutionSession = parentSession;
            }
        }
        D d = q.decls().get(i);
        for (P body : resolveTPExp(cx, d.body())) {
            if (isTBoolean(body.type())) {
                out.add(Alt.err(pos, "The type of declaration of a quantified expression must not be 'TBoolean'"));
                continue;
            }
            List<D> next = new ArrayList<>(done);
            next.add(new D(d.disj(), d.locals(), body));
            if (declAlternatives(cx, p, q, i + 1, next, out)) {
                return true;
            }
        }
        return false;
    }

    private List<List<P>> product(Ctx cx, List<P> args) {
        List<List<P>> resolved = new ArrayList<>(args.size());
        for (P a : args) {
            resolved.add(resolveTPExp(cx, a));
        }
        return cartesian(resolved);
    }

    private static List<List<P>> cartesian(List<List<P>> lists) {
        List<List<P>> out = new ArrayList<>();
        out.add(List.of());
        for (List<P> alts : lists) {
            List<List<P>> next = new ArrayList<>(out.size() * alts.size());
            for (List<P> prefix : out) {
                for (P x : alts) {
                    List<P> l = new ArrayList<>(prefix.size() + 1);
                    l.addAll(prefix);
                    l.add(x);
                    next.add(l);
                }
            }
            out = next;
        }
        return out;
    }

    private String topmost(String u) {
        C c = find(u);
        if (c == null) {
            return u;
        }
        List<C> h = findHierarchy(this::getSuper, c);
        return h.get(h.size() - 1).uid;
    }

    private static List<Alt> prioritizeBvErrors(List<Alt> bvErrors) {
        List<Alt> sorted = new ArrayList<>(bvErrors);
        sorted.sort(java.util.Comparator.comparingInt(a -> {
            String m = a.err().diagnostic.message();
            if (m.contains("width mismatch") || m.contains("does not fit") || m.contains("Cannot mix bitvector")
                    || m.contains("out of bounds") || m.contains("target width")
                    || m.contains("must be nonnegative")) {
                return 0;
            }
            return 1;
        }));
        return sorted;
    }

    private record Coerced(P expr, SourceSpan errorSpan, String error) {
        Coerced(P expr, String error) {
            this(expr, null, error);
        }

        SourceSpan spanOr(SourceSpan fallback) {
            return errorSpan != null ? errorSpan : fallback;
        }
    }

    private static BigInteger extractIntLiteral(P p) {
        if (p.exp() instanceof IntE i) {
            return BigInteger.valueOf(i.value());
        }
        if (p.exp() instanceof BigIntE b) {
            return b.value();
        }
        if (p.exp() instanceof Fun f && f.op().equals("-") && f.args().size() == 1) {
            BigInteger inner = extractIntLiteral(f.args().get(0));
            return inner == null ? null : inner.negate();
        }
        return null;
    }

    /** Closed integer arithmetic for bitvector contexts, without machine overflow. */
    private static BigInteger extractIntConstant(P p) {
        BigInteger literal = extractIntLiteral(p);
        if (literal != null) return literal;
        if (!(p.exp() instanceof Fun f)) return null;
        if (f.op().equals("-") && f.args().size() == 1) {
            BigInteger inner = extractIntConstant(f.args().getFirst());
            return inner == null ? null : inner.negate();
        }
        if (f.args().size() != 2) return null;
        BigInteger left = extractIntConstant(f.args().get(0));
        BigInteger right = extractIntConstant(f.args().get(1));
        if (left == null || right == null) return null;
        return switch (f.op()) {
            case "+" -> left.add(right);
            case "-" -> left.subtract(right);
            case "*" -> left.multiply(right);
            // Match integer arithmetic: division truncates toward zero and
            // the remainder has the dividend's sign. Zero divisors are invalid.
            case "/" -> right.signum() == 0 ? null : left.divide(right);
            case "%" -> right.signum() == 0 ? null : left.remainder(right);
            default -> null;
        };
    }

    private static Coerced coerceToBitVec(P arg, int width, String op) {
        return coerceToBitVec(arg, width, op, false);
    }

    private static List<Integer> bitVecWidths(List<P> alts) {
        List<Integer> widths = new ArrayList<>();
        for (P alt : alts) {
            TBitVec bv = unwrapBitVec(alt.type());
            if (bv != null && !widths.contains(bv.width())) {
                widths.add(bv.width());
            }
        }
        return widths;
    }

    private static boolean isContextualBitVecBinaryOp(String op) {
        return BitwiseInfix.containsKey(op) || op.equals("&") || BvBinaryValueOps.contains(op)
                || op.equals("+") || op.equals("-") || op.equals("*")
                || op.equals("--") || op.equals("**");
    }

    private static boolean isBitVecBinaryOp(String op) {
        return BitwiseInfix.containsKey(op) || op.equals("&")
                || Arithmetic.contains(op) || op.equals("+")
                || Comparisons.contains(op)
                || op.equals("=") || op.equals("!=")
                || op.equals("in") || op.equals("not in")
                || op.equals("--") || op.equals("**");
    }

    private static Coerced coerceIntConstantToBitVec(BigInteger literal, SourceSpan span,
            int width, String op, boolean shiftOrRotateAmount) {
        if (shiftOrRotateAmount) {
            BigInteger maxUnsigned = BigInteger.ONE.shiftLeft(width).subtract(BigInteger.ONE);
            String kind = (op.equals("rotl") || op.equals("rotr")) ? "Rotate" : "Shift";
            if (literal.signum() < 0) {
                return new Coerced(null, span, kind + " amount " + literal + " in '" + op
                        + "' must be nonnegative (0.." + maxUnsigned + ")");
            }
            if (literal.compareTo(maxUnsigned) > 0) {
                return new Coerced(null, span, kind + " amount " + literal + " does not fit in "
                        + BitVec.typeName(width) + " (valid range 0.." + maxUnsigned + ")");
            }
        }
        if (!BitVec.fits(literal, width)) {
            BigInteger minSigned = BigInteger.ONE.shiftLeft(width - 1).negate();
            BigInteger maxUnsigned = BigInteger.ONE.shiftLeft(width).subtract(BigInteger.ONE);
            return new Coerced(null, span, "Literal " + literal + " does not fit in " + BitVec.typeName(width)
                    + " (valid range " + minSigned + ".." + maxUnsigned + ")");
        }
        return new Coerced(new P(new TBitVec(width), span,
                new BitVecE(width, BitVec.normalizeUnsigned(literal, width))), null, null);
    }

    private Coerced coerceOrResolveBitVec(Ctx cx, P rawArg, P resolvedArg, int width,
            String op, boolean shiftOrRotateAmount) {
        Coerced direct = coerceToBitVec(resolvedArg, width, op, shiftOrRotateAmount);
        if (direct.error() == null) {
            return direct;
        }
        if (!is(resolvedArg.type(), Prim.TInteger)) {
            return direct;
        }
        return resolveCoercedToBitVec(cx, rawArg, width, op, shiftOrRotateAmount);
    }

    private static boolean containsContextualBitAnd(P raw) {
        if (raw.exp() instanceof LetE l) {
            return containsContextualBitAnd(l.body());
        }
        if (raw.exp() instanceof Fun f) {
            String op = f.op();
            int arity = f.args().size();
            if (op.equals("&") && arity == 2) {
                return true;
            }
            if (op.equals("ifthenelse") && arity == 3) {
                return containsContextualBitAnd(f.args().get(1))
                        || containsContextualBitAnd(f.args().get(2));
            }
            if (op.equals("++") && arity == 2) {
                return containsContextualBitAnd(f.args().get(0))
                        || containsContextualBitAnd(f.args().get(1));
            }
            if ((op.equals("~") || op.equals("bvnot") || op.equals("-")) && arity == 1) {
                return containsContextualBitAnd(f.args().get(0));
            }
            if (arity == 2 && isContextualBitVecBinaryOp(op)) {
                return containsContextualBitAnd(f.args().get(0))
                        || containsContextualBitAnd(f.args().get(1));
            }
        }
        return false;
    }

    /**
     * Propagate an enclosing expected {@code bv<width>} type downward through
     * untyped conditionals, unions, unary bitwise/negation ops, and binary
     * bitwise/wrapping ops when neither operand carries an explicit width.
     * Closed pure-integer subexpressions are folded first with exact integer
     * semantics before range-checking against {@code width}.
     */
    private Coerced resolveCoercedToBitVec(Ctx cx, P raw, int width,
            String outerOp, boolean shiftOrRotateAmount) {
        BigInteger literal = extractIntConstant(raw);
        if (literal != null) {
            return coerceIntConstantToBitVec(literal, raw.span(), width, outerOp, shiftOrRotateAmount);
        }
        if (raw.exp() instanceof LetE l) {
            Ctx bodyContext = letContext(cx, raw, l);
            Coerced body = resolveCoercedToBitVec(bodyContext, l.body(), width, outerOp, shiftOrRotateAmount);
            if (body.error() != null) {
                return body;
            }
            return new Coerced(new P(new TBitVec(width), raw.span(),
                    new LetE(l.local(), l.value(), body.expr(), l.formula())), null, null);
        }
        if (raw.exp() instanceof Fun f) {
            String op = f.op();
            int arity = f.args().size();
            if (op.equals("ifthenelse") && arity == 3) {
                List<P> conds;
                try {
                    conds = resolveTPExp(cx, f.args().get(0));
                } catch (Abort e) {
                    return new Coerced(null, e.diagnostic.span(), e.diagnostic.message());
                }
                P cond = null;
                for (P c : conds) {
                    if (isTBoolean(c.type())) {
                        cond = c;
                        break;
                    }
                }
                if (cond == null) {
                    return new Coerced(null, raw.span(),
                            "The type of condition in 'if/then/else' must be 'TBoolean', insted it is "
                                    + showType(conds.getFirst()));
                }
                String branchOp = shiftOrRotateAmount ? outerOp : "if/then/else";
                Coerced cThen = resolveCoercedToBitVec(cx, f.args().get(1), width,
                        branchOp, shiftOrRotateAmount);
                if (cThen.error() != null) {
                    return cThen;
                }
                Coerced cElse = resolveCoercedToBitVec(cx, f.args().get(2), width,
                        branchOp, shiftOrRotateAmount);
                if (cElse.error() != null) {
                    return cElse;
                }
                return new Coerced(new P(new TBitVec(width), raw.span(),
                        new Fun("ifthenelse", List.of(cond, cThen.expr(), cElse.expr()))), null, null);
            }
            if (op.equals("++") && arity == 2) {
                String elemOp = shiftOrRotateAmount ? outerOp : "++";
                Coerced c1 = resolveCoercedToBitVec(cx, f.args().get(0), width, elemOp, shiftOrRotateAmount);
                if (c1.error() != null) {
                    return c1;
                }
                Coerced c2 = resolveCoercedToBitVec(cx, f.args().get(1), width, elemOp, shiftOrRotateAmount);
                if (c2.error() != null) {
                    return c2;
                }
                return new Coerced(new P(new TBitVec(width), raw.span(),
                        new Fun("++", List.of(c1.expr(), c2.expr()))), null, null);
            }
            if ((op.equals("~") || op.equals("bvnot")) && arity == 1) {
                Coerced c1 = resolveCoercedToBitVec(cx, f.args().get(0), width, op, false);
                if (c1.error() != null) {
                    return c1;
                }
                return new Coerced(new P(new TBitVec(width), raw.span(),
                        new Fun("bvnot", List.of(c1.expr()))), null, null);
            }
            if (op.equals("-") && arity == 1) {
                Coerced c1 = resolveCoercedToBitVec(cx, f.args().get(0), width, "-", false);
                if (c1.error() != null) {
                    return c1;
                }
                return new Coerced(new P(new TBitVec(width), raw.span(),
                        new Fun("-", List.of(c1.expr()))), null, null);
            }
            if (arity == 2 && isContextualBitVecBinaryOp(op)) {
                Coerced c1 = resolveCoercedToBitVec(cx, f.args().get(0), width, op, false);
                if (c1.error() != null) {
                    return c1;
                }
                Coerced c2 = resolveCoercedToBitVec(cx, f.args().get(1), width, op,
                        BvShiftOrRotateOps.contains(op));
                if (c2.error() != null) {
                    return c2;
                }
                String actualOp = BitwiseInfix.containsKey(op) ? BitwiseInfix.get(op)
                        : op.equals("&") ? "bvand" : op;
                return new Coerced(new P(new TBitVec(width), raw.span(),
                        new Fun(actualOp, List.of(c1.expr(), c2.expr()))), null, null);
            }
        }
        List<P> alts;
        try {
            alts = resolveTPExp(cx, raw);
        } catch (Abort e) {
            return new Coerced(null, e.diagnostic.span(), e.diagnostic.message());
        }
        List<Alt> errors = new ArrayList<>();
        for (P alt : alts) {
            Coerced c = coerceToBitVec(alt, width, outerOp, shiftOrRotateAmount);
            if (c.error() == null) {
                return c;
            }
            errors.add(Alt.err(c.spanOr(alt.span()), c.error()));
        }
        Alt best = prioritizeBvErrors(errors).getFirst();
        return new Coerced(null, best.err().diagnostic.span(), best.err().diagnostic.message());
    }

    private static Coerced coerceToBitVec(P arg, int width, String op, boolean shiftOrRotateAmount) {
        TBitVec bv = unwrapBitVec(arg.type());
        if (bv != null) {
            if (bv.width() == width) {
                return new Coerced(arg, null, null);
            }
            return new Coerced(null, arg.span(), "Bitvector width mismatch in '" + op + "': cannot combine "
                    + BitVec.typeName(width) + " and " + BitVec.typeName(bv.width())
                    + "; use zext, sext, or extract to match widths");
        }
        // Fold integer arithmetic before conversion, rather than changing its
        // operators to modular bitvector arithmetic or truncating intermediates.
        BigInteger literal = extractIntConstant(arg);
        if (literal != null) {
            return coerceIntConstantToBitVec(literal, arg.span(), width, op, shiftOrRotateAmount);
        }
        if (arg.exp() instanceof Fun f
                && ((f.op().equals("++") && f.args().size() == 2)
                || (f.op().equals("ifthenelse") && f.args().size() == 3))) {
            List<P> args = new ArrayList<>(f.args());
            // Keep the Boolean condition as resolved; only the value branches
            // inherit the enclosing bitvector width and amount restriction.
            int firstValue = f.op().equals("ifthenelse") ? 1 : 0;
            for (int i = firstValue; i < args.size(); i++) {
                Coerced value = coerceToBitVec(args.get(i), width, op, shiftOrRotateAmount);
                if (value.error() != null) {
                    return value;
                }
                args.set(i, value.expr());
            }
            return new Coerced(new P(new TBitVec(width), arg.span(),
                    new Fun(f.op(), List.copyOf(args))), null, null);
        }
        if (is(arg.type(), Prim.TInteger)) {
            return new Coerced(null, arg.span(), "Cannot mix bitvector " + BitVec.typeName(width) + " with integer in '" + op
                    + "'; use " + BitVec.typeName(width) + "(...) or toUInt(...)/toSInt(...)");
        }
        return new Coerced(null, arg.span(), "Function '" + op + "' expected " + BitVec.typeName(width)
                + " but got " + showType(arg));
    }

    private static final Set<String> BvShiftOrRotateOps = Set.of(
            "bvshl", "bvlshr", "bvashr", "rotl", "rotr", "<<", ">>", ">>>");

    private static Coerced coerceShiftOrRotateAmount(P arg, int width, String op) {
        return coerceToBitVec(arg, width, op, true);
    }

    private static final Set<String> BvBinaryValueOps = Set.of(
            "bvand", "bvor", "bvxor", "bvshl", "bvlshr", "bvashr", "rotl", "rotr",
            "bvudiv", "bvurem", "bvsdiv", "bvsrem");
    private static final Set<String> BvBinaryCmpOps = Set.of(
            "bvult", "bvule", "bvugt", "bvuge", "bvslt", "bvsle", "bvsgt", "bvsge");

    private List<Alt> resolveBitVecCall(Ctx cx, P p, Fun f) {
        SourceSpan pos = p.span();
        String op = f.op();
        int arity = f.args().size();
        OptionalInt targetWidth = BitVec.parseWidth(op);
        if (targetWidth.isPresent()) {
            if (arity != 1) {
                return List.of(Alt.err(pos, "'" + op + "' requires 1 argument, got " + arity));
            }
            int w = targetWidth.getAsInt();
            P rawArg = f.args().get(0);
            if (containsContextualBitAnd(rawArg)) {
                Coerced coerced = resolveCoercedToBitVec(cx, rawArg, w, op, false);
                if (coerced.error() == null) {
                    return List.of(Alt.ok(coerced.expr()));
                }
                return List.of(Alt.err(coerced.spanOr(rawArg.span()), coerced.error()));
            }
            List<P> resolvedArgs;
            try {
                resolvedArgs = resolveTPExp(cx, rawArg);
            } catch (Abort e) {
                Coerced coerced = resolveCoercedToBitVec(cx, rawArg, w, op, false);
                if (coerced.error() == null) {
                    return List.of(Alt.ok(coerced.expr()));
                }
                return List.of(Alt.err(coerced.spanOr(rawArg.span()), coerced.error()));
            }
            List<Alt> out = new ArrayList<>();
            List<Alt> specificErrors = new ArrayList<>();
            for (P arg : resolvedArgs) {
                BigInteger lit = extractIntLiteral(arg);
                if (lit != null) {
                    if (!BitVec.fits(lit, w)) {
                        BigInteger minSigned = BigInteger.ONE.shiftLeft(w - 1).negate();
                        BigInteger maxUnsigned = BigInteger.ONE.shiftLeft(w).subtract(BigInteger.ONE);
                        specificErrors.add(Alt.err(arg.span(), "Literal " + lit + " does not fit in " + op
                                + " (valid range " + minSigned + ".." + maxUnsigned + ")"));
                    } else {
                        out.add(typed(p, new TBitVec(w), new BitVecE(w, BitVec.normalizeUnsigned(lit, w))));
                    }
                    continue;
                }
                TBitVec bv = unwrapBitVec(arg.type());
                if (bv != null) {
                    if (bv.width() == w) {
                        out.add(Alt.ok(arg));
                    } else {
                        specificErrors.add(Alt.err(arg.span(), "Cannot convert " + BitVec.typeName(bv.width())
                                + " to " + op + "; use zext, sext, or extract to change bitvector width"));
                    }
                    continue;
                }
                if (is(arg.type(), Prim.TInteger)) {
                    out.add(typed(p, new TBitVec(w), new Fun(op, List.of(arg))));
                } else {
                    out.add(Alt.err(pos, "'" + op + "' requires an integer or " + op + " argument, got " + showType(arg)));
                }
            }
            if (out.stream().noneMatch(a -> a.ok() != null) && !specificErrors.isEmpty()) {
                return prioritizeBvErrors(specificErrors);
            }
            return out;
        }
        if (op.equals("bvnot") || op.equals("toUInt") || op.equals("toSInt")) {
            if (arity != 1) {
                return List.of(Alt.err(pos, "'" + op + "' requires 1 argument, got " + arity));
            }
            List<Alt> out = new ArrayList<>();
            for (P arg : resolveTPExp(cx, f.args().get(0))) {
                TBitVec bv = unwrapBitVec(arg.type());
                if (bv == null) {
                    out.add(Alt.err(pos, "'" + op + "' requires a bitvector argument, got " + showType(arg)));
                } else {
                    Type res = op.equals("bvnot") ? bv : Prim.TInteger;
                    out.add(typed(p, res, new Fun(op, List.of(arg))));
                }
            }
            return out;
        }
        if (BvBinaryValueOps.contains(op) || BvBinaryCmpOps.contains(op)) {
            if (arity != 2) {
                return List.of(Alt.err(pos, "'" + op + "' requires 2 arguments, got " + arity));
            }
            boolean cmp = BvBinaryCmpOps.contains(op);
            boolean isShiftOrRotate = BvShiftOrRotateOps.contains(op);
            List<Alt> out = new ArrayList<>();
            List<Alt> specificErrors = new ArrayList<>();
            P rawLeft = f.args().get(0);
            P rawRight = f.args().get(1);
            List<P> left = null;
            List<P> right = null;
            Abort leftErr = null;
            Abort rightErr = null;
            try {
                left = resolveTPExp(cx, rawLeft);
            } catch (Abort e) {
                leftErr = e;
            }
            try {
                right = resolveTPExp(cx, rawRight);
            } catch (Abort e) {
                rightErr = e;
            }
            if (leftErr != null && rightErr != null) {
                throw leftErr;
            }
            if (leftErr != null || rightErr != null) {
                boolean coerceLeft = leftErr != null;
                List<P> known = coerceLeft ? right : left;
                P rawUnknown = coerceLeft ? rawLeft : rawRight;
                List<Integer> widths = bitVecWidths(known);
                if (widths.isEmpty()) {
                    throw coerceLeft ? leftErr : rightErr;
                }
                for (int w : widths) {
                    Coerced c = resolveCoercedToBitVec(cx, rawUnknown, w, op,
                            !coerceLeft && isShiftOrRotate);
                    if (c.error() != null) {
                        specificErrors.add(Alt.err(c.spanOr(rawUnknown.span()), c.error()));
                        continue;
                    }
                    for (P k : known) {
                        TBitVec bvk = unwrapBitVec(k.type());
                        if (bvk != null && bvk.width() == w) {
                            List<P> pair = coerceLeft ? List.of(c.expr(), k) : List.of(k, c.expr());
                            out.add(typed(p, cmp ? Prim.TBoolean : new TBitVec(w), new Fun(op, pair)));
                        }
                    }
                }
                if (out.stream().noneMatch(a -> a.ok() != null) && !specificErrors.isEmpty()) {
                    return prioritizeBvErrors(specificErrors);
                }
                if (out.isEmpty()) {
                    throw coerceLeft ? leftErr : rightErr;
                }
                return out;
            }
            for (P a1 : left) {
                for (P a2 : right) {
                    TBitVec bv1 = unwrapBitVec(a1.type());
                    TBitVec bv2 = unwrapBitVec(a2.type());
                    if (bv1 == null && bv2 == null) {
                        out.add(Alt.err(pos, "'" + op + "' requires bitvector operands, got "
                                + showType(a1) + " and " + showType(a2)));
                        continue;
                    }
                    int w = bv1 != null ? bv1.width() : bv2.width();
                    Coerced c1 = bv1 != null
                            ? coerceToBitVec(a1, w, op)
                            : coerceOrResolveBitVec(cx, rawLeft, a1, w, op, false);
                    Coerced c2 = bv2 != null
                            ? (isShiftOrRotate ? coerceShiftOrRotateAmount(a2, w, op) : coerceToBitVec(a2, w, op))
                            : coerceOrResolveBitVec(cx, rawRight, a2, w, op, isShiftOrRotate);
                    if (c1.error() != null) {
                        specificErrors.add(Alt.err(c1.spanOr(a1.span()), c1.error()));
                    } else if (c2.error() != null) {
                        specificErrors.add(Alt.err(c2.spanOr(a2.span()), c2.error()));
                    } else {
                        out.add(typed(p, cmp ? Prim.TBoolean : new TBitVec(w),
                                new Fun(op, List.of(c1.expr(), c2.expr()))));
                    }
                }
            }
            if (out.stream().noneMatch(a -> a.ok() != null) && !specificErrors.isEmpty()) {
                return prioritizeBvErrors(specificErrors);
            }
            return out;
        }
        if (op.equals("extract")) {
            if (arity != 3) {
                return List.of(Alt.err(pos, "'extract' requires 3 arguments (bv, hi, lo), got " + arity));
            }
            List<Alt> out = new ArrayList<>();
            List<Alt> specificErrors = new ArrayList<>();
            for (List<P> args : product(cx, f.args())) {
                P src = args.get(0), hiArg = args.get(1), loArg = args.get(2);
                TBitVec bv = unwrapBitVec(src.type());
                if (bv == null) {
                    out.add(Alt.err(src.span(), "'extract' requires a bitvector first argument, got " + showType(src)));
                    continue;
                }
                BigInteger hi = extractIntConstant(hiArg);
                BigInteger lo = extractIntConstant(loArg);
                if (hi == null || lo == null) {
                    specificErrors.add(Alt.err(pos, "'extract' bit indices hi and lo must be constant integer expressions"));
                    continue;
                }
                if (lo.signum() < 0 || hi.compareTo(lo) < 0 || hi.compareTo(BigInteger.valueOf(bv.width())) >= 0) {
                    specificErrors.add(Alt.err(pos, "'extract' range [" + hi + ".." + lo
                            + "] is out of bounds for " + BitVec.typeName(bv.width())
                            + " (expected 0 <= lo <= hi < " + bv.width() + ")"));
                    continue;
                }
                int hiInt = hi.intValueExact();
                int loInt = lo.intValueExact();
                int outWidth = hiInt - loInt + 1;
                out.add(typed(p, new TBitVec(outWidth), new Fun("extract", List.of(src,
                        new P(Prim.TInteger, hiArg.span(), new IntE(hiInt)),
                        new P(Prim.TInteger, loArg.span(), new IntE(loInt))))));
            }
            if (out.stream().noneMatch(a -> a.ok() != null) && !specificErrors.isEmpty()) {
                return prioritizeBvErrors(specificErrors);
            }
            return out;
        }
        if (op.equals("zext") || op.equals("sext")) {
            if (arity != 2) {
                return List.of(Alt.err(pos, "'" + op + "' requires 2 arguments (bv, targetWidth), got " + arity));
            }
            List<Alt> out = new ArrayList<>();
            List<Alt> specificErrors = new ArrayList<>();
            for (List<P> args : product(cx, f.args())) {
                P src = args.get(0), widthArg = args.get(1);
                TBitVec bv = unwrapBitVec(src.type());
                if (bv == null) {
                    out.add(Alt.err(src.span(), "'" + op + "' requires a bitvector first argument, got " + showType(src)));
                    continue;
                }
                BigInteger wBig = extractIntConstant(widthArg);
                if (wBig == null) {
                    specificErrors.add(Alt.err(widthArg.span(), "'" + op + "' target width must be a constant integer expression"));
                    continue;
                }
                if (wBig.compareTo(BigInteger.valueOf(bv.width())) < 0
                        || wBig.compareTo(BigInteger.valueOf(BitVec.MAX_WIDTH)) > 0) {
                    specificErrors.add(Alt.err(widthArg.span(), "'" + op + "' target width " + wBig
                            + " must be between operand width " + bv.width() + " and " + BitVec.MAX_WIDTH
                            + (wBig.compareTo(BigInteger.valueOf(bv.width())) < 0
                                    ? "; use extract(x, hi, lo) to truncate" : "")));
                    continue;
                }
                int w = wBig.intValueExact();
                out.add(typed(p, new TBitVec(w), new Fun(op, List.of(src,
                        new P(Prim.TInteger, widthArg.span(), new IntE(w))))));
            }
            if (out.stream().noneMatch(a -> a.ok() != null) && !specificErrors.isEmpty()) {
                return prioritizeBvErrors(specificErrors);
            }
            return out;
        }
        if (op.equals("bvconcat")) {
            if (arity < 2) {
                return List.of(Alt.err(pos, "'bvconcat' requires at least 2 bitvector arguments, got " + arity));
            }
            List<List<P>> resolvedArgs = new ArrayList<>(arity);
            for (P arg : f.args()) {
                resolvedArgs.add(resolveTPExp(cx, arg));
            }
            List<List<P>> bvArgs = new ArrayList<>(arity);
            for (List<P> alts : resolvedArgs) {
                List<P> filtered = alts.stream().filter(a -> unwrapBitVec(a.type()) != null).toList();
                if (filtered.isEmpty()) {
                    P bad = alts.getFirst();
                    return List.of(Alt.err(bad.span(), "'bvconcat' operands must have explicit bitvector types"
                            + " (e.g. bv8(0x01)), got " + showType(bad)));
                }
                bvArgs.add(filtered);
            }
            List<Alt> out = new ArrayList<>();
            List<Alt> specificErrors = new ArrayList<>();
            for (List<P> args : cartesian(bvArgs)) {
                int total = 0;
                String err = null;
                for (P arg : args) {
                    total += unwrapBitVec(arg.type()).width();
                    if (total > BitVec.MAX_WIDTH) {
                        err = "'bvconcat' result width exceeds maximum " + BitVec.MAX_WIDTH;
                        break;
                    }
                }
                if (err != null) {
                    specificErrors.add(Alt.err(pos, err));
                    continue;
                }
                // Left-fold into binary bvconcat nodes with intermediate TBitVec widths.
                P acc = args.get(0);
                int accWidth = unwrapBitVec(acc.type()).width();
                for (int i = 1; i < args.size(); i++) {
                    P next = args.get(i);
                    accWidth += unwrapBitVec(next.type()).width();
                    acc = new P(new TBitVec(accWidth), pos, new Fun("bvconcat", List.of(acc, next)));
                }
                out.add(Alt.ok(acc));
            }
            if (out.stream().noneMatch(a -> a.ok() != null) && !specificErrors.isEmpty()) {
                return prioritizeBvErrors(specificErrors);
            }
            return out;
        }
        return List.of(Alt.err(pos, "Unknown bitvector function '" + op + "'"));
    }

    private List<Alt> unary(Ctx cx, P p, Fun f) {
        SourceSpan pos = p.span();
        String op = f.op();
        List<Alt> out = new ArrayList<>();
        for (P arg : resolveTPExp(cx, f.args().get(0))) {
            Type t = arg.type();
            TBitVec bv = unwrapBitVec(t);
            String msg = "Function '" + op + "' cannot be performed on " + op + " '" + showType(arg) + "'";
            Type result;
            boolean ok;
            String actualOp = op;
            if (op.equals("!") || LtlUnOps.contains(op)) {
                ok = isTBoolean(t);
                result = Prim.TBoolean;
            } else if (op.equals("~")) {
                ok = bv != null;
                result = bv;
                actualOp = "bvnot";
                if (!ok) {
                    msg = "Bitwise '~' requires a bitvector operand (e.g. ~bv32(0)), got '" + showType(arg) + "'";
                }
            } else if (op.equals("#")) {
                // Counting a clafer must not also count its implicit presence
                // test. Keeping that invalid alternative duplicates every
                // cardinality and grows arithmetic combinations exponentially.
                ok = !isTBoolean(t);
                result = Prim.TInteger;
            } else if (op.equals("sum")) {
                if (bv != null) {
                    ok = true;
                    result = bv;
                } else {
                    ok = is(t, Prim.TInteger) || is(t, Prim.TDecimal) || is(t, Prim.TDouble) || is(t, Prim.TReal);
                    result = is(t, Prim.TReal) ? Prim.TReal : is(t, Prim.TDouble) ? Prim.TDouble
                            : is(t, Prim.TDecimal) ? Prim.TDecimal : Prim.TInteger;
                }
            } else if (op.equals("product")) {
                if (bv != null) {
                    ok = true;
                    result = bv;
                } else {
                    ok = is(t, Prim.TInteger) || is(t, Prim.TDouble) || is(t, Prim.TReal);
                    result = is(t, Prim.TReal) ? Prim.TReal : is(t, Prim.TDouble) ? Prim.TDouble : Prim.TInteger;
                }
            } else if (Set.of("-", "min", "max", "minimize", "maximize").contains(op)) {
                if (bv != null) {
                    ok = true;
                    result = bv;
                } else {
                    ok = numeric(t);
                    result = t;
                }
            } else {
                continue;
            }
            if (!ok) {
                out.add(Alt.err(pos, msg));
                continue;
            }
            out.add(typed(p, result, splitUnion(result, new Fun(actualOp, List.of(arg)))));
        }
        return out;
    }

    private static E splitUnion(Type t, E e) {
        // Binary64 folds sort all occurrences together before rounding each step.
        // Splitting a union into separately rounded folds changes that result.
        if (is(t, Prim.TDouble)) return e;
        if (e instanceof Fun f && (f.op().equals("sum") || f.op().equals("product")) && f.args().size() == 1
                && f.args().get(0).exp() instanceof Fun u && u.op().equals("++") && u.args().size() == 2) {
            return new Fun(f.op().equals("sum") ? "+" : "*", List.of(part(t, f.op(), u.args().get(0)),
                    part(t, f.op(), u.args().get(1))));
        }
        return e;
    }

    private static P part(Type t, String op, P a) {
        if (a.exp() instanceof IntE || a.exp() instanceof DecimalE || a.exp() instanceof BitVecE) {
            return a;
        }
        return new P(t, a.span(), splitUnion(t, new Fun(op, List.of(a))));
    }

    private static final Set<String> Comparisons = Set.of("<", ">", "<=", ">=");
    private static final Set<String> Arithmetic = Set.of("-", "*", "/", "%");
    private static final Map<String, String> BitwiseInfix = Map.of(
            "|", "bvor", "^", "bvxor", "<<", "bvshl", ">>", "bvashr", ">>>", "bvlshr");
    private static final Set<String> IntersectOps = Set.of("=", "!=", "in", "not in", "--", "**", "<:", ":>");

    private List<Alt> binary(Ctx cx, P p, Fun f) {
        SourceSpan pos = p.span();
        String op = f.op();
        List<Alt> out = new ArrayList<>();
        List<Alt> bvErrors = new ArrayList<>();
        Alt hintedErr = null;
        P rawLeft = f.args().get(0);
        P rawRight = f.args().get(1);
        List<P> left = null;
        List<P> right = null;
        Abort leftErr = null;
        Abort rightErr = null;
        try {
            left = resolveTPExp(cx, rawLeft);
        } catch (Abort e) {
            leftErr = e;
        }
        try {
            right = resolveTPExp(cx, rawRight);
        } catch (Abort e) {
            rightErr = e;
        }
        if (leftErr != null || rightErr != null) {
            if (!isBitVecBinaryOp(op) || (leftErr != null && rightErr != null)) {
                throw leftErr != null ? leftErr : rightErr;
            }
            boolean coerceLeft = leftErr != null;
            List<P> known = coerceLeft ? right : left;
            P rawUnknown = coerceLeft ? rawLeft : rawRight;
            List<Integer> widths = bitVecWidths(known);
            if (widths.isEmpty()) {
                throw coerceLeft ? leftErr : rightErr;
            }
            boolean isShift = BvShiftOrRotateOps.contains(op);
            String actualOp = BitwiseInfix.containsKey(op) ? BitwiseInfix.get(op)
                    : op.equals("&") ? "bvand" : op;
            boolean boolResult = Comparisons.contains(op) || op.equals("=") || op.equals("!=")
                    || op.equals("in") || op.equals("not in");
            for (int w : widths) {
                Coerced c = resolveCoercedToBitVec(cx, rawUnknown, w, op, !coerceLeft && isShift);
                if (c.error() != null) {
                    bvErrors.add(Alt.err(c.spanOr(rawUnknown.span()), c.error()));
                    continue;
                }
                for (P k : known) {
                    TBitVec bvk = unwrapBitVec(k.type());
                    if (bvk != null && bvk.width() == w) {
                        List<P> pair = coerceLeft ? List.of(c.expr(), k) : List.of(k, c.expr());
                        Type res = boolResult ? Prim.TBoolean : new TBitVec(w);
                        out.add(typed(p, res, new Fun(actualOp, pair)));
                    }
                }
            }
            if (out.stream().noneMatch(a -> a.ok() != null) && !bvErrors.isEmpty()) {
                return prioritizeBvErrors(bvErrors);
            }
            if (out.isEmpty()) {
                throw coerceLeft ? leftErr : rightErr;
            }
            return out;
        }
        for (P a1 : left) {
            for (P a2 : right) {
                Type t1 = a1.type();
                Type t2 = a2.type();
                TBitVec bv1 = unwrapBitVec(t1);
                TBitVec bv2 = unwrapBitVec(t2);
                String msg = "Function '" + op + "' cannot be performed on\n" + showType(a1) + "\n" + op + "\n" + showType(a2);
                Alt err = Alt.err(pos, msg);
                if (BitwiseInfix.containsKey(op)) {
                    if (bv1 == null && bv2 == null) {
                        out.add(err);
                        continue;
                    }
                    int w = bv1 != null ? bv1.width() : bv2.width();
                    boolean isShift = BvShiftOrRotateOps.contains(op);
                    Coerced c1 = bv1 != null
                            ? coerceToBitVec(a1, w, op)
                            : coerceOrResolveBitVec(cx, rawLeft, a1, w, op, false);
                    Coerced c2 = bv2 != null
                            ? (isShift ? coerceShiftOrRotateAmount(a2, w, op) : coerceToBitVec(a2, w, op))
                            : coerceOrResolveBitVec(cx, rawRight, a2, w, op, isShift);
                    if (c1.error() != null) {
                        bvErrors.add(Alt.err(c1.spanOr(a1.span()), c1.error()));
                    } else if (c2.error() != null) {
                        bvErrors.add(Alt.err(c2.spanOr(a2.span()), c2.error()));
                    } else {
                        out.add(typed(p, new TBitVec(w), new Fun(BitwiseInfix.get(op), List.of(c1.expr(), c2.expr()))));
                    }
                    continue;
                }
                if (op.equals("&")) {
                    if (bv1 != null || bv2 != null) {
                        int w = bv1 != null ? bv1.width() : bv2.width();
                        Coerced c1 = bv1 != null
                                ? coerceToBitVec(a1, w, "&")
                                : coerceOrResolveBitVec(cx, rawLeft, a1, w, "&", false);
                        Coerced c2 = bv2 != null
                                ? coerceToBitVec(a2, w, "&")
                                : coerceOrResolveBitVec(cx, rawRight, a2, w, "&", false);
                        if (c1.error() != null) {
                            bvErrors.add(Alt.err(c1.spanOr(a1.span()), c1.error()));
                        } else if (c2.error() != null) {
                            bvErrors.add(Alt.err(c2.spanOr(a2.span()), c2.error()));
                        } else {
                            out.add(typed(p, new TBitVec(w), new Fun("bvand", List.of(c1.expr(), c2.expr()))));
                        }
                        continue;
                    }
                    // Backwards-compatible deprecated set intersection (`&` as `**`) on non-bitvectors.
                    Type inter = testIntersect(t1, t2);
                    out.add(inter == null ? err : typed(p, inter, new Fun("**", List.of(a1, a2))));
                    continue;
                }
                if ((bv1 != null || bv2 != null) && (Arithmetic.contains(op) || op.equals("+")
                        || Comparisons.contains(op) || op.equals("=") || op.equals("!=")
                        || op.equals("in") || op.equals("not in") || op.equals("--") || op.equals("**"))) {
                    int w = bv1 != null ? bv1.width() : bv2.width();
                    Coerced c1 = bv1 != null
                            ? coerceToBitVec(a1, w, op)
                            : coerceOrResolveBitVec(cx, rawLeft, a1, w, op, false);
                    Coerced c2 = bv2 != null
                            ? coerceToBitVec(a2, w, op)
                            : coerceOrResolveBitVec(cx, rawRight, a2, w, op, false);
                    if (c1.error() != null) {
                        bvErrors.add(Alt.err(c1.spanOr(a1.span()), c1.error()));
                    } else if (c2.error() != null) {
                        bvErrors.add(Alt.err(c2.spanOr(a2.span()), c2.error()));
                    } else {
                        Type res = (Comparisons.contains(op) || op.equals("=") || op.equals("!=")
                                || op.equals("in") || op.equals("not in")) ? Prim.TBoolean : new TBitVec(w);
                        out.add(typed(p, res, new Fun(op, List.of(c1.expr(), c2.expr()))));
                    }
                    continue;
                }
                Type result;
                try {
                    if (LogBinOps.contains(op) || LtlBinOps.contains(op)) {
                        result = isTBoolean(t1) && isTBoolean(t2) ? Prim.TBoolean : null;
                    } else if (Comparisons.contains(op)) {
                        result = numeric(t1) && numeric(t2) ? Prim.TBoolean : null;
                    } else if (op.equals("=") || op.equals("!=") || op.equals("in") || op.equals("not in")) {
                        result = testIntersect(t1, t2) != null ? Prim.TBoolean : null;
                    } else if (op.equals("--")) {
                        result = testIntersect(t1, t2) != null ? t1 : null;
                    } else if (op.equals("**") || op.equals("<:") || op.equals(":>")) {
                        result = testIntersect(t1, t2);
                    } else if (Arithmetic.contains(op)) {
                        result = allNumeric(t1) && allNumeric(t2) ? coerce(t1, t2) : null;
                    } else if (op.equals("+")) {
                        if (is(t1, Prim.TString) && is(t2, Prim.TString)) {
                            result = Prim.TString;
                        } else {
                            result = allNumeric(t1) && allNumeric(t2) ? coerce(t1, t2) : null;
                        }
                    } else {
                        continue;
                    }
                } catch (Drop d) {
                    continue;
                }
                if (result == null) {
                    if (hintedErr == null && IntersectOps.contains(op)) {
                        if ((t1 instanceof TRel) != (t2 instanceof TRel)) {
                            Type setT = t1 instanceof TRel ? t2 : t1;
                            Type relT = t1 instanceof TRel ? t1 : t2;
                            hintedErr = Alt.err(pos, "Cannot use '" + op + "' between set '" + showUserType(setT)
                                    + "' and binary relation '" + showUserType(relT)
                                    + "'; join the relation with a set first (e.g., 'this.closure(...)')");
                        } else {
                            String hint = decimalDoubleHint(a1, a2, cx.letValues());
                            if (hint != null) {
                                hintedErr = Alt.err(pos, msg + "\n" + hint);
                            }
                        }
                    }
                    out.add(err);
                } else {
                    out.add(typed(p, result, new Fun(op, List.of(a1, a2))));
                }
            }
        }
        if (out.stream().noneMatch(a -> a.ok() != null) && !bvErrors.isEmpty()) {
            return prioritizeBvErrors(bvErrors);
        }
        if (hintedErr != null && out.stream().noneMatch(a -> a.ok() != null)) {
            return List.of(hintedErr);
        }
        List<Alt> sorted = new ArrayList<>(out);
        sorted.sort(java.util.Comparator.comparingInt((Alt a) -> a.ok() == null ? Integer.MAX_VALUE : viaClafer(a.ok().exp()))
                .thenComparingInt(a -> a.ok() == null ? Integer.MAX_VALUE : comparesReferences(a.ok().exp())));
        return sorted;
    }

    private static String decimalDoubleHint(P a1, P a2, Map<String, BoundVal> letValues) {
        String hint = decimalDoubleHintDirected(a1, a2, letValues);
        return hint != null ? hint : decimalDoubleHintDirected(a2, a1, letValues);
    }

    private static String decimalDoubleHintDirected(P refSide, P valSide, Map<String, BoundVal> letValues) {
        if (!(refSide.type() instanceof TMap m) || valSide.type() instanceof TMap) {
            return null;
        }
        Type target = m.ta();
        Type valType = valSide.type();
        if (target == Prim.TDouble) {
            if (valType == Prim.TDecimal) {
                String exact = decimalLiteral(valSide);
                if (exact != null) {
                    return "Hint: fixed-point literal '" + exact + "' has type 'decimal', whereas 'double' literals"
                            + " require scientific notation (e.g., '" + exact + "e0').";
                }
                String nested = firstDecimalLiteral(valSide, letValues);
                if (nested != null) {
                    return "Hint: fixed-point literals such as '" + nested + "' have type 'decimal', whereas 'double'"
                            + " literals require scientific notation (e.g., '" + nested + "e0').";
                }
                return "Hint: 'decimal' and 'double' are distinct types; fixed-point literals (e.g., '10.0') have type"
                        + " 'decimal', whereas 'double' literals require scientific notation (e.g., '10.0e0').";
            }
            if (valType == Prim.TReal && !containsRealLeaf(valSide, letValues)) {
                String lit = firstDecimalLiteral(valSide, letValues);
                if (lit != null) {
                    return "Hint: fixed-point literal '" + lit + "' has type 'decimal', so combining it with 'double'"
                            + " yields 'real'; 'double' literals require scientific notation (e.g., '" + lit + "e0').";
                }
                return "Hint: combining 'decimal' and 'double' yields 'real'; fixed-point literals (e.g., '10.0')"
                        + " have type 'decimal', whereas 'double' literals require scientific notation (e.g., '10.0e0').";
            }
        } else if (target == Prim.TDecimal) {
            if (valType == Prim.TDouble) {
                Double d = firstDoubleLiteralValue(valSide, letValues);
                if (d != null) {
                    return "Hint: scientific-notation literals have type 'double', whereas 'decimal' literals omit"
                            + " the exponent (e.g., '" + decimalExample(d) + "').";
                }
                return "Hint: 'double' and 'decimal' are distinct types; scientific-notation literals (e.g., '1.0e1')"
                        + " have type 'double', whereas 'decimal' literals omit the exponent (e.g., '10.0').";
            }
            if (valType == Prim.TReal && !containsRealLeaf(valSide, letValues)) {
                Double d = firstDoubleLiteralValue(valSide, letValues);
                if (d != null) {
                    return "Hint: scientific-notation literals have type 'double', so combining one with 'decimal'"
                            + " yields 'real'; 'decimal' literals omit the exponent (e.g., '" + decimalExample(d) + "').";
                }
                return "Hint: combining 'double' and 'decimal' yields 'real'; scientific-notation literals (e.g.,"
                        + " '1.0e1') have type 'double', whereas 'decimal' literals omit the exponent (e.g., '10.0').";
            }
        }
        return null;
    }

    private static String decimalLiteral(P p) {
        if (p.exp() instanceof DecimalE d) {
            return d.text();
        }
        if (p.exp() instanceof Fun f && f.op().equals("-") && f.args().size() == 1
                && f.args().get(0).exp() instanceof DecimalE d) {
            return "-" + d.text();
        }
        return null;
    }

    private static String firstDecimalLiteral(P p, Map<String, BoundVal> letValues) {
        if (p.type() != null && !is(p.type(), Prim.TDecimal) && !is(p.type(), Prim.TReal)) {
            return null;
        }
        String lit = decimalLiteral(p);
        if (lit != null) {
            return lit;
        }
        if (p.exp() instanceof Id i && i.bind() == Bind.CAPTURED) {
            BoundVal bound = letValues.get(i.id());
            return bound != null ? firstDecimalLiteral(bound.value(), bound.env()) : null;
        }
        if (p.exp() instanceof Fun f) {
            if (f.op().equals(".")) {
                return null;
            }
            int start = f.op().equals("ifthenelse") ? 1 : 0;
            int end = f.op().equals("--") ? 1 : f.args().size();
            for (int i = start; i < end; i++) {
                String found = firstDecimalLiteral(f.args().get(i), letValues);
                if (found != null) {
                    return found;
                }
            }
        } else if (p.exp() instanceof LetE l) {
            Map<String, BoundVal> next = new HashMap<>(letValues);
            next.put(l.local(), new BoundVal(l.value(), letValues));
            return firstDecimalLiteral(l.body(), Map.copyOf(next));
        }
        return null;
    }

    private static Double doubleLiteralValue(P p) {
        if (p.exp() instanceof DoubleE d) {
            return d.value();
        }
        if (p.exp() instanceof Fun f && f.op().equals("-") && f.args().size() == 1
                && f.args().get(0).exp() instanceof DoubleE d) {
            return -d.value();
        }
        return null;
    }

    private static Double firstDoubleLiteralValue(P p, Map<String, BoundVal> letValues) {
        if (p.type() != null && !is(p.type(), Prim.TDouble) && !is(p.type(), Prim.TReal)) {
            return null;
        }
        Double v = doubleLiteralValue(p);
        if (v != null) {
            return v;
        }
        if (p.exp() instanceof Id i && i.bind() == Bind.CAPTURED) {
            BoundVal bound = letValues.get(i.id());
            return bound != null ? firstDoubleLiteralValue(bound.value(), bound.env()) : null;
        }
        if (p.exp() instanceof Fun f) {
            if (f.op().equals(".")) {
                return null;
            }
            int start = f.op().equals("ifthenelse") ? 1 : 0;
            int end = f.op().equals("--") ? 1 : f.args().size();
            for (int i = start; i < end; i++) {
                Double found = firstDoubleLiteralValue(f.args().get(i), letValues);
                if (found != null) {
                    return found;
                }
            }
        } else if (p.exp() instanceof LetE l) {
            Map<String, BoundVal> next = new HashMap<>(letValues);
            next.put(l.local(), new BoundVal(l.value(), letValues));
            return firstDoubleLiteralValue(l.body(), Map.copyOf(next));
        }
        return null;
    }

    private static boolean containsRealLeaf(P p, Map<String, BoundVal> letValues) {
        if (p.type() != null && !is(p.type(), Prim.TReal)) {
            return false;
        }
        if (p.exp() instanceof Id i) {
            if (i.bind() == Bind.CAPTURED) {
                BoundVal bound = letValues.get(i.id());
                if (bound != null) {
                    return containsRealLeaf(bound.value(), bound.env());
                }
            }
            return p.type() != null && is(p.type(), Prim.TReal);
        }
        if (p.exp() instanceof Fun f) {
            if (f.op().equals(".")) {
                return p.type() != null && is(p.type(), Prim.TReal);
            }
            int start = f.op().equals("ifthenelse") ? 1 : 0;
            int end = f.op().equals("--") ? 1 : f.args().size();
            for (int i = start; i < end; i++) {
                if (containsRealLeaf(f.args().get(i), letValues)) {
                    return true;
                }
            }
        } else if (p.exp() instanceof LetE l) {
            Map<String, BoundVal> next = new HashMap<>(letValues);
            next.put(l.local(), new BoundVal(l.value(), letValues));
            return containsRealLeaf(l.body(), Map.copyOf(next));
        }
        return false;
    }

    static String decimalExample(double value) {
        if (!Double.isFinite(value)) {
            return "10.0";
        }
        String plain = BigDecimal.valueOf(value).toPlainString();
        if (!plain.contains(".")) {
            plain += ".0";
        }
        return plain.length() <= 16 ? plain : "10.0";
    }

    /**
     * The intersection of the types, or null if there is none or it is a
     * boolean.
     */
    private Type testIntersect(Type t1, Type t2) {
        Optional<Type> it = intersection(t1, t2);
        return it.isPresent() && !isTBoolean(it.get()) ? it.get() : null;
    }

    private static int viaClafer(E e) {
        if (e instanceof Fun f) {
            return (int) f.args().stream().filter(a -> a.type() != null && unionType(a.type()).contains(BaseClafer)).count();
        }
        return 0;
    }

    private int comparesReferences(E e) {
        if (e instanceof Fun f && f.args().size() == 2 && Set.of("=", "!=", "in", "not in", "**", "--").contains(f.op())
                && f.args().stream().allMatch(this::isReferenceNav)) {
            return 1;
        }
        return 0;
    }

    private boolean isReferenceNav(P p) {
        String last = lastName(p);
        if (last == null) {
            return false;
        }
        C c = find(last);
        return c != null && findHierarchy(this::getSuper, c).stream().anyMatch(x -> !getReference(x).isEmpty());
    }

    private static String lastName(P p) {
        if (p.exp() instanceof Fun f && f.op().equals(".") && f.args().size() == 2) {
            return lastName(f.args().get(1));
        }
        if (p.exp() instanceof Id i && !SpecialNames.contains(i.id()) && i.bind() != Bind.LOCAL && i.bind() != Bind.CAPTURED) {
            return i.id();
        }
        return null;
    }

    /**
     * The type of the reference of a clafer, as the first phase of the type
     * checker gives it, or null.
     */
    private Type refType(C c) {
        if (c.refTyped) {
            return c.refType;
        }
        c.refTyped = true;
        Optional<Symbols.Reference> ref = c.symbol.reference();
        if (ref.isEmpty()) {
            return null;
        }
        P p = referenceExp(c);
        if (p == null) {
            return null;
        }
        Type t = p.type() == null ? null : addHierarchy(p.type());
        c.refType = t == null || isTBoolean(t) ? null : t;
        return c.refType;
    }

    private final Map<C, P> referenceExps = new IdentityHashMap<>();

    /**
     * The reference's target with its names resolved and its type, as the
     * first phase of the type checker leaves it; null after an error, which
     * is reported.
     */
    private P referenceExp(C c) {
        if (referenceExps.containsKey(c)) {
            return referenceExps.get(c);
        }
        referenceExps.put(c, null);
        Symbols.Reference ref = c.symbol.reference().orElseThrow();
        P result;
        try {
            P target;
            if (ref.primitive().isPresent() && !(ref.target() instanceof Syntax.ClaferId)
                    && !isSetExp(desugarExp(ref.target()).exp())) {
                // the type of a constant, -> 1 as -> integer = 1
                target = pexp(ref.span(), id(ref.primitive().get(), true, Bind.NONE, null));
            } else {
                target = desugarExp(ref.target());
            }
            Env env = new Env(c, null, null, List.of(), List.of(), null);
            P named = resolvePExp(env, target);
            // Constraints prefer comparing referenced values. A reference target
            // names the objects themselves, including inside -- and **, so prefer
            // the alternative with the fewest inserted dereferences.
            List<P> alternatives = resolveTPExp(Ctx.referenceTarget(c), named);
            if (ref.clafer().isPresent()) {
                // Disjoint object operands can type check only after dereferencing.
                // Reject that fallback, while allowing dereferences inside a path
                // that are needed to navigate to its final named object.
                alternatives = alternatives.stream().filter(p -> !isTBoolean(p.type())
                        && !getRefIds(p).contains("dref")).toList();
                if (alternatives.isEmpty()) {
                    throw new Abort(named.span(),
                            "The object types in a reference target must be compatible without dereferencing");
                }
            }
            result = alternatives.stream()
                    .min(java.util.Comparator.comparingInt(Resolver::dereferenceCount)).orElseThrow();
        } catch (Abort a) {
            diagnostics.add(a.diagnostic);
            result = null;
        }
        referenceExps.put(c, result);
        return result;
    }

    private static int dereferenceCount(P p) {
        return switch (p.exp()) {
            case Id i -> i.id().equals("dref") ? 1 : 0;
            case Fun f -> f.args().stream().mapToInt(Resolver::dereferenceCount).sum();
            default -> 0;
        };
    }

    // ======================================================================
    // The elements
    // ======================================================================
    /**
     * A constraint or an assertion of a clafer, or of the model: the
     * conjunction of its expressions, a formula.
     */
    Optional<Ir.Exp> constraint(List<Syntax.Exp> exps, ClaferSymbol clafer, boolean assertion) {
        return run(() -> {
            Syntax.Exp e = exps.get(0);
            for (int i = 1; i < exps.size(); i++) {
                e = new Syntax.Binary(exps.get(0).span(), Syntax.BinaryOp.And, e, exps.get(i));
            }
            C c = of(clafer);
            P named = resolvePExp(elementEnv(c), desugarPath(desugarExp(e)));
            P typed = resolveTPExp(new Ctx(c, null, List.of()), named).get(0);
            if (!isTBoolean(typed.type())) {
                throw new Abort(typed.span(), "A constraint requires an expression of type 'TBoolean' but got '"
                        + showType(typed) + "'");
            }
            return gen(export(exps.get(0), constraintAfterRoot(root(c, typed, true))));
        });
    }

    /**
     * Keeps a constraint, an assertion or a transition as the compiler's IR
     * has it after {@code ResolverRoot}, for the scope analysis.
     */
    private P constraintAfterRoot(P rooted) {
        constraints.add(rooted);
        return rooted;
    }

    /**
     * An objective of a clafer, or of the model.
     */
    Optional<Ir.Exp> goal(Syntax.Goal g, ClaferSymbol clafer) {
        return run(() -> {
            boolean max = g.kind() == Syntax.GoalKind.Maximize || g.kind() == Syntax.GoalKind.MaxDeprecated;
            C c = of(clafer);
            P goal = desugarPath(pexp(g.span(), new Fun(max ? "maximize" : "minimize",
                    List.of(desugarExp(g.exps().get(0))))));
            P named = resolvePExp(elementEnv(c), goal);
            P typed = resolveTPExp(new Ctx(c, null, List.of()), named).get(0);
            P rooted = root(c, typed, false);
            export(g, rooted);
            return gen(((Fun) rooted.exp()).args().get(0));
        });
    }

    /**
     * The value of the initializer of a clafer: the equation {@code x = e},
     * in the context of the parent of {@code x}.
     */
    Optional<Ir.Exp> initializer(ClaferSymbol clafer, Syntax.Exp value, SourceSpan span) {
        return run(() -> {
            C c = of(clafer);
            P cId = pexp(clafer.nameSpan(), id(c.ident, false, Bind.NONE, null));
            P equation = pexp(span, new Fun("=", List.of(cId, desugarExp(value))));
            Env env = elementEnv(c).parentEnv();
            P named = resolvePExp(env, equation);
            C context = c.isTopLevel() ? root : find(c.parentUid);
            P typed = resolveTPExp(new Ctx(context, null, List.of()), named).get(0);
            if (!isTBoolean(typed.type())) {
                throw new Abort(typed.span(), "An initializer requires a value of the type of its reference, but got '"
                        + showType(typed) + "'");
            }
            P initial = ((Fun) typed.exp()).args().get(1);
            if (c.isAbstract && clafer.initializer().equals(Optional.of(Ir.InitKind.EACH)) && !atMostOne(initial)) {
                initialValueErrors.add(new Diagnostic(initial.span(), "The initializer ':=' of the abstract clafer "
                        + c.ident + " gives each instance of " + c.ident + " its initial value, which must have at"
                        + " most one element, but that could not be established for '" + written(initial)
                        + "' from the declarations (literals, clafers with at most one instance, and the operators"
                        + " that keep one element). To initialize all the instances of " + c.ident
                        + " together, write ':= together': abstract " + c.ident + " -> ... := together ..."));
            }
            P rooted = root(context == root ? null : context, typed, true);
            export(clafer.declaration(), rooted);
            return gen(((Fun) rooted.exp()).args().get(1));
        });
    }

    // ------------------------------------------------------------------
    // The values with at most one element (InitializerChecks.atMostOne)
    // ------------------------------------------------------------------
    /**
     * Whether the value has at most one element, established from the
     * declarations and from the operators that keep one element, without the
     * constraints ({@code InitializerChecks.atMostOne}).
     */
    private boolean atMostOne(P p) {
        return switch (p.exp()) {
            case FoldE a -> true;
            case LetE l -> atMostOne(scopeExpression(p));
            case IntE i -> true;
            case BigIntE i -> true;
            case BitVecE b -> true;
            case DecimalE d -> true;
            case DoubleE d -> true;
            case StrE s -> true;
            case Id i when i.id().equals("this") || i.id().equals("parent") -> true;
            case Id i when i.bind() == Bind.GLOBAL -> {
                C c = i.bound() == null ? null : find(i.bound());
                yield c != null && c.isTopLevel() && single(c);
            }
            case Fun f when BitVec.isIrCall(f.op()) -> f.args().stream().allMatch(this::atMostOne);
            case Fun f when f.args().size() == 1 -> switch (f.op()) {
                case "#", "sum", "product", "max", "min" -> true;
                case "-", "bvnot" -> atMostOne(f.args().get(0));
                default -> false;
            };
            case Fun f when f.args().size() == 2 -> {
                P a = f.args().get(0);
                P b = f.args().get(1);
                yield switch (f.op()) {
                    case "." -> atMostOne(a) && step(b);
                    case "++" -> atMostOne(a) && atMostOne(b) && written(a).equals(written(b));
                    case "**" -> atMostOne(a) || atMostOne(b);
                    case "--" -> atMostOne(a);
                    case "+", "-", "*", "/", "%" -> atMostOne(a) && atMostOne(b);
                    default -> false;
                };
            }
            case Fun f when f.args().size() == 3 && f.op().equals("ifthenelse") ->
                atMostOne(f.args().get(1)) && atMostOne(f.args().get(2));
            default -> false;
        };
    }

    /**
     * A navigation step from at most one instance to at most one instance.
     */
    private boolean step(P p) {
        if (p.exp() instanceof Id i) {
            if (i.id().equals("dref") || i.id().equals("parent")) {
                return true;
            }
            if (i.bind() == Bind.GLOBAL) {
                C c = i.bound() == null ? null : find(i.bound());
                return c != null && single(c);
            }
        }
        return false;
    }

    /**
     * At most one instance under each parent.
     */
    private static boolean single(C c) {
        return !c.isAbstract && (c.card.high() == 0 || c.card.high() == 1);
    }

    /**
     * An expression as the compiler writes it in a message: as
     * {@code printTree} prints it, without the spaces around {@code .} and
     * {@code ..} ({@code InitializerChecks.written}).
     */
    static String written(P p) {
        return SyntaxPrinter.print(sugar(p)).replace(" . ", ".").replace(" .. ", "..");
    }

    /**
     * An expression in the syntax ({@code Desugarer.sugarExp}).
     */
    private static Syntax.Exp sugar(P p) {
        SourceSpan s = p.span();
        return switch (p.exp()) {
            case FoldE a -> new Syntax.FilteredAggregate(s, a.product(), new Syntax.Ident(s, a.local()),
                    sugar(a.domain()), sugar(a.filter()), sugar(a.body()));
            case LetE l -> new Syntax.Let(s, new Syntax.Ident(s, l.local()), sugar(l.value()), sugar(l.body()));
            case Id i -> {
                List<Syntax.Ident> path = new ArrayList<>();
                if (!i.mod().isEmpty()) {
                    path.add(new Syntax.Ident(s, i.mod()));
                }
                path.add(new Syntax.Ident(s, i.id()));
                yield new Syntax.ClaferId(s, new Syntax.Name(s, path));
            }
            case IntE i -> new Syntax.Literal(s, Syntax.LiteralKind.Int, Long.toString(i.value()));
            case BigIntE i -> new Syntax.Literal(s, Syntax.LiteralKind.Int, i.value().toString());
            case BitVecE b -> new Syntax.Call(s, new Syntax.Ident(s, BitVec.typeName(b.width())),
                    List.of(new Syntax.Literal(s, Syntax.LiteralKind.Int, BitVec.formatHex(b.value(), b.width()))));
            case DoubleE d -> new Syntax.Literal(s, Syntax.LiteralKind.Double, Double.toString(d.value()));
            case DecimalE d -> new Syntax.Literal(s, Syntax.LiteralKind.Real, d.text());
            case StrE t -> new Syntax.Literal(s, Syntax.LiteralKind.Str, t.text());
            case RelOfE r -> new Syntax.Call(s, new Syntax.Ident(s, r.isDref() ? "dref" : "parent"),
                    List.of(new Syntax.ClaferId(s, new Syntax.Name(s, List.of(new Syntax.Ident(s, r.claferUid()))))));
            case Fun f when BitVec.isIrCall(f.op()) || isRelationalOp(f.op()) -> new Syntax.Call(s, new Syntax.Ident(s, f.op()),
                    f.args().stream().map(Resolver::sugar).toList());
            case Fun f when f.op().equals("ifthenelse") && f.args().size() == 3 ->
                new Syntax.IfThenElse(s, sugar(f.args().get(0)), sugar(f.args().get(1)), sugar(f.args().get(2)));
            case Fun f when f.args().size() == 1 -> {
                Syntax.Exp a = sugar(f.args().get(0));
                yield switch (f.op()) {
                    case "$presence" -> a;
                    case "initially" -> new Syntax.Anchor(s, true, a);
                    case "finally" -> new Syntax.Anchor(s, false, a);
                    default -> new Syntax.Unary(s, sugarUnOp(f.op()), a);
                };
            }
            case Fun f when f.args().size() == 2 ->
                new Syntax.Binary(s, sugarBinOp(f.op()), sugar(f.args().get(0)), sugar(f.args().get(1)));
            case Q q when q.decls().isEmpty() -> new Syntax.QuantExp(s, sugarQuant(q.quant()), sugar(q.body()));
            case Q q when q.decls().size() == 1 -> {
                D d = q.decls().get(0);
                List<Syntax.Ident> locals = d.locals().stream().map(l -> new Syntax.Ident(s, l)).toList();
                yield new Syntax.Quantified(s, sugarQuant(q.quant()), d.disj(),
                        new Syntax.Decl(s, locals, sugar(d.body())), sugar(q.body()));
            }
            default -> throw new IllegalArgumentException("Desugarer.sugarExp': invalid argument: " + p.exp());
        };
    }

    private static Syntax.UnaryOp sugarUnOp(String op) {
        return switch (op) {
            case "!" -> Syntax.UnaryOp.Neg;
            case "#" -> Syntax.UnaryOp.Card;
            case "-" -> Syntax.UnaryOp.Minus;
            case "max" -> Syntax.UnaryOp.GMax;
            case "min" -> Syntax.UnaryOp.GMin;
            case "sum" -> Syntax.UnaryOp.Sum;
            case "product" -> Syntax.UnaryOp.Product;
            case "F" -> Syntax.UnaryOp.LtlF;
            case "G" -> Syntax.UnaryOp.LtlG;
            case "X" -> Syntax.UnaryOp.LtlX;
            case "previous" -> Syntax.UnaryOp.Previous;
            case "once" -> Syntax.UnaryOp.Once;
            case "historically" -> Syntax.UnaryOp.Historically;
            default -> throw new IllegalArgumentException(op + "is not an op");
        };
    }

    private static Syntax.BinaryOp sugarBinOp(String op) {
        for (Syntax.BinaryOp b : Syntax.BinaryOp.values()) {
            if (b.syntax().equals(op)) {
                return b;
            }
        }
        throw new IllegalArgumentException(op + "is not an op");
    }

    private static Syntax.Quant sugarQuant(Ir.Quantifier q) {
        return switch (q) {
            case ALL -> Syntax.Quant.All;
            case SOME -> Syntax.Quant.Some;
            case NO -> Syntax.Quant.No;
            case LONE -> Syntax.Quant.Lone;
            case ONE -> Syntax.Quant.One;
        };
    }

    /**
     * The transition of a clafer, a constraint of the clafer whose source is
     * its instance: {@code this --> e}.
     */
    Optional<Ir.Exp> transition(ClaferSymbol clafer, Syntax.ClaferTransition t) {
        return run(() -> {
            C c = of(clafer);
            SourceSpan name = clafer.nameSpan();
            SourceSpan span = new SourceSpan(name.line(), name.column(), t.span().endLine(), t.span().endColumn());
            P exp = desugarExp(new Syntax.TransitionExp(span, thisAt(span), t.arrow(), t.exp()));
            P named = resolvePExp(elementEnv(c), exp);
            P typed = resolveTPExp(new Ctx(c, null, List.of()), named).get(0);
            if (!isTBoolean(typed.type())) {
                throw new Abort(typed.span(), "A constraint requires an expression of type 'TBoolean' but got '"
                        + showType(typed) + "'");
            }
            return gen(export(t, constraintAfterRoot(root(c, typed, true))));
        });
    }

    /**
     * The constraints of a reference to a set expression
     * ({@code genSetExpTarget}): for primitives, a formula of
     * {@code this.dref = v}, none for a primitive type, or {@code no this};
     * for clafers, {@code this.dref in e}.
     */
    List<Ir.Exp> referenceConstraints(ClaferSymbol clafer) {
        C c = of(clafer);
        P ref = referenceExp(c);
        if (ref == null) {
            return List.of();
        }
        try {
            SourceSpan span = ref.span();
            Ir.Exp dref = new Ir.Dref(span, new Ir.This(span));
            if (getRefIds(ref).stream().anyMatch(Resolver::isPrimitiveType)) {
                Member m = member(ref, dref);
                if (m.formula != null) {
                    return List.of(m.formula);
                }
                return m.truth ? List.of() : List.of(new Ir.QuantifiedSet(span, Ir.Quantifier.NO, new Ir.This(span)));
            }
            return List.of(new Ir.Binary(span, Ir.BinaryOp.IN, List.of(dref, gen(ref))));
        } catch (Abort a) {
            diagnostics.add(a.diagnostic);
            return List.of();
        }
    }

    private static List<String> getRefIds(P p) {
        return switch (p.exp()) {
            case LetE l -> unionType(p.type());
            case Id i -> List.of(i.id());
            case Fun f when f.args().size() == 2 && f.op().equals(".") ->
                f.args().get(1).type() instanceof TRel rel ? unionType(rel.rng()) : getRefIds(f.args().get(1));
            case Fun f when f.args().size() == 2 && Set.of("++", "--", "**").contains(f.op()) -> {
                List<String> l = new ArrayList<>(getRefIds(f.args().get(0)));
                l.addAll(getRefIds(f.args().get(1)));
                yield l;
            }
            case IntE i -> List.of("integer");
            case BigIntE i -> List.of("integer");
            case BitVecE b -> List.of(BitVec.typeName(b.width()));
            case DoubleE d -> List.of("double");
            case DecimalE d -> List.of("decimal");
            case StrE s -> List.of("string");
            case Q q when q.quant() == Ir.Quantifier.SOME -> List.of();
            default -> throw new Abort(p.span(), "[Bug] Commmon.getRefIds called on unexpected argument");
        };
    }

    private record Member(Ir.Exp formula, boolean truth) {
    }

    private Member member(P e, Ir.Exp dref) {
        SourceSpan span = e.span();
        if (e.exp() instanceof Fun f && f.args().size() == 2 && Set.of("++", "**", "--").contains(f.op())) {
            Member a = member(f.args().get(0), dref);
            Member b = member(f.args().get(1), dref);
            return switch (f.op()) {
                case "++" -> or(span, a, b);
                case "**" -> and(span, a, b);
                default -> and(span, a, not(span, b));
            };
        }
        if (e.exp() instanceof Id i && isPrimitiveType(i.id())) {
            return new Member(null, true);
        }
        return new Member(new Ir.Binary(span, Ir.BinaryOp.EQ, List.of(dref, gen(e))), false);
    }

    private static Member or(SourceSpan span, Member a, Member b) {
        if (a.formula == null) {
            return a.truth ? a : b;
        }
        if (b.formula == null) {
            return b.truth ? b : a;
        }
        return new Member(new Ir.Binary(span, Ir.BinaryOp.OR, List.of(a.formula, b.formula)), false);
    }

    private static Member and(SourceSpan span, Member a, Member b) {
        if (a.formula == null) {
            return a.truth ? b : a;
        }
        if (b.formula == null) {
            return b.truth ? a : b;
        }
        return new Member(new Ir.Binary(span, Ir.BinaryOp.AND, List.of(a.formula, b.formula)), false);
    }

    private static Member not(SourceSpan span, Member a) {
        return a.formula == null ? new Member(null, !a.truth)
                : new Member(new Ir.Unary(span, Ir.UnaryOp.NOT, a.formula), false);
    }

    private Optional<Ir.Exp> run(java.util.function.Supplier<Ir.Exp> f) {
        try {
            return Optional.of(f.get());
        } catch (Abort a) {
            diagnostics.add(a.diagnostic);
            return Optional.empty();
        }
    }

    // ======================================================================
    // The root (ResolverRoot.hs)
    // ======================================================================
    /**
     * The root's rewrites of an expression of a clafer, or of the model if
     * the clafer is the root; none in a temporal model.
     */
    private P root(C context, P p, boolean isConstraint) {
        if (dynamic) {
            return p;
        }
        return new RootRewriter(context == root ? null : context).rewrite(p, isConstraint);
    }

    private static boolean isDynamic(Symbols.Result symbols, Syntax.Model model) {
        for (ClaferSymbol s : symbols.all()) {
            if (s.isInitial() || s.isFinal()) {
                return true;
            }
        }
        boolean[] found = {false};
        forEachExp(model, e -> {
            switch (e) {
                case Syntax.TransitionExp t -> found[0] = true;
                case Syntax.Pattern p -> found[0] = true;
                case Syntax.Anchor a -> found[0] = true;
                case Syntax.Binary b -> found[0] |= Set.of("U", "W", "since", "triggered").contains(binOp(b.op()));
                case Syntax.Unary u -> found[0] |= Set.of("X", "G", "F", "previous", "once", "historically")
                        .contains(unOp(u.op()));
                default -> {
                }
            }
        });
        for (Syntax.Declaration d : model.declarations()) {
            if (d instanceof Syntax.Element el) {
                found[0] |= hasTransition(el);
            }
        }
        return found[0];
    }

    private static boolean hasTransition(Syntax.Element e) {
        if (e instanceof Syntax.Clafer c) {
            if (c.transition().isPresent()) {
                return true;
            }
            return c.elements().map(es -> es.elements().stream().anyMatch(Resolver::hasTransition)).orElse(false);
        }
        if (e instanceof Syntax.ClaferUse u) {
            return u.elements().map(es -> es.elements().stream().anyMatch(Resolver::hasTransition)).orElse(false);
        }
        return false;
    }

    /**
     * Applies the function to every expression of the model.
     */
    static void forEachExp(Syntax.Model model, java.util.function.Consumer<Syntax.Exp> f) {
        for (Syntax.Declaration d : model.declarations()) {
            if (d instanceof Syntax.Element e) {
                forEachExp(e, f);
            }
        }
    }

    private static void forEachExp(Syntax.Element e, java.util.function.Consumer<Syntax.Exp> f) {
        switch (e) {
            case Syntax.Clafer c -> {
                c.dimensions().forEach(d -> walk(d, f));
                c.superClafer().ifPresent(s -> walk(s.exp(), f));
                c.reference().ifPresent(r -> walk(r.exp(), f));
                c.init().ifPresent(i -> walk(i.exp(), f));
                c.transition().ifPresent(t -> walk(t.exp(), f));
                c.elements().ifPresent(es -> es.elements().forEach(x -> forEachExp(x, f)));
            }
            case Syntax.ClaferUse u -> u.elements().ifPresent(es -> es.elements().forEach(x -> forEachExp(x, f)));
            case Syntax.Constraint c -> c.exps().forEach(x -> walk(x, f));
            case Syntax.Assertion a -> a.exps().forEach(x -> walk(x, f));
            case Syntax.Goal g -> g.exps().forEach(x -> walk(x, f));
            case Syntax.ForLoop fl -> {
                walk(fl.low(), f);
                walk(fl.high(), f);
                fl.elements().elements().forEach(x -> forEachExp(x, f));
            }
            case Syntax.StaticIf si -> {
                walk(si.condition(), f);
                si.thenElements().elements().forEach(x -> forEachExp(x, f));
                si.elseElements().ifPresent(es -> es.elements().forEach(x -> forEachExp(x, f)));
            }
        }
    }

    private static void walk(Syntax.Exp x, java.util.function.Consumer<Syntax.Exp> f) {
        f.accept(x);
        mapChildren(x, c -> {
            walk(c, f);
            return c;
        });
    }

    private static long maxFractionalDigits(Syntax.Model model) {
        long[] max = {0};
        forEachExp(model, e -> {
            if (e instanceof Syntax.Literal l && l.kind() == Syntax.LiteralKind.Real) {
                int dot = l.text().indexOf('.');
                max[0] = Math.max(max[0], dot < 0 ? 0 : l.text().length() - dot - 1);
            }
        });
        return max[0];
    }

    /**
     * Whether the parent of {@code this} is the root, in one part of a split
     * constraint.
     */
    private record ThisParent(boolean unsplit, C nested) {

        static final ThisParent Unsplit = new ThisParent(true, null);
        static final ThisParent RootParent = new ThisParent(false, null);
    }

    /**
     * The parent of the instances of a top-level clafer: the root for a
     * concrete one, and for an abstract one, an instance when its concrete
     * subclafers are nested, the root when they are at the top level, or
     * both ({@code ParentKind}).
     */
    private record ParentKind(boolean real, boolean root, List<C> tops, List<C> nested) {
    }

    private static final ParentKind RealParentKind = new ParentKind(true, false, List.of(), List.of());

    private Map<String, ParentKind> parentKinds() {
        if (parentKinds != null) {
            return parentKinds;
        }
        Map<String, List<C>> subsByUid = new HashMap<>();
        List<C> sorted = new ArrayList<>(uidMap.values());
        sorted.sort(java.util.Comparator.comparing(c -> c.uid));
        for (C c : sorted) {
            if (!c.isAbstract && !c.uid.equals(RootIdent)) {
                List<C> h = superHierarchy(c);
                if (h.size() > 1) {
                    Set<String> seen = h.size() > 2 ? new java.util.HashSet<>() : null;
                    for (int i = 1; i < h.size(); i++) {
                        String supUid = h.get(i).uid;
                        if (seen == null || seen.add(supUid)) {
                            subsByUid.computeIfAbsent(supUid, k -> new ArrayList<>()).add(c);
                        }
                    }
                }
            }
        }
        Map<String, ParentKind> out = new HashMap<>(subsByUid.size() * 2);
        for (Map.Entry<String, List<C>> entry : subsByUid.entrySet()) {
            List<C> subs = entry.getValue();
            List<C> tops = subs.stream().filter(C::isRootChild).toList();
            List<C> nested = subs.stream().filter(c -> !c.isRootChild()).toList();
            ParentKind kind;
            if (tops.isEmpty()) {
                kind = new ParentKind(true, false, tops, nested);
            } else if (nested.isEmpty()) {
                kind = new ParentKind(false, true, tops, nested);
            } else {
                kind = new ParentKind(false, false, tops, nested);
            }
            out.put(entry.getKey(), kind);
        }
        parentKinds = out;
        return out;
    }

    private ParentKind parentKind(String uid) {
        return parentKinds().getOrDefault(uid, RealParentKind);
    }

    private static boolean isMixed(ParentKind k) {
        return k != null && !k.real() && !k.root();
    }

    private static boolean isRootKind(ParentKind k) {
        return k != null && k.root();
    }

    private final class RootRewriter {

        private final C ctx;

        RootRewriter(C ctx) {
            this.ctx = ctx;
        }

        P rewrite(P pexp, boolean isConstraint) {
            if (isConstraint && ctx != null) {
                ParentKind kind = parentKind(ctx.uid);
                if (isMixed(kind) && takesParentOfThis(pexp)) {
                    SourceSpan s = pexp.span();
                    List<P> parts = new ArrayList<>();
                    parts.add(implies(s, kind.tops(), rootPExp(ThisParent.RootParent, pexp)));
                    for (C n : kind.nested()) {
                        parts.add(implies(s, List.of(n), rootPExp(new ThisParent(false, n), pexp)));
                    }
                    P acc = parts.get(0);
                    for (int i = 1; i < parts.size(); i++) {
                        acc = new P(Prim.TBoolean, s, new Fun("&&", List.of(acc, parts.get(i))));
                    }
                    return pexp.withExp(acc.exp());
                }
            }
            return rootPExp(ThisParent.Unsplit, pexp);
        }

        private P implies(SourceSpan s, List<C> cs, P e) {
            P in = new P(Prim.TBoolean, s, new Fun("in", List.of(thisOf(s, ctx), unionOf(s, cs))));
            return new P(Prim.TBoolean, s, new Fun("=>", List.of(in, e)));
        }

        private P rootPExp(ThisParent split, P pexp) {
            SourceSpan pos = pexp.span();
            E exp = pexp.exp();
            if (exp instanceof Fun f && f.op().equals(".") && f.args().size() == 2 && isId(f.args().get(1), "parent")) {
                P r = f.args().get(1);
                P l = rootPExp(split, f.args().get(0));
                ParentKind k = parentKindOf(l);
                if (isRootKind(k) && (isSingle(l) || alwaysExists(l))) {
                    return toRoot(pexp);
                }
                if (isMixed(k) && isId(l, "this") && !split.unsplit() && split.nested() == null) {
                    return toRoot(pexp);
                }
                if (isMixed(k) && isId(l, "this") && split.nested() != null) {
                    P inter = l.withExp(new Fun("**", List.of(l, unionOf(pos, List.of(split.nested())))));
                    return pexp.withExp(join(inter, r));
                }
                if (isRootKind(k)) {
                    String n = claferNames(l);
                    throw new Abort(pos, "The parent of " + n + " is the root when an instance exists, and nothing"
                            + " otherwise: it can be navigated from, quantified or counted, e.g., `" + n
                            + ".parent.a`, `some " + n + ".parent` or `#" + n + ".parent`");
                }
                if (isMixed(k)) {
                    throw new Abort(pos, "The parent of an instance of " + claferNames(l) + " is the root for its"
                            + " top-level subclafers (" + String.join(" ", k.tops().stream().map(c -> c.ident).toList())
                            + ") and an instance for the others: take the parent of `this` in a constraint of "
                            + claferNames(l));
                }
                return pexp.withExp(join(l, r));
            }
            if (exp instanceof Fun f && f.op().equals(".") && f.args().size() == 2
                    && f.args().get(0).exp() instanceof Fun g && g.op().equals(".") && g.args().size() == 2
                    && isId(g.args().get(1), "parent") && isRootKind(parentKindOf(g.args().get(0)))
                    && !(isSingle(g.args().get(0)) || alwaysExists(g.args().get(0)))) {
                P l = rootPExp(split, g.args().get(0));
                P r = rootPExp(split, f.args().get(1));
                P nav = pexp.withExp(join(toRoot(l), r));
                P noClafer = new P(NoClaferT, pos, noClaferIExp());
                return pexp.withExp(new Fun("ifthenelse", List.of(exists(l), nav, noClafer)));
            }
            if (exp instanceof Fun f && f.op().equals(".") && f.args().size() == 2) {
                P l = rootPExp(split, f.args().get(0));
                P r = rootPExp(split, f.args().get(1));
                if (isId(r, RootIdent)) {
                    throw new Abort(pos, "The root is not a child of any clafer");
                }
                return pexp.withExp(join(l, r));
            }
            if (exp instanceof Fun f && f.op().equals("#") && f.args().size() == 1
                    && f.args().get(0).exp() instanceof Fun g && g.op().equals(".") && g.args().size() == 2
                    && isId(g.args().get(1), "parent") && isRootKind(parentKindOf(g.args().get(0)))
                    && !(isSingle(g.args().get(0)) || alwaysExists(g.args().get(0)))) {
                P l = rootPExp(split, g.args().get(0));
                return new P(Prim.TInteger, pos, new Fun("ifthenelse", List.of(exists(l), integer(pos, 1),
                        integer(pos, 0))));
            }
            if (exp instanceof Fun f && f.op().equals("#") && f.args().size() == 1) {
                P e = rootPExp(split, f.args().get(0));
                return isId(e, RootIdent) ? new P(Prim.TInteger, pos, new IntE(1)) : pexp.withExp(new Fun("#", List.of(e)));
            }
            if (exp instanceof Fun f) {
                List<P> es = f.args().stream().map(a -> rootPExp(split, a)).toList();
                if (es.stream().anyMatch(a -> isId(a, RootIdent))) {
                    throw new Abort(pos, "The root has no instance: `root` can be navigated from, e.g., `root.a`,"
                            + " counted (`#root` is 1) and quantified (`some root` holds), but not used in '"
                            + f.op() + "'");
                }
                if (Set.of("=", "!=", "<", ">", "<=", ">=").contains(f.op()) && es.size() == 2
                        && es.get(0).exp() instanceof IntE m && es.get(1).exp() instanceof IntE n
                        && (becameInt(f.args().get(0), es.get(0)) || becameInt(f.args().get(1), es.get(1)))) {
                    boolean b = switch (f.op()) {
                        case "=" -> m.value() == n.value();
                        case "!=" -> m.value() != n.value();
                        case "<" -> m.value() < n.value();
                        case ">" -> m.value() > n.value();
                        case "<=" -> m.value() <= n.value();
                        default -> m.value() >= n.value();
                    };
                    return new P(Prim.TBoolean, pos, constant(pos, b));
                }
                return pexp.withExp(new Fun(f.op(), es));
            }
            if (exp instanceof FoldE a) {
                P domain = rootPExp(split, a.domain());
                if (isId(domain, RootIdent)) throw new Abort(pos, "A comprehension variable cannot range over the root");
                return pexp.withExp(new FoldE(a.product(), a.local(), domain,
                        rootPExp(split, a.filter()), rootPExp(split, a.body())));
            }
            if (exp instanceof LetE l) {
                return pexp.withExp(new LetE(l.local(), rootPExp(split, l.value()), rootPExp(split, l.body()), l.formula()));
            }
            if (exp instanceof Q q && q.decls().isEmpty() && q.body().exp() instanceof Fun g && g.op().equals(".")
                    && g.args().size() == 2 && isId(g.args().get(1), "parent")
                    && isRootKind(parentKindOf(g.args().get(0)))
                    && !(isSingle(g.args().get(0)) || alwaysExists(g.args().get(0)))) {
                P l = rootPExp(split, g.args().get(0));
                return switch (q.quant()) {
                    case LONE -> new P(Prim.TBoolean, pos, constant(pos, true));
                    case NO -> pexp.withExp(new Q(Ir.Quantifier.NO, List.of(), l));
                    default -> pexp.withExp(new Q(Ir.Quantifier.SOME, List.of(), l));
                };
            }
            if (exp instanceof Q q && q.decls().isEmpty()) {
                P e = rootPExp(split, q.body());
                return isId(e, RootIdent) ? new P(Prim.TBoolean, pos, constant(pos, q.quant() != Ir.Quantifier.NO))
                        : pexp.withExp(new Q(q.quant(), List.of(), e));
            }
            if (exp instanceof Q q) {
                List<D> ds = new ArrayList<>();
                for (D d : q.decls()) {
                    P body = rootPExp(split, d.body());
                    if (isId(body, RootIdent)) {
                        throw new Abort(pos, "A variable cannot range over the root, which has no instance");
                    }
                    ds.add(new D(d.disj(), d.locals(), body));
                }
                return pexp.withExp(new Q(q.quant(), ds, rootPExp(split, q.body())));
            }
            if (isId(pexp, BaseClafer)) {
                List<C> tops = topClafers();
                if (tops.isEmpty()) {
                    return new P(NoClaferT, pos, noClaferIExp());
                }
                P acc = instancesOf(pos, tops.get(0));
                for (int i = 1; i < tops.size(); i++) {
                    P r = instancesOf(pos, tops.get(i));
                    acc = new P(acc.type() == null || r.type() == null ? null : union(acc.type(), r.type()), pos,
                            new Fun("++", List.of(acc, r)));
                }
                return new P(acc.type(), pos, acc.exp());
            }
            return pexp;
        }

        private P toRoot(P p) {
            return new P(RootT, p.span(), rootIExp());
        }

        private P exists(P l) {
            return new P(Prim.TBoolean, l.span(), new Q(Ir.Quantifier.SOME, List.of(), l));
        }
    }

    private static P integer(SourceSpan span, long n) {
        return new P(Prim.TInteger, span, new IntE(n));
    }

    /**
     * True as {@code 0 < 1}, false as {@code 1 < 0}.
     */
    private static E constant(SourceSpan span, boolean b) {
        return new Fun("<", b ? List.of(integer(span, 0), integer(span, 1)) : List.of(integer(span, 1), integer(span, 0)));
    }

    private static boolean becameInt(P before, P after) {
        return !(before.exp() instanceof IntE) && after.exp() instanceof IntE;
    }

    private static boolean isSingle(P p) {
        return p.exp() instanceof Id i && (i.bind() == Bind.LOCAL || i.id().equals("this"));
    }

    private boolean alwaysExists(P p) {
        if (p.exp() instanceof Id i && i.bind() == Bind.GLOBAL) {
            C c = find(i.id());
            return c != null && c.isRootChild() && c.card.low() >= 1;
        }
        return false;
    }

    private ParentKind parentKindOf(P p) {
        if (p.exp() instanceof Fun f && f.op().equals("**") && f.args().size() == 2) {
            return parentKindOf(f.args().get(1));
        }
        if (p.type() instanceof TClafer t && !t.hi().isEmpty()) {
            List<C> cs = t.hi().stream().map(this::find).toList();
            if (cs.stream().allMatch(c -> c != null && c.isRootChild())) {
                return new ParentKind(false, true, List.of(), List.of());
            }
            if (t.hi().size() == 1 && cs.get(0) != null && cs.get(0).isTopLevel() && cs.get(0).isAbstract) {
                return parentKind(cs.get(0).uid);
            }
        }
        return null;
    }

    private String claferNames(P p) {
        if (p.type() instanceof TClafer t) {
            return String.join(" ", t.hi().stream().map(u -> {
                C c = find(u);
                return c == null ? u : c.ident;
            }).toList());
        }
        return "the expression";
    }

    /**
     * Expand bindings only for syntactic scope/cardinality hints, never for evaluation.
     * ScopeAnalysis inspects top-level cardinalities and conjunctions, not temporal
     * operands or quantified bodies. CAPTURED identifiers distinguish these uses
     * from a quantifier that shadows the same spelling.
     */
    static P scopeExpression(P p) { return scopeExpression(p, Map.of()); }

    private static P scopeExpression(P p, Map<String, P> locals) {
        return switch (p.exp()) {
            case LetE l -> {
                Map<String, P> bound = new HashMap<>(locals);
                bound.put(l.local(), scopeExpression(l.value(), locals));
                yield scopeExpression(l.body(), bound);
            }
            case Id i when i.bind() == Bind.CAPTURED -> locals.getOrDefault(i.id(), p);
            case Fun f -> p.withExp(new Fun(f.op(), f.args().stream().map(a -> scopeExpression(a, locals)).toList()));
            case FoldE a -> p.withExp(new FoldE(a.product(), a.local(), scopeExpression(a.domain(), locals),
                    scopeExpression(a.filter(), locals), scopeExpression(a.body(), locals)));
            case Q q -> p.withExp(new Q(q.quant(), q.decls().stream()
                    .map(d -> new D(d.disj(), d.locals(), scopeExpression(d.body(), locals))).toList(),
                    scopeExpression(q.body(), locals)));
            default -> p;
        };
    }

    private static boolean takesParentOfThis(P p) {
        return switch (p.exp()) {
            case Fun f when f.op().equals(".") && f.args().size() == 2 && isId(f.args().get(1), "parent")
                    && isId(f.args().get(0), "this") -> true;
            case Fun f -> f.args().stream().anyMatch(Resolver::takesParentOfThis);
            case Q q -> q.decls().stream().anyMatch(d -> takesParentOfThis(d.body())) || takesParentOfThis(q.body());
            case FoldE a -> takesParentOfThis(a.domain()) || takesParentOfThis(a.filter()) || takesParentOfThis(a.body());
            case LetE l -> takesParentOfThis(l.value()) || takesParentOfThis(l.body());
            default -> false;
        };
    }

    private static P thisOf(SourceSpan s, C c) {
        return new P(new TClafer(List.of(c.uid)), s, id("this", true, Bind.GLOBAL, c.uid));
    }

    private P unionOf(SourceSpan s, List<C> cs) {
        P acc = instancesOf(s, cs.get(0));
        for (int i = 1; i < cs.size(); i++) {
            acc = new P(new TClafer(List.of()), s, new Fun("++", List.of(acc, instancesOf(s, cs.get(i)))));
        }
        return acc;
    }

    /**
     * All the instances of a clafer, a nested one by its path from the top
     * level, e.g., {@code g.f2}.
     */
    private P instancesOf(SourceSpan s, C c) {
        List<C> ancestors = new ArrayList<>();
        C x = c;
        while (true) {
            ancestors.add(x);
            C p = find(x.parentUid);
            if (p != null && !x.isTopLevel() && !p.uid.equals(RootIdent)) {
                x = p;
            } else {
                break;
            }
        }
        java.util.Collections.reverse(ancestors);
        P acc = null;
        for (C a : ancestors) {
            P id = new P(new TClafer(List.of(a.uid)), s, id(a.uid, a.isTopLevel(), Bind.GLOBAL, a.uid));
            acc = acc == null ? id : new P(id.type(), s, join(acc, id));
        }
        return acc;
    }

    /**
     * The clafers with no super clafer, in the order of the model.
     */
    private List<C> topClafers() {
        List<C> out = new ArrayList<>();
        for (C c : topLevel) {
            preOrder(c, out);
        }
        return out;
    }

    private void preOrder(C c, List<C> out) {
        if (c.superUid == null) {
            out.add(c);
        }
        for (C child : c.children) {
            preOrder(child, out);
        }
    }

    // ======================================================================
    // The expression of the explicit model (ChocoModel.hs)
    // ======================================================================
    private static P rewrite(P p1) {
        if (p1.type() != null && p1.exp() instanceof Fun f && f.op().equals(".") && f.args().size() == 2
                && f.args().get(1).exp() instanceof Fun g && g.op().equals(".")) {
            P p2 = f.args().get(0);
            P p3 = f.args().get(1);
            P r = rewrite(p3);
            if (r.exp() instanceof Fun h && h.op().equals(".") && h.args().size() == 2) {
                P p4 = h.args().get(0);
                P p5 = h.args().get(1);
                return p1.withExp(join(new P(p4.type(), p3.span(), join(p2, p4)), p5));
            }
            return p1;
        }
        if (p1.exp() instanceof Fun f && f.op().equals("-") && f.args().size() == 1) {
            E arg = f.args().get(0).exp();
            if (arg instanceof IntE i) {
                return p1.withExp(new IntE(-i.value()));
            }
            if (arg instanceof BigIntE i) {
                BigInteger neg = i.value().negate();
                if (neg.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) >= 0
                        && neg.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) <= 0) {
                    return p1.withExp(new IntE(neg.longValueExact()));
                }
                return p1.withExp(new BigIntE(neg));
            }
            if (arg instanceof BitVecE b) {
                return p1.withExp(new BitVecE(b.width(), BitVec.normalizeUnsigned(b.value().negate(), b.width())));
            }
        }
        return p1;
    }

    Ir.Exp gen(P p) {
        P r = rewrite(p);
        return genExp(r.span(), r.exp());
    }

    private Ir.Exp genExp(SourceSpan span, E e) {
        return switch (e) {
            case FoldE a -> {
                Ir.Exp body = gen(a.body());
                // Retain the numeric sort even when no domain member is allocated.
                if (a.body().type() != Prim.TInteger) {
                    body = new Ir.Cast(body.span(), true, body, unionType(a.body().type()).stream()
                            .map(t -> new Ir.Name(a.body().span(), t)).toList());
                }
                yield new Ir.FilteredAggregate(span, a.product(), new Ir.Name(span, a.local()),
                        gen(a.domain()), gen(a.filter()), body);
            }
            case LetE l -> new Ir.Call(span, "let", List.of(new Ir.NameExp(span, l.local()), gen(l.value()), gen(l.body())));
            case Q q when q.decls().isEmpty() -> new Ir.QuantifiedSet(span, q.quant(), gen(q.body()));
            case Q q -> new Ir.Quantified(span, q.quant(), q.decls().stream().map(d -> new Ir.Decl(d.body().span(),
                    d.disj(), d.locals().stream().map(l -> new Ir.Name(d.body().span(), l)).toList(), gen(d.body())))
                    .toList(), gen(q.body()));
            case Fun f when f.op().equals(".") && f.args().size() == 2 -> {
                P l = f.args().get(0);
                P r = f.args().get(1);
                if (isId(l, RootIdent)) {
                    yield gen(r);
                }
                if (isId(r, "dref")) {
                    yield new Ir.Dref(span, gen(l));
                }
                if (isId(r, "parent")) {
                    yield new Ir.ParentOf(span, gen(l));
                }
                if (r.exp() instanceof Id i) {
                    yield new Ir.Join(span, gen(l), new Ir.NameExp(r.span(), i.id()));
                }
                if (r.type() instanceof TRel || r.exp() instanceof RelOfE
                        || (r.exp() instanceof Fun rf && isRelationalOp(rf.op()))) {
                    yield new Ir.Join(span, gen(l), gen(r));
                }
                throw new Abort(span, "Did not rewrite all joins to left joins.");
            }
            case Fun f when f.op().equals("-") && f.args().size() == 1 -> new Ir.Unary(span, Ir.UnaryOp.MINUS,
                    gen(f.args().get(0)));
            case Fun f when (f.op().equals("sum") || f.op().equals("product")) && f.args().size() == 1 -> {
                P arg = rewrite(f.args().get(0));
                Ir.UnaryOp op = f.op().equals("sum") ? Ir.UnaryOp.SUM : Ir.UnaryOp.PRODUCT;
                // a union of doubles is one aggregate, of the references and numbers in it
                if (is(arg.type(), Prim.TDouble) && !(arg.exp() instanceof Id) && !(arg.exp() instanceof LetE)) {
                    yield new Ir.Unary(span, op, aggregateHeads(gen(arg)));
                }
                if (arg.exp() instanceof Fun a && a.args().size() == 2 && isId(a.args().get(1), "dref")) {
                    yield new Ir.Unary(span, op, gen(a.args().get(0)));
                }
                // values, e.g., those bound by let
                yield new Ir.Unary(span, op == Ir.UnaryOp.SUM ? Ir.UnaryOp.SUM_VALUES : Ir.UnaryOp.PRODUCT_VALUES,
                        gen(f.args().get(0)));
            }
            case Fun f when f.op().equals("+") && is(f.args().get(0).type(), Prim.TString) -> new Ir.Call(span, "concat",
                    f.args().stream().map(this::gen).toList());
            case Fun f -> fun(span, f);
            case Id i when i.id().equals(NoClaferIdent) -> new Ir.NoClafer(span);
            case Id i when i.id().equals("this") -> new Ir.This(span);
            case Id i -> new Ir.NameExp(span, i.id());
            case IntE i -> new Ir.IntLit(span, i.value());
            case BigIntE i -> {
                if (i.value().compareTo(BigInteger.valueOf(Long.MIN_VALUE)) >= 0
                        && i.value().compareTo(BigInteger.valueOf(Long.MAX_VALUE)) <= 0) {
                    yield new Ir.IntLit(span, i.value().longValueExact());
                }
                throw new Abort(span, "The number " + i.value()
                        + " is too large for int; use a fixed-width bitvector type such as bv64 or bv128");
            }
            case BitVecE b -> new Ir.BitVecLit(span, b.width(), b.value());
            case StrE s -> new Ir.StringLit(span, s.text());
            case RelOfE r -> new Ir.RelationOf(span, r.isDref(), new Ir.Name(span, r.claferUid()));
            case DoubleE d -> new Ir.DoubleLit(span, showEFloat(d.value()));
            case DecimalE d -> new Ir.DecimalLit(span, genDecimal(d.text()));
        };
    }

    private static Ir.Exp aggregateHeads(Ir.Exp exp) {
        if (exp instanceof Ir.Dref d) return d.left();
        if (exp instanceof Ir.Binary b && b.op() == Ir.BinaryOp.UNION)
            return new Ir.Binary(b.span(), b.op(), b.operands().stream().map(Resolver::aggregateHeads).toList());
        return exp;
    }

    private String genDecimal(String literal) {
        int dot = literal.indexOf('.');
        long digits = dot < 0 ? 0 : literal.length() - dot - 1;
        return literal + "0".repeat((int) Math.max(0, decimalScale - digits));
    }

    /**
     * A double as Haskell's {@code showEFloat Nothing} writes it, e.g.,
     * {@code 1.5e3}.
     */
    static String showEFloat(double v) {
        if (v == 0) {
            return (1 / v < 0 ? "-" : "") + "0.0e0";
        }
        BigDecimal d = new BigDecimal(Double.toString(Math.abs(v))).stripTrailingZeros();
        String digits = d.unscaledValue().toString();
        int exponent = digits.length() - d.scale() - 1;
        String mantissa = digits.substring(0, 1) + "." + (digits.length() > 1 ? digits.substring(1) : "0");
        return (v < 0 ? "-" : "") + mantissa + "e" + exponent;
    }

    private Ir.Exp fun(SourceSpan span, Fun f) {
        String op = f.op();
        List<Ir.Exp> args = f.args().stream().map(a -> isId(a, NoClaferIdent) ? (Ir.Exp) new Ir.NoClafer(a.span())
                : gen(a)).toList();
        if (BitVec.isIrCall(op)) {
            return new Ir.Call(span, op, args);
        }
        Ir.BinaryOp bin = switch (op) {
            case "<=>" -> Ir.BinaryOp.IFF;
            case "=>" -> Ir.BinaryOp.IMPLIES;
            case "||" -> Ir.BinaryOp.OR;
            case "xor" -> Ir.BinaryOp.XOR;
            case "&&" -> Ir.BinaryOp.AND;
            case "<" -> Ir.BinaryOp.LT;
            case ">" -> Ir.BinaryOp.GT;
            case "=" -> Ir.BinaryOp.EQ;
            case "<=" -> Ir.BinaryOp.LE;
            case ">=" -> Ir.BinaryOp.GE;
            case "!=" -> Ir.BinaryOp.NE;
            case "in" -> Ir.BinaryOp.IN;
            case "not in" -> Ir.BinaryOp.NOT_IN;
            case "+" -> Ir.BinaryOp.ADD;
            case "-" -> Ir.BinaryOp.SUB;
            case "*" -> Ir.BinaryOp.MUL;
            case "/" -> Ir.BinaryOp.DIV;
            case "%" -> Ir.BinaryOp.MOD;
            case "++" -> Ir.BinaryOp.UNION;
            case "--" -> Ir.BinaryOp.DIFF;
            case "**" -> Ir.BinaryOp.INTER;
            case "<:" -> Ir.BinaryOp.DOMAIN;
            case ":>" -> Ir.BinaryOp.RANGE;
            default -> null;
        };
        if (bin != null && args.size() == 2) {
            return new Ir.Binary(span, bin, args);
        }
        switch (op) {
            case "!":
                return new Ir.Unary(span, Ir.UnaryOp.NOT, args.get(0));
            case "#":
                return new Ir.Unary(span, Ir.UnaryOp.CARD, args.get(0));
            case "inverse":
                return new Ir.Unary(span, Ir.UnaryOp.INVERSE, args.get(0));
            case "closure":
                return new Ir.Unary(span, Ir.UnaryOp.CLOSURE, args.get(0));
            case "rclosure":
                return new Ir.Unary(span, Ir.UnaryOp.REFLEXIVE_CLOSURE, args.get(0));
            case "min":
                return new Ir.Unary(span, Ir.UnaryOp.MIN, args.get(0));
            case "max":
                return new Ir.Unary(span, Ir.UnaryOp.MAX, args.get(0));
            case "ifthenelse":
                return new Ir.IfThenElse(span, args.get(0), args.get(1), args.get(2));
            case "initially", "finally":
                return new Ir.Anchor(span, op.equals("initially"), args.get(0));
            case "-->":
                return new Ir.Transition(span, false, args.get(0), Optional.empty(), args.get(1));
            case "-[]->":
                return new Ir.Transition(span, false, args.get(0), Optional.of(args.get(1)), args.get(2));
            case "-->>":
                return new Ir.Transition(span, true, args.get(0), Optional.empty(), args.get(1));
            case "-[]->>":
                return new Ir.Transition(span, true, args.get(0), Optional.of(args.get(1)), args.get(2));
            default:
                break;
        }
        for (Ir.TemporalOp t : Ir.TemporalOp.values()) {
            if (t.keyword().equals(op) && t.arity() == args.size()) {
                return new Ir.Temporal(span, t, args);
            }
        }
        if (PatternOps.contains(op)) {
            int space = op.indexOf(' ');
            String kind = space < 0 ? op : op.substring(0, space);
            String scope = space < 0 ? "" : op.substring(space + 1);
            Ir.PatternKind k = Ir.PatternKind.valueOf(kind.toUpperCase());
            Ir.PatternScope s = switch (scope) {
                case "" -> Ir.PatternScope.GLOBALLY;
                case "before" -> Ir.PatternScope.BEFORE;
                case "after" -> Ir.PatternScope.AFTER;
                case "between" -> Ir.PatternScope.BETWEEN;
                default -> Ir.PatternScope.AFTER_UNTIL;
            };
            return new Ir.Pattern(span, k, s, args);
        }
        throw new Abort(span, "Choco-solver: Unknown op: " + op);
    }
}
