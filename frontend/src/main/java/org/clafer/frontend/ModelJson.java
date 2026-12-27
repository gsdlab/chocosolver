package org.clafer.frontend;

import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.Symbols.ClaferSymbol;
import static org.clafer.frontend.Resolver.*;

/** The compiler's typed rich/core model JSON (Intclafer's tagged records). */
final class ModelJson {
    private final ToIr.ResolvedModel model;
    private final ModelFiles files;
    private final boolean core, provenance;
    private final Set<Id> originalIds = Collections.newSetFromMap(new IdentityHashMap<>());
    private final Map<String, ClaferSymbol> byUid = new HashMap<>();
    private final IdentityHashMap<P, String> expressionIds = new IdentityHashMap<>();
    private final Map<ClaferSymbol, List<BigInteger>> globalCards = new IdentityHashMap<>();

    private ModelJson(ToIr.ResolvedModel model, ModelFiles files, boolean provenance) {
        this.model = model;
        this.files = files;
        this.core = files.options().core();
        this.provenance = core && provenance;
        model.symbols().all().forEach(c -> byUid.put(c.uid(), c));
    }

    static String generate(ToIr.ResolvedModel model, ModelFiles files, boolean provenance) {
        return encode(new ModelJson(model, files, provenance).document());
    }

    private Map<String, Object> document() {
        List<TypedCore.Element> declarations = new ArrayList<>();
        List<String> qualities = new ArrayList<>();
        for (Syntax.Declaration declaration : model.syntax().declarations()) {
            if (declaration instanceof Syntax.EnumDecl e) {
                declarations.add(declaration(model.symbols().of(e).orElseThrow()));
                for (Syntax.Ident literal : e.literals())
                    declarations.add(declaration(model.symbols().of(literal).orElseThrow()));
            } else element((Syntax.Element) declaration, null, declarations);
            if (declaration instanceof Syntax.Goal g)
                qualities.add(0, (maximizes(g) ? "max " : "min ") + SyntaxPrinter.print(g.exps().get(0)));
        }
        if (core) declarations = TypedCore.lower(declarations, model.resolver().isDynamic(), model.resolver());
        Map<String, Object> result = object("iModule", object("_mName", "", "_mDecls",
                declarations.stream().map(this::elementJson).toList()));
        if (!qualities.isEmpty()) {
            List<String> attributes = model.symbols().all().stream().filter(c -> c.reference().isPresent())
                    .filter(c -> integerReference(model.resolver().exportedReference(c))).map(ClaferSymbol::uid).toList();
            result.put("objectives", object("_qualities", qualities, "_attributes", attributes));
        }
        return result;
    }

    private static boolean integerReference(P p) {
        if (p == null) return false;
        return switch (p.exp()) {
            case Id i -> i.id().equals("integer") || i.id().equals("int");
            case Fun f -> f.args().stream().anyMatch(ModelJson::integerReference);
            case IntE i -> true;
            default -> false;
        };
    }

    private void element(Syntax.Element e, ClaferSymbol parent, List<TypedCore.Element> out) {
        switch (e) {
            case Syntax.Clafer c -> {
                ClaferSymbol symbol = model.symbols().of(c).orElseThrow();
                if (symbol.parent().orElse(null) == parent) out.add(declaration(symbol));
            }
            case Syntax.ClaferUse c -> {
                ClaferSymbol symbol = model.symbols().of(c).orElseThrow();
                if (symbol.parent().orElse(null) == parent) out.add(declaration(symbol));
            }
            case Syntax.Constraint c -> out.add(constraint(true, c.exps().get(0)));
            case Syntax.Assertion a -> out.add(constraint(false, a.exps().get(0)));
            case Syntax.Goal g -> out.add(new TypedCore.Goal(maximizes(g), exported(g)));
            case Syntax.ForLoop fl -> throw new IllegalStateException("Unexpanded for loop");
            case Syntax.StaticIf si -> throw new IllegalStateException("Unexpanded static if");
        }
    }

    private static boolean maximizes(Syntax.Goal g) {
        return g.kind() == Syntax.GoalKind.Maximize || g.kind() == Syntax.GoalKind.MaxDeprecated;
    }

    private P exported(Syntax.Node node) {
        P p = Objects.requireNonNull(model.resolver().exportedExpressions.get(node), "Missing typed expression");
        rememberIds(p);
        return p;
    }

    private TypedCore.Constraint constraint(boolean hard, Syntax.Node source) {
        return new TypedCore.Constraint(hard, exported(source), null);
    }

    private TypedCore.Declaration declaration(ClaferSymbol c) {
        List<TypedCore.Element> elements = new ArrayList<>();
        Optional<Syntax.Elements> block = switch (c.declaration()) {
            case Syntax.Clafer s -> s.elements();
            case Syntax.ClaferUse s -> s.elements();
            default -> Optional.empty();
        };
        Set<ClaferSymbol> built = Collections.newSetFromMap(new IdentityHashMap<>());
        for (Syntax.Element element : block.map(Syntax.Elements::elements).orElse(List.of())) {
            element(element, c, elements);
            model.symbols().of(element).ifPresent(built::add);
        }
        if (c.initializer().isPresent()) {
            boolean clock = c.declaration() instanceof Syntax.Clafer s && s.init().isPresent()
                    && (s.init().get().how() == Syntax.InitHow.Each || s.init().get().how() == Syntax.InitHow.Together);
            elements.add(new TypedCore.Initializer(c.initializer().get() == Ir.InitKind.FIXED,
                    c.initializer().get() == Ir.InitKind.TOGETHER
                            || c.initializer().get() == Ir.InitKind.FIXED && c.writtenCard()
                                    .map(i -> i.high() < 0 || i.high() > 1).orElse(false),
                    clock, exported(c.declaration())));
        }
        if (c.declaration() instanceof Syntax.Clafer s && s.transition().isPresent())
            elements.add(constraint(true, s.transition().get()));
        for (ClaferSymbol child : c.children()) if (!built.contains(child)) elements.add(declaration(child));
        return new TypedCore.Declaration(c, elements, model.resolver().isDynamic());
    }

    private Object elementJson(TypedCore.Element e) {
        return switch (e) {
            case TypedCore.Declaration d -> clafer(d);
            case TypedCore.Constraint c -> {
                Map<String, Object> out = tag("IEConstraint", "_isHard", c.hard(), "_cpexp", expression(c.expression()));
                if (provenance && c.origin() != null) out.put("_eOrigin", origin(c.origin()));
                yield out;
            }
            case TypedCore.Goal g -> tag("IEGoal", "_isMaximize", g.maximize(), "_cpexp", expression(g.expression()));
            case TypedCore.Initializer i -> tag("IEInitializer", "_isConstant", i.constant(), "_isSetInit", i.set(),
                    "_isExplicitClock", i.explicitClock(), "_cpexp", expression(i.expression()));
        };
    }

    private Object origin(TypedCore.Origin origin) {
        return object("_construct", origin.construct(), "_originPos", span(origin.span()));
    }

    private Object clafer(TypedCore.Declaration d) {
        ClaferSymbol c = d.symbol;
        Object superExpression = c.superClafer().map(s -> {
            SourceSpan span = c.superExp().map(Syntax.Exp::span).orElse(c.nameSpan());
            return expression(new P(new TClafer(List.of(s.uid())), span,
                    new Id("", s.uid(), s.isTopLevel(), Bind.GLOBAL, s.uid())), c.parent().isEmpty());
        }).orElse(null);
        Object reference = c.reference().map(r -> object("_isSet", r.isSet(),
                "_refModifiers", d.referencesLowered ? List.of() : c.refModifiers().stream().map(Enum::name).toList(),
                "_ref", expression(model.resolver().exportedReference(c), true))).orElse(null);
        Object modifiers = object("_abstract", c.isAbstract(), "_initial", d.initial, "_final", d.fin,
                "_enum", d.enumeration, "_finalReferences", c.reference().isEmpty() && !d.referencesLowered
                        ? c.refModifiers().stream().map(Enum::name).toList() : List.of());
        Map<String, Object> out = object("_cinPos", span(c.declaration().span()),
                "_modifiers", modifiers, "_gcard", object("_isKeyword", c.groupCard().keyword(),
                        "_interval", interval(c.groupCard().interval())),
                "_ident", c.name(), "_uid", c.uid(), "_parentUID", c.parent().map(ClaferSymbol::uid)
                        .orElse(c.isAbstract() ? "clafer" : "root"),
                "_super", superExpression, "_reference", reference, "_card", interval(d.card),
                "_glCard", globalCard(c), "_elements", d.elements.stream().map(this::elementJson).toList());
        if (provenance && d.origin != null) out.put("_cOrigin", origin(d.origin));
        return tag("IEClafer", "_iClafer", out);
    }

    private List<BigInteger> globalCard(ClaferSymbol c) {
        if (globalCards.containsKey(c)) return globalCards.get(c);
        List<BigInteger> parent = c.parent().map(this::globalCard).orElse(List.of(BigInteger.ONE, BigInteger.ONE));
        BigInteger high = BigInteger.valueOf(c.card().high());
        high = high.signum() == 0 || parent.get(1).signum() == 0 ? BigInteger.ZERO
                : high.signum() < 0 || parent.get(1).signum() < 0 ? BigInteger.valueOf(-1) : high.multiply(parent.get(1));
        List<BigInteger> result = List.of(parent.get(0).multiply(BigInteger.valueOf(c.card().low())), high);
        globalCards.put(c, result);
        return result;
    }

    private static List<Integer> interval(Symbols.Interval i) { return List.of(i.low(), i.high()); }

    private Object expression(P p) { return expression(p, false); }

    private Object expression(P p, boolean hierarchy) { return expression(p, hierarchy, Set.of()); }

    private Object expression(P p, boolean hierarchy, Set<String> locals) {
        Objects.requireNonNull(p, "Missing typed expression");
        String id = expressionIds.computeIfAbsent(p, ignored -> "e" + expressionIds.size() + "_");
        Object e = switch (p.exp()) {
            case Id i -> tag("IClaferId", "_modName", i.mod(), "_sident", i.id(), "_isTop", i.top() || (!core || originalIds.contains(i)) && (locals.contains(i.id()) || Set.of("this", "parent", "dref").contains(i.id())),
                    "_binding", i.bind() == Bind.NONE ? tag("NoBind")
                            : tag(switch (i.bind()) { case LOCAL -> "LocalBind"; case CAPTURED -> "CapturedBind";
                                default -> "GlobalBind"; }, "contents", i.bound()));
            case Fun f -> tag("IFunExp", "_op", f.op(), "_exps", f.args().stream().map(x -> expression(x, false, locals)).toList());
            case FoldE a -> tag("IFilteredAggregate", "_product", a.product(), "_local", a.local(),
                    "_domain", expression(a.domain(), false, locals),
                    "_filter", expression(a.filter(), false, extend(locals, List.of(a.local()))),
                    "_body", expression(a.body(), false, extend(locals, List.of(a.local()))));
            case LetE l -> tag("ILet", "_letName", l.local(), "_letValue", expression(l.value(), false, locals),
                    "_letBody", expression(l.body(), false, extend(locals, List.of(l.local()))));
            case Q q -> {
                List<Object> declarations = new ArrayList<>();
                Set<String> scope = locals;
                for (D d : q.decls()) {
                    declarations.add(object("_isDisj", d.disj(), "_decls", d.locals(),
                            "_body", expression(d.body(), false, scope)));
                    scope = extend(scope, d.locals());
                }
                yield tag("IDeclPExp", "_quant", "I" + q.quant().name().charAt(0)
                                + q.quant().name().substring(1).toLowerCase(Locale.ROOT),
                        "_oDecls", declarations, "_bpexp", expression(q.body(), false, scope));
            }
            case IntE i -> tag("IInt", "_iint", i.value());
            case BigIntE i -> tag("IInt", "_iint", i.value().toString());
            case BitVecE b -> tag("IBitVec", "_width", b.width(), "_hex", BitVec.formatHex(b.value(), b.width()));
            case DoubleE d -> tag("IDouble", "_idouble", Double.isFinite(d.value()) ? d.value() : null);
            case DecimalE d -> tag("IDecimal", "_idecimal", d.text());
            case StrE s -> tag("IStr", "_istr", s.text());
            case RelOfE r -> tag("IRelationOf", "_isDref", r.isDref(), "_clafer", r.claferUid());
        };
        return object("_iType", type(p.type(), hierarchy), "_pid", id, "_inPos", span(p.span()), "_exp", e);
    }

    private void rememberIds(P p) {
        switch (p.exp()) {
            case Id i -> originalIds.add(i);
            case Fun f -> f.args().forEach(this::rememberIds);
            case Q q -> { q.decls().forEach(d -> rememberIds(d.body())); rememberIds(q.body()); }
            case FoldE a -> { rememberIds(a.domain()); rememberIds(a.filter()); rememberIds(a.body()); }
            case LetE l -> { rememberIds(l.value()); rememberIds(l.body()); }
            default -> {}
        }
    }

    private static Set<String> extend(Set<String> scope, List<String> names) {
        Set<String> result = new HashSet<>(scope); result.addAll(names); return result;
    }

    private Object type(Type t, boolean hierarchy) {
        if (t == null) return null;
        return switch (t) {
            case Prim p -> tag(p.name());
            case TBitVec b -> tag("TBitVec", "_width", b.width());
            case TClafer c -> tag("TClafer", "_hi", hierarchy && c.hi().size() == 1 ? hierarchy(c.hi()) : c.hi());
            case TMap m -> tag("TMap", "_so", type(m.so(), hierarchy), "_ta", type(m.ta(), hierarchy));
            case TUnion u -> tag("TUnion", "_un", u.un().stream().map(x -> type(x, hierarchy)).toList());
            case TRel r -> tag("TRel", "_dom", type(r.dom(), hierarchy), "_rng", type(r.rng(), hierarchy));
        };
    }

    private List<String> hierarchy(List<String> uids) {
        Set<String> result = new LinkedHashSet<>();
        for (String uid : uids) {
            result.add(uid);
            ClaferSymbol c = byUid.get(uid);
            while (c != null && c.superClafer().isPresent()) {
                c = c.superClafer().get();
                result.add(c.uid());
            }
        }
        return List.copyOf(result);
    }

    private Object span(SourceSpan s) {
        ModelFiles.Position p = files.position(s.line());
        return object("file", p.path(), "start", object("line", p.line(), "column", s.column()),
                "end", object("line", p.line() + s.endLine() - s.line(), "column", s.endColumn()));
    }

    private static Map<String, Object> tag(String tag, Object... fields) {
        Map<String, Object> result = object(fields); result.put("tag", tag); return result;
    }
    private static Map<String, Object> object(Object... fields) {
        Map<String, Object> result = new LinkedHashMap<>();
        for (int i = 0; i < fields.length; i += 2) result.put((String) fields[i], fields[i + 1]);
        return result;
    }
    private static String encode(Object value) {
        if (value == null) return "null";
        if (value instanceof String s) return ClaferCommand.json(s);
        if (value instanceof Map<?, ?> m) return "{" + String.join(",", m.entrySet().stream()
                .map(e -> encode(e.getKey()) + ":" + encode(e.getValue())).toList()) + "}";
        if (value instanceof List<?> list) return "[" + String.join(",", list.stream().map(ModelJson::encode).toList()) + "]";
        return value.toString();
    }
}
