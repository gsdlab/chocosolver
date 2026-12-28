package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.Core;
import org.clafer.frontend.ToCore;
import static org.clafer.frontend.Ir.*;

/** Conservative elimination of equality-guarded, unbounded integer quantifiers. */
final class IntegerQuantifiers {
    private static final String INTEGER = "integer", BOOLEAN = "boolean";
    private static final Set<String> PRIMITIVES = Set.of("int", INTEGER, "decimal", "real", "double", "string");
    /** Keyed by globally unique IR declaration UIDs (already disambiguated by {@code ToIr}). */
    private final Map<String, ClaferDecl> declarations = new HashMap<>();

    Model lower(Model model) {
        collect(model);
        return new Model(model.span(), model.options(), elements(model.elements(), "root"),
                model.objectives().stream().map(o -> new Objective(o.span(), o.maximize(),
                        expression(o.exp(), "root", Map.of()))).toList(),
                model.assertions().stream().map(a -> new Assertion(a.span(),
                        expression(a.exp(), "root", Map.of()), a.origin())).toList());
    }

    private void collect(Node node) {
        if (node instanceof ClaferDecl d) declarations.put(d.name().text(), d);
        Core.children(node).forEach(this::collect);
    }

    private List<Element> elements(List<Element> elements, String owner) {
        return elements.stream().map(e -> (Element) switch (e) {
            case ClaferDecl d -> new ClaferDecl(d.span(), d.isAbstract(), d.modifiers(), d.groupCard(), d.name(),
                    d.superName(), d.ref(), d.card(), d.abstractMultiplicity(),
                    d.initializer().map(i -> new Initializer(i.span(), i.kind(),
                            expression(i.value(), d.name().text(), Map.of()))),
                    elements(d.elements(), d.name().text()), d.origin());
            case Constraint c -> new Constraint(c.span(), expression(c.exp(), owner, Map.of()), c.origin());
            case RootBlock r -> new RootBlock(r.span(), r.constraints().stream().map(c ->
                    new Constraint(c.span(), expression(c.exp(), "root", Map.of()), c.origin())).toList());
            case EnumDecl e1 -> e1;
        }).toList();
    }

    private Exp expression(Exp exp, String owner, Map<String, String> locals) {
        if (exp instanceof Quantified q) {
            Map<String, String> bound = new HashMap<>(locals);
            List<Decl> decls = new ArrayList<>();
            for (Decl d : q.decls()) {
                if (primitive(d.set(), bound)) {
                    Exp rewritten = capture(q, owner, locals);
                    if (rewritten != null) return expression(rewritten, owner, locals);
                    throw unsupported(d.set());
                }
                Exp set = expression(d.set(), owner, bound);
                String type = totalType(set, owner, bound);
                d.locals().forEach(n -> bound.put(n.text(), type));
                decls.add(new Decl(d.span(), d.disjoint(), d.locals(), set));
            }
            return new Quantified(q.span(), q.quantifier(), decls, expression(q.body(), owner, bound));
        }
        if (exp instanceof Call c && c.isLet()) {
            Exp value = expression(c.args().get(1), owner, locals);
            Map<String, String> bound = new HashMap<>(locals);
            bound.put(((NameExp) c.args().getFirst()).name(), totalType(value, owner, locals));
            return new Call(c.span(), c.function(), List.of(c.args().getFirst(), value,
                    expression(c.args().get(2), owner, bound)));
        }
        if (exp instanceof FilteredAggregate a) {
            if (primitive(a.domain(), locals)) throw unsupported(a.domain());
            Exp domain = expression(a.domain(), owner, locals);
            Map<String, String> bound = new HashMap<>(locals);
            bound.put(a.local().text(), totalType(domain, owner, locals));
            return new FilteredAggregate(a.span(), a.product(), a.local(), domain,
                    expression(a.filter(), owner, bound), expression(a.body(), owner, bound));
        }
        if (exp instanceof QuantifiedSet q && primitive(q.set(), locals)) throw unsupported(q.set());
        return ToCore.mapChildren(exp, e -> expression(e, owner, locals));
    }

    private boolean primitive(Exp exp, Map<String, String> locals) {
        return exp instanceof NameExp n && !locals.containsKey(n.name()) && PRIMITIVES.contains(n.name());
    }

    private UnsupportedModel unsupported(Exp domain) {
        return new UnsupportedModel(domain.span(), "quantification over primitive domain '"
                + ((NameExp) domain).name() + "' in this form. For value capture, consider"
                + " `let v = <expr>.dref in ...`. A bare let rewrite requires a defined singleton"
                + " and a guard/body defined for every value of the original domain; empty or"
                + " multi-valued set equality is vacuous. Automatic rewriting accepts only"
                + " a single equality-guarded all over integer with total integer/set operations.");
    }

    private record Match(Exp value, Exp guard) {}

    private Exp capture(Quantified q, String owner, Map<String, String> locals) {
        if (q.quantifier() != Quantifier.ALL || q.decls().size() != 1) return null;
        Decl d = q.decls().getFirst();
        if (d.locals().size() != 1 || !(d.set() instanceof NameExp n)
                || !Set.of("int", INTEGER).contains(n.name()) || locals.containsKey(n.name())) return null;
        if (!(q.body() instanceof Binary implication) || implication.op() != BinaryOp.IMPLIES
                || implication.operands().size() != 2) return null;
        String local = d.locals().getFirst().text();
        Match match = match(implication.operands().getFirst(), local);
        if (match == null || mentions(match.value(), local)
                || !INTEGER.equals(totalType(match.value(), owner, locals))) return null;
        Map<String, String> bound = new HashMap<>(locals);
        bound.put(local, INTEGER);
        if (!BOOLEAN.equals(totalType(q.body(), owner, bound))) return null;

        // LetCapture.lean: quant_all_implies[_and]_satisfies_iff_letSet for singleton
        // values, quant_all_implies_eq_vacuous otherwise. Z3 EQ is relational set
        // equality; an arithmetic LHS already denotes its coerced integer singleton.
        // totalType establishes strict D3 definedness even at unmatched integers AND
        // empty/multi-valued captures. In particular, implication is not short-circuiting.
        Exp name = new NameExp(d.locals().getFirst().span(), local);
        Exp body = implication.operands().get(1);
        if (match.guard() != null) body = new Binary(implication.span(), BinaryOp.IMPLIES,
                List.of(match.guard(), body));
        body = new Binary(q.span(), BinaryOp.IMPLIES,
                List.of(new QuantifiedSet(q.span(), Quantifier.ONE, name), body));
        return new Call(q.span(), "let", List.of(name, match.value(), body));
    }

    private Match match(Exp exp, String local) {
        if (!(exp instanceof Binary b)) return null;
        if (b.op() == BinaryOp.EQ && b.operands().size() == 2) {
            for (int i = 0; i < 2; i++)
                if (b.operands().get(i) instanceof NameExp n && n.name().equals(local))
                    return new Match(b.operands().get(1 - i), null);
        }
        if (b.op() == BinaryOp.AND) {
            for (int i = 0; i < b.operands().size(); i++) {
                Match m = match(b.operands().get(i), local);
                if (m == null) continue;
                List<Exp> guards = new ArrayList<>(b.operands());
                if (m.guard() == null) guards.remove(i); else guards.set(i, m.guard());
                return new Match(m.value(), guards.isEmpty() ? null : guards.size() == 1
                        ? guards.getFirst() : new Binary(b.span(), BinaryOp.AND, guards));
            }
        }
        return null;
    }

    private boolean mentions(Node node, String name) {
        return mentions(node, name, false);
    }

    private boolean mentions(Node node, String name, boolean relation) {
        return switch (node) {
            case NameExp n -> !relation && n.name().equals(name);
            case Join j -> mentions(j.left(), name, relation) || mentions(j.right(), name, true);
            case Unary u -> mentions(u.arg(), name,
                    u.op() == UnaryOp.INVERSE || u.op() == UnaryOp.CLOSURE || u.op() == UnaryOp.REFLEXIVE_CLOSURE);
            case Binary b -> {
                for (int i = 0; i < b.operands().size(); i++) {
                    boolean argRelation = switch (b.op()) {
                        case DOMAIN -> i == 1 && relation;
                        case RANGE -> i == 0 && relation;
                        case UNION, INTER, DIFF -> relation;
                        default -> false;
                    };
                    if (mentions(b.operands().get(i), name, argRelation)) yield true;
                }
                yield false;
            }
            case Connected c -> mentions(c.nodes(), name, false) || mentions(c.relation(), name, true);
            case IfThenElse ite -> mentions(ite.condition(), name, false)
                    || mentions(ite.then(), name, relation)
                    || mentions(ite.otherwise(), name, relation);
            case Quantified q -> {
                for (Decl d : q.decls()) {
                    if (mentions(d.set(), name, false)) yield true;
                    if (d.locals().stream().anyMatch(l -> l.text().equals(name))) yield false;
                }
                yield mentions(q.body(), name, false);
            }
            case FilteredAggregate a -> mentions(a.domain(), name, false)
                    || (!a.local().text().equals(name)
                            && (mentions(a.filter(), name, false) || mentions(a.body(), name, false)));
            case Call c when c.isLet() -> mentions(c.args().get(1), name, false)
                    || (!((NameExp) c.args().getFirst()).name().equals(name)
                            && mentions(c.args().get(2), name, relation));
            case Cast c -> mentions(c.base(), name, relation);
            default -> Core.children(node).stream().anyMatch(c -> mentions(c, name, false));
        };
    }

    /** A type also certifies totality for arbitrary finite values of the locals.
     * Unknown constructs fail closed. Aggregates are excluded: let retains RHS
     * occurrences whereas a quantified integer has exactly one occurrence. */
    private String totalType(Exp exp, String owner, Map<String, String> locals) {
        return switch (exp) {
            case IntLit i -> INTEGER;
            case This t -> owner;
            case NameExp n -> locals.containsKey(n.name()) ? locals.get(n.name())
                    : declarations.containsKey(n.name()) ? n.name() : null;
            case Join j -> object(totalType(j.left(), owner, locals)) && j.right() instanceof NameExp n
                    && declarations.containsKey(n.name()) ? n.name() : null;
            case Dref d -> reference(totalType(d.left(), owner, locals));
            case Unary u -> {
                String arg = totalType(u.arg(), owner, locals);
                yield switch (u.op()) {
                    case NOT -> BOOLEAN.equals(arg) ? BOOLEAN : null;
                    case MINUS -> INTEGER.equals(arg) ? INTEGER : null;
                    case CARD -> arg != null && !BOOLEAN.equals(arg) ? INTEGER : null;
                    default -> null;
                };
            }
            case Binary b -> {
                List<String> types = b.operands().stream().map(e -> totalType(e, owner, locals)).toList();
                boolean integers = !types.isEmpty() && types.stream().allMatch(INTEGER::equals);
                boolean booleans = !types.isEmpty() && types.stream().allMatch(BOOLEAN::equals);
                boolean same = !types.isEmpty() && types.getFirst() != null
                        && types.stream().allMatch(types.getFirst()::equals);
                yield switch (b.op()) {
                    case ADD, SUB, MUL -> integers ? INTEGER : null;
                    case LT, LE, GT, GE -> integers ? BOOLEAN : null;
                    case EQ, NE, IN, NOT_IN -> same ? BOOLEAN : null;
                    case AND, OR, IMPLIES, IFF, XOR -> booleans ? BOOLEAN : null;
                    case UNION, DIFF, INTER -> same && !booleans ? types.getFirst() : null;
                    default -> null;
                };
            }
            case IfThenElse i -> {
                String a = totalType(i.then(), owner, locals), b = totalType(i.otherwise(), owner, locals);
                yield BOOLEAN.equals(totalType(i.condition(), owner, locals)) && a != null && a.equals(b) ? a : null;
            }
            case QuantifiedSet q -> totalType(q.set(), owner, locals) != null ? BOOLEAN : null;
            case Temporal t -> t.args().stream().allMatch(e -> BOOLEAN.equals(totalType(e, owner, locals))) ? BOOLEAN : null;
            case Anchor a -> BOOLEAN.equals(totalType(a.body(), owner, locals)) ? BOOLEAN : null;
            default -> null;
        };
    }

    private boolean object(String type) { return type != null && (type.equals("root") || declarations.containsKey(type)); }

    private String reference(String type) {
        Set<String> seen = new HashSet<>();
        while (type != null && seen.add(type)) {
            ClaferDecl d = declarations.get(type);
            if (d == null) return null;
            if (d.ref().isPresent()) {
                String target = d.ref().get().target().text();
                return Set.of("int", INTEGER).contains(target) ? INTEGER : declarations.containsKey(target) ? target : null;
            }
            type = d.superName().map(Name::text).orElse(null);
        }
        return null;
    }
}
