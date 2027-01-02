package org.clafer.ast;

import java.math.BigDecimal;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.assertion.Assertion;
import org.clafer.frontend.BitVec;
import org.clafer.frontend.Core;
import org.clafer.frontend.Diagnostic;
import org.clafer.frontend.ExplicitParser;
import org.clafer.frontend.ToCore;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Ir.BinaryOp;
import org.clafer.frontend.Ir.ClaferDecl;
import org.clafer.frontend.Ir.Element;
import org.clafer.frontend.Ir.Exp;
import org.clafer.frontend.Ir.Node;
import org.clafer.frontend.SourceSpan;
import org.clafer.objective.Objective;

/**
 * Builds chocosolver's {@link AstModel} from a static explicit model of the
 * {@link Ir explicit IR}: the core explicit model that {@code clafer -m clafer
 * --core} prints, a static rich one, which it lowers to the core with
 * {@link ToCore}, or what
 * {@link AstPrinter} prints. It resolves the names: the clafers, which may be
 * used before they are declared, and the variables of the quantifiers.
 * <p>
 * The clafers are created in the order of the source, so that the instances
 * are numbered as the compiler numbers them, then given their super clafers,
 * and then their references and group cards, after their super clafers'.
 * What the printer writes because it applies, this sets only where it is not
 * inherited: a group card equal to the super clafer's is the super clafer's.
 * A written reference is the clafer's own.
 * <p>
 * A nested abstract clafer's multiplicity counts the instances of its
 * subclafers in each parent, so it becomes a constraint of the parent on
 * {@code #this.A}, as the compiler gives it to chocosolver. A temporal
 * model has a diagnostic on each line with a temporal construct, since
 * chocosolver solves only static models. {@code real} and {@code double} have
 * no solver.
 * <p>
 * Clafers, constraints, objectives and assertions get the spans of their
 * source, so chocosolver's errors name their positions. Errors do not stop
 * the build: it reports a diagnostic and goes on with the next declaration or
 * constraint.
 */
public final class ToAst {

    /**
     * A model built from an explicit model.
     *
     * @param model the model
     * @param objectives the objectives
     * @param assertions the assertions
     * @param diagnostics the errors, empty if the model is complete
     */
    public record Result(AstModel model, Objective[] objectives, Assertion[] assertions,
            List<Diagnostic> diagnostics) {
    }

    /**
     * An error at a node, unwinding to the constraint that contains it.
     */
    private static final class BuildError extends RuntimeException {

        private final Diagnostic diagnostic;

        BuildError(SourceSpan span, String message) {
            super(message, null, false, false);
            this.diagnostic = new Diagnostic(span, message);
        }
    }

    private static final Map<BinaryOp, AstArithm.Op> ArithmOps = Map.of(
            BinaryOp.ADD, AstArithm.Op.Add, BinaryOp.SUB, AstArithm.Op.Sub, BinaryOp.MUL, AstArithm.Op.Mul,
            BinaryOp.DIV, AstArithm.Op.Div, BinaryOp.DECIMAL_MUL, AstArithm.Op.DecimalMul,
            BinaryOp.DECIMAL_DIV, AstArithm.Op.DecimalDiv);
    private static final Map<BinaryOp, AstBoolArithm.Op> BoolOps = Map.of(
            BinaryOp.AND, AstBoolArithm.Op.And, BinaryOp.OR, AstBoolArithm.Op.Or,
            BinaryOp.IMPLIES, AstBoolArithm.Op.Implies, BinaryOp.IFF, AstBoolArithm.Op.IfOnlyIf,
            BinaryOp.XOR, AstBoolArithm.Op.Xor);
    private static final Map<BinaryOp, AstCompare.Op> CompareOps = Map.of(
            BinaryOp.LT, AstCompare.Op.LessThan, BinaryOp.LE, AstCompare.Op.LessThanEqual,
            BinaryOp.GT, AstCompare.Op.GreaterThan, BinaryOp.GE, AstCompare.Op.GreaterThanEqual);
    private static final Set<String> Unsolved = Set.of("real", "double");

    private static boolean isUnsolvedPrimitive(String name) {
        return Unsolved.contains(name) || BitVec.isTypeName(name);
    }

    private final org.clafer.frontend.GuardedCore lowering = new org.clafer.frontend.GuardedCore();
    private final List<Diagnostic> diagnostics = new ArrayList<>();
    private final AstModel model = Asts.newModel();
    private final Map<String, AstClafer> clafers = new LinkedHashMap<>();
    // In the order of declaration, which is the order in which sub clafers
    // extend their super clafer, as in the compiler's output.
    private final Map<AstClafer, ClaferDecl> declOf = new LinkedHashMap<>();
    private final Deque<Map<String, AstExpr>> locals = new ArrayDeque<>();
    private final List<Objective> objectives = new ArrayList<>();
    private final List<Assertion> assertions = new ArrayList<>();

    private ToAst() {
        clafers.put("int", Asts.IntType);
        clafers.put("integer", Asts.IntType);
        clafers.put("string", Asts.StringType);
        clafers.put("decimal", Asts.DecimalType);
        clafers.put("bool", Asts.BoolType);
    }

    /**
     * Parses an explicit model and builds its {@link AstModel}.
     *
     * @param source the text
     * @return the model, its objectives and assertions, and the errors of the
     * parser and the build, by position
     */
    public static Result parse(String source) {
        ExplicitParser.Result parsed = ExplicitParser.parse(source);
        return toAst(parsed.model(), parsed.diagnostics());
    }

    /**
     * Builds the {@link AstModel} of an explicit model.
     *
     * @param tree the explicit model
     * @return the model, its objectives and assertions, and the errors
     */
    public static Result toAst(Ir.Model tree) {
        return toAst(tree, List.of());
    }

    private static Result toAst(Ir.Model tree, List<Diagnostic> parseErrors) {
        ToAst builder = new ToAst();
        // a model that declares itself the core but has rich constructs is not an explicit
        // core model, temporal or not: those are its errors
        List<Diagnostic> refused = Core.richInCore(tree);
        if (refused.isEmpty()) {
            refused = temporal(tree);
        }
        if (refused.isEmpty()) {
            // the rich constructs of a static model: its enumerations,
            // initializers and top-level abstract multiplicities
            tree = builder.lowering.lower(tree);
            // := in a model with a trace length gives an initial value
            refused = temporal(tree);
        }
        if (!refused.isEmpty()) {
            // the other errors of a temporal model follow from its temporal constructs
            builder.diagnostics.addAll(refused);
        } else {
            // what could be read, so that its errors are reported too
            builder.diagnostics.addAll(parseErrors);
            builder.build(tree);
        }
        List<Diagnostic> diagnostics = new ArrayList<>(new LinkedHashSet<>(builder.diagnostics));
        diagnostics.sort((a, b) -> a.span().line() != b.span().line()
                ? Integer.compare(a.span().line(), b.span().line())
                : Integer.compare(a.span().column(), b.span().column()));
        return new Result(builder.model,
                builder.objectives.toArray(new Objective[0]),
                builder.assertions.toArray(new Assertion[0]),
                Collections.unmodifiableList(diagnostics));
    }

    /**
     * The temporal constructs of a model, the first on each line.
     */
    private static List<Diagnostic> temporal(Ir.Model tree) {
        List<Diagnostic> temporal = new ArrayList<>();
        collectTemporal(tree, temporal);
        temporal.sort((a, b) -> a.span().line() != b.span().line()
                ? Integer.compare(a.span().line(), b.span().line())
                : Integer.compare(a.span().column(), b.span().column()));
        List<Diagnostic> first = new ArrayList<>();
        int line = -1;
        for (Diagnostic d : temporal) {
            if (d.span().line() != line) {
                first.add(d);
                line = d.span().line();
            }
        }
        return first;
    }

    private static void collectTemporal(Node node, List<Diagnostic> temporal) {
        String what = switch (node) {
            case Ir.Modifier m -> m.kind().keyword() + " is a temporal modifier";
            case Ir.Temporal t -> t.op().keyword() + " is a temporal operator";
            case Ir.Anchor a -> (a.initially() ? "initially" : "finally") + " is a temporal operator";
            case Ir.Pattern p -> p.kind().keyword() + " is a behavioral pattern";
            case Ir.Transition t -> "a transition is temporal";
            default -> null;
        };
        if (what != null) {
            temporal.add(new Diagnostic(node.span(), "Choco-solver does not solve temporal models: " + what
                    + "; Alloy solves them (claferIG)"));
        }
        for (Node child : Core.children(node)) {
            collectTemporal(child, temporal);
        }
    }

    // ------------------------------------------------------------------
    // The clafers
    // ------------------------------------------------------------------
    private void build(Ir.Model tree) {
        // The clafers, so that every name can be found.
        for (Element element : tree.elements()) {
            if (element instanceof ClaferDecl decl) {
                declare(decl, null);
            }
        }
        // Supers, then references and group cards, which depend on the
        // super clafers' ones.
        for (Map.Entry<AstClafer, ClaferDecl> entry : declOf.entrySet()) {
            setSuper(entry.getKey(), entry.getValue());
        }
        Set<AstClafer> done = new HashSet<>();
        for (AstClafer clafer : new ArrayList<>(declOf.keySet())) {
            setInherited(clafer, done, new HashSet<>());
        }
        // The expressions.
        for (Element element : tree.elements()) {
            switch (element) {
                case Ir.Constraint c -> addConstraint(model.getAbstractRoot(), c);
                case Ir.RootBlock r -> r.constraints().forEach(c -> addConstraint(model.getRoot(), c));
                default -> {
                }
            }
        }
        for (Map.Entry<AstClafer, ClaferDecl> entry : declOf.entrySet()) {
            for (Element element : entry.getValue().elements()) {
                if (element instanceof Ir.Constraint c) {
                    addConstraint(entry.getKey(), c);
                }
            }
        }
        for (Ir.Objective objective : tree.objectives()) {
            AstExpr expr = convertTop(objective.exp());
            if (expr instanceof AstSetExpr set) {
                objectives.add(objective.maximize()
                        ? Objective.maximize(set, objective.span())
                        : Objective.minimize(set, objective.span()));
            } else if (expr != null) {
                diagnostics.add(new Diagnostic(objective.span(), "An objective must be a number, not a constraint"));
            }
        }
        for (Ir.Assertion assertion : tree.assertions()) {
            AstExpr expr = convertTop(assertion.exp());
            if (expr instanceof AstBoolExpr bool) {
                assertions.add(new Assertion(bool, assertion.span()));
            } else if (expr != null) {
                diagnostics.add(new Diagnostic(assertion.span(), "An assertion must be a constraint"));
            }
        }
    }

    private void declare(ClaferDecl decl, AstClafer parent) {
        String name = decl.name().text();
        if (clafers.containsKey(name)) {
            diagnostics.add(new Diagnostic(decl.name().span(), "A clafer named " + name + " is already declared"));
            return;
        }
        AstClafer clafer;
        if (decl.isAbstract()) {
            clafer = parent == null ? model.addAbstract(name) : parent.addAbstractChild(name);
            Ir.Card card = decl.card();
            if (!card.isAny()) {
                if (parent == null) {
                    diagnostics.add(new Diagnostic(card.span(),
                            "The multiplicity of the top-level abstract clafer " + name + " is rich"));
                } else {
                    // the number of the instances of its subclafers in each
                    // parent, a constraint of the parent
                    AstSetExpr own = Asts.card(Asts.join(Asts.$this(), clafer));
                    if (card.low() > 0) {
                        parent.addConstraint(Asts.greaterThanEqual(own, Asts.constant(card.low())), card.span());
                    }
                    if (!card.isUnbounded()) {
                        parent.addConstraint(Asts.lessThanEqual(own, Asts.constant(card.high())), card.span());
                    }
                }
            }
        } else {
            AstConcreteClafer concrete = parent == null ? model.addChild(name) : parent.addChild(name);
            concrete.withCard(card(decl.card()));
            clafer = concrete;
        }
        clafer.at(decl.name().span());
        clafers.put(name, clafer);
        declOf.put(clafer, decl);
        for (Element element : decl.elements()) {
            if (element instanceof ClaferDecl child) {
                declare(child, clafer);
            }
        }
    }

    private static Card card(Ir.Card card) {
        return card.isUnbounded() ? new Card(card.low()) : new Card(card.low(), card.high());
    }

    private void setSuper(AstClafer clafer, ClaferDecl decl) {
        if (decl.superName().isEmpty()) {
            return;
        }
        Ir.Name superName = decl.superName().get();
        AstClafer sup = clafers.get(superName.text());
        if (sup == null) {
            diagnostics.add(new Diagnostic(superName.span(), "No clafer named " + superName.text()));
        } else if (!(sup instanceof AstAbstractClafer abstractSuper) || sup.isPrimitive()) {
            diagnostics.add(new Diagnostic(superName.span(), superName.text() + " is not an abstract clafer"));
        } else {
            clafer.extending(abstractSuper);
        }
    }

    /**
     * Sets the reference of a clafer, if it has one written, and its group
     * card where it differs from what it inherits, after its super clafer's.
     */
    private void setInherited(AstClafer clafer, Set<AstClafer> done, Set<AstClafer> visiting) {
        if (done.contains(clafer) || !declOf.containsKey(clafer)) {
            return;
        }
        if (!visiting.add(clafer)) {
            diagnostics.add(new Diagnostic(declOf.get(clafer).name().span(), clafer.getName() + " extends itself"));
            return;
        }
        AstClafer sup = clafer.hasSuperClafer() ? clafer.getSuperClafer() : null;
        if (sup != null) {
            setInherited(sup, done, visiting);
        }
        ClaferDecl decl = declOf.get(clafer);
        // A written reference is the clafer's own, as in Clafer: on a sub
        // clafer it redefines the inherited one, even with the same target.
        if (decl.ref().isPresent()) {
            Ir.RefDecl ref = decl.ref().get();
            Ir.Name targetName = ref.target();
            AstClafer target = clafers.get(targetName.text());
            if (target == null) {
                diagnostics.add(new Diagnostic(targetName.span(), isUnsolvedPrimitive(targetName.text())
                        ? "Choco-solver does not solve " + targetName.text()
                        : "No clafer named " + targetName.text()));
            } else if (ref.isSet()) {
                clafer.refToUnique(target);
            } else {
                clafer.refTo(target);
            }
        }
        Card inheritedGroupCard = sup == null ? null : AstUtil.getInheritedGroupCard(sup);
        Card groupCard = card(decl.groupCard());
        boolean asInherited = inheritedGroupCard == null
                ? groupCard.getLow() == 0 && !groupCard.hasHigh()
                : inheritedGroupCard.equals(groupCard);
        if (!asInherited) {
            clafer.withGroupCard(groupCard);
        }
        visiting.remove(clafer);
        done.add(clafer);
    }

    private void addConstraint(AstClafer context, Ir.Constraint constraint) {
        AstExpr expr = convertTop(constraint.exp());
        if (expr instanceof AstBoolExpr bool) {
            context.addConstraint(bool, constraint.span());
        } else if (expr != null) {
            diagnostics.add(new Diagnostic(constraint.span(), "A constraint must be true or false, not a set or a number"));
        }
    }

    // ------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------
    /**
     * Converts an expression, or reports why not and returns null.
     */
    private AstExpr convertTop(Exp exp) {
        try {
            AstExpr value = convert(exp, false);
            if (!needsDefinedness(exp)) return value;
            AstBoolExpr defined = defined(exp, false);
            if (value instanceof AstBoolExpr predicate) return Asts.and(defined, predicate);
            model.addConstraint(defined, exp.span());
            return value;
        } catch (BuildError e) {
            diagnostics.add(e.diagnostic);
            return null;
        } finally {
            locals.clear();
        }
    }

    private int filteredDepth;

    private static boolean needsDefinedness(Exp exp) {
        if (exp instanceof Ir.FilteredAggregate) return true;
        if (exp instanceof Ir.Call c && c.isLet()) return true;
        return Core.children(exp).stream().anyMatch(n -> n instanceof Exp e && needsDefinedness(e));
    }

    /** Definedness is separate from truth: Boolean connectives cannot erase an unused RHS. */
    private AstBoolExpr defined(Exp exp, boolean operand) {
        if (!operand && !needsDefinedness(exp)) return Asts.equal(Asts.constant(0), Asts.constant(0));
        if (exp instanceof Ir.Call let && let.isLet()) {
            Exp rhs = let.args().get(1);
            AstBoolExpr rhsDefined = defined(rhs, true);
            AstExpr value = convert(rhs, false);
            locals.push(Map.of(((Ir.NameExp) let.args().getFirst()).name(), value));
            try { return Asts.and(rhsDefined, defined(let.args().get(2), operand)); }
            finally { locals.pop(); }
        }
        if (exp instanceof Ir.FilteredAggregate a) {
            AstBoolExpr domainDefined = defined(a.domain(), true);
            AstSetExpr domain = set(a, convert(a.domain(), false));
            AstLocal local = Asts.local(a.local().text());
            locals.push(Map.of(a.local().text(), local));
            filteredDepth++;
            try {
                AstBoolExpr filterDefined = defined(a.filter(), true);
                AstBoolExpr filter = bool(a, convert(a.filter(), false));
                AstBoolExpr bodyDefined = defined(a.body(), true);
                // Compile definedness under the same evaluation guards as values.
                // An implication alone would still compile partial arithmetic in
                // the skipped body and impose its auxiliary bounds on the model.
                AstSetExpr filtersDefined = new AstFilteredAggregate(true, local, domain,
                        Asts.equal(Asts.constant(1), Asts.constant(1)),
                        Asts.ifThenElse(filterDefined, Asts.constant(1), Asts.constant(0)));
                AstSetExpr bodiesDefined = new AstFilteredAggregate(true, local, domain, filter,
                        Asts.ifThenElse(bodyDefined, Asts.constant(1), Asts.constant(0)));
                return Asts.and(domainDefined, Asts.equal(filtersDefined, Asts.constant(1)),
                        Asts.equal(bodiesDefined, Asts.constant(1)));
            } finally { filteredDepth--; locals.pop(); }
        }
        if (exp instanceof Ir.Quantified q) return definedQuantified(q, operand, 0);
        if (exp instanceof Ir.Binary b && lowering.guards.contains(b)) {
            Exp condition = b.operands().getFirst(), body = b.operands().get(1);
            return Asts.and(defined(condition, operand),
                    Asts.implies(bool(condition, convert(condition, false)), defined(body, operand)));
        }
        List<AstBoolExpr> conditions = new ArrayList<>();
        for (Node child : Core.children(exp)) {
            if (child instanceof Exp e) conditions.add(defined(e, operand));
        }
        if (operand && exp instanceof Ir.Binary b
                && Set.of(BinaryOp.DIV, BinaryOp.MOD, BinaryOp.DECIMAL_DIV).contains(b.op())) {
            for (Exp divisor : b.operands().subList(1, b.operands().size())) {
                AstSetExpr value = set(divisor, convert(divisor, false));
                // Arithmetic coerces an integer collection by summing its distinct values.
                conditions.add(Asts.notEqual(Asts.add(value, Asts.constant(0)), Asts.constant(0)));
            }
        }
        return conditions.isEmpty() ? Asts.equal(Asts.constant(0), Asts.constant(0))
                : Asts.and(conditions.toArray(AstBoolExpr[]::new));
    }

    private AstBoolExpr definedQuantified(Ir.Quantified q, boolean operand, int index) {
        if (index == q.decls().size()) return defined(q.body(), operand);
        Ir.Decl d = q.decls().get(index);
        AstBoolExpr domain = defined(d.set(), operand);
        AstSetExpr set = set(d, convert(d.set(), false));
        Map<String, AstExpr> scope = new HashMap<>();
        AstLocal[] names = d.locals().stream().map(n -> Asts.local(n.text())).toArray(AstLocal[]::new);
        for (AstLocal name : names) scope.put(name.getName(), name);
        locals.push(scope);
        try {
            return Asts.and(domain, Asts.all(new AstDecl(d.disjoint(), names, set),
                    definedQuantified(q, operand, index + 1)));
        } finally { locals.pop(); }
    }

    private static BuildError error(Node at, String message) {
        return new BuildError(at.span(), message);
    }

    /**
     * @param relation whether names are child relations, as on the right of
     * a navigation
     */
    private AstExpr convert(Exp exp, boolean relation) {
        return switch (exp) {
            case Ir.This e -> new AstThis();
            case Ir.NameExp e -> name(e, relation);
            case Ir.IntLit e -> {
                if (e.value() < Integer.MIN_VALUE || e.value() > Integer.MAX_VALUE) {
                    throw error(e, "The number " + e.value() + " is too large");
                }
                yield Asts.constant((int) e.value());
            }
            case Ir.DecimalLit e -> new AstDecimalConstant(new BigDecimal(e.text()));
            case Ir.DoubleLit e -> throw error(e, "Choco-solver does not solve double");
            case Ir.BitVecLit e -> throw error(e, "Choco-solver does not solve " + BitVec.typeName(e.width()));
            // The IR retains source syntax; the solver operates on character values.
            case Ir.StringLit e -> new AstStringConstant(org.clafer.frontend.Lexer.unescape(e.text()));
            case Ir.NoClafer e -> noClafer(null);
            case Ir.Join e -> {
                AstSetExpr left = set(e, convert(e.left(), relation));
                if (e.right() instanceof Ir.NameExp n) {
                    yield new AstJoin(left, new AstChildRelation(clafer(n.span(), n.name())));
                }
                yield new AstJoin(left, set(e, convert(e.right(), true)));
            }
            case Ir.Dref e -> new AstJoinRef(set(e, convert(e.left(), relation)));
            case Ir.ParentOf e -> new AstJoinParent(set(e, convert(e.left(), relation)));
            case Ir.Unary e -> unary(e, relation);
            case Ir.Binary e -> binary(e, relation);
            case Ir.IfThenElse e -> {
                AstBoolExpr antecedent = bool(e, convert(e.condition(), relation));
                AstExpr consequent = convert(e.then(), relation);
                AstExpr alternative = convert(e.otherwise(), relation);
                if (consequent instanceof AstBoolExpr c && alternative instanceof AstBoolExpr a) {
                    yield new AstIfThenElse(antecedent, c, a);
                }
                AstSetExpr c = set(e, consequent);
                AstSetExpr a = set(e, alternative);
                yield new AstTernary(antecedent, typedBeside(c, a), typedBeside(a, c));
            }
            case Ir.FilteredAggregate a -> {
                AstSetExpr domain = set(a, convert(a.domain(), false));
                AstLocal local = Asts.local(a.local().text());
                locals.push(Map.of(a.local().text(), local));
                filteredDepth++;
                try {
                    yield new AstFilteredAggregate(a.product(), local, domain,
                            bool(a, convert(a.filter(), false)), set(a, convert(a.body(), false)));
                } finally { filteredDepth--; locals.pop(); }
            }
            case Ir.Quantified e -> quantified(e);
            case Ir.QuantifiedSet e -> {
                AstSetExpr set = set(e, convert(e.set(), false));
                yield switch (e.quantifier()) {
                    case SOME -> Asts.some(set);
                    case NO -> Asts.none(set);
                    case LONE -> Asts.lone(set);
                    case ONE -> Asts.one(set);
                    case ALL -> throw error(e, "Choco-solver has no 'all' without variables");
                };
            }
            case Ir.Call e -> {
                if (lowering.markers.contains(e.function())) yield convert(e.args().getFirst(), relation);
                if (e.isLet()) {
                    AstExpr value = convert(e.args().get(1), relation);
                    locals.push(Map.of(((Ir.NameExp) e.args().getFirst()).name(), value));
                    try { yield convert(e.args().get(2), relation); }
                    finally { locals.pop(); }
                }
                if (BitVec.isIrCall(e.function())) {
                    throw error(e, "Choco-solver does not solve bitvector operation " + e.function());
                }
                AstSetExpr first = set(e, convert(e.args().get(0), false));
                AstSetExpr second = set(e, convert(e.args().get(1), false));
                yield switch (e.function()) {
                    case "concat" -> new AstConcat(first, second);
                    case "prefix" -> new AstPrefix(first, second);
                    default -> new AstSuffix(first, second);
                };
            }
            case Ir.RelationOf e -> {
                AstClafer source = clafer(e.clafer().span(), e.clafer().text());
                if (e.isDref()) {
                    if (source.hasRef()) {
                        yield new AstRefRelation(source.getRef());
                    }
                    org.clafer.ast.AstRef inherited = org.clafer.ast.AstUtil.getInheritedRef(source);
                    if (inherited == null) {
                        throw error(e.clafer(), e.clafer().text() + " has no reference");
                    }
                    yield Asts.domainRestriction(Asts.global(source), new AstRefRelation(inherited));
                }
                if (!(source instanceof AstConcreteClafer concrete)) {
                    throw error(e.clafer(), e.clafer().text() + " is not a concrete clafer");
                }
                yield new AstParentRelation(concrete);
            }
            case Ir.Cast e -> {
                AstSetExpr base = set(e, convert(e.base(), false));
                ProductType type = type(e.type());
                yield e.up() ? new AstUpcast(base, type) : new AstDowncast(base, type);
            }
            case Ir.Connected e -> new AstConnected(set(e, convert(e.nodes(), false)),
                    set(e, convert(e.relation(), false)), e.directed());
            case Ir.ConstantSet e -> {
                ProductType type = type(e.type());
                if (type.arity() != e.rows().size()) {
                    throw error(e, "The constant has " + e.rows().size() + " columns but its type " + type
                            + " has " + type.arity());
                }
                int[][] rows = e.rows().stream().map(r -> r.stream().mapToInt(Integer::intValue).toArray())
                        .toArray(int[][]::new);
                yield new AstConstant(type, rows);
            }
            case Ir.Temporal e -> throw error(e, "Choco-solver does not solve temporal models");
            case Ir.Anchor e -> throw error(e, "Choco-solver does not solve temporal models");
            case Ir.Pattern e -> throw error(e, "Choco-solver does not solve temporal models");
            case Ir.Transition e -> throw error(e, "Choco-solver does not solve temporal models");
        };
    }

    private AstExpr name(Ir.NameExp e, boolean relation) {
        if (!relation) {
            for (Map<String, AstExpr> scope : locals) {
                AstExpr local = scope.get(e.name());
                if (local != null) {
                    return local;
                }
            }
        }
        AstClafer clafer = clafer(e.span(), e.name());
        return relation ? new AstChildRelation(clafer) : new AstGlobal(clafer);
    }

    private AstExpr unary(Ir.Unary e, boolean relation) {
        boolean argRel = relation || e.op() == Ir.UnaryOp.INVERSE
                || e.op() == Ir.UnaryOp.CLOSURE || e.op() == Ir.UnaryOp.REFLEXIVE_CLOSURE;
        AstExpr arg = convert(e.arg(), argRel);
        return switch (e.op()) {
            case NOT -> new AstNot(bool(e, arg));
            case MINUS -> new AstMinus(set(e, arg));
            case CARD -> new AstCard(set(e, arg));
            case SUM -> new AstSum(set(e, arg));
            case PRODUCT -> new AstProduct(set(e, arg));
            // GuardedCore lowers those of the names bound by let
            case SUM_VALUES, PRODUCT_VALUES -> throw error(e, "Cannot take the " + e.op().syntax()
                    + "of this set: it takes references, x.dref, or a name bound by let");
            case MAX -> new AstMax(set(e, arg));
            case MIN -> new AstMin(set(e, arg));
            case LENGTH -> new AstLength(set(e, arg));
            case INVERSE -> new AstInverse(set(e, arg));
            case CLOSURE -> new AstTransitiveClosure(set(e, arg), false);
            case REFLEXIVE_CLOSURE -> new AstTransitiveClosure(set(e, arg), true);
        };
    }

    private AstExpr binary(Ir.Binary e, boolean relation) {
        BinaryOp op = e.op();
        List<AstExpr> operands;
        if (op == BinaryOp.DOMAIN && e.operands().size() == 2) {
            operands = List.of(convert(e.operands().get(0), false), convert(e.operands().get(1), relation));
        } else if (op == BinaryOp.RANGE && e.operands().size() == 2) {
            operands = List.of(convert(e.operands().get(0), relation), convert(e.operands().get(1), false));
        } else {
            operands = e.operands().stream().map(o -> convert(o, relation)).toList();
        }
        if (filteredDepth > 0 && (op == BinaryOp.DIV || op == BinaryOp.MOD)) {
            List<AstExpr> safe = new ArrayList<>(operands);
            for (int i = 1; i < safe.size(); i++) {
                AstSetExpr divisor = Asts.add(set(e, safe.get(i)), Asts.constant(0));
                safe.set(i, new AstTernary(Asts.notEqual(divisor, Asts.constant(0)), divisor, Asts.constant(1)));
            }
            operands = safe;
        }
        if (ArithmOps.containsKey(op)) {
            return new AstArithm(ArithmOps.get(op), operands.stream().map(o -> set(e, o)).toArray(AstSetExpr[]::new));
        }
        if (BoolOps.containsKey(op)) {
            return new AstBoolArithm(BoolOps.get(op), operands.stream().map(o -> bool(e, o)).toArray(AstBoolExpr[]::new));
        }
        if (operands.size() > 2) {
            throw error(e, "Parenthesize: '" + op.syntax() + "' takes two operands");
        }
        AstSetExpr left0 = set(e, operands.get(0));
        AstSetExpr right0 = set(e, operands.get(1));
        AstSetExpr left = typedBeside(left0, right0);
        AstSetExpr right = typedBeside(right0, left0);
        return switch (op) {
            case LT, LE, GT, GE -> new AstCompare(left, CompareOps.get(op), right);
            case EQ -> new AstSetTest(left, AstSetTest.Op.Equal, right);
            case NE -> new AstSetTest(left, AstSetTest.Op.NotEqual, right);
            case IN -> new AstMembership(left, AstMembership.Op.In, right);
            case NOT_IN -> new AstMembership(left, AstMembership.Op.NotIn, right);
            case MOD -> new AstMod(left, right);
            case UNION -> new AstUnion(left, right);
            case DIFF -> new AstDifference(left, right);
            case INTER -> new AstIntersection(left, right);
            case DOMAIN -> new AstDomainRestriction(left, right);
            case RANGE -> new AstRangeRestriction(left, right);
            default -> throw error(e, "Unknown operator " + op.syntax());
        };
    }

    private AstExpr quantified(Ir.Quantified e) {
        AstQuantify.Quantifier quantifier = switch (e.quantifier()) {
            case ALL -> AstQuantify.Quantifier.All;
            case SOME -> AstQuantify.Quantifier.Some;
            case NO -> AstQuantify.Quantifier.None;
            case LONE -> AstQuantify.Quantifier.Lone;
            case ONE -> AstQuantify.Quantifier.One;
        };
        Map<String, AstExpr> scope = new HashMap<>();
        List<AstDecl> decls = new ArrayList<>();
        for (Ir.Decl decl : e.decls()) {
            List<AstLocal> names = decl.locals().stream().map(n -> Asts.local(n.text())).toList();
            // The body of a declaration sees the variables declared before it.
            locals.push(scope);
            AstSetExpr body;
            try {
                body = set(decl, convert(decl.set(), false));
            } finally {
                locals.pop();
            }
            decls.add(new AstDecl(decl.disjoint(), names.toArray(new AstLocal[0]), body));
            for (AstLocal local : names) {
                scope.put(local.getName(), local);
            }
        }
        locals.push(scope);
        try {
            return new AstQuantify(quantifier, decls.toArray(new AstDecl[0]), bool(e, convert(e.body(), false)));
        } finally {
            locals.pop();
        }
    }

    private ProductType type(List<Ir.Name> names) {
        return new ProductType(names.stream().map(n -> clafer(n.span(), n.text())).toArray(AstClafer[]::new));
    }

    private AstClafer clafer(SourceSpan span, String name) {
        AstClafer clafer = clafers.get(name);
        if (clafer == null) {
            throw new BuildError(span, Unsolved.contains(name)
                    ? "Choco-solver does not solve " + name
                    : "No clafer named " + name);
        }
        return clafer;
    }

    private static AstSetExpr set(Node at, AstExpr expr) {
        if (expr instanceof AstSetExpr set) {
            return set;
        }
        throw error(at, "Expected a set or a number, not a constraint");
    }

    private static AstBoolExpr bool(Node at, AstExpr expr) {
        if (expr instanceof AstBoolExpr bool) {
            return bool;
        }
        throw error(at, "Expected a constraint, not a set or a number");
    }

    // ------------------------------------------------------------------
    // noclafer, the empty set
    // ------------------------------------------------------------------
    /**
     * The noclafers built, by identity: each is an empty set of the model's
     * first clafer until a set beside it gives it its type.
     */
    private final Set<AstConstant> noClafers = Collections.newSetFromMap(new IdentityHashMap<>());

    /**
     * Clafer's {@code noclafer}: an empty set of the given clafer, as the
     * Clafer compiler writes it ({@code constant(c0_a)}), or, without one, of
     * the model's first clafer, as for {@code #noclafer}.
     */
    private AstConstant noClafer(AstClafer type) {
        AstClafer t = type != null ? type
                : declOf.keySet().stream().findFirst().orElse(model.getAbstractRoot());
        AstConstant empty = Asts.constant(t);
        noClafers.add(empty);
        return empty;
    }

    /**
     * A noclafer beside another set, e.g., in {@code a ++ noclafer} or
     * {@code if c then a else noclafer}, is an empty set of that set's clafer.
     */
    private AstSetExpr typedBeside(AstSetExpr expr, AstSetExpr other) {
        if (expr instanceof AstConstant c && noClafers.contains(c) && !noClafers.contains(other)) {
            AstClafer type = claferOf(other);
            if (type != null) {
                return noClafer(type);
            }
        }
        return expr;
    }

    /**
     * The clafer whose instances a set is of, as far as the expression shows
     * it, or null.
     */
    private static AstClafer claferOf(AstSetExpr expr) {
        return switch (expr) {
            case AstGlobal e -> e.type();
            case AstJoin e when e.right() instanceof AstChildRelation r -> r.childType();
            case AstJoinRef e -> {
                AstClafer c = claferOf(e.deref());
                AstRef ref = c == null ? null : AstUtil.getInheritedRef(c);
                yield ref == null ? null : ref.getTargetType();
            }
            case AstJoinParent e -> {
                AstClafer c = claferOf(e.children());
                yield c == null || !c.hasParent() ? null : c.getParent();
            }
            case AstConstant e -> e.type().arity() == 1 ? e.type().get(0) : null;
            case AstUnion e -> firstNonNull(claferOf(e.left()), claferOf(e.right()));
            case AstIntersection e -> firstNonNull(claferOf(e.right()), claferOf(e.left()));
            case AstDifference e -> claferOf(e.left());
            case AstTernary e -> firstNonNull(claferOf(e.consequent()), claferOf(e.alternative()));
            default -> null;
        };
    }

    private static AstClafer firstNonNull(AstClafer a, AstClafer b) {
        return a != null ? a : b;
    }
}
