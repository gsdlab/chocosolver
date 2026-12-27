package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.*;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Supplier;
import org.clafer.frontend.BitVec;
import org.clafer.frontend.Core;
import org.clafer.frontend.Lexer;
import org.clafer.frontend.SourceSpan;
import static org.clafer.frontend.Ir.*;
import org.clafer.frontend.Ir.Quantifier;
import org.clafer.frontend.Ir.Pattern;
import static org.clafer.z3.SlotAllocator.Kind.*;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;
import org.clafer.z3.NumericEncoding.Scalar;
import org.clafer.z3.StaticConstantAnalysis.ConstantValue;
import org.clafer.z3.StaticConstantAnalysis.FixedRef;

/** Finite guarded tuples. All binders and closure steps expand to quantifier-free formulas. */
@SuppressWarnings({"rawtypes", "unchecked"})
final class ExpressionEncoder {
    record Type(Kind kind, String objectType, int bitWidth) {
        Type(Kind kind, String objectType) { this(kind, objectType, 0); }
    }
    record Term(BoolExpr active, List<Expr<?>> tuple) {
        Term(BoolExpr active, Expr<?> value) { this(active, List.of(value)); }
        Expr<?> value() {
            if (tuple.size() != 1) throw new IllegalArgumentException("Expected a unary collection");
            return tuple.getFirst();
        }
    }
    record Value(List<Type> types, List<Term> terms, BoolExpr defined) {
        Value(Kind kind, List<Term> terms, BoolExpr defined, String objectType) {
            this(List.of(new Type(kind, objectType, 0)), terms, defined);
        }
        Value(Kind kind, int bitWidth, List<Term> terms, BoolExpr defined) {
            this(List.of(new Type(kind, null, bitWidth)), terms, defined);
        }
        Kind kind() { return types.getLast().kind(); }
        String objectType() { return types.getLast().objectType(); }
        int bitWidth() { return types.getLast().bitWidth(); }
    }
    record Environment(Slot self, Map<String, Value> locals) {}
    final Context ctx;
    final SlotAllocator slots;
    final NumericEncoding numbers;
    private final GuardedLowering lowering;
    private final Map<Value, SourceSpan> sourceSpans = new IdentityHashMap<>();
    private final Set<String> extractions = new LinkedHashSet<>();

    private final Map<BoolExpr, ReferenceSetEquality.Rewrite> searchEqualities = new LinkedHashMap<>();
    private final Set<Value> intersections = Collections.newSetFromMap(new IdentityHashMap<>());
    private ReferenceSetEquality referenceSets;
    private boolean collectingSearchEqualities;
    final FiniteSetEncoding finiteSets;

    private enum Polarity {
        POSITIVE, NEGATIVE, MIXED;
        Polarity flip() { return this == POSITIVE ? NEGATIVE : this == NEGATIVE ? POSITIVE : MIXED; }
    }
    private enum TriBool { TRUE, FALSE, UNKNOWN }
    private record StaticResult(TriBool value, boolean strengthened) {
        static final StaticResult UNKNOWN = new StaticResult(TriBool.UNKNOWN, false);
    }
    private record SlotAccess(Slot slot, boolean guaranteedLive, boolean usedFact) {}
    private record StaticSingleton(ConstantValue value, boolean nonEmpty, boolean usedFact) {}

    private final StaticConstantAnalysis analysis;
    private final IntNum[] slotIdExprs;
    private final Map<Expr<?>, Slot> slotByExpr = new IdentityHashMap<>();
    private final Map<List<Term>, Map<Expr<?>, List<Term>>> relationIndices = new IdentityHashMap<>();
    private Constraint currentConstraint;
    private boolean allowFixedRefPruning = true;
    private boolean usedNonWeakeningPruning;
    private Polarity currentPolarity = Polarity.POSITIVE;
    private final List<Slot> knownAlive = new ArrayList<>();
    /** Slots whose {@code alive()} is directly assumed by the constraint guard or enclosing quantifier binder. */
    private final List<Slot> directlyAlive = new ArrayList<>();
    private Map<Exp, Boolean> alwaysDefinedCache = new IdentityHashMap<>();

    void attachDefinitions(Consumer<BoolExpr> definitions) {
        finiteSets.attachDefinitions(definitions);
    }
    void finishSearch(Solver enumeration) {
        intersections.clear();
        finiteSets.finishSearch(enumeration);
    }
    void analyzeStaticConstants(org.clafer.frontend.Ir.Model model) {
        if (temporal == null) analysis.analyzeModel(model);
    }
    void beginConstraint() { beginConstraint(null, slots.root); }
    void beginConstraint(Constraint constraint, Slot self) {
        sourceSpans.clear(); extractions.clear(); searchEqualities.clear();
        intersections.clear();
        finiteSets.beginConstraint();
        collectingSearchEqualities = true;
        currentConstraint = constraint;
        usedNonWeakeningPruning = false;
        currentPolarity = Polarity.POSITIVE;
        knownAlive.clear();
        directlyAlive.clear();
        if (self != null) {
            directlyAlive.add(self);
            if (!analysis.alwaysAlive(self)) knownAlive.add(self);
        }
        alwaysDefinedCache = new IdentityHashMap<>();
    }
    boolean usedNonWeakeningPruning() { return usedNonWeakeningPruning; }
    Value evaluateWithoutFixedRefPruning(Exp exp, Environment env) {
        boolean prevAllow = allowFixedRefPruning;
        boolean prevCollect = collectingSearchEqualities;
        Constraint prevConstraint = currentConstraint;
        Polarity prevPolarity = currentPolarity;
        boolean prevUsed = usedNonWeakeningPruning;
        List<Slot> prevAlive = new ArrayList<>(knownAlive);
        List<Slot> prevDirect = new ArrayList<>(directlyAlive);
        Map<Exp, Boolean> prevCache = alwaysDefinedCache;
        try {
            allowFixedRefPruning = false;
            collectingSearchEqualities = false;
            currentConstraint = null;
            currentPolarity = Polarity.POSITIVE;
            usedNonWeakeningPruning = false;
            knownAlive.clear();
            directlyAlive.clear();
            alwaysDefinedCache = new IdentityHashMap<>();
            return evaluate(exp, env);
        } finally {
            allowFixedRefPruning = prevAllow;
            collectingSearchEqualities = prevCollect;
            currentConstraint = prevConstraint;
            currentPolarity = prevPolarity;
            usedNonWeakeningPruning = prevUsed;
            knownAlive.clear();
            knownAlive.addAll(prevAlive);
            directlyAlive.clear();
            directlyAlive.addAll(prevDirect);
            alwaysDefinedCache = prevCache;
        }
    }
    BoolExpr searchConstraint(Value value, BoolExpr guard) {
        collectingSearchEqualities = false;
        currentConstraint = null;
        knownAlive.clear();
        directlyAlive.clear();
        alwaysDefinedCache = new IdentityHashMap<>();
        BoolExpr body = truth(value);
        finiteSets.recordSearchConstraint(guard, body);
        BoolExpr original = guard.isTrue() ? body : ctx.mkImplies(guard, body);
        BoolExpr result = original;
        if (!searchEqualities.isEmpty()) {
            List<BoolExpr> clauses = new ArrayList<>();
            for (var equality : searchEqualities.entrySet())
                clauses.addAll(referenceSets.assignments(original, equality.getKey(), equality.getValue()));
            clauses.add((BoolExpr) original.substitute(searchEqualities.keySet().toArray(Expr<?>[]::new),
                    searchEqualities.values().stream().map(ReferenceSetEquality.Rewrite::equality).toArray(Expr<?>[]::new)));
            searchEqualities.clear();
            result = ctx.mkAnd(clauses.toArray(BoolExpr[]::new));
        }
        if (finiteSets.hasSearchRewrites()) result = finiteSets.applySearchRewrites(result);
        finiteSets.recordSearchOrdering(guard, result);
        return result;
    }
    String definednessDescription() {
        return "definedness of constraint" + (extractions.isEmpty() ? "" : "; " + String.join("; ", extractions)
                + ". Implication and if do not suppress undefined operands. For an optional feature, attach"
                + " the constraint inside that feature so it is inactive when the feature is absent.");
    }
    interface TemporalEvaluation { Value evaluate(Exp exp, Environment env); }
    private final TemporalEvaluation temporal;
    private final Map<Type, List<Slot>> pools = new HashMap<>();
    private final Map<Type, Value> references = new HashMap<>();
    private final Map<Type, Value> parents = new HashMap<>();
    private final Map<String, Value> children = new HashMap<>();
    private final Map<String, List<Term>> extentTerms = new HashMap<>();
    private final Map<ClaferDecl, Map<ClaferDecl, Boolean>> parentsInExtentCache = new IdentityHashMap<>();
    private final Map<Slot, Map<ClaferDecl, List<Slot>>> childrenByDecl = new IdentityHashMap<>();
    private Set<BoolExpr> mandatoryAlives;

    private Set<BoolExpr> mandatoryAlives() {
        if (mandatoryAlives != null) return mandatoryAlives;
        Set<BoolExpr> out = new HashSet<>();
        for (Slot s : slots.slots) {
            boolean mandatory = true;
            for (Slot cur = s; cur != slots.root; cur = cur.parent()) {
                ClaferDecl d = cur.declaration();
                if (d.isAbstract() || d.card().low() < 1) { mandatory = false; break; }
                long localCount = slots.childrenOf(cur.parent()).stream()
                        .filter(sib -> sib.declaration() == d).count();
                if (d.card().low() < localCount) { mandatory = false; break; }
            }
            if (mandatory) out.add(s.alive());
        }
        mandatoryAlives = out;
        return out;
    }

    ExpressionEncoder(Context ctx, SlotAllocator slots, NumericEncoding numbers, GuardedLowering lowering) {
        this(ctx, slots, numbers, lowering, null);
    }

    ExpressionEncoder(Context ctx, SlotAllocator slots, NumericEncoding numbers, GuardedLowering lowering, TemporalEvaluation temporal) {
        this.ctx = ctx; this.slots = slots; this.numbers = numbers; this.lowering = lowering; this.temporal = temporal;
        this.finiteSets = new FiniteSetEncoding(ctx, slots, this);
        this.slotIdExprs = new IntNum[slots.slots.size() + 1];
        this.slotIdExprs[0] = ctx.mkInt(0);
        this.slotByExpr.put(this.slotIdExprs[0], slots.root);
        for (Slot s : slots.slots) {
            IntNum idExpr = ctx.mkInt(s.id());
            this.slotIdExprs[s.id()] = idExpr;
            this.slotByExpr.put(idExpr, s);
        }
        this.analysis = new StaticConstantAnalysis(slots, numbers, lowering);
    }

    private IntNum slotIdExpr(Slot slot) { return slotIdExprs[slot.id()]; }
    private Slot slotOf(Expr<?> expr) {
        Slot fast = slotByExpr.get(expr);
        if (fast != null) return fast;
        if (expr instanceof IntNum num) {
            BigInteger bi = num.getBigInteger();
            if (bi.signum() >= 0 && bi.bitLength() <= 31) {
                int id = bi.intValue();
                if (id == 0) return slots.root;
                if (id <= slots.slots.size()) return slots.slots.get(id - 1);
            }
        }
        return null;
    }
    private IntNum canonicalSlotExpr(IntNum num) {
        if (slotByExpr.containsKey(num)) return num;
        BigInteger bi = num.getBigInteger();
        if (bi.signum() < 0 || bi.bitLength() > 31) return null;
        int id = bi.intValue();
        return id < slotIdExprs.length ? slotIdExprs[id] : null;
    }

    /** Lazily re-encode with no structural domain assumptions or shared finite-set caches. */
    Supplier<Value> coreValue(Exp exp, Environment env) {
        return new Supplier<>() {
            private Value value;
            @Override public Value get() {
                if (value == null) {
                    ExpressionEncoder encoder = new ExpressionEncoder(ctx, slots, numbers, lowering);
                    encoder.allowFixedRefPruning = false;
                    encoder.finiteSets.disableReferenceDomains();
                    value = encoder.evaluate(exp, env);
                }
                return value;
            }
        };
    }

    Value single(Kind kind, Expr<?> value, BoolExpr defined) {
        return single(kind, value instanceof BitVecExpr bv ? bv.getSortSize() : 0, value, defined);
    }
    Value single(Kind kind, int bitWidth, Expr<?> value, BoolExpr defined) {
        return new Value(kind, bitWidth, List.of(new Term(ctx.mkTrue(), value)), defined);
    }
    Value bool(BoolExpr truth, BoolExpr defined) { return single(BOOLEAN, truth, defined); }
    BoolExpr truth(Value value) {
        if (value.kind() != BOOLEAN) throw new IllegalArgumentException("Expected a Boolean expression");
        return (BoolExpr) value.terms().getFirst().value();
    }
    BoolExpr and2(BoolExpr a, BoolExpr b) {
        if (a.isFalse() || b.isFalse()) return ctx.mkFalse();
        if (a.isTrue()) return b;
        if (b.isTrue()) return a;
        if (a.equals(b)) return a;
        return ctx.mkAnd(a, b);
    }
    BoolExpr or2(BoolExpr a, BoolExpr b) {
        if (a.isTrue() || b.isTrue()) return ctx.mkTrue();
        if (a.isFalse()) return b;
        if (b.isFalse()) return a;
        if (a.equals(b)) return a;
        return ctx.mkOr(a, b);
    }
    BoolExpr not1(BoolExpr a) {
        if (a.isTrue()) return ctx.mkFalse();
        if (a.isFalse()) return ctx.mkTrue();
        return ctx.mkNot(a);
    }
    BoolExpr all(List<BoolExpr> clauses) {
        List<BoolExpr> filtered = null;
        BoolExpr single = null;
        for (BoolExpr c : clauses) {
            if (c.isFalse()) return ctx.mkFalse();
            if (c.isTrue()) continue;
            if (single == null) single = c;
            else {
                if (filtered == null) { filtered = new ArrayList<>(clauses.size()); filtered.add(single); }
                filtered.add(c);
            }
        }
        if (filtered != null) return ctx.mkAnd(filtered.toArray(BoolExpr[]::new));
        return single == null ? ctx.mkTrue() : single;
    }
    BoolExpr any(List<BoolExpr> clauses) {
        List<BoolExpr> filtered = null;
        BoolExpr single = null;
        for (BoolExpr c : clauses) {
            if (c.isTrue()) return ctx.mkTrue();
            if (c.isFalse()) continue;
            if (single == null) single = c;
            else {
                if (filtered == null) { filtered = new ArrayList<>(clauses.size()); filtered.add(single); }
                filtered.add(c);
            }
        }
        if (filtered != null) return ctx.mkOr(filtered.toArray(BoolExpr[]::new));
        return single == null ? ctx.mkFalse() : single;
    }
    private Type objectType(String uid) { return new Type(OBJECT, uid); }
    private Value empty(Type type) { return new Value(List.of(type), List.of(), ctx.mkTrue()); }

    List<Slot> pool(Type type) {
        return pools.computeIfAbsent(type, this::buildPool);
    }
    private List<Slot> buildPool(Type type) {
        if (type.kind() != OBJECT) throw new IllegalArgumentException("Expected an object type");
        if (type.objectType() == null || type.objectType().isEmpty()) return slots.slots;
        if (type.objectType().indexOf('|') < 0) {
            if (type.objectType().equals("root")) return List.of(slots.root);
            ClaferDecl d = slots.declarations.get(type.objectType());
            return d == null ? List.of() : slots.extent(d);
        }
        Set<String> names = new HashSet<>(List.of(type.objectType().split("\\|")));
        List<Slot> out = new ArrayList<>();
        Set<Integer> seen = new HashSet<>();
        if (names.contains("root") && seen.add(0)) out.add(slots.root);
        for (String name : names) {
            ClaferDecl d = slots.declarations.get(name);
            if (d != null) for (Slot s : slots.extent(d)) if (seen.add(s.id())) out.add(s);
        }
        out.sort(Comparator.comparingInt(Slot::id));
        return out;
    }
    private Type common(Type a, Type b) {
        Kind kind = numbers.common(a.kind(), b.kind());
        if (kind == BITVEC) {
            if (a.bitWidth() != b.bitWidth())
                throw new IllegalArgumentException("Incompatible bitvector widths: bv" + a.bitWidth() + " and bv" + b.bitWidth());
            return new Type(BITVEC, null, a.bitWidth());
        }
        if (kind != OBJECT) return new Type(kind, null);
        if (a.objectType() == null) return b;
        if (b.objectType() == null) return a;
        Set<String> names = new TreeSet<>(List.of(a.objectType().split("\\|")));
        names.addAll(List.of(b.objectType().split("\\|")));
        return objectType(String.join("|", names));
    }
    private List<Type> common(Value a, Value b) {
        if (a.terms().isEmpty() && a.objectType() == null && a.kind() == OBJECT) return b.types();
        if (b.terms().isEmpty() && b.objectType() == null && b.kind() == OBJECT) return a.types();
        if (a.types().size() != b.types().size()) throw new IllegalArgumentException("Different relation arities");
        List<Type> types = new ArrayList<>();
        for (int i = 0; i < a.types().size(); i++) types.add(common(a.types().get(i), b.types().get(i)));
        return types;
    }

    private Value identity(Slot slot) {
        Value observed = object(slot);
        return new Value(observed.types(), List.of(new Term(ctx.mkTrue(), slotIdExpr(slot))), ctx.mkTrue());
    }
    Value object(Slot slot) {
        return new Value(OBJECT, List.of(new Term(slot.alive(), slotIdExpr(slot))), ctx.mkTrue(),
                slot == slots.root ? "root" : slot.declaration().name().text());
    }
    Value evaluate(Exp exp, Environment env) { return evaluate(exp, env, false); }
    private Value evaluate(Exp exp, Environment env, boolean relation) {
        EncodingBudget.check();
        if (temporal != null && TemporalFormula.formula(exp)) return temporal.evaluate(exp, env);
        return evaluateLocal(exp, env, relation);
    }
    private Value evaluateWithPolarity(Exp exp, Environment env, boolean relation, Polarity polarity) {
        Polarity prev = currentPolarity;
        currentPolarity = polarity;
        try { return evaluate(exp, env, relation); }
        finally { currentPolarity = prev; }
    }
    Value evaluateLocal(Exp exp, Environment env, boolean relation) {
        Value evaluated = switch (exp) {
            case This e -> object(env.self());
            case NameExp e -> {
                if (env.locals().containsKey(e.name())) yield env.locals().get(e.name());
                if (e.name().equals("root")) yield object(slots.root);
                ClaferDecl d = slots.declarations.get(e.name());
                if (d == null) throw new UnsupportedModel(e.span(), "name " + e.name());
                if (relation) yield childRelation(d);
                yield extentValue(d);
            }
            case IntLit e -> single(INTEGER, ctx.mkInt(e.value()), ctx.mkTrue());
            case BitVecLit e -> single(BITVEC, e.width(), ctx.mkBV(e.value().toString(), e.width()), ctx.mkTrue());
            case DecimalLit e -> single(DECIMAL, ctx.mkInt(new BigDecimal(e.text())
                    .movePointRight(numbers.digits).toBigIntegerExact().toString()), ctx.mkTrue());
            case DoubleLit e -> single(DOUBLE, ctx.mkFP(Double.parseDouble(e.text()), ctx.mkFPSort64()), ctx.mkTrue());
            case StringLit e -> single(STRING, stringLiteral(ctx, Lexer.unescape(e.text())), ctx.mkTrue());
            case NoClafer e -> empty(objectType(null));
            case Join e -> evaluateJoin(e, env, relation);
            case Dref e -> dereference(evaluateWithPolarity(e.left(), env, relation, Polarity.MIXED), e);
            case ParentOf e -> evaluateParentOf(e, env, relation);
            case Unary e -> unary(e, env, relation);
            case Binary e -> evaluateBinary(e, env, relation);
            case IfThenElse e -> conditional(e, env, relation);
            case FilteredAggregate a -> filteredAggregate(a, env);
            case Quantified e -> quantified(e, env);
            case QuantifiedSet e -> {
                if (e.set() instanceof Binary inter && inter.op() == BinaryOp.INTER && inter.operands().size() == 2) {
                    Value fast = tryQuantifiedIntersection(e.quantifier(), inter, env);
                    if (fast != null) yield fast;
                }
                Value set = evaluateWithPolarity(e.set(), env, false, Polarity.MIXED);
                yield bool(setQuantifierTest(e.quantifier(), set), set.defined());
            }
            case Call e -> e.isLet() ? let(e, env, bound -> evaluate(e.args().get(2), bound, relation))
                    : lowering.markers.contains(e.function()) ? evaluate(e.args().getFirst(), env) : call(e, env);
            case Cast e -> cast(e, env);
            case RelationOf e -> e.isDref() ? refRelation(objectType(e.clafer().text()), e)
                    : aliveParentRelation(objectType(e.clafer().text()));
            case Connected e -> connected(e, env);
            case ConstantSet e -> constant(e);
            case Temporal e -> throw new UnsupportedModel(e.span(), "temporal operators in a static evaluation");
            case Anchor e -> throw new IllegalStateException("Unlowered anchor");
            case Pattern e -> throw new IllegalStateException("Unlowered pattern");
            case Transition e -> throw new IllegalStateException("Unlowered transition");
        };
        sourceSpans.putIfAbsent(evaluated, exp.span());
        return evaluated;
    }

    private Value evaluateBinary(Binary e, Environment env, boolean relation) {
        Polarity saved = currentPolarity;
        if (e.operands().size() == 2 && !relation) {
            Value cardCmp = tryCompareCardinality(e, env);
            if (cardCmp != null) return cardCmp;
        }
        if (temporal == null && !relation && allowFixedRefPruning) {
            if (e.op() == BinaryOp.IMPLIES && e.operands().size() == 2) {
                Exp lhsExp = e.operands().get(0), rhsExp = e.operands().get(1);
                StaticResult lhsStatic = staticTruth(lhsExp, env, saved.flip(), null);
                if (lhsStatic.value() == TriBool.FALSE && isAlwaysDefined(rhsExp, env, null)) {
                    if (lhsStatic.strengthened()) usedNonWeakeningPruning = true;
                    return bool(ctx.mkTrue(), ctx.mkTrue());
                }
                Value lhs = evaluateWithPolarity(lhsExp, env, false, saved.flip());
                if (truth(lhs).isFalse() && isAlwaysDefined(rhsExp, env, null))
                    return bool(ctx.mkTrue(), lhs.defined());
                boolean wasDefining = finiteSets.isDefining();
                if (finiteSets.isKnownFalseInSearch(truth(lhs))) finiteSets.setDefining(false);
                Value rhs;
                try { rhs = evaluateWithPolarity(rhsExp, env, false, saved); }
                finally { finiteSets.setDefining(wasDefining); }
                return binary(BinaryOp.IMPLIES, lhs, rhs, e);
            }
            if (e.op() == BinaryOp.AND) {
                List<Exp> ops = e.operands();
                for (int i = 0; i < ops.size(); i++) {
                    StaticResult part = staticTruth(ops.get(i), env, saved, null);
                    if (part.value() == TriBool.FALSE && allOthersAlwaysDefined(ops, i, env, null)) {
                        if (part.strengthened()) usedNonWeakeningPruning = true;
                        return bool(ctx.mkFalse(), ctx.mkTrue());
                    }
                }
                Value result = evaluateWithPolarity(ops.getFirst(), env, false, saved);
                for (int i = 1; i < ops.size(); i++) {
                    if (truth(result).isFalse() && allRemainingAlwaysDefined(ops, i, env, null))
                        return bool(ctx.mkFalse(), result.defined());
                    result = binary(BinaryOp.AND, result, evaluateWithPolarity(ops.get(i), env, false, saved), e);
                }
                return result;
            }
            if (e.op() == BinaryOp.OR) {
                List<Exp> ops = e.operands();
                for (int i = 0; i < ops.size(); i++) {
                    StaticResult part = staticTruth(ops.get(i), env, saved, null);
                    if (part.value() == TriBool.TRUE && allOthersAlwaysDefined(ops, i, env, null)) {
                        if (part.strengthened()) usedNonWeakeningPruning = true;
                        return bool(ctx.mkTrue(), ctx.mkTrue());
                    }
                }
                Value result = evaluateWithPolarity(ops.getFirst(), env, false, saved);
                for (int i = 1; i < ops.size(); i++) {
                    if (truth(result).isTrue() && allRemainingAlwaysDefined(ops, i, env, null))
                        return bool(ctx.mkTrue(), result.defined());
                    result = binary(BinaryOp.OR, result, evaluateWithPolarity(ops.get(i), env, false, saved), e);
                }
                return result;
            }
        }
        if (e.op() == BinaryOp.IMPLIES && e.operands().size() == 2) {
            Value lhs = evaluateWithPolarity(e.operands().get(0), env, relation, saved.flip());
            boolean wasDefining = finiteSets.isDefining();
            if (finiteSets.isKnownFalseInSearch(truth(lhs))) finiteSets.setDefining(false);
            Value rhs;
            try { rhs = evaluateWithPolarity(e.operands().get(1), env, relation, saved); }
            finally { finiteSets.setDefining(wasDefining); }
            return binary(BinaryOp.IMPLIES, lhs, rhs, e);
        }
        if (e.op() == BinaryOp.DOMAIN && e.operands().size() == 2) {
            return binary(BinaryOp.DOMAIN,
                    evaluateWithPolarity(e.operands().get(0), env, false, Polarity.MIXED),
                    evaluateWithPolarity(e.operands().get(1), env, relation, Polarity.MIXED), e);
        }
        if (e.op() == BinaryOp.RANGE && e.operands().size() == 2) {
            return binary(BinaryOp.RANGE,
                    evaluateWithPolarity(e.operands().get(0), env, relation, Polarity.MIXED),
                    evaluateWithPolarity(e.operands().get(1), env, false, Polarity.MIXED), e);
        }
        Polarity childPolarity = (e.op() == BinaryOp.AND || e.op() == BinaryOp.OR) ? saved : Polarity.MIXED;
        Value result = evaluateWithPolarity(e.operands().getFirst(), env, relation,
                e.op() == BinaryOp.IMPLIES ? saved.flip() : childPolarity);
        for (int i = 1; i < e.operands().size(); i++)
            result = binary(e.op(), result, evaluateWithPolarity(e.operands().get(i), env, relation,
                    e.op() == BinaryOp.IMPLIES ? saved : childPolarity), e);
        return result;
    }

    private Value indexRelation(Value value) {
        if (value.terms().size() > 1) {
            Map<Expr<?>, List<Term>> index = new IdentityHashMap<>();
            for (Term t : value.terms())
                index.computeIfAbsent(t.tuple().getFirst(), k -> new ArrayList<>(1)).add(t);
            relationIndices.put(value.terms(), index);
        }
        return value;
    }

    private List<Term> extentTerms(ClaferDecl d) {
        return extentTerms.computeIfAbsent(d.name().text(), uid ->
                slots.extent(d).stream().map(s -> new Term(s.alive(), slotIdExpr(s))).toList());
    }
    private Value extentValue(ClaferDecl d) {
        return new Value(List.of(objectType(d.name().text())), extentTerms(d), ctx.mkTrue());
    }
    private boolean allParentsInExtent(ClaferDecl child, ClaferDecl parentDecl) {
        Map<ClaferDecl, Boolean> byParent = parentsInExtentCache.computeIfAbsent(child, k -> new IdentityHashMap<>());
        Boolean cached = byParent.get(parentDecl);
        if (cached != null) return cached;
        boolean ok = true;
        for (Slot s : slots.extent(child)) {
            if (s.parent() == slots.root || !slots.isA(s.parent().declaration(), parentDecl)) {
                ok = false;
                break;
            }
        }
        byParent.put(parentDecl, ok);
        return ok;
    }
    private boolean allParentsEqual(ClaferDecl child, Slot self) {
        for (Slot s : slots.extent(child)) if (s.parent() != self) return false;
        return true;
    }
    private List<Slot> childrenOfDecl(Slot parent, ClaferDecl childDecl) {
        return childrenByDecl.computeIfAbsent(parent, k -> new IdentityHashMap<>())
                .computeIfAbsent(childDecl, d -> {
                    List<Slot> matched = null;
                    for (Slot ch : slots.childrenOf(parent)) {
                        if (slots.isA(ch.declaration(), d)) {
                            if (matched == null) matched = new ArrayList<>(1);
                            matched.add(ch);
                        }
                    }
                    return matched == null ? List.of() : List.copyOf(matched);
                });
    }
    private ClaferDecl fullExtentTarget(Exp exp, Environment env) {
        if (exp instanceof NameExp n && !env.locals().containsKey(n.name()) && !n.name().equals("root"))
            return slots.declarations.get(n.name());
        if (exp instanceof Join j && j.right() instanceof NameExp rn && !env.locals().containsKey(rn.name())) {
            ClaferDecl c = slots.declarations.get(rn.name());
            if (c == null) return null;
            ClaferDecl leftDecl = fullExtentTarget(j.left(), env);
            if (leftDecl != null && allParentsInExtent(c, leftDecl)) return c;
            if (j.left() instanceof This && allParentsEqual(c, env.self())) return c;
        }
        return null;
    }
    private record DirectSlots(List<Slot> slots, boolean elidedParentAlive) {}
    private DirectSlots resolveDirectSlots(Exp exp, Environment env) {
        return switch (exp) {
            case This ignored -> new DirectSlots(List.of(env.self()), temporal == null && !env.self().alive().isTrue());
            case NameExp n -> {
                if (env.locals().containsKey(n.name())) {
                    Value v = env.locals().get(n.name());
                    if (v.types().size() != 1 || v.kind() != OBJECT || !v.defined().isTrue() || v.terms().size() != 1)
                        yield null;
                    Term t = v.terms().getFirst();
                    Slot s = slotOf(t.value());
                    if (s == null) yield null;
                    if (t.active().isTrue()) yield new DirectSlots(List.of(s), false);
                    if (t.active().equals(s.alive())) yield new DirectSlots(List.of(s), true);
                    yield null;
                }
                if (n.name().equals("root")) yield new DirectSlots(List.of(slots.root), false);
                ClaferDecl d = slots.declarations.get(n.name());
                yield d == null ? null : new DirectSlots(slots.extent(d), true);
            }
            case ParentOf p -> {
                if (temporal != null && p.left() instanceof This) {
                    yield env.self() == slots.root
                            ? new DirectSlots(List.of(), false)
                            : new DirectSlots(List.of(env.self().parent()), true);
                }
                yield null;
            }
            case Join j -> {
                if (!(j.right() instanceof NameExp rn) || env.locals().containsKey(rn.name())) yield null;
                ClaferDecl c = slots.declarations.get(rn.name());
                if (c == null) yield null;
                if (fullExtentTarget(j, env) == c) yield new DirectSlots(slots.extent(c), true);
                DirectSlots left = resolveDirectSlots(j.left(), env);
                if (left == null) yield null;
                if (left.slots().isEmpty()) yield new DirectSlots(List.of(), true);
                if (left.slots().size() == 1)
                    yield new DirectSlots(childrenOfDecl(left.slots().getFirst(), c), true);
                List<Slot> out = new ArrayList<>();
                for (Slot p : left.slots()) out.addAll(childrenOfDecl(p, c));
                yield new DirectSlots(out, true);
            }
            default -> null;
        };
    }
    /**
     * Direct slot-level navigation for unary child joins {@code left.child}: collapses global
     * declaring-parent chains ({@code a.b.d.e -> extent(e)}) and avoids building intermediate
     * relation tables and redundant {@code parent.alive() && child.alive()} conjunctions when
     * structural parent presence implies parent liveness. Static unsat cores re-encode lazily
     * with {@code allowFixedRefPruning = false} to retain exact parent-presence provenance.
     */
    private Value evaluateJoin(Join e, Environment env, boolean relation) {
        if (!relation && e.right() instanceof NameExp rn && !env.locals().containsKey(rn.name())) {
            ClaferDecl child = slots.declarations.get(rn.name());
            if (child != null) {
                if (allowFixedRefPruning && fullExtentTarget(e, env) == child) {
                    boolean elided = !(e.left() instanceof This && (temporal != null || env.self().alive().isTrue()));
                    if (elided && temporal == null) usedNonWeakeningPruning = true;
                    return extentValue(child);
                }
                DirectSlots left = resolveDirectSlots(e.left(), env);
                if (left != null && (!left.elidedParentAlive() || allowFixedRefPruning)) {
                    if (left.elidedParentAlive() && temporal == null) usedNonWeakeningPruning = true;
                    List<Slot> targetSlots;
                    if (left.slots().isEmpty()) targetSlots = List.of();
                    else if (left.slots().size() == 1) targetSlots = childrenOfDecl(left.slots().getFirst(), child);
                    else {
                        targetSlots = new ArrayList<>();
                        for (Slot p : left.slots()) targetSlots.addAll(childrenOfDecl(p, child));
                    }
                    List<Term> terms = new ArrayList<>(targetSlots.size());
                    for (Slot s : targetSlots) terms.add(new Term(s.alive(), slotIdExpr(s)));
                    return new Value(List.of(objectType(child.name().text())), terms, ctx.mkTrue());
                }
            }
        }
        return compose(temporal != null && e.left() instanceof This ? identity(env.self())
                : evaluateWithPolarity(e.left(), env, relation, Polarity.MIXED),
                evaluateWithPolarity(e.right(), env, true, Polarity.MIXED));
    }
    private Value evaluateParentOf(ParentOf e, Environment env, boolean relation) {
        if (!relation && e.left() instanceof This) {
            if (env.self() == slots.root) return empty(objectType("root"));
            Slot p = env.self().parent();
            BoolExpr active = temporal != null ? p.alive() : env.self().alive();
            Type parentType = objectType(p == slots.root ? "root" : p.declaration().name().text());
            return new Value(List.of(parentType), List.of(new Term(active, slotIdExpr(p))), ctx.mkTrue());
        }
        return parent(temporal != null && e.left() instanceof This ? identity(env.self())
                : evaluateWithPolarity(e.left(), env, relation, Polarity.MIXED));
    }

    private Value childRelation(ClaferDecl child) {
        return children.computeIfAbsent(child.name().text(), uid -> indexRelation(buildChildRelation(child)));
    }
    private Value buildChildRelation(ClaferDecl child) {
        List<Term> terms = new ArrayList<>();
        Type parent = null;
        for (Slot s : slots.extent(child)) {
            Type p = object(s.parent()).types().getFirst();
            parent = parent == null ? p : common(parent, p);
            terms.add(new Term(s.alive(), List.of(slotIdExpr(s.parent()), slotIdExpr(s))));
        }
        if (parent == null) parent = declaredParents(objectType(child.name().text()));
        return new Value(List.of(parent, objectType(child.name().text())), terms, ctx.mkTrue());
    }
    private Value aliveParentRelation(Type source) {
        if (temporal == null) return parentRelation(source);
        List<Term> terms = new ArrayList<>();
        Type target = null;
        for (Slot s : pool(source)) if (s != slots.root) {
            Type t = object(s.parent()).types().getFirst();
            target = target == null ? t : common(target, t);
            terms.add(new Term(s.alive(), List.of(slotIdExpr(s), slotIdExpr(s.parent()))));
        }
        return indexRelation(new Value(List.of(source, target == null ? declaredParents(source) : target), terms, ctx.mkTrue()));
    }
    private Value parentRelation(Type source) {
        return parents.computeIfAbsent(source, type -> indexRelation(buildParentRelation(type)));
    }
    private Value buildParentRelation(Type source) {
        List<Term> terms = new ArrayList<>();
        Type target = null;
        for (Slot s : pool(source)) if (s != slots.root) {
            Type t = object(s.parent()).types().getFirst();
            target = target == null ? t : common(target, t);
            terms.add(new Term(temporal != null ? s.parent().alive() : s.alive(), List.of(slotIdExpr(s), slotIdExpr(s.parent()))));
        }
        return new Value(List.of(source, target == null ? declaredParents(source) : target), terms, ctx.mkTrue());
    }
    private Type declaredParents(Type source) {
        Type target = null;
        if (source.objectType() != null) for (String uid : source.objectType().split("\\|")) {
            String parent = slots.parents.get(uid);
            Type t = objectType(parent == null ? "root" : parent);
            target = target == null ? t : common(target, t);
        }
        return target == null ? objectType(null) : target;
    }
    private Type refType(Type source, Node at) {
        Type target = null;
        if (source.objectType() != null) for (String uid : source.objectType().split("\\|")) {
            ClaferDecl d = slots.declarations.get(uid);
            RefDecl r = d == null ? null : slots.reference(d);
            if (r == null) throw new UnsupportedModel(at.span(), "dereference of " + uid + " without a reference");
            Kind kind = SlotAllocator.kind(r.target().text());
            Type t = new Type(kind, kind == OBJECT ? r.target().text() : null,
                    kind == BITVEC ? SlotAllocator.bitWidth(r.target().text()) : 0);
            target = target == null ? t : common(target, t);
        }
        if (target == null) throw new UnsupportedModel(at.span(), "dereference without a target type");
        return target;
    }
    private Value refRelation(Type source, Node at) {
        return references.computeIfAbsent(source, type -> indexRelation(buildRefRelation(type, at)));
    }
    private Value buildRefRelation(Type source, Node at) {
        Type target = refType(source, at);
        List<Term> out = new ArrayList<>();
        List<BoolExpr> domains = new ArrayList<>();
        for (Slot s : pool(source)) if (s.reference() != null) {
            Scalar v = numbers.convert(numbers.scalar(s.kind(), s.bitWidth(), s.reference()), target.kind(), target.bitWidth());
            out.add(new Term(s.alive(), List.of(slotIdExpr(s), v.value())));
            if (!v.defined().isTrue()) domains.add(ctx.mkImplies(s.alive(), v.defined()));
        }
        return new Value(List.of(source, target), out, all(domains));
    }
    private Value parent(Value value) { return compose(value, parentRelation(value.types().getLast())); }
    Value dereference(Value value, Node at) {
        if (value.kind() != OBJECT) throw new UnsupportedModel(at.span(), "dereferencing a primitive value");
        return compose(value, refRelation(value.types().getLast(), at));
    }
    private Value compose(Value a, Value b) {
        Type middle = common(a.types().getLast(), b.types().getFirst());
        List<Type> at = new ArrayList<>(a.types()), bt = new ArrayList<>(b.types());
        at.set(at.size() - 1, middle); bt.set(0, middle);
        a = converted(a, at); b = converted(b, bt);
        List<Type> types = new ArrayList<>(at.subList(0, at.size() - 1));
        types.addAll(bt.subList(1, bt.size()));
        if (types.isEmpty()) throw new IllegalArgumentException("Join produces a zero-arity relation");
        Map<Expr<?>, List<Term>> index = relationIndices.get(b.terms());
        List<Term> out = new ArrayList<>();
        for (Term x : a.terms()) {
            if (x.active().isFalse()) continue;
            Expr<?> last = x.tuple().getLast();
            List<Term> candidates;
            if (index != null && last instanceof IntNum num) {
                IntNum key = canonicalSlotExpr(num);
                candidates = key == null ? List.of() : index.getOrDefault(key, List.of());
            } else {
                candidates = b.terms();
            }
            for (Term y : candidates) {
                if (y.active().isFalse()) continue;
                Expr<?> first = y.tuple().getFirst();
                boolean sameExpr = last == first;
                if (!sameExpr) {
                    if (last instanceof IntNum && first instanceof IntNum) {
                        if (slotByExpr.containsKey(last) && slotByExpr.containsKey(first)) continue;
                        if (!last.equals(first)) continue;
                        sameExpr = true;
                    }
                }
                List<Expr<?>> tuple = new ArrayList<>(x.tuple().size() + y.tuple().size() - 2);
                tuple.addAll(x.tuple().subList(0, x.tuple().size() - 1));
                tuple.addAll(y.tuple().subList(1, y.tuple().size()));
                BoolExpr active = and2(x.active(), y.active());
                if (!sameExpr && !last.equals(first)) active = and2(active, ctx.mkEq(last, first));
                if (!active.isFalse()) out.add(new Term(active, tuple));
            }
        }
        return compact(new Value(types, out, and2(a.defined(), b.defined())));
    }

    /** Coalescing identical symbolic tuples limits growth during repeated navigation. */
    Value compact(Value value) {
        if (value.terms().isEmpty()) return value;
        if (value.terms().size() == 1)
            return value.terms().getFirst().active().isFalse()
                    ? new Value(value.types(), List.of(), value.defined()) : value;
        Map<List<Expr<?>>, List<BoolExpr>> terms = new LinkedHashMap<>();
        for (Term t : value.terms()) {
            BoolExpr active = t.active();
            if (!active.isFalse()) terms.computeIfAbsent(t.tuple(), key -> new ArrayList<>(1)).add(active);
        }
        return new Value(value.types(), terms.entrySet().stream()
                .map(e -> new Term(any(e.getValue()), e.getKey())).toList(), value.defined());
    }
    BoolExpr same(Term a, Term b, boolean ieee) {
        List<BoolExpr> equal = new ArrayList<>(a.tuple().size());
        for (int i = 0; i < a.tuple().size(); i++) {
            Expr<?> x = a.tuple().get(i), y = b.tuple().get(i);
            if (!ieee && ((x instanceof IntNum && y instanceof IntNum) || (x instanceof BitVecNum && y instanceof BitVecNum))) {
                if (x == y) continue;
                if (slotByExpr.containsKey(x) && slotByExpr.containsKey(y)) return ctx.mkFalse();
                if (!x.equals(y)) return ctx.mkFalse();
                continue;
            }
            equal.add(ieee ? numbers.equal(x, y) : ctx.mkEq(x, y));
        }
        return all(equal);
    }
    List<Term> distinct(Value value) {
        Value compacted = compact(value);
        if (compacted.terms().size() <= 1) return compacted.terms();
        if (allDistinctSlotIds(compacted.terms())) return compacted.terms();
        List<Term> out = new ArrayList<>(compacted.terms().size());
        for (Term t : compacted.terms()) {
            List<BoolExpr> active = new ArrayList<>(List.of(t.active()));
            for (Term prior : out) {
                BoolExpr eq = same(prior, t, false);
                if (!eq.isFalse()) active.add(not1(and2(prior.active(), eq)));
            }
            out.add(new Term(all(active), t.tuple()));
        }
        return out;
    }
    private boolean allDistinctSlotIds(List<Term> terms) {
        Set<Expr<?>> seen = Collections.newSetFromMap(new IdentityHashMap<>(terms.size()));
        for (Term t : terms) {
            if (t.tuple().size() != 1) return false;
            Expr<?> v = t.tuple().getFirst();
            if (!slotByExpr.containsKey(v) || !seen.add(v)) return false;
        }
        return true;
    }
    IntExpr cardinality(Value value) {
        List<Term> terms = distinct(value);
        if (terms.isEmpty()) return ctx.mkInt(0);
        IntExpr one = ctx.mkInt(1), zero = ctx.mkInt(0);
        if (terms.size() == 1) return (IntExpr) ctx.mkITE(terms.getFirst().active(), one, zero);
        IntExpr[] addends = new IntExpr[terms.size()];
        for (int i = 0; i < terms.size(); i++)
            addends[i] = (IntExpr) ctx.mkITE(terms.get(i).active(), one, zero);
        return (IntExpr) ctx.mkAdd(addends);
    }
    private BoolExpr setQuantifierTest(Quantifier q, Value set) {
        return switch (q) {
            case SOME -> any(set.terms().stream().map(Term::active).toList());
            case NO -> not1(any(set.terms().stream().map(Term::active).toList()));
            case ONE -> {
                List<Term> terms = distinct(set);
                if (terms.isEmpty()) yield ctx.mkFalse();
                if (terms.size() == 1) yield terms.getFirst().active();
                BoolExpr[] alives = terms.stream().map(Term::active).toArray(BoolExpr[]::new);
                yield and2(any(Arrays.asList(alives)), finiteSets.encodeAtMost(alives, 1));
            }
            case LONE -> {
                List<Term> terms = distinct(set);
                if (terms.size() <= 1) yield ctx.mkTrue();
                if (terms.size() == 2) yield not1(and2(terms.get(0).active(), terms.get(1).active()));
                BoolExpr[] alives = terms.stream().map(Term::active).toArray(BoolExpr[]::new);
                yield finiteSets.encodeAtMost(alives, 1);
            }
            case ALL -> throw new IllegalArgumentException("all requires a body");
        };
    }

    private BigInteger constantInt(Exp exp) {
        if (exp instanceof IntLit lit) return BigInteger.valueOf(lit.value());
        if (exp instanceof Unary u && u.op() == UnaryOp.MINUS && u.arg() instanceof IntLit lit)
            return BigInteger.valueOf(lit.value()).negate();
        return null;
    }

    private Value tryQuantifiedIntersection(Quantifier q, Binary inter, Environment env) {
        Value a = evaluateWithPolarity(inter.operands().get(0), env, false, Polarity.MIXED);
        Value b = evaluateWithPolarity(inter.operands().get(1), env, false, Polarity.MIXED);
        List<Type> common = common(a, b);
        a = converted(a, common); b = converted(b, common);
        BoolExpr domain = and2(a.defined(), b.defined());
        Value fast = finiteSets.quantifiedIntersection(q, a, b, common, domain);
        if (fast != null) return fast;
        Value fallback = binary(BinaryOp.INTER, a, b, inter);
        return bool(setQuantifierTest(q, fallback), fallback.defined());
    }

    private Value tryCompareCardinality(Binary e, Environment env) {
        BinaryOp op = e.op();
        if (op != BinaryOp.LE && op != BinaryOp.LT && op != BinaryOp.GE && op != BinaryOp.GT
                && op != BinaryOp.EQ && op != BinaryOp.NE) return null;
        Exp lhs = e.operands().get(0), rhs = e.operands().get(1);
        Exp setExp;
        BigInteger k;
        BinaryOp normOp;
        boolean cardOnLeft;
        if (lhs instanceof Unary u && u.op() == UnaryOp.CARD && (k = constantInt(rhs)) != null) {
            setExp = u.arg(); normOp = op; cardOnLeft = true;
        } else if (rhs instanceof Unary u && u.op() == UnaryOp.CARD && (k = constantInt(lhs)) != null) {
            setExp = u.arg(); cardOnLeft = false;
            normOp = switch (op) {
                case LE -> BinaryOp.GE; case LT -> BinaryOp.GT;
                case GE -> BinaryOp.LE; case GT -> BinaryOp.LT;
                default -> op;
            };
        } else return null;
        if (setExp instanceof Binary inter && inter.op() == BinaryOp.INTER && inter.operands().size() == 2) {
            if ((normOp == BinaryOp.LE && k.signum() == 0)
                    || (normOp == BinaryOp.LT && k.equals(BigInteger.ONE))
                    || (normOp == BinaryOp.EQ && k.signum() == 0))
                return tryQuantifiedIntersection(Quantifier.NO, inter, env);
            if ((normOp == BinaryOp.GE && k.equals(BigInteger.ONE))
                    || (normOp == BinaryOp.GT && k.signum() == 0)
                    || (normOp == BinaryOp.NE && k.signum() == 0))
                return tryQuantifiedIntersection(Quantifier.SOME, inter, env);
            if ((normOp == BinaryOp.LE && k.equals(BigInteger.ONE))
                    || (normOp == BinaryOp.LT && k.equals(BigInteger.TWO)))
                return tryQuantifiedIntersection(Quantifier.LONE, inter, env);
            if (normOp == BinaryOp.EQ && k.equals(BigInteger.ONE))
                return tryQuantifiedIntersection(Quantifier.ONE, inter, env);
            Value set = evaluateWithPolarity(setExp, env, false, Polarity.MIXED);
            return finiteSets.compareCardinality(normOp, set, k);
        }
        Value set = evaluateWithPolarity(setExp, env, false, Polarity.MIXED);
        if (intersections.contains(set)) return finiteSets.compareCardinality(normOp, set, k);
        Value card = single(INTEGER, cardinality(set), set.defined());
        Value lit = single(INTEGER, ctx.mkInt(k.toString()), ctx.mkTrue());
        return cardOnLeft ? binary(op, card, lit, e) : binary(op, lit, card, e);
    }
    Scalar scalar(Value value) {
        if (value.types().size() != 1 || value.kind() == OBJECT || value.kind() == BOOLEAN)
            throw new IllegalArgumentException("Expected a primitive operand");
        int bitWidth = value.bitWidth();
        Expr<?> result = numbers.zero(value.kind(), bitWidth);
        if (value.kind() == BITVEC) {
            List<Term> terms = distinct(value);
            // Keep pure QF_BV formulas free of LIA integer terms when extracting scalar bitvectors.
            if (terms.size() == 1 && terms.getFirst().active().isTrue()) {
                return new Scalar(BITVEC, bitWidth, terms.getFirst().value(), value.defined());
            }
            SourceSpan source = sourceSpans.get(value);
            if (source != null && !(terms.size() == 1 && mandatoryAlives().contains(terms.getFirst().active())))
                extractions.add(BitVec.typeName(bitWidth)
                        + " extraction at " + source.line() + ":" + source.column() + " requires exactly one distinct value");
            if (terms.isEmpty()) return new Scalar(BITVEC, bitWidth, result, ctx.mkFalse());
            if (terms.size() == 1) {
                Term t = terms.getFirst();
                return new Scalar(BITVEC, bitWidth, t.value(), and2(value.defined(), t.active()));
            }
            for (Term t : terms) result = ctx.mkITE(t.active(), (Expr) t.value(), (Expr) result);
            return new Scalar(BITVEC, bitWidth, result, and2(value.defined(), setQuantifierTest(Quantifier.ONE, value)));
        }
        if (value.kind() != STRING && value.kind() != DOUBLE && value.terms().size() > 1) {
            Value compacted = compact(value);
            if (compacted.terms().size() > 1 && finiteSets.mutuallyExclusiveGuards(compacted.terms())) {
                Expr<?> ite = result;
                for (int i = compacted.terms().size() - 1; i >= 0; i--) {
                    Term t = compacted.terms().get(i);
                    ite = ctx.mkITE(t.active(), (Expr) t.value(), (Expr) ite);
                }
                return new Scalar(value.kind(), ite, compacted.defined());
            }
        }
        List<Term> terms = distinct(value);
        if (value.kind() == STRING || value.kind() == DOUBLE) {
            SourceSpan source = sourceSpans.get(value);
            if (source != null) extractions.add(value.kind().name().toLowerCase(Locale.ROOT)
                    + " extraction at " + source.line() + ":" + source.column() + " requires exactly one distinct value");
            for (Term t : terms) result = ctx.mkITE(t.active(), (Expr) t.value(), (Expr) result);
            return new Scalar(value.kind(), result, ctx.mkAnd(value.defined(), ctx.mkEq(cardinality(value), ctx.mkInt(1))));
        }
        if (terms.isEmpty()) return new Scalar(value.kind(), result, value.defined());
        if (terms.size() == 1) {
            Term t = terms.getFirst();
            Expr<?> expr = t.active().isTrue() ? t.value()
                    : ctx.mkITE(t.active(), (Expr) t.value(), (Expr) result);
            return new Scalar(value.kind(), expr, value.defined());
        }
        ArithExpr<?>[] addends = new ArithExpr[terms.size()];
        for (int i = 0; i < terms.size(); i++) {
            Term t = terms.get(i);
            addends[i] = t.active().isTrue() ? (ArithExpr<?>) t.value()
                    : (ArithExpr<?>) ctx.mkITE(t.active(), (Expr) t.value(), (Expr) result);
        }
        return new Scalar(value.kind(), ctx.mkAdd(addends), value.defined());
    }

    private Value unary(Unary e, Environment env, boolean relation) {
        Polarity saved = currentPolarity;
        if (e.op() == UnaryOp.SUM || e.op() == UnaryOp.PRODUCT) {
            currentPolarity = Polarity.MIXED;
            try { return fold(e.arg(), env, e.op() == UnaryOp.PRODUCT, e); }
            finally { currentPolarity = saved; }
        }
        if (e.op() == UnaryOp.SUM_VALUES || e.op() == UnaryOp.PRODUCT_VALUES) {
            currentPolarity = Polarity.MIXED;
            try { return foldOccurrences(occurrences(e.arg(), env), e.op() == UnaryOp.PRODUCT_VALUES, e); }
            finally { currentPolarity = saved; }
        }
        boolean argRel = relation || e.op() == UnaryOp.INVERSE
                || e.op() == UnaryOp.CLOSURE || e.op() == UnaryOp.REFLEXIVE_CLOSURE;
        Value a = evaluateWithPolarity(e.arg(), env, argRel, e.op() == UnaryOp.NOT ? saved.flip() : Polarity.MIXED);
        return switch (e.op()) {
            case NOT -> bool(not1(truth(a)), a.defined());
            case CARD -> single(INTEGER, cardinality(a), a.defined());
            case MINUS -> { Scalar s = scalar(a); yield single(s.kind(), s.bitWidth(), numbers.negate(s.value()), s.defined()); }
            case LENGTH -> { Scalar s = scalar(a); yield single(INTEGER, ctx.mkLength(string(s.value())), s.defined()); }
            case MIN, MAX -> extreme(a, e.op() == UnaryOp.MAX);
            case INVERSE -> inverse(a);
            case CLOSURE, REFLEXIVE_CLOSURE -> closure(a, e.op() == UnaryOp.REFLEXIVE_CLOSURE, e);
            case SUM, PRODUCT, SUM_VALUES, PRODUCT_VALUES -> throw new IllegalStateException();
        };
    }
    private Value fold(Exp exp, Environment env, boolean product, Node at) {
        return fold(exp, env, product, at, new IdentityHashMap<>());
    }
    private Value fold(Exp exp, Environment env, boolean product, Node at, Map<Exp, Value> leaves) {
        if (floatingAggregate(exp, env, at, leaves))
            return floatingFold(converted(foldValues(exp, env, at, leaves), List.of(new Type(DOUBLE, null))), product);
        // The frontend's aggregate syntax retains union operand occurrences, even
        // when the same head occurs on both sides (unlike ordinary set union).
        if (exp instanceof Binary b && b.op() == BinaryOp.UNION) {
            Value result = fold(b.operands().getFirst(), env, product, at, leaves);
            for (int i = 1; i < b.operands().size(); i++) result = binary(product ? BinaryOp.MUL : BinaryOp.ADD,
                    result, fold(b.operands().get(i), env, product, at, leaves), at);
            return result;
        }
        Value heads = leaves.computeIfAbsent(exp, e -> evaluate(e, env));
        Type target = refType(heads.types().getLast(), at);
        if (target.kind() == STRING || target.kind() == OBJECT)
            throw new UnsupportedModel(at.span(), "order-independent aggregate of " + target.kind());
        Scalar result = target.kind() == BITVEC
                ? numbers.scalar(BITVEC, target.bitWidth(), ctx.mkBV(product ? 1 : 0, target.bitWidth()))
                : numbers.convert(numbers.scalar(INTEGER, ctx.mkInt(product ? 1 : 0)), target.kind());
        List<BoolExpr> domains = new ArrayList<>(List.of(heads.defined()));
        for (Term head : distinct(heads)) {
            Value one = new Value(heads.types(), List.of(new Term(ctx.mkTrue(), head.tuple())), ctx.mkTrue());
            Scalar v = scalar(dereference(one, at));
            Scalar next = numbers.binary(product ? BinaryOp.MUL : BinaryOp.ADD, result, v);
            result = new Scalar(target.kind(), target.bitWidth(),
                    ctx.mkITE(head.active(), (Expr) next.value(), (Expr) result.value()), ctx.mkTrue());
            domains.add(ctx.mkImplies(head.active(), v.defined()));
        }
        return single(result.kind(), result.bitWidth(), result.value(), all(domains));
    }

    /** Explicit aggregates retain head/union occurrences; numeric extraction uses distinct values. */
    private boolean floatingAggregate(Exp exp, Environment env, Node at, Map<Exp, Value> leaves) {
        if (exp instanceof Binary b && b.op() == BinaryOp.UNION)
            return b.operands().stream().anyMatch(e -> floatingAggregate(e, env, at, leaves));
        Type type = leaves.computeIfAbsent(exp, e -> evaluate(e, env)).types().getLast();
        return type.kind() == DOUBLE || type.kind() == OBJECT && refType(type, at).kind() == DOUBLE;
    }

    private Value foldValues(Exp exp, Environment env, Node at, Map<Exp, Value> leaves) {
        if (exp instanceof Binary b && b.op() == BinaryOp.UNION) {
            List<Value> parts = b.operands().stream().map(e -> foldValues(e, env, at, leaves)).toList();
            List<Type> types = List.of(new Type(DOUBLE, null));
            return new Value(types, parts.stream().map(v -> converted(v, types)).flatMap(v -> v.terms().stream()).toList(),
                    all(parts.stream().map(Value::defined).toList()));
        }
        Value heads = leaves.computeIfAbsent(exp, e -> evaluate(e, env));
        return heads.types().getLast().kind() != OBJECT ? occurrences(exp, env) : referenced(heads, at);
    }

    /** The value of the reference of each distinct head. */
    private Value referenced(Value heads, Node at) {
        List<Term> values = new ArrayList<>();
        List<BoolExpr> domains = new ArrayList<>(List.of(heads.defined()));
        for (Term head : distinct(heads)) {
            Scalar value = scalar(dereference(new Value(heads.types(),
                    List.of(new Term(ctx.mkTrue(), head.tuple())), ctx.mkTrue()), at));
            values.add(new Term(head.active(), value.value()));
            domains.add(ctx.mkImplies(head.active(), value.defined()));
        }
        return new Value(List.of(refType(heads.types().getLast(), at)), values, all(domains));
    }

    /**
     * The values of the expression, each as often as it occurs: once for each distinct head of a
     * reference and each operand of a union, and those of a name bound by let as captured there.
     * A difference or an intersection is a set, with equal values once.
     */
    Value occurrences(Exp exp, Environment env) {
        return switch (exp) {
            case Dref d -> referenced(evaluate(d.left(), env), d);
            case Binary b when b.op() == BinaryOp.UNION -> {
                Value all = occurrences(b.operands().getFirst(), env);
                for (Exp operand : b.operands().subList(1, b.operands().size()))
                    all = both(all, occurrences(operand, env), null);
                yield all;
            }
            case IfThenElse i -> both(occurrences(i.then(), env), occurrences(i.otherwise(), env), evaluate(i.condition(), env));
            case Call c when c.isLet() -> let(c, env, true, bound -> occurrences(c.args().get(2), bound));
            case NameExp n when env.locals().containsKey(occurrencesOf(n.name())) -> env.locals().get(occurrencesOf(n.name()));
            default -> {
                Value value = evaluate(exp, env);
                yield new Value(value.types(), distinct(value), value.defined());
            }
        };
    }
    /** The occurrences of both, or with a condition, of the first if it holds and of the second otherwise. */
    private Value both(Value a, Value b, Value condition) {
        List<Type> types = common(a, b);
        a = converted(a, types); b = converted(b, types);
        List<Term> terms = new ArrayList<>();
        for (Term t : a.terms()) terms.add(condition == null ? t : new Term(and2(truth(condition), t.active()), t.tuple()));
        for (Term t : b.terms()) terms.add(condition == null ? t : new Term(and2(not1(truth(condition)), t.active()), t.tuple()));
        BoolExpr defined = and2(a.defined(), b.defined());
        return new Value(types, terms, condition == null ? defined : and2(condition.defined(), defined));
    }
    private Value foldOccurrences(Value values, boolean product, Node at) {
        if (values.types().size() != 1 || values.kind() == STRING || values.kind() == BOOLEAN
                || values.kind() == OBJECT && !values.terms().isEmpty())
            throw new UnsupportedModel(at.span(), "order-independent aggregate of " + values.kind());
        if (values.kind() == DOUBLE) return floatingFold(values, product);
        Kind kind = values.kind() == OBJECT ? INTEGER : values.kind();
        int bitWidth = values.bitWidth();
        Scalar result = kind == BITVEC
                ? numbers.scalar(BITVEC, bitWidth, ctx.mkBV(product ? 1 : 0, bitWidth))
                : numbers.convert(numbers.scalar(INTEGER, ctx.mkInt(product ? 1 : 0)), kind);
        for (Term t : values.terms()) {
            Scalar next = numbers.binary(product ? BinaryOp.MUL : BinaryOp.ADD, result, numbers.scalar(kind, bitWidth, t.value()));
            result = new Scalar(kind, bitWidth, ctx.mkITE(t.active(), (Expr) next.value(), (Expr) result.value()), ctx.mkTrue());
        }
        return single(kind, bitWidth, result.value(), values.defined());
    }
    /** The local name of the occurrences of a name bound by let; no name in a model has a space. */
    static String occurrencesOf(String name) { return "occurrences of " + name; }
    static boolean aggregates(Node node) {
        return node instanceof Unary u && Set.of(UnaryOp.SUM, UnaryOp.PRODUCT, UnaryOp.SUM_VALUES, UnaryOp.PRODUCT_VALUES).contains(u.op())
                || Core.children(node).stream().anyMatch(ExpressionEncoder::aggregates);
    }

    private Value floatingFold(Value values, boolean product) {
        // Symbolic insertion sort. Inactive entries sort last. Numeric ascending order,
        // with -0 before +0 and the canonical NaN last, is independent of slot identities.
        List<Term> ordered = new ArrayList<>(values.terms());
        for (int i = 1; i < ordered.size(); i++) for (int j = i; j > 0; j--) {
            EncodingBudget.check();
            Term a = ordered.get(j - 1), b = ordered.get(j);
            FPExpr x = (FPExpr) a.value(), y = (FPExpr) b.value();
            BoolExpr less = ctx.mkOr(ctx.mkAnd(ctx.mkNot(ctx.mkFPIsNaN(y)), ctx.mkFPIsNaN(x)),
                    ctx.mkFPLt(y, x), ctx.mkAnd(ctx.mkFPIsZero(x), ctx.mkFPIsZero(y),
                            ctx.mkFPIsNegative(y), ctx.mkNot(ctx.mkFPIsNegative(x))));
            BoolExpr swap = ctx.mkAnd(b.active(), ctx.mkOr(ctx.mkNot(a.active()), less));
            ordered.set(j - 1, new Term((BoolExpr) ctx.mkITE(swap, b.active(), a.active()), ctx.mkITE(swap, y, x)));
            ordered.set(j, new Term((BoolExpr) ctx.mkITE(swap, a.active(), b.active()), ctx.mkITE(swap, x, y)));
        }
        FPExpr result = ctx.mkFP(product ? 1.0 : 0.0, ctx.mkFPSort64());
        for (Term value : ordered) {
            FPExpr next = product ? ctx.mkFPMul(ctx.mkFPRNE(), result, (FPExpr) value.value())
                    : ctx.mkFPAdd(ctx.mkFPRNE(), result, (FPExpr) value.value());
            result = (FPExpr) ctx.mkITE(value.active(), next, result);
        }
        return single(DOUBLE, result, values.defined());
    }
    private Value extreme(Value a, boolean maximum) {
        List<Term> out = new ArrayList<>();
        for (Term x : a.terms()) {
            List<BoolExpr> tests = new ArrayList<>(List.of(x.active()));
            for (Term y : a.terms()) tests.add(ctx.mkImplies(y.active(), numbers.compare(maximum ? BinaryOp.GE : BinaryOp.LE,
                    x.value(), y.value())));
            out.add(new Term(all(tests), x.tuple()));
        }
        return new Value(a.types(), out, a.defined());
    }

    private Value converted(Value value, List<Type> types) {
        if (value.types().equals(types)) return value;
        if (value.types().size() == types.size() && java.util.stream.IntStream.range(0, types.size())
                .allMatch(i -> value.types().get(i).kind() == types.get(i).kind()
                        && value.types().get(i).bitWidth() == types.get(i).bitWidth()))
            return new Value(types, value.terms(), value.defined());
        List<Term> out = new ArrayList<>();
        List<BoolExpr> defined = new ArrayList<>(List.of(value.defined()));
        for (Term t : value.terms()) {
            List<Expr<?>> tuple = new ArrayList<>();
            for (int i = 0; i < types.size(); i++) {
                Type srcType = value.types().get(i), dstType = types.get(i);
                Scalar s = numbers.convert(numbers.scalar(srcType.kind(), srcType.bitWidth(), t.tuple().get(i)),
                        dstType.kind(), dstType.bitWidth());
                tuple.add(s.value());
                if (!s.defined().isTrue()) defined.add(ctx.mkImplies(t.active(), s.defined()));
            }
            out.add(new Term(t.active(), tuple));
        }
        return new Value(types, out, all(defined));
    }
    private BoolExpr member(Term x, Value b, boolean ieee) {
        return any(b.terms().stream().map(y -> ctx.mkAnd(y.active(), same(x, y, ieee))).toList());
    }
    private BoolExpr included(Value a, Value b, boolean ieee) {
        return all(a.terms().stream().map(x -> ctx.mkImplies(x.active(), member(x, b, ieee))).toList());
    }
    private Value binary(BinaryOp op, Value a, Value b, Node source) {
        BoolExpr domain = and2(a.defined(), b.defined());
        switch (op) {
            case AND: return bool(and2(truth(a), truth(b)), domain);
            case OR: return bool(or2(truth(a), truth(b)), domain);
            case IMPLIES: {
                BoolExpr lhs = truth(a), rhs = truth(b);
                BoolExpr impl = lhs.isTrue() ? rhs : lhs.isFalse() || rhs.isTrue() ? ctx.mkTrue() : ctx.mkImplies(lhs, rhs);
                return bool(impl, lowering.guards.contains(source)
                        ? and2(a.defined(), b.defined().isTrue() ? ctx.mkTrue() : ctx.mkImplies(lhs, b.defined())) : domain);
            }
            case IFF: return bool(ctx.mkIff(truth(a), truth(b)), domain);
            case XOR: return bool(ctx.mkXor(truth(a), truth(b)), domain);
            case EQ, NE, IN, NOT_IN, UNION, DIFF, INTER: {
                List<Type> common = common(a, b);
                a = converted(a, common); b = converted(b, common);
                domain = and2(a.defined(), b.defined());
                if ((op == BinaryOp.EQ || op == BinaryOp.NE)
                        && a.types().size() == 1 && a.kind() == BITVEC
                        && a.terms().size() == 1 && b.terms().size() == 1
                        && a.terms().getFirst().active().isTrue() && b.terms().getFirst().active().isTrue()) {
                    BoolExpr eq = ctx.mkEq(a.terms().getFirst().value(), b.terms().getFirst().value());
                    return bool(op == BinaryOp.NE ? not1(eq) : eq, domain);
                }
                if (op == BinaryOp.UNION) {
                    List<Term> terms = new ArrayList<>(a.terms()); terms.addAll(b.terms());
                    return compact(new Value(common, terms, domain));
                }
                if (op == BinaryOp.DIFF || op == BinaryOp.INTER) {
                    if (op == BinaryOp.INTER) {
                        Value fast = finiteSets.intersect(a, b, common, domain);
                        if (fast != null) {
                            intersections.add(fast);
                            return fast;
                        }
                    }
                    List<Term> out = new ArrayList<>();
                    for (Term x : a.terms()) {
                        BoolExpr in = member(x, b, false);
                        out.add(new Term(ctx.mkAnd(x.active(), op == BinaryOp.DIFF ? ctx.mkNot(in) : in), x.tuple()));
                    }
                    Value res = new Value(common, out, domain);
                    if (op == BinaryOp.INTER) intersections.add(res);
                    return res;
                }
                boolean ieee = op == BinaryOp.EQ || op == BinaryOp.NE;
                BoolExpr test = included(a, b, ieee);
                if (ieee) {
                    test = ctx.mkAnd(test, included(b, a, true));
                    if (collectingSearchEqualities && a.types().size() == 1 && a.kind() == OBJECT) {
                        if (referenceSets == null) referenceSets = new ReferenceSetEquality(ctx, slots);
                        var direct = referenceSets.equal(a, b);
                        if (direct != null) searchEqualities.put(test, direct);
                        if (op == BinaryOp.EQ) finiteSets.recordSetEquality(test, a, b);
                    }
                }
                if (op == BinaryOp.NE || op == BinaryOp.NOT_IN) test = ctx.mkNot(test);
                return bool(test, domain);
            }
            case DOMAIN, RANGE: return restrict(a, b, op == BinaryOp.DOMAIN);
            case LT, LE, GT, GE: {
                Scalar x = scalar(a), y = scalar(b);
                Kind kind = numbers.common(x.kind(), y.kind());
                int bitWidth = kind == BITVEC ? x.bitWidth() : 0;
                x = numbers.convert(x, kind, bitWidth); y = numbers.convert(y, kind, bitWidth);
                if (kind != DOUBLE && x.value().equals(y.value())) {
                    BoolExpr sameCmp = (op == BinaryOp.LE || op == BinaryOp.GE) ? ctx.mkTrue() : ctx.mkFalse();
                    return bool(sameCmp, and2(x.defined(), y.defined()));
                }
                BoolExpr cmp = numbers.compare(op, x.value(), y.value());
                finiteSets.recordMonotonicSearchCompare(op, a, b, cmp);
                return bool(cmp, and2(x.defined(), y.defined()));
            }
            case ADD: if (a.kind() == STRING && b.kind() == STRING) {
                Scalar x = scalar(a), y = scalar(b);
                return single(STRING, ctx.mkConcat(string(x.value()), string(y.value())), and2(x.defined(), y.defined()));
            }
            default: break;
        }
        Scalar leftScalar = scalar(a), rightScalar = scalar(b);
        Scalar result = numbers.binary(op, leftScalar, rightScalar);
        if (result.kind() == BITVEC && (op == BinaryOp.DIV || op == BinaryOp.MOD)
                && !(rightScalar.value() instanceof BitVecNum n && n.getBigInteger().signum() != 0)) {
            extractions.add("bitvector " + (op == BinaryOp.DIV ? "division" : "remainder")
                    + " at " + source.span().line() + ":" + source.span().column() + " requires a nonzero divisor");
        }
        return single(result.kind(), result.bitWidth(), result.value(), result.defined());
    }
    private Value restrict(Value a, Value b, boolean domain) {
        Value relation = domain ? b : a, set = domain ? a : b;
        int column = domain ? 0 : relation.types().size() - 1;
        Type type = common(relation.types().get(column), set.types().getFirst());
        List<Type> types = new ArrayList<>(relation.types()); types.set(column, type);
        relation = converted(relation, types); set = converted(set, List.of(type));
        List<Term> out = new ArrayList<>();
        for (Term t : relation.terms()) out.add(new Term(ctx.mkAnd(t.active(),
                member(new Term(ctx.mkTrue(), t.tuple().get(column)), set, false)), t.tuple()));
        return new Value(types, out, ctx.mkAnd(relation.defined(), set.defined()));
    }
    private Value conditional(IfThenElse e, Environment env, boolean relation) {
        Polarity saved = currentPolarity;
        Value condition = evaluateWithPolarity(e.condition(), env, false, Polarity.MIXED);
        Polarity branchPolarity = relation ? Polarity.MIXED : saved;
        Value a = evaluateWithPolarity(e.then(), env, relation, branchPolarity);
        Value b = evaluateWithPolarity(e.otherwise(), env, relation, branchPolarity);
        List<Type> types = common(a, b); a = converted(a, types); b = converted(b, types);
        BoolExpr domain = and2(condition.defined(), and2(a.defined(), b.defined()));
        if (a.kind() == BOOLEAN) return temporal != null ? temporal.evaluate(e, env)
                : bool((BoolExpr) ctx.mkITE(truth(condition), truth(a), truth(b)), domain);
        if (a.types().size() == 1 && a.kind() == BITVEC
                && a.terms().size() == 1 && b.terms().size() == 1
                && a.terms().getFirst().active().isTrue() && b.terms().getFirst().active().isTrue()) {
            return single(BITVEC, a.bitWidth(),
                    ctx.mkITE(truth(condition), (Expr) a.terms().getFirst().value(), (Expr) b.terms().getFirst().value()),
                    domain);
        }
        List<Term> out = new ArrayList<>();
        for (Term t : a.terms()) out.add(new Term(ctx.mkAnd(truth(condition), t.active()), t.tuple()));
        for (Term t : b.terms()) out.add(new Term(ctx.mkAnd(ctx.mkNot(truth(condition)), t.active()), t.tuple()));
        return compact(new Value(types, out, domain));
    }

    private Value inverse(Value relation) {
        if (relation.types().size() != 2) throw new IllegalArgumentException("Inverse requires a binary relation");
        return new Value(List.of(relation.types().getLast(), relation.types().getFirst()), relation.terms().stream()
                .map(t -> new Term(t.active(), List.of(t.tuple().getLast(), t.tuple().getFirst()))).toList(), relation.defined());
    }
    private Value closure(Value relation, boolean reflexive, Node at) {
        if (relation.types().size() != 2) throw new UnsupportedModel(at.span(), "closure of a nonbinary relation");
        Type type = common(relation.types().getFirst(), relation.types().getLast());
        relation = converted(relation, List.of(type, type));
        List<Term> vertices = new ArrayList<>();
        if (type.kind() == OBJECT) for (Slot s : pool(type)) vertices.add(new Term(s.alive(), slotIdExpr(s)));
        else {
            if (reflexive) throw new UnsupportedModel(at.span(), "reflexive closure over an unbounded primitive universe");
            for (Term t : relation.terms()) for (Expr<?> v : t.tuple()) vertices.add(new Term(t.active(), v));
            vertices = distinct(new Value(List.of(type), vertices, ctx.mkTrue()));
        }
        int n = vertices.size();
        BoolExpr[][] reach = new BoolExpr[n][n];
        for (int i = 0; i < n; i++) for (int j = 0; j < n; j++) {
            BoolExpr edge = member(new Term(ctx.mkTrue(), List.of(vertices.get(i).value(), vertices.get(j).value())), relation, false);
            reach[i][j] = i == j && reflexive ? ctx.mkOr(edge, vertices.get(i).active()) : edge;
        }
        for (int k = 0; k < n; k++) {
            BoolExpr[][] next = new BoolExpr[n][n];
            for (int i = 0; i < n; i++) for (int j = 0; j < n; j++)
                next[i][j] = (BoolExpr) ctx.mkOr(reach[i][j], ctx.mkAnd(reach[i][k], reach[k][j])).simplify();
            reach = next;
        }
        List<Term> out = new ArrayList<>();
        for (int i = 0; i < n; i++) for (int j = 0; j < n; j++)
            out.add(new Term(reach[i][j], List.of(vertices.get(i).value(), vertices.get(j).value())));
        return compact(new Value(List.of(type, type), out, relation.defined()));
    }
    private Value connected(Connected e, Environment env) {
        Value nodes = evaluateWithPolarity(e.nodes(), env, false, Polarity.MIXED);
        Value relation = evaluateWithPolarity(e.relation(), env, false, Polarity.MIXED);
        // Preserve the explicit IR contract used by AstConnected: directed requires
        // nonempty paths; undirected permits identity paths on a supplied symmetric relation.
        Value reach = closure(relation, !e.directed(), e);
        List<BoolExpr> tests = new ArrayList<>();
        for (Term a : nodes.terms()) for (Term b : nodes.terms()) tests.add(ctx.mkImplies(ctx.mkAnd(a.active(), b.active()),
                member(new Term(ctx.mkTrue(), List.of(a.value(), b.value())), reach, false)));
        return bool(all(tests), ctx.mkAnd(nodes.defined(), reach.defined()));
    }
    private Type namedType(Name name) {
        Kind kind = SlotAllocator.kind(name.text());
        return new Type(kind, kind == OBJECT ? name.text() : null,
                kind == BITVEC ? SlotAllocator.bitWidth(name.text()) : 0);
    }
    private Value cast(Cast e, Environment env) {
        Value value = evaluateWithPolarity(e.base(), env, false, Polarity.MIXED);
        List<Type> types = e.type().stream().map(this::namedType).toList();
        if (types.size() != value.types().size()) throw new UnsupportedModel(e.span(), "cast with different arity");
        if (e.up()) return converted(value, types);
        List<Term> out = new ArrayList<>();
        for (Term t : value.terms()) {
            List<BoolExpr> guards = new ArrayList<>(List.of(t.active()));
            List<Expr<?>> tuple = new ArrayList<>();
            for (int i = 0; i < types.size(); i++) {
                Type target = types.get(i), source = value.types().get(i);
                Expr<?> item = t.tuple().get(i);
                if (target.kind() == OBJECT) {
                    List<BoolExpr> choices = new ArrayList<>();
                    for (Slot slot : pool(target)) choices.add(ctx.mkAnd(slot.alive(), ctx.mkEq(item, slotIdExpr(slot))));
                    guards.add(any(choices)); tuple.add(item);
                } else {
                    Scalar narrowed = narrow(e.span(), numbers.scalar(source.kind(), source.bitWidth(), item), target);
                    tuple.add(narrowed.value()); guards.add(narrowed.defined());
                }
            }
            out.add(new Term(all(guards), tuple));
        }
        return new Value(types, out, value.defined());
    }
    private Scalar narrow(SourceSpan span, Scalar value, Type target) {
        if (value.kind() == target.kind()) {
            if (target.kind() == BITVEC && value.bitWidth() != target.bitWidth()) {
                throw new UnsupportedModel(span, "cannot downcast "
                        + BitVec.typeName(value.bitWidth()) + " to " + BitVec.typeName(target.bitWidth()));
            }
            return value;
        }
        if (value.kind() == BITVEC || target.kind() == BITVEC) {
            throw new UnsupportedModel(span, "cannot downcast " + value.kind() + " to " + target.kind());
        }
        Kind targetKind = target.kind();
        Scalar real = numbers.convert(value, REAL);
        RealExpr x = (RealExpr) real.value();
        if (targetKind == INTEGER || targetKind == DECIMAL) {
            RealExpr scaled = targetKind == DECIMAL ? (RealExpr) ctx.mkMul(x, ctx.mkReal(numbers.scale.toString())) : x;
            return new Scalar(targetKind, ctx.mkReal2Int(scaled), ctx.mkAnd(real.defined(), ctx.mkIsInteger(scaled)));
        }
        if (targetKind == DOUBLE) {
            FPExpr fp = ctx.mkFPToFP(ctx.mkFPRNE(), x, ctx.mkFPSort64());
            return new Scalar(DOUBLE, fp, ctx.mkAnd(real.defined(), ctx.mkNot(ctx.mkFPIsInfinite(fp)),
                    ctx.mkNot(ctx.mkFPIsNaN(fp)), ctx.mkEq(ctx.mkFPToReal(fp), x)));
        }
        return numbers.convert(value, targetKind);
    }
    private Value constant(ConstantSet e) {
        List<Type> types = e.type().stream().map(this::namedType).toList();
        if (types.isEmpty() || e.rows().size() != types.size()) throw new UnsupportedModel(e.span(), "malformed constant table");
        int size = e.rows().getFirst().size();
        if (e.rows().stream().anyMatch(r -> r.size() != size)) throw new UnsupportedModel(e.span(), "ragged constant table");
        List<Term> out = new ArrayList<>();
        for (int row = 0; row < size; row++) {
            List<Expr<?>> tuple = new ArrayList<>();
            for (int col = 0; col < types.size(); col++) {
                int index = e.rows().get(col).get(row); Type type = types.get(col);
                if (type.kind() == OBJECT) {
                    List<Slot> pool = pool(type);
                    if (index < 0 || index >= pool.size()) throw new UnsupportedModel(e.span(), "constant object index outside the scope");
                    Slot s = pool.get(index); tuple.add(slotIdExpr(s));
                } else if (type.kind() == INTEGER) tuple.add(ctx.mkInt(index));
                else throw new UnsupportedModel(e.span(), "constant table of " + type.kind());
            }
            out.add(new Term(ctx.mkTrue(), tuple));
        }
        return new Value(types, out, ctx.mkTrue());
    }

    Value let(Call e, Environment env, Function<Environment, Value> body) {
        return let(e, env, aggregates(e.args().get(2)), body);
    }
    /** @param counted whether the body may have an aggregate of the bound name, or is itself in one */
    private Value let(Call e, Environment env, boolean counted, Function<Environment, Value> body) {
        Polarity saved = currentPolarity;
        Value captured = evaluateWithPolarity(e.args().get(1), env, false, Polarity.MIXED);
        Map<String, Value> locals = new HashMap<>(env.locals());
        String name = ((NameExp) e.args().getFirst()).name();
        Value boundValue = new Value(captured.types(), captured.terms(), ctx.mkTrue());
        if (intersections.contains(captured)) intersections.add(boundValue);
        locals.put(name, boundValue);
        locals.remove(occurrencesOf(name));
        BoolExpr defined = captured.defined();
        // The set has equal values once, which an aggregate in the body counts each time.
        if (captured.kind() != OBJECT && captured.kind() != BOOLEAN && counted) {
            currentPolarity = Polarity.MIXED;
            Value occurrences;
            try { occurrences = occurrences(e.args().get(1), env); }
            finally { currentPolarity = saved; }
            locals.put(occurrencesOf(name), new Value(occurrences.types(), occurrences.terms(), ctx.mkTrue()));
            defined = and2(defined, occurrences.defined());
        }
        currentPolarity = saved;
        Map<Exp, Boolean> prevCache = null;
        if (temporal == null) {
            prevCache = alwaysDefinedCache;
            alwaysDefinedCache = new IdentityHashMap<>();
        }
        try {
            Value result = body.apply(new Environment(env.self(), locals));
            return new Value(result.types(), result.terms(), and2(defined, result.defined()));
        } finally {
            if (prevCache != null) alwaysDefinedCache = prevCache;
        }
    }

    private Value call(Call e, Environment env) {
        String fn = e.function();
        OptionalInt bvWidth = BitVec.parseWidth(fn);
        if (bvWidth.isPresent()) {
            if (e.args().size() != 1) throw new UnsupportedModel(e.span(), fn + " call arity " + e.args().size());
            Scalar res = numbers.bvFromInt(bvWidth.getAsInt(), callArgument(e.args().getFirst(), env));
            return single(res.kind(), res.bitWidth(), res.value(), res.defined());
        }
        if (BitVec.IrCalls.contains(fn)) {
            return bvCall(e, fn, env);
        }
        List<Scalar> args = e.args().stream().map(x -> callArgument(x, env)).toList();
        BoolExpr domain = all(args.stream().map(Scalar::defined).toList());
        if (args.size() != 2) throw new UnsupportedModel(e.span(), "string call arity " + args.size());
        Expr<SeqSort<CharSort>> a = string(args.get(0).value()), b = string(args.get(1).value());
        return switch (fn) {
            case "concat" -> single(STRING, ctx.mkConcat(a, b), domain);
            case "prefix" -> bool(ctx.mkPrefixOf(a, b), domain);
            case "suffix" -> bool(ctx.mkSuffixOf(a, b), domain);
            default -> throw new UnsupportedModel(e.span(), "function " + fn);
        };
    }

    private Value bvCall(Call e, String fn, Environment env) {
        return switch (fn) {
            case "bvnot", "toUInt", "toSInt" -> {
                if (e.args().size() != 1) throw new UnsupportedModel(e.span(), fn + " call arity " + e.args().size());
                Scalar res = numbers.bvUnary(fn, callArgument(e.args().getFirst(), env));
                yield single(res.kind(), res.bitWidth(), res.value(), res.defined());
            }
            case "bvand", "bvor", "bvxor", "bvshl", "bvlshr", "bvashr", "rotl", "rotr",
                    "bvudiv", "bvurem", "bvsdiv", "bvsrem" -> {
                if (e.args().size() != 2) throw new UnsupportedModel(e.span(), fn + " call arity " + e.args().size());
                Scalar left = callArgument(e.args().get(0), env);
                Scalar right = callArgument(e.args().get(1), env);
                Scalar res = numbers.bvBinary(fn, left, right);
                if ((fn.equals("bvudiv") || fn.equals("bvurem") || fn.equals("bvsdiv") || fn.equals("bvsrem"))
                        && !(right.value() instanceof BitVecNum n && n.getBigInteger().signum() != 0)) {
                    extractions.add("bitvector " + (fn.endsWith("div") ? "division" : "remainder")
                            + " at " + e.span().line() + ":" + e.span().column() + " requires a nonzero divisor");
                }
                yield single(res.kind(), res.bitWidth(), res.value(), res.defined());
            }
            case "bvult", "bvule", "bvugt", "bvuge", "bvslt", "bvsle", "bvsgt", "bvsge" -> {
                if (e.args().size() != 2) throw new UnsupportedModel(e.span(), fn + " call arity " + e.args().size());
                Scalar left = callArgument(e.args().get(0), env);
                Scalar right = callArgument(e.args().get(1), env);
                yield bool(numbers.bvCompare(fn, left, right), and2(left.defined(), right.defined()));
            }
            case "extract" -> {
                if (e.args().size() != 3 || !(e.args().get(1) instanceof IntLit hi) || !(e.args().get(2) instanceof IntLit lo))
                    throw new UnsupportedModel(e.span(), "extract requires (bv, hi, lo) with constant integer bounds");
                Scalar res = numbers.bvExtract(callArgument(e.args().get(0), env),
                        Math.toIntExact(hi.value()), Math.toIntExact(lo.value()));
                yield single(res.kind(), res.bitWidth(), res.value(), res.defined());
            }
            case "zext", "sext" -> {
                if (e.args().size() != 2 || !(e.args().get(1) instanceof IntLit width))
                    throw new UnsupportedModel(e.span(), fn + " requires (bv, targetWidth) with constant integer width");
                Scalar res = numbers.bvExtend(callArgument(e.args().get(0), env),
                        width.value(), fn.equals("sext"), e.span());
                yield single(res.kind(), res.bitWidth(), res.value(), res.defined());
            }
            case "bvconcat" -> {
                if (e.args().size() < 2) throw new UnsupportedModel(e.span(), "bvconcat requires at least 2 arguments");
                Scalar acc = callArgument(e.args().get(0), env);
                for (int i = 1; i < e.args().size(); i++) {
                    acc = numbers.bvConcat(acc, callArgument(e.args().get(i), env), e.span());
                }
                yield single(acc.kind(), acc.bitWidth(), acc.value(), acc.defined());
            }
            default -> throw new UnsupportedModel(e.span(), "bitvector function " + fn);
        };
    }
    private Scalar callArgument(Exp argument, Environment env) {
        return scalar(evaluateWithPolarity(argument, env, false, Polarity.MIXED));
    }
    private Expr<SeqSort<CharSort>> string(Expr<?> value) { return (Expr<SeqSort<CharSort>>) value; }
    static SeqExpr<CharSort> stringLiteral(Context ctx, String value) {
        StringBuilder encoded = new StringBuilder();
        value.codePoints().forEach(code -> encoded.append("\\u{").append(Integer.toHexString(code)).append('}'));
        return ctx.mkString(encoded.toString());
    }
    private BoolExpr countTest(Quantifier q, IntExpr n) {
        return switch (q) {
            case SOME -> ctx.mkGt(n, ctx.mkInt(0));
            case ONE -> ctx.mkEq(n, ctx.mkInt(1));
            case LONE -> ctx.mkLe(n, ctx.mkInt(1));
            case NO -> ctx.mkEq(n, ctx.mkInt(0));
            case ALL -> throw new IllegalArgumentException("all requires a body");
        };
    }
    private Value filteredAggregate(FilteredAggregate a, Environment env) {
        Value domain = evaluate(a.domain(), env);
        if (domain.types().size() != 1 || domain.kind() != OBJECT)
            throw new UnsupportedModel(a.domain().span(), "filtered aggregate domain must contain clafer instances");
        List<Term> terms = new ArrayList<>();
        List<BoolExpr> defined = new ArrayList<>(List.of(domain.defined()));
        Type resultType = a.body() instanceof Cast cast && cast.type().size() == 1
                ? namedType(cast.type().getFirst()) : new Type(INTEGER, null);
        for (Term member : distinct(domain)) {
            if (member.active().isFalse()) continue;
            Map<String, Value> locals = new HashMap<>(env.locals());
            locals.put(a.local().text(), new Value(domain.types(),
                    List.of(new Term(ctx.mkTrue(), member.tuple())), ctx.mkTrue()));
            locals.remove(occurrencesOf(a.local().text()));
            Environment inner = new Environment(env.self(), locals);
            Value filter = evaluate(a.filter(), inner);
            Scalar body = scalar(evaluate(a.body(), inner));
            if (body.kind() != INTEGER && body.kind() != DECIMAL && body.kind() != REAL && body.kind() != BITVEC)
                throw new UnsupportedModel(a.body().span(), "filtered aggregate body must be an exact numeric value");
            resultType = new Type(body.kind(), null, body.bitWidth());
            BoolExpr selected = and2(member.active(), truth(filter));
            defined.add(ctx.mkImplies(member.active(), filter.defined()));
            defined.add(ctx.mkImplies(selected, body.defined()));
            terms.add(new Term(selected, body.value()));
        }
        return foldOccurrences(new Value(List.of(resultType), terms, all(defined)), a.product(), a);
    }

    private Value quantified(Quantified e, Environment env) {
        return quantified(e, env, null);
    }
    Value quantified(Quantified e, Environment env, Function<Environment, Value> body) {
        boolean staticDirect = body == null && temporal == null;
        Function<Environment, Value> evaluator = body != null ? body : at -> evaluate(e.body(), at);
        Polarity savedPolarity = currentPolarity;
        Polarity bodyPolarity = switch (e.quantifier()) {
            case ALL, SOME -> savedPolarity;
            case NO, LONE -> savedPolarity.flip();
            case ONE -> Polarity.MIXED;
        };
        List<BoolExpr> hits = new ArrayList<>(), domains = new ArrayList<>(), allBodies = new ArrayList<>();
        Environment startEnv = staticDirect ? new Environment(env.self(), new HashMap<>(env.locals())) : env;
        Map<String, Type> baseLocalTypes = localTypesOf(env);
        Map<Exp, Boolean> prevCache = null;
        if (staticDirect) {
            prevCache = alwaysDefinedCache;
            alwaysDefinedCache = new IdentityHashMap<>();
        }
        try {
            bind(e, 0, 0, startEnv, ctx.mkTrue(), null, null, null, null, null, 0,
                    new ArrayList<>(), hits, domains, allBodies, evaluator, staticDirect, bodyPolarity, baseLocalTypes);
        } finally {
            currentPolarity = savedPolarity;
            if (prevCache != null) alwaysDefinedCache = prevCache;
        }
        BoolExpr result;
        if (e.quantifier() == Quantifier.ALL) result = all(new ArrayList<>(new LinkedHashSet<>(allBodies)));
        else if (e.quantifier() == Quantifier.SOME) result = any(hits);
        else if (e.quantifier() == Quantifier.NO) result = not1(any(hits));
        else {
            IntExpr count = ctx.mkInt(0);
            for (BoolExpr hit : hits)
                if (!hit.isFalse()) count = (IntExpr) ctx.mkAdd(count, (IntExpr) ctx.mkITE(hit, ctx.mkInt(1), ctx.mkInt(0)));
            result = countTest(e.quantifier(), count);
        }
        return bool(result, all(domains));
    }
    private void bind(Quantified q, int declaration, int local, Environment env, BoolExpr active,
            Value capturedDomain, List<Term> domainTerms, boolean[] symPrev, Slot[] termSlots, boolean[] termImpliesAlive,
            int lastIndex, List<Term> chosen, List<BoolExpr> hits, List<BoolExpr> domains, List<BoolExpr> allBodies,
            Function<Environment, Value> body, boolean staticDirect, Polarity bodyPolarity, Map<String, Type> localTypes) {
        EncodingBudget.check();
        if (declaration == q.decls().size()) {
            if (staticDirect && allowFixedRefPruning) {
                StaticResult sr = staticTruth(q.body(), env, bodyPolarity, localTypes);
                if (sr.value() != TriBool.UNKNOWN) {
                    if (sr.strengthened()) usedNonWeakeningPruning = true;
                    if (q.quantifier() == Quantifier.ALL) {
                        if (sr.value() == TriBool.FALSE) allBodies.add(not1(active));
                    } else if (sr.value() == TriBool.TRUE && !active.isFalse()) {
                        hits.add(active);
                    }
                    return;
                }
            }
            currentPolarity = bodyPolarity;
            Value evaluated = body.apply(env);
            if (q.quantifier() == Quantifier.ALL) {
                BoolExpr t = truth(evaluated);
                allBodies.add(active.isTrue() ? t : t.isTrue() ? ctx.mkTrue() : ctx.mkImplies(active, t));
            } else {
                BoolExpr hit = and2(active, truth(evaluated));
                if (!hit.isFalse()) hits.add(hit);
            }
            if (!evaluated.defined().isTrue())
                domains.add(active.isTrue() ? evaluated.defined() : ctx.mkImplies(active, evaluated.defined()));
            return;
        }
        Decl decl = q.decls().get(declaration);
        if (local == decl.locals().size()) {
            Map<Exp, Boolean> prevCache = null;
            if (staticDirect && declaration + 1 < q.decls().size()) {
                prevCache = alwaysDefinedCache;
                alwaysDefinedCache = new IdentityHashMap<>();
            }
            try {
                bind(q, declaration + 1, 0, env, active, null, null, null, null, null, 0,
                        new ArrayList<>(), hits, domains, allBodies, body, staticDirect, bodyPolarity, localTypes);
            } finally {
                if (prevCache != null) alwaysDefinedCache = prevCache;
            }
            return;
        }
        Value set = capturedDomain;
        Map<String, Type> declLocalTypes = localTypes;
        if (set == null) {
            set = evaluateWithPolarity(decl.set(), env, false, Polarity.MIXED);
            if (!set.defined().isTrue())
                domains.add(active.isTrue() ? set.defined() : ctx.mkImplies(active, set.defined()));
            domainTerms = distinct(set);
            declLocalTypes = new HashMap<>(localTypes);
            Type elemType = set.types().size() == 1 ? set.types().getFirst() : null;
            for (Name name : decl.locals()) declLocalTypes.put(name.text(), elemType);
            symPrev = new boolean[decl.locals().size()];
            Type selfType = selfType(env.self());
            for (int k = 1; k < decl.locals().size(); k++)
                symPrev[k] = analysis.isSymmetricPair(q, declaration, decl.locals().get(k - 1).text(),
                        decl.locals().get(k).text(), selfType, declLocalTypes);
            if (staticDirect && set.types().size() == 1 && set.kind() == OBJECT) {
                termSlots = new Slot[domainTerms.size()];
                termImpliesAlive = new boolean[domainTerms.size()];
                for (int i = 0; i < domainTerms.size(); i++) {
                    Term t = domainTerms.get(i);
                    Slot s = slotOf(t.value());
                    termSlots[i] = s;
                    termImpliesAlive[i] = s != null && impliesSlotAlive(t.active(), s.alive());
                }
            }
        }
        int start = symPrev[local] ? (decl.disjoint() ? lastIndex + 1 : lastIndex) : 0;
        String localName = decl.locals().get(local).text();
        String occName = occurrencesOf(localName);
        for (int i = start; i < domainTerms.size(); i++) {
            Term term = domainTerms.get(i);
            if (term.active().isFalse()) continue;
            BoolExpr nextActive = and2(active, term.active());
            if (nextActive.isFalse()) continue;
            if (decl.disjoint()) {
                boolean duplicate = false;
                for (int c = 0; c < chosen.size(); c++) {
                    Term previous = chosen.get(c);
                    if (previous == term) { duplicate = true; break; }
                    BoolExpr eq = same(previous, term, false);
                    if (eq.isTrue()) { duplicate = true; break; }
                    if (!eq.isFalse()) nextActive = and2(nextActive, not1(eq));
                    if (nextActive.isFalse()) { duplicate = true; break; }
                }
                if (duplicate) continue;
            }
            Value boundVal = new Value(set.types(), List.of(new Term(ctx.mkTrue(), term.tuple())), ctx.mkTrue());
            chosen.add(term);
            boolean pushedDirect = termImpliesAlive != null && termImpliesAlive[i];
            boolean pushedAlive = pushedDirect && !analysis.alwaysAlive(termSlots[i]);
            if (pushedDirect) directlyAlive.add(termSlots[i]);
            if (pushedAlive) knownAlive.add(termSlots[i]);
            if (staticDirect) {
                Map<String, Value> locals = env.locals();
                Value prevVal = locals.put(localName, boundVal);
                Value prevOcc = locals.remove(occName);
                try {
                    bind(q, declaration, local + 1, env, nextActive, set, domainTerms, symPrev, termSlots, termImpliesAlive,
                            i, chosen, hits, domains, allBodies, body, true, bodyPolarity, declLocalTypes);
                } finally {
                    if (prevVal == null) locals.remove(localName); else locals.put(localName, prevVal);
                    if (prevOcc != null) locals.put(occName, prevOcc);
                    if (pushedAlive) knownAlive.removeLast();
                    if (pushedDirect) directlyAlive.removeLast();
                    chosen.removeLast();
                }
            } else {
                Map<String, Value> locals = new HashMap<>(env.locals());
                locals.put(localName, boundVal);
                locals.remove(occName);
                try {
                    bind(q, declaration, local + 1, new Environment(env.self(), locals), nextActive, set, domainTerms,
                            symPrev, termSlots, termImpliesAlive, i, chosen, hits, domains, allBodies, body,
                            false, bodyPolarity, declLocalTypes);
                } finally {
                    if (pushedAlive) knownAlive.removeLast();
                    if (pushedDirect) directlyAlive.removeLast();
                    chosen.removeLast();
                }
            }
        }
    }

    private static boolean impliesSlotAlive(BoolExpr expr, BoolExpr alive) {
        if (expr.equals(alive)) return true;
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs())
                if (arg instanceof BoolExpr b && impliesSlotAlive(b, alive)) return true;
        }
        return false;
    }

    private Type selfType(Slot self) {
        return new Type(OBJECT, self == slots.root ? "root" : self.declaration().name().text());
    }

    private Map<String, Type> localTypesOf(Environment env) {
        if (env.locals().isEmpty()) return Map.of();
        Map<String, Type> out = new HashMap<>(env.locals().size());
        for (var entry : env.locals().entrySet()) {
            Value v = entry.getValue();
            out.put(entry.getKey(), v.types().size() == 1 ? v.types().getFirst() : null);
        }
        return out;
    }

    private boolean isDirectlyAlive(Slot s) {
        if (s == slots.root) return true;
        for (int i = 0; i < directlyAlive.size(); i++) if (directlyAlive.get(i) == s) return true;
        return false;
    }

    private boolean isAlwaysDefined(Exp exp, Environment env, Map<String, Type> localTypes) {
        Map<String, Type> types = localTypes != null ? localTypes : localTypesOf(env);
        return analysis.isAlwaysDefined(exp, selfType(env.self()), types, alwaysDefinedCache);
    }

    private boolean allOthersAlwaysDefined(List<Exp> ops, int skipIndex, Environment env, Map<String, Type> localTypes) {
        Map<String, Type> types = null;
        for (int i = 0; i < ops.size(); i++) {
            if (i == skipIndex) continue;
            if (types == null) types = localTypes != null ? localTypes : localTypesOf(env);
            if (!analysis.isAlwaysDefined(ops.get(i), selfType(env.self()), types, alwaysDefinedCache)) return false;
        }
        return true;
    }

    private boolean allRemainingAlwaysDefined(List<Exp> ops, int fromIndex, Environment env, Map<String, Type> localTypes) {
        Map<String, Type> types = null;
        for (int i = fromIndex; i < ops.size(); i++) {
            if (types == null) types = localTypes != null ? localTypes : localTypesOf(env);
            if (!analysis.isAlwaysDefined(ops.get(i), selfType(env.self()), types, alwaysDefinedCache)) return false;
        }
        return true;
    }

    /** Evaluates static constant truth using fixed singleton references, without constructing Z3 ASTs. */
    private StaticResult staticTruth(Exp exp, Environment env, Polarity pol, Map<String, Type> localTypes) {
        if (!allowFixedRefPruning) return StaticResult.UNKNOWN;
        if (exp instanceof Call c && lowering.markers.contains(c.function()))
            return staticTruth(c.args().getFirst(), env, pol, localTypes);
        if (exp instanceof Unary u && u.op() == UnaryOp.NOT) {
            StaticResult inner = staticTruth(u.arg(), env, pol.flip(), localTypes);
            if (inner.value() == TriBool.UNKNOWN) return StaticResult.UNKNOWN;
            return new StaticResult(inner.value() == TriBool.TRUE ? TriBool.FALSE : TriBool.TRUE, inner.strengthened());
        }
        if (exp instanceof Binary b) {
            return switch (b.op()) {
                case EQ -> staticEquality(b, env, pol);
                case NE -> {
                    StaticResult eq = staticEquality(b, env, pol.flip());
                    if (eq.value() == TriBool.UNKNOWN) yield StaticResult.UNKNOWN;
                    yield new StaticResult(eq.value() == TriBool.TRUE ? TriBool.FALSE : TriBool.TRUE, eq.strengthened());
                }
                case IMPLIES -> {
                    if (b.operands().size() != 2) yield StaticResult.UNKNOWN;
                    StaticResult lhs = staticTruth(b.operands().get(0), env, pol.flip(), localTypes);
                    if (lhs.value() == TriBool.FALSE && isAlwaysDefined(b.operands().get(1), env, localTypes))
                        yield new StaticResult(TriBool.TRUE, lhs.strengthened());
                    yield StaticResult.UNKNOWN;
                }
                case AND -> {
                    for (int i = 0; i < b.operands().size(); i++) {
                        StaticResult part = staticTruth(b.operands().get(i), env, pol, localTypes);
                        if (part.value() == TriBool.FALSE && allOthersAlwaysDefined(b.operands(), i, env, localTypes))
                            yield new StaticResult(TriBool.FALSE, part.strengthened());
                    }
                    yield StaticResult.UNKNOWN;
                }
                case OR -> {
                    for (int i = 0; i < b.operands().size(); i++) {
                        StaticResult part = staticTruth(b.operands().get(i), env, pol, localTypes);
                        if (part.value() == TriBool.TRUE && allOthersAlwaysDefined(b.operands(), i, env, localTypes))
                            yield new StaticResult(TriBool.TRUE, part.strengthened());
                    }
                    yield StaticResult.UNKNOWN;
                }
                default -> StaticResult.UNKNOWN;
            };
        }
        return StaticResult.UNKNOWN;
    }

    private StaticResult staticEquality(Binary b, Environment env, Polarity pol) {
        if (b.operands().size() != 2) return StaticResult.UNKNOWN;
        StaticSingleton left = resolveStaticSingleton(b.operands().get(0), env);
        if (left == null) return StaticResult.UNKNOWN;
        StaticSingleton right = resolveStaticSingleton(b.operands().get(1), env);
        if (right == null) return StaticResult.UNKNOWN;
        if (!compatibleConstantKinds(left.value().kind(), right.value().kind())) return StaticResult.UNKNOWN;
        boolean same = left.value().sameValue(right.value(), numbers);
        if (!same && (left.nonEmpty() || right.nonEmpty())) {
            boolean strengthened = (left.usedFact() || right.usedFact()) && pol != Polarity.NEGATIVE;
            return new StaticResult(TriBool.FALSE, strengthened);
        }
        if (same && left.nonEmpty() && right.nonEmpty()) {
            boolean strengthened = (left.usedFact() || right.usedFact()) && pol != Polarity.POSITIVE;
            return new StaticResult(TriBool.TRUE, strengthened);
        }
        return StaticResult.UNKNOWN;
    }

    private static boolean compatibleConstantKinds(Kind a, Kind b) {
        if (a == b) return true;
        return (a == INTEGER && b == DECIMAL) || (a == DECIMAL && b == INTEGER);
    }

    private StaticSingleton resolveStaticSingleton(Exp exp, Environment env) {
        return switch (exp) {
            case IntLit e -> new StaticSingleton(new ConstantValue(INTEGER, BigInteger.valueOf(e.value())), true, false);
            case DecimalLit e -> {
                ConstantValue cv = analysis.parseDecimal(e.text(), false);
                yield cv == null ? null : new StaticSingleton(cv, true, false);
            }
            case StringLit e -> new StaticSingleton(new ConstantValue(STRING, Lexer.unescape(e.text())), true, false);
            case Unary u when u.op() == UnaryOp.MINUS -> switch (u.arg()) {
                case IntLit e -> new StaticSingleton(new ConstantValue(INTEGER, BigInteger.valueOf(e.value()).negate()), true, false);
                case DecimalLit e -> {
                    ConstantValue cv = analysis.parseDecimal(e.text(), true);
                    yield cv == null ? null : new StaticSingleton(cv, true, false);
                }
                default -> null;
            };
            case Dref d -> {
                Slot refSlot;
                boolean parentLive;
                Type leftType;
                if (d.left() instanceof Join j && j.right() instanceof NameExp child && !env.locals().containsKey(child.name())) {
                    SlotAccess parent = resolveSlotAccess(j.left(), env);
                    if (parent == null) yield null;
                    refSlot = analysis.uniqueChild(parent.slot(), child.name());
                    parentLive = parent.guaranteedLive();
                    leftType = objectType(child.name());
                } else {
                    SlotAccess access = resolveSlotAccess(d.left(), env);
                    if (access == null) yield null;
                    refSlot = access.slot();
                    parentLive = access.guaranteedLive();
                    leftType = staticAccessType(d.left(), env);
                }
                if (refSlot == null || refSlot.reference() == null) yield null;
                if (!analysis.isTotalRefTarget(leftType)) yield null;
                FixedRef ref = analysis.fixedRef(refSlot, currentConstraint, allowFixedRefPruning);
                if (ref == null || !analysis.isKnownAlive(ref.guard(), knownAlive)) yield null;
                boolean nonEmpty = parentLive && (analysis.isKnownAlive(refSlot, knownAlive) || ref.mustBeAlive());
                yield new StaticSingleton(ref.target(), nonEmpty, true);
            }
            case NameExp e -> {
                Value local = env.locals().get(e.name());
                if (local != null && local.types().size() == 1 && local.terms().size() == 1) {
                    Term t = local.terms().getFirst();
                    if ((local.kind() == INTEGER || local.kind() == DECIMAL)
                            && t.active().isTrue() && t.value() instanceof IntNum num) {
                        yield new StaticSingleton(new ConstantValue(local.kind(), num.getBigInteger()), true, false);
                    }
                }
                SlotAccess access = resolveSlotAccess(exp, env);
                yield access == null ? null : new StaticSingleton(new ConstantValue(OBJECT, access.slot().id()), access.guaranteedLive(), access.usedFact());
            }
            case This ignored -> {
                SlotAccess access = resolveSlotAccess(exp, env);
                yield access == null ? null : new StaticSingleton(new ConstantValue(OBJECT, access.slot().id()), access.guaranteedLive(), access.usedFact());
            }
            case Join ignored -> {
                SlotAccess access = resolveSlotAccess(exp, env);
                yield access == null ? null : new StaticSingleton(new ConstantValue(OBJECT, access.slot().id()), access.guaranteedLive(), access.usedFact());
            }
            case ParentOf ignored -> {
                SlotAccess access = resolveSlotAccess(exp, env);
                yield access == null ? null : new StaticSingleton(new ConstantValue(OBJECT, access.slot().id()), access.guaranteedLive(), access.usedFact());
            }
            default -> null;
        };
    }

    private Type staticAccessType(Exp exp, Environment env) {
        return switch (exp) {
            case This ignored -> selfType(env.self());
            case NameExp e -> {
                Value local = env.locals().get(e.name());
                if (local != null) yield local.types().size() == 1 ? local.types().getFirst() : null;
                if (e.name().equals("root")) yield objectType("root");
                yield slots.declarations.containsKey(e.name()) ? objectType(e.name()) : null;
            }
            case Join e -> {
                if (!(e.right() instanceof NameExp child) || env.locals().containsKey(child.name())
                        || !slots.declarations.containsKey(child.name())) yield null;
                yield objectType(child.name());
            }
            case ParentOf e -> {
                Type inner = staticAccessType(e.left(), env);
                yield inner == null ? null : analysis.declaredParentType(inner);
            }
            default -> null;
        };
    }

    private SlotAccess resolveSlotAccess(Exp exp, Environment env) {
        return switch (exp) {
            case This ignored -> {
                boolean live = analysis.isKnownAlive(env.self(), knownAlive);
                yield new SlotAccess(env.self(), live, live && !isDirectlyAlive(env.self()));
            }
            case NameExp e -> {
                Value local = env.locals().get(e.name());
                if (local != null) {
                    if (local.types().size() != 1 || local.kind() != OBJECT || local.terms().size() != 1) yield null;
                    Term t = local.terms().getFirst();
                    Slot s = slotOf(t.value());
                    if (s == null) yield null;
                    if (t.active().isTrue()) yield new SlotAccess(s, true, false);
                    boolean live = t.active().equals(s.alive()) && analysis.isKnownAlive(s, knownAlive);
                    yield new SlotAccess(s, live, live && !isDirectlyAlive(s));
                }
                if (e.name().equals("root")) yield new SlotAccess(slots.root, true, false);
                ClaferDecl d = slots.declarations.get(e.name());
                if (d == null) yield null;
                List<Slot> extent = slots.extent(d);
                if (extent.size() != 1) yield null;
                Slot s = extent.getFirst();
                boolean live = analysis.isKnownAlive(s, knownAlive);
                yield new SlotAccess(s, live, live && !isDirectlyAlive(s));
            }
            case ParentOf e -> {
                SlotAccess inner = resolveSlotAccess(e.left(), env);
                if (inner == null || inner.slot() == slots.root) yield null;
                boolean live = inner.guaranteedLive() && analysis.isKnownAlive(inner.slot(), knownAlive);
                boolean usedFact = live && (inner.usedFact() || !isDirectlyAlive(inner.slot()));
                yield new SlotAccess(inner.slot().parent(), live, usedFact);
            }
            case Join e -> {
                if (!(e.right() instanceof NameExp child) || env.locals().containsKey(child.name())) yield null;
                SlotAccess parent = resolveSlotAccess(e.left(), env);
                if (parent == null) yield null;
                Slot c = analysis.uniqueChild(parent.slot(), child.name());
                if (c == null) yield null;
                boolean live = parent.guaranteedLive() && analysis.isKnownAlive(c, knownAlive);
                boolean usedFact = live && (parent.usedFact() || !isDirectlyAlive(c));
                yield new SlotAccess(c, live, usedFact);
            }
            default -> null;
        };
    }
}
