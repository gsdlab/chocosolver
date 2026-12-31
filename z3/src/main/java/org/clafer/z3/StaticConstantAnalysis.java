package org.clafer.z3;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.Core;
import org.clafer.frontend.Ir.*;
import org.clafer.frontend.Lexer;
import org.clafer.z3.ExpressionEncoder.Type;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;

/**
 * Lightweight static analysis for the Z3 encoder:
 * <ul>
 *   <li>Tracks mandatory-presence roots so liveness implications can be answered in Java.</li>
 *   <li>Collects statically fixed singleton reference targets from structural singleton domains
 *       and static model constraints so dead quantifier pairs can be pruned before building Z3 ASTs.</li>
 *   <li>Detects expressions guaranteed to be defined (total) and symmetric quantifier variable pairs.</li>
 * </ul>
 */
final class StaticConstantAnalysis {
    record ConstantValue(Kind kind, Object value) {
        /** Compares two constant values under Clafer's numeric promotion rules. */
        boolean sameValue(ConstantValue other, NumericEncoding numbers) {
            if (kind == other.kind) return Objects.equals(value, other.value);
            if (kind == Kind.INTEGER && other.kind == Kind.DECIMAL)
                return ((BigInteger) value).multiply(numbers.scale).equals(other.value);
            if (kind == Kind.DECIMAL && other.kind == Kind.INTEGER)
                return value.equals(((BigInteger) other.value).multiply(numbers.scale));
            return false;
        }
    }

    record FixedRef(Slot guard, ConstantValue target, boolean mustBeAlive, boolean structural, Constraint source) {}

    private static final FixedRef CONFLICT = new FixedRef(null, null, false, false, null);

    private final SlotAllocator slots;
    private final NumericEncoding numbers;
    private final GuardedLowering lowering;
    /** Highest ancestor of each slot (by id) whose liveness structurally implies this slot's liveness. */
    private final Slot[] mandatoryRoot;
    /** Statically fixed singleton targets keyed by reference slot id; {@link #CONFLICT} marks disagreement. */
    private final FixedRef[] fixedRefs;
    /** Cached unique child lookup: {@code uniqueChildren.get(parent.id()).get(declName)} -> unique slot or null. */
    private final List<Map<String, Slot>> uniqueChildren;
    /** Cached check that dereferencing a declared object type (or union) is valid and always defined. */
    private final Map<String, Boolean> totalRefTargets = new HashMap<>();
    private static final Slot AMBIGUOUS_CHILD = new Slot(-1, null, null, null, null, Kind.OBJECT);
    private boolean analyzedConstraints;

    StaticConstantAnalysis(SlotAllocator slots, NumericEncoding numbers, GuardedLowering lowering) {
        this.slots = slots;
        this.numbers = numbers;
        this.lowering = lowering;
        int totalSlots = slots.slots.size() + 1;
        this.mandatoryRoot = new Slot[totalSlots];
        this.fixedRefs = new FixedRef[totalSlots];
        this.uniqueChildren = new ArrayList<>(totalSlots);
        for (int i = 0; i < totalSlots; i++) uniqueChildren.add(null);
        computeMandatoryRoots();
        collectStructuralFixedRefs();
    }

    private void computeMandatoryRoots() {
        mandatoryRoot[0] = slots.root;
        // Count how many slots in each (parent, declaration) local extent exist (including subtypes).
        Map<Slot, Map<ClaferDecl, Integer>> localExtentCounts = new IdentityHashMap<>();
        for (Slot s : slots.slots) {
            Map<ClaferDecl, Integer> counts = localExtentCounts.computeIfAbsent(s.parent(), k -> new IdentityHashMap<>());
            for (ClaferDecl ancestor : slots.hierarchy(s.declaration()))
                counts.merge(ancestor, 1, Integer::sum);
        }
        // Slots are allocated in parent-before-child order, so parent's mandatoryRoot is already computed.
        for (Slot s : slots.slots) {
            int localSize = localExtentCounts.getOrDefault(s.parent(), Map.of()).getOrDefault(s.declaration(), 0);
            boolean mandatoryUnderParent = localSize == 1 && s.declaration().card().low() >= 1;
            mandatoryRoot[s.id()] = mandatoryUnderParent ? mandatoryRoot[s.parent().id()] : s;
        }
    }

    private void collectStructuralFixedRefs() {
        for (Slot s : slots.slots) {
            if (s.reference() == null || s.kind() != Kind.OBJECT) continue;
            RefDecl ref = slots.reference(s.declaration());
            if (ref == null) continue;
            ClaferDecl targetDecl = slots.declarations.get(ref.target().text());
            if (targetDecl == null) continue;
            List<Slot> extent = slots.extent(targetDecl);
            if (extent.size() == 1) {
                Slot target = extent.getFirst();
                // Structural live-reference-target forces: s.alive() => (target.alive() && s.ref = target.id).
                fixedRefs[s.id()] = new FixedRef(s, new ConstantValue(Kind.OBJECT, target.id()), false, true, null);
            }
        }
    }

    /** Collects constant-reference facts implied by static model constraints. */
    void analyzeModel(Model model) {
        if (slots.temporal || analyzedConstraints) return;
        analyzedConstraints = true;
        collectConstraints(model.elements(), null);
    }

    private void collectConstraints(List<Element> elements, ClaferDecl attachment) {
        for (Element element : elements) {
            switch (element) {
                case ClaferDecl d -> collectConstraints(d.elements(), d);
                case Constraint c -> {
                    List<Slot> contexts = attachment == null ? List.of(slots.root) : slots.extent(attachment);
                    for (Slot self : contexts) extractFacts(c.exp(), self, c);
                }
                case RootBlock r -> collectConstraints(new ArrayList<Element>(r.constraints()), null);
                case EnumDecl e -> {}
            }
        }
    }

    private void extractFacts(Exp exp, Slot self, Constraint source) {
        if (exp instanceof Call call && lowering.markers.contains(call.function())) {
            extractFacts(call.args().getFirst(), self, source);
            return;
        }
        if (exp instanceof Binary b) {
            if (b.op() == BinaryOp.AND) {
                for (Exp op : b.operands()) extractFacts(op, self, source);
                return;
            }
            if (b.op() == BinaryOp.IMPLIES && b.operands().size() == 2) {
                Exp lhs = b.operands().get(0), rhs = b.operands().get(1);
                if (lhs instanceof QuantifiedSet qs && qs.quantifier() == Quantifier.SOME) {
                    Slot guardSlot = resolveGuaranteedLiveSlot(qs.set(), self);
                    if (guardSlot != null) {
                        // `some qs.set` is guaranteed true whenever `self` is alive.
                        extractFacts(rhs, self, source);
                        return;
                    }
                    // Optional initializer form: `(some base) => (base.dref = const)`.
                    // Sound only when `guardedRef.alive()` structurally implies `some qs.set()`
                    // (excluding e.g. `some child.parent`, where `child` may be absent while `parent` is alive).
                    Slot guardedRef = resolveUniqueSlot(qs.set(), self);
                    if (guardedRef != null && guardedRef.reference() != null
                            && slotAliveImpliesPath(qs.set(), self, guardedRef))
                        extractGuardedEquality(rhs, self, guardedRef, source);
                }
                return;
            }
            if (b.op() == BinaryOp.EQ && b.operands().size() == 2) {
                extractEquality(b.operands().get(0), b.operands().get(1), self, true, null, source);
                extractEquality(b.operands().get(1), b.operands().get(0), self, true, null, source);
            }
        }
    }

    private void extractGuardedEquality(Exp exp, Slot self, Slot guardedRef, Constraint source) {
        if (exp instanceof Call call && lowering.markers.contains(call.function())) {
            extractGuardedEquality(call.args().getFirst(), self, guardedRef, source);
            return;
        }
        if (exp instanceof Binary b && b.op() == BinaryOp.EQ && b.operands().size() == 2) {
            extractEquality(b.operands().get(0), b.operands().get(1), self, false, guardedRef, source);
            extractEquality(b.operands().get(1), b.operands().get(0), self, false, guardedRef, source);
        }
    }

    private void extractEquality(Exp lhs, Exp rhs, Slot self, boolean unconditional, Slot requiredRefSlot, Constraint source) {
        if (!(lhs instanceof Dref dref)) return;
        Slot refSlot = resolveUniqueSlot(dref.left(), self);
        if (refSlot == null || refSlot.reference() == null) return;
        if (requiredRefSlot != null && refSlot != requiredRefSlot) return;
        ConstantValue raw = resolveConstantSingleton(rhs, self);
        if (raw == null) return;
        ConstantValue converted = convertToSlotKind(raw, refSlot.kind());
        if (converted == null) return;
        // When unconditional, equality with a guaranteed-nonempty singleton forces `refSlot.alive()` under `self.alive()`.
        // When guarded by `some base`, `refSlot.alive()` implies `some base` only if every ancestor is alive (always true
        // for `this.child` paths); checking `guaranteedAliveGiven(dref.left(), refSlot)` ensures `refSlot.alive() => some base`.
        if (!unconditional && !slotAliveImpliesPath(dref.left(), self, refSlot)) return;
        recordFixedRef(refSlot, new FixedRef(self, converted, unconditional, false, source));
    }

    private boolean slotAliveImpliesPath(Exp path, Slot self, Slot refSlot) {
        // For `this`, `this.c`, `this.c1.c2`, or top-level unique `C.c`, the target slot's liveness
        // implies all its ancestor slots are alive; verify the path starts from an ancestor of refSlot.
        return switch (path) {
            case This ignored -> isAncestor(self, refSlot);
            case NameExp n -> {
                if (n.name().equals("root")) yield true;
                ClaferDecl d = slots.declarations.get(n.name());
                yield d != null && slots.extent(d).size() == 1 && isAncestor(slots.extent(d).getFirst(), refSlot);
            }
            case Join j -> j.right() instanceof NameExp && slotAliveImpliesPath(j.left(), self, refSlot);
            default -> false;
        };
    }

    private void recordFixedRef(Slot refSlot, FixedRef candidate) {
        FixedRef existing = fixedRefs[refSlot.id()];
        if (existing == null) {
            fixedRefs[refSlot.id()] = candidate;
            return;
        }
        if (existing == CONFLICT) return;
        if (!existing.target().sameValue(candidate.target(), numbers)) {
            fixedRefs[refSlot.id()] = CONFLICT;
            return;
        }
        // Same target value: keep the stronger fact (structural > always-alive guard > mustBeAlive).
        if (existing.structural()) return;
        boolean candAlways = alwaysAlive(candidate.guard());
        boolean existAlways = alwaysAlive(existing.guard());
        if (candidate.structural()
                || (candAlways && !existAlways)
                || (candAlways == existAlways && !existing.mustBeAlive() && candidate.mustBeAlive())) {
            fixedRefs[refSlot.id()] = candidate;
        }
    }

    private ConstantValue convertToSlotKind(ConstantValue value, Kind slotKind) {
        if (value.kind() == slotKind) return value;
        if (value.kind() == Kind.INTEGER && slotKind == Kind.DECIMAL)
            return new ConstantValue(Kind.DECIMAL, ((BigInteger) value.value()).multiply(numbers.scale));
        if (value.kind() == Kind.DECIMAL && slotKind == Kind.INTEGER) {
            BigInteger[] qr = ((BigInteger) value.value()).divideAndRemainder(numbers.scale);
            if (qr[1].signum() == 0) return new ConstantValue(Kind.INTEGER, qr[0]);
        }
        return null;
    }

    private ConstantValue resolveConstantSingleton(Exp exp, Slot self) {
        return switch (exp) {
            case IntLit e -> new ConstantValue(Kind.INTEGER, BigInteger.valueOf(e.value()));
            case DecimalLit e -> parseDecimal(e.text(), false);
            case StringLit e -> new ConstantValue(Kind.STRING, Lexer.unescape(e.text()));
            case Unary u when u.op() == UnaryOp.MINUS -> switch (u.arg()) {
                case IntLit e -> new ConstantValue(Kind.INTEGER, BigInteger.valueOf(e.value()).negate());
                case DecimalLit e -> parseDecimal(e.text(), true);
                default -> null;
            };
            case This ignored -> new ConstantValue(Kind.OBJECT, self.id());
            case NameExp ignored -> {
                Slot s = resolveGuaranteedLiveSlot(exp, self);
                yield s == null ? null : new ConstantValue(Kind.OBJECT, s.id());
            }
            case Join ignored -> {
                Slot s = resolveGuaranteedLiveSlot(exp, self);
                yield s == null ? null : new ConstantValue(Kind.OBJECT, s.id());
            }
            case ParentOf ignored -> {
                Slot s = resolveGuaranteedLiveSlot(exp, self);
                yield s == null ? null : new ConstantValue(Kind.OBJECT, s.id());
            }
            default -> null;
        };
    }

    ConstantValue parseDecimal(String text, boolean negate) {
        try {
            BigInteger scaled = new BigDecimal(text).movePointRight(numbers.digits).toBigIntegerExact();
            return new ConstantValue(Kind.DECIMAL, negate ? scaled.negate() : scaled);
        } catch (ArithmeticException | NumberFormatException ignored) {
            return null;
        }
    }

    /** Resolves an object navigation expression that can match at most one slot (without locals). */
    private Slot resolveUniqueSlot(Exp exp, Slot self) {
        return switch (exp) {
            case This ignored -> self;
            case NameExp e -> {
                if (e.name().equals("root")) yield slots.root;
                ClaferDecl d = slots.declarations.get(e.name());
                if (d == null) yield null;
                List<Slot> extent = slots.extent(d);
                yield extent.size() == 1 ? extent.getFirst() : null;
            }
            case ParentOf e -> {
                Slot s = resolveUniqueSlot(e.left(), self);
                yield s == null || s == slots.root ? null : s.parent();
            }
            case Join e -> {
                if (!(e.right() instanceof NameExp child)) yield null;
                Slot parent = resolveUniqueSlot(e.left(), self);
                yield parent == null ? null : uniqueChild(parent, child.name());
            }
            default -> null;
        };
    }

    /** Resolves an object navigation expression whose entire chain is guaranteed live whenever {@code self} is alive. */
    private Slot resolveGuaranteedLiveSlot(Exp exp, Slot self) {
        return switch (exp) {
            case This ignored -> self;
            case NameExp e -> {
                if (e.name().equals("root")) yield slots.root;
                ClaferDecl d = slots.declarations.get(e.name());
                if (d == null) yield null;
                List<Slot> extent = slots.extent(d);
                if (extent.size() != 1) yield null;
                Slot target = extent.getFirst();
                yield guaranteedAliveGiven(target, self) ? target : null;
            }
            case ParentOf e -> {
                Slot inner = resolveGuaranteedLiveSlot(e.left(), self);
                yield inner == null || inner == slots.root ? null : inner.parent();
            }
            case Join e -> {
                if (!(e.right() instanceof NameExp child)) yield null;
                Slot parent = resolveGuaranteedLiveSlot(e.left(), self);
                if (parent == null) yield null;
                Slot c = uniqueChild(parent, child.name());
                yield c != null && guaranteedAliveGiven(c, self) ? c : null;
            }
            default -> null;
        };
    }

    /** Returns the unique child slot of {@code parent} matching {@code declName}, or {@code null} if 0 or >1. */
    Slot uniqueChild(Slot parent, String declName) {
        Map<String, Slot> map = uniqueChildren.get(parent.id());
        if (map == null) {
            map = new HashMap<>();
            for (Slot child : slots.childrenOf(parent)) {
                for (ClaferDecl ancestor : slots.hierarchy(child.declaration())) {
                    String name = ancestor.name().text();
                    Slot prev = map.putIfAbsent(name, child);
                    if (prev != null && prev != child) map.put(name, AMBIGUOUS_CHILD);
                }
            }
            uniqueChildren.set(parent.id(), map);
        }
        Slot found = map.get(declName);
        return found == AMBIGUOUS_CHILD ? null : found;
    }

    boolean alwaysAlive(Slot slot) {
        return mandatoryRoot[slot.id()] == slots.root;
    }

    boolean isAncestor(Slot ancestor, Slot slot) {
        for (Slot cur = slot; cur != null; cur = cur.parent()) if (cur == ancestor) return true;
        return false;
    }

    /** Whether {@code given.alive()} structurally implies {@code target.alive()}. */
    boolean guaranteedAliveGiven(Slot target, Slot given) {
        Slot root = mandatoryRoot[target.id()];
        return root == slots.root || isAncestor(root, given);
    }

    /** Whether any slot in {@code knownAlive} structurally implies {@code target.alive()}. */
    boolean isKnownAlive(Slot target, List<Slot> knownAlive) {
        Slot root = mandatoryRoot[target.id()];
        if (root == slots.root) return true;
        for (int i = 0; i < knownAlive.size(); i++)
            if (isAncestor(root, knownAlive.get(i))) return true;
        return false;
    }

    /**
     * Returns the statically fixed reference fact for {@code refSlot}, or {@code null} if unknown,
     * conflicting, disallowed, or sourced from {@code currentConstraint} itself.
     */
    FixedRef fixedRef(Slot refSlot, Constraint currentConstraint, boolean allowFixedRefPruning) {
        if (!allowFixedRefPruning) return null;
        FixedRef ref = fixedRefs[refSlot.id()];
        if (ref == null || ref == CONFLICT) return null;
        if (!ref.structural() && currentConstraint != null && ref.source() == currentConstraint) return null;
        return ref;
    }

    // ------------------------------------------------------------------
    // Total (always-defined) expression analysis
    // ------------------------------------------------------------------

    /**
     * Returns {@code true} only when {@code exp} is guaranteed to evaluate without throwing
     * {@link UnsupportedModel} and with {@code defined == true} in static evaluation.
     */
    boolean isAlwaysDefined(Exp exp, Type selfType, Map<String, Type> localTypes, Map<Exp, Boolean> cache) {
        Boolean cached = cache.get(exp);
        if (cached != null) return cached;
        boolean result = staticDefinedType(exp, selfType, localTypes) != null;
        cache.put(exp, result);
        return result;
    }

    /** Returns the static unary {@link Type} of {@code exp} if provably always defined, or {@code null} otherwise. */
    private Type staticDefinedType(Exp exp, Type selfType, Map<String, Type> localTypes) {
        return switch (exp) {
            case This ignored -> selfType;
            case NameExp e -> {
                if (localTypes.containsKey(e.name())) yield localTypes.get(e.name());
                if (e.name().equals("root")) yield new Type(Kind.OBJECT, "root");
                yield slots.declarations.containsKey(e.name()) ? new Type(Kind.OBJECT, e.name()) : null;
            }
            case IntLit ignored -> new Type(Kind.INTEGER, null);
            case BitVecLit e -> new Type(Kind.BITVEC, null, e.width());
            case DecimalLit e -> parseDecimal(e.text(), false) != null ? new Type(Kind.DECIMAL, null) : null;
            case NoClafer ignored -> new Type(Kind.OBJECT, null);
            case DoubleLit ignored -> null; // Conservative: avoids DOUBLE scalar extraction / DOUBLE->REAL conversion.
            case StringLit ignored -> null; // Conservative: avoids STRING scalar extraction.
            case Join e -> {
                Type left = staticDefinedType(e.left(), selfType, localTypes);
                if (left == null || left.kind() != Kind.OBJECT) yield null;
                if (!(e.right() instanceof NameExp n)
                        || !slots.declarations.containsKey(n.name())) yield null;
                yield new Type(Kind.OBJECT, n.name());
            }
            case ParentOf e -> {
                Type left = staticDefinedType(e.left(), selfType, localTypes);
                if (left == null || left.kind() != Kind.OBJECT) yield null;
                yield declaredParentType(left);
            }
            case Dref e -> {
                Type left = staticDefinedType(e.left(), selfType, localTypes);
                if (left == null || left.kind() != Kind.OBJECT) yield null;
                yield definedRefTarget(left);
            }
            case Unary e -> switch (e.op()) {
                case NOT -> {
                    Type arg = staticDefinedType(e.arg(), selfType, localTypes);
                    yield arg != null && arg.kind() == Kind.BOOLEAN ? arg : null;
                }
                case CARD -> staticDefinedType(e.arg(), selfType, localTypes) != null ? new Type(Kind.INTEGER, null) : null;
                case MINUS, MIN, MAX -> {
                    Type arg = staticDefinedType(e.arg(), selfType, localTypes);
                    yield arg != null && isExactNumeric(arg.kind()) ? arg : null;
                }
                case SUM, PRODUCT -> staticDefinedAggregate(e.arg(), selfType, localTypes);
                case SUM_VALUES, PRODUCT_VALUES -> {
                    Type arg = staticDefinedType(e.arg(), selfType, localTypes);
                    yield arg != null && isExactNumeric(arg.kind()) ? arg : null;
                }
                case LENGTH, INVERSE, CLOSURE, REFLEXIVE_CLOSURE -> null;
            };
            case Binary e -> staticDefinedBinary(e, selfType, localTypes);
            // Conservative: a filtered aggregate's body may be partial for selected members.
            case FilteredAggregate ignored -> null;
            case IfThenElse e -> {
                Type cond = staticDefinedType(e.condition(), selfType, localTypes);
                if (cond == null || cond.kind() != Kind.BOOLEAN) yield null;
                Type t = staticDefinedType(e.then(), selfType, localTypes);
                Type f = staticDefinedType(e.otherwise(), selfType, localTypes);
                yield t == null || f == null ? null : definedCommon(t, f);
            }
            case QuantifiedSet e -> {
                if (e.quantifier() == Quantifier.ALL) yield null;
                yield staticDefinedType(e.set(), selfType, localTypes) != null ? new Type(Kind.BOOLEAN, null) : null;
            }
            case Quantified e -> {
                Map<String, Type> nested = new HashMap<>(localTypes);
                for (Decl d : e.decls()) {
                    Type setType = staticDefinedType(d.set(), selfType, nested);
                    if (setType == null) yield null;
                    for (Name local : d.locals()) nested.put(local.text(), setType);
                }
                Type body = staticDefinedType(e.body(), selfType, nested);
                yield body != null && body.kind() == Kind.BOOLEAN ? body : null;
            }
            case Call e -> {
                if (lowering.markers.contains(e.function()))
                    yield staticDefinedType(e.args().getFirst(), selfType, localTypes);
                if (!e.isLet()) yield null;
                Type bound = staticDefinedType(e.args().get(1), selfType, localTypes);
                if (bound == null) yield null;
                Map<String, Type> nested = new HashMap<>(localTypes);
                nested.put(((NameExp) e.args().getFirst()).name(), bound);
                yield staticDefinedType(e.args().get(2), selfType, nested);
            }
            case RelationOf ignored -> null;
            case Cast ignored -> null;
            case Connected ignored -> null;
            case ConstantSet ignored -> null;
            case Temporal ignored -> null;
            case Anchor ignored -> null;
            case Pattern ignored -> null;
            case Transition ignored -> null;
        };
    }

    private Type staticDefinedAggregate(Exp exp, Type selfType, Map<String, Type> localTypes) {
        if (exp instanceof Binary b && b.op() == BinaryOp.UNION) {
            Type result = null;
            for (Exp op : b.operands()) {
                Type t = staticDefinedAggregate(op, selfType, localTypes);
                if (t == null) return null;
                result = result == null ? t : definedCommon(result, t);
                if (result == null) return null;
            }
            return result;
        }
        Type heads = staticDefinedType(exp, selfType, localTypes);
        if (heads == null || heads.kind() != Kind.OBJECT) return null;
        Type target = definedRefTarget(heads);
        return target != null && isExactNumeric(target.kind()) ? target : null;
    }

    private Type staticDefinedBinary(Binary e, Type selfType, Map<String, Type> localTypes) {
        if (e.operands().isEmpty()) return null;
        Type result = staticDefinedType(e.operands().getFirst(), selfType, localTypes);
        if (result == null) return null;
        for (int i = 1; i < e.operands().size(); i++) {
            Type right = staticDefinedType(e.operands().get(i), selfType, localTypes);
            if (right == null) return null;
            result = switch (e.op()) {
                case AND, OR, IMPLIES, IFF, XOR ->
                        result.kind() == Kind.BOOLEAN && right.kind() == Kind.BOOLEAN ? result : null;
                case EQ, NE, IN, NOT_IN -> definedCommon(result, right) != null ? new Type(Kind.BOOLEAN, null) : null;
                case UNION, DIFF, INTER -> definedCommon(result, right);
                case LT, LE, GT, GE -> isExactNumeric(result.kind()) && isExactNumeric(right.kind())
                        ? new Type(Kind.BOOLEAN, null) : null;
                case ADD, SUB, MUL, DECIMAL_MUL -> isExactNumeric(result.kind()) && isExactNumeric(right.kind())
                        ? definedCommon(result, right) : null;
                case DIV, DECIMAL_DIV, MOD, DOMAIN, RANGE -> null;
            };
            if (result == null) return null;
        }
        return result;
    }

    private static boolean isExactNumeric(Kind kind) {
        return kind == Kind.INTEGER || kind == Kind.DECIMAL || kind == Kind.REAL;
    }

    private Type definedCommon(Type a, Type b) {
        if (a.kind() == Kind.OBJECT && b.kind() == Kind.OBJECT) {
            if (a.objectType() == null) return b;
            if (b.objectType() == null) return a;
            Set<String> names = new TreeSet<>(List.of(a.objectType().split("\\|")));
            names.addAll(List.of(b.objectType().split("\\|")));
            return new Type(Kind.OBJECT, String.join("|", names));
        }
        if (a.kind() == b.kind()) return a.bitWidth() == b.bitWidth() ? a : null;
        if (isExactNumeric(a.kind()) && isExactNumeric(b.kind()))
            return new Type(numbers.common(a.kind(), b.kind()), null);
        return null;
    }

    Type declaredParentType(Type source) {
        Type target = null;
        // A subtype may be contained under a different declaration than its abstract supertype.
        // Match buildParentRelation's candidate parents before falling back to declared parents:
        // missing a DOUBLE parent could incorrectly certify a skipped expression as total.
        if (source.objectType() != null) for (String uid : source.objectType().split("\\|")) {
            ClaferDecl d = slots.declarations.get(uid);
            if (d == null) continue;
            for (Slot s : slots.extent(d)) {
                Slot parent = s.parent();
                Type t = new Type(Kind.OBJECT,
                        parent == slots.root ? "root" : parent.declaration().name().text());
                target = target == null ? t : definedCommon(target, t);
                if (target == null) return null;
            }
        }
        if (target != null) return target;
        if (source.objectType() != null) for (String uid : source.objectType().split("\\|")) {
            String parent = slots.parents.get(uid);
            Type t = new Type(Kind.OBJECT, parent == null ? "root" : parent);
            target = target == null ? t : definedCommon(target, t);
            if (target == null) return null;
        }
        return target == null ? new Type(Kind.OBJECT, null) : target;
    }

    /** Returns {@code true} iff dereferencing {@code source} is valid and guaranteed to have {@code defined == true}. */
    boolean isTotalRefTarget(Type source) {
        if (source == null || source.kind() != Kind.OBJECT
                || source.objectType() == null || source.objectType().isEmpty()) return false;
        return totalRefTargets.computeIfAbsent(source.objectType(),
                ignored -> definedRefTarget(source) != null);
    }

    /** Returns the reference target type if dereferencing {@code source} is guaranteed valid and total. */
    private Type definedRefTarget(Type source) {
        if (source.objectType() == null || source.objectType().isEmpty()) return null;
        Type target = null;
        for (String uid : source.objectType().split("\\|")) {
            ClaferDecl d = slots.declarations.get(uid);
            RefDecl r = d == null ? null : slots.reference(d);
            if (r == null) return null;
            Kind kind = SlotAllocator.kind(r.target().text());
            if (kind == Kind.DOUBLE) return null; // Avoids DOUBLE scalar extraction or DOUBLE->REAL NaN/Inf guards.
            Type t = new Type(kind, kind == Kind.OBJECT ? r.target().text() : null,
                    kind == Kind.BITVEC ? SlotAllocator.bitWidth(r.target().text()) : 0);
            target = target == null ? t : definedCommon(target, t);
            if (target == null) return null;
        }
        if (target == null) return null;
        // Even if the declared target is REAL, check that no concrete subtype refines it to DOUBLE.
        if (target.kind() == Kind.REAL) {
            for (String uid : source.objectType().split("\\|")) {
                ClaferDecl d = slots.declarations.get(uid);
                if (d != null) for (Slot s : slots.extent(d)) if (s.kind() == Kind.DOUBLE) return null;
            }
        }
        return target;
    }

    // ------------------------------------------------------------------
    // Quantifier variable-pair symmetry detection
    // ------------------------------------------------------------------

    /**
     * Checks whether swapping adjacent variables {@code u} and {@code v} declared in
     * {@code q.decls().get(declaration)} preserves the exact semantics (truth and definedness)
     * of all subsequent declarations and {@code q.body()}.
     */
    boolean isSymmetricPair(Quantified q, int declaration, String u, String v, Type selfType, Map<String, Type> localTypes) {
        Quantifier kind = q.quantifier();
        if (kind != Quantifier.ALL && kind != Quantifier.SOME && kind != Quantifier.NO) return false;
        if (u.equals(v)) return false;
        Map<String, Type> scoped = localTypes;
        if (declaration + 1 < q.decls().size()) {
            scoped = new HashMap<>(localTypes);
            for (int i = declaration + 1; i < q.decls().size(); i++) {
                Decl later = q.decls().get(i);
                for (Name name : later.locals()) if (name.text().equals(u) || name.text().equals(v)) return false;
                if (!isSwapped(later.set(), later.set(), u, v, selfType, scoped, false, false)) return false;
                Type laterType = staticDefinedType(later.set(), selfType, scoped);
                for (Name name : later.locals()) scoped.put(name.text(), laterType);
            }
        }
        return isSwapped(q.body(), q.body(), u, v, selfType, scoped, false, false);
    }

    private boolean isSwapped(Exp a, Exp b, String u, String v, Type selfType, Map<String, Type> localTypes,
            boolean preserveUnionOrder, boolean relation) {
        if (a.getClass() != b.getClass()) return false;
        return switch (a) {
            case This ignored -> true;
            case NoClafer ignored -> true;
            case IntLit x -> x.value() == ((IntLit) b).value();
            case BitVecLit x -> x.width() == ((BitVecLit) b).width() && x.value().equals(((BitVecLit) b).value());
            case DecimalLit x -> x.text().equals(((DecimalLit) b).text());
            case DoubleLit x -> x.text().equals(((DoubleLit) b).text());
            case StringLit x -> x.text().equals(((StringLit) b).text());
            case NameExp x -> {
                String bName = ((NameExp) b).name();
                if (relation && slots.declarations.containsKey(x.name())) {
                    yield x.name().equals(bName);
                }
                String expected = x.name().equals(u) ? v : x.name().equals(v) ? u : x.name();
                yield expected.equals(bName);
            }
            case Join x -> {
                Join y = (Join) b;
                yield isSwapped(x.left(), y.left(), u, v, selfType, localTypes, preserveUnionOrder, relation)
                        && isSwapped(x.right(), y.right(), u, v, selfType, localTypes, preserveUnionOrder, true);
            }
            case Dref x -> isSwapped(x.left(), ((Dref) b).left(), u, v, selfType, localTypes, preserveUnionOrder, false);
            case ParentOf x -> isSwapped(x.left(), ((ParentOf) b).left(), u, v, selfType, localTypes, preserveUnionOrder, false);
            case Unary x -> {
                Unary y = (Unary) b;
                if (x.op() != y.op()) yield false;
                boolean argPreserve = switch (x.op()) {
                    case PRODUCT, PRODUCT_VALUES -> {
                        // Fixed-point decimal multiplication rounds per step and is not associative;
                        // preserve collection order unless the aggregate is provably pure INTEGER
                        // (REAL products can still fold nested DECIMAL unions before promoting).
                        Type t = staticDefinedType(x, selfType, localTypes);
                        yield t == null || t.kind() != Kind.INTEGER || preserveUnionOrder;
                    }
                    case INVERSE, MIN, MAX -> preserveUnionOrder;
                    default -> false;
                };
                boolean argRelation = switch (x.op()) {
                    case INVERSE, CLOSURE, REFLEXIVE_CLOSURE -> true;
                    default -> false;
                };
                yield isSwapped(x.arg(), y.arg(), u, v, selfType, localTypes, argPreserve, argRelation);
            }
            case Binary x -> isSwappedBinary(x, (Binary) b, u, v, selfType, localTypes, preserveUnionOrder, relation);
            // Conservative: never prune a symmetric pair through a filtered aggregate.
            case FilteredAggregate ignored -> false;
            case IfThenElse x -> {
                IfThenElse y = (IfThenElse) b;
                yield isSwapped(x.condition(), y.condition(), u, v, selfType, localTypes, false, false)
                        && isSwapped(x.then(), y.then(), u, v, selfType, localTypes, preserveUnionOrder, relation)
                        && isSwapped(x.otherwise(), y.otherwise(), u, v, selfType, localTypes, preserveUnionOrder, relation);
            }
            case QuantifiedSet x -> {
                QuantifiedSet y = (QuantifiedSet) b;
                yield x.quantifier() == y.quantifier()
                        && isSwapped(x.set(), y.set(), u, v, selfType, localTypes, false, false);
            }
            case Quantified x -> {
                Quantified y = (Quantified) b;
                if (x.quantifier() != y.quantifier() || x.decls().size() != y.decls().size()) yield false;
                Map<String, Type> nested = new HashMap<>(localTypes);
                for (int i = 0; i < x.decls().size(); i++) {
                    Decl dx = x.decls().get(i), dy = y.decls().get(i);
                    if (dx.disjoint() != dy.disjoint() || dx.locals().size() != dy.locals().size()) yield false;
                    for (int j = 0; j < dx.locals().size(); j++) {
                        String n = dx.locals().get(j).text();
                        if (!n.equals(dy.locals().get(j).text()) || n.equals(u) || n.equals(v)) yield false;
                    }
                    if (!isSwapped(dx.set(), dy.set(), u, v, selfType, nested, false, false)) yield false;
                    Type setType = staticDefinedType(dx.set(), selfType, nested);
                    for (Name local : dx.locals()) nested.put(local.text(), setType);
                }
                yield isSwapped(x.body(), y.body(), u, v, selfType, nested, false, false);
            }
            case Call x -> {
                Call y = (Call) b;
                if (!x.function().equals(y.function()) || x.args().size() != y.args().size()) yield false;
                if (x.isLet()) {
                    String name = ((NameExp) x.args().getFirst()).name();
                    if (!name.equals(((NameExp) y.args().getFirst()).name()) || name.equals(u) || name.equals(v))
                        yield false;
                    // ExpressionEncoder.let() captures occurrences in operand order when the body aggregates;
                    // preserve collection order on the RHS if it can flow into a product aggregate.
                    boolean rhsPreserve = preserveUnionOrder || containsProduct(x.args().get(2));
                    if (!isSwapped(x.args().get(1), y.args().get(1), u, v, selfType, localTypes, rhsPreserve, false))
                        yield false;
                    Map<String, Type> nested = new HashMap<>(localTypes);
                    Type bound = staticDefinedType(x.args().get(1), selfType, localTypes);
                    nested.put(name, bound);
                    yield isSwapped(x.args().get(2), y.args().get(2), u, v, selfType, nested, preserveUnionOrder, relation);
                }
                boolean argPreserve = lowering.markers.contains(x.function()) && preserveUnionOrder;
                for (int i = 0; i < x.args().size(); i++)
                    if (!isSwapped(x.args().get(i), y.args().get(i), u, v, selfType, localTypes, argPreserve, false)) yield false;
                yield true;
            }
            case Cast x -> {
                Cast y = (Cast) b;
                yield x.up() == y.up() && sameNames(x.type(), y.type())
                        && isSwapped(x.base(), y.base(), u, v, selfType, localTypes, preserveUnionOrder, relation);
            }
            case RelationOf x -> {
                RelationOf y = (RelationOf) b;
                yield x.isDref() == y.isDref() && x.clafer().text().equals(y.clafer().text());
            }
            case Connected x -> {
                Connected y = (Connected) b;
                yield x.directed() == y.directed()
                        && isSwapped(x.nodes(), y.nodes(), u, v, selfType, localTypes, false, false)
                        && isSwapped(x.relation(), y.relation(), u, v, selfType, localTypes, false, true);
            }
            case ConstantSet x -> {
                ConstantSet y = (ConstantSet) b;
                yield sameNames(x.type(), y.type()) && x.rows().equals(y.rows());
            }
            case Temporal x -> {
                Temporal y = (Temporal) b;
                if (x.op() != y.op() || x.args().size() != y.args().size()) yield false;
                for (int i = 0; i < x.args().size(); i++)
                    if (!isSwapped(x.args().get(i), y.args().get(i), u, v, selfType, localTypes, false, false)) yield false;
                yield true;
            }
            case Anchor x -> {
                Anchor y = (Anchor) b;
                yield x.initially() == y.initially()
                        && isSwapped(x.body(), y.body(), u, v, selfType, localTypes, false, false);
            }
            case Pattern ignored -> false;
            case Transition ignored -> false;
        };
    }

    private boolean isSwappedBinary(Binary x, Binary y, String u, String v, Type selfType,
            Map<String, Type> localTypes, boolean preserveUnionOrder, boolean relation) {
        if (x.operands().size() == 2 && y.operands().size() == 2 && isConverse(x.op(), y.op())) {
            return isSwapped(x.operands().get(0), y.operands().get(1), u, v, selfType, localTypes, false, false)
                    && isSwapped(x.operands().get(1), y.operands().get(0), u, v, selfType, localTypes, false, false);
        }
        if (x.op() != y.op()) return false;
        if (x.op() == BinaryOp.IMPLIES && lowering.guards.contains(x) != lowering.guards.contains(y)) return false;

        boolean collectionOp = x.op() == BinaryOp.UNION || x.op() == BinaryOp.INTER
                || x.op() == BinaryOp.DIFF || x.op() == BinaryOp.DOMAIN || x.op() == BinaryOp.RANGE;
        boolean childPreserve = collectionOp && preserveUnionOrder;
        boolean setRelation = relation && (x.op() == BinaryOp.UNION || x.op() == BinaryOp.INTER || x.op() == BinaryOp.DIFF);
        if (isAssociativeCommutative(x, selfType, localTypes, preserveUnionOrder)) {
            List<Exp> xs = new ArrayList<>(), ys = new ArrayList<>();
            flattenOp(x, x.op(), xs);
            flattenOp(y, y.op(), ys);
            if (xs.size() != ys.size()) return false;
            if (xs.size() == 2) {
                return (isSwapped(xs.get(0), ys.get(0), u, v, selfType, localTypes, childPreserve, setRelation)
                        && isSwapped(xs.get(1), ys.get(1), u, v, selfType, localTypes, childPreserve, setRelation))
                        || (isSwapped(xs.get(0), ys.get(1), u, v, selfType, localTypes, childPreserve, setRelation)
                        && isSwapped(xs.get(1), ys.get(0), u, v, selfType, localTypes, childPreserve, setRelation));
            }
            if (xs.size() <= 8)
                return matchPermutation(xs, ys, 0, new boolean[ys.size()], u, v, selfType, localTypes, childPreserve, setRelation);
        }

        if (x.operands().size() != y.operands().size()) return false;
        if (x.operands().size() == 2 && isBinaryCommutative(x, selfType, localTypes, preserveUnionOrder)) {
            return (isSwapped(x.operands().get(0), y.operands().get(0), u, v, selfType, localTypes, childPreserve, setRelation)
                    && isSwapped(x.operands().get(1), y.operands().get(1), u, v, selfType, localTypes, childPreserve, setRelation))
                    || (isSwapped(x.operands().get(0), y.operands().get(1), u, v, selfType, localTypes, childPreserve, setRelation)
                    && isSwapped(x.operands().get(1), y.operands().get(0), u, v, selfType, localTypes, childPreserve, setRelation));
        }
        for (int i = 0; i < x.operands().size(); i++) {
            boolean argRelation = switch (x.op()) {
                case DOMAIN -> i == 1 && relation;
                case RANGE -> i == 0 && relation;
                case UNION, INTER, DIFF -> relation;
                default -> false;
            };
            if (!isSwapped(x.operands().get(i), y.operands().get(i), u, v, selfType, localTypes, childPreserve, argRelation))
                return false;
        }
        return true;
    }

    private boolean matchPermutation(List<Exp> xs, List<Exp> ys, int index, boolean[] used,
            String u, String v, Type selfType, Map<String, Type> localTypes, boolean preserveUnionOrder, boolean relation) {
        if (index == xs.size()) return true;
        Exp x = xs.get(index);
        for (int j = 0; j < ys.size(); j++) {
            if (used[j]) continue;
            if (isSwapped(x, ys.get(j), u, v, selfType, localTypes, preserveUnionOrder, relation)) {
                used[j] = true;
                if (matchPermutation(xs, ys, index + 1, used, u, v, selfType, localTypes, preserveUnionOrder, relation)) return true;
                used[j] = false;
            }
        }
        return false;
    }

    private static void flattenOp(Exp exp, BinaryOp op, List<Exp> out) {
        if (exp instanceof Binary b && b.op() == op) {
            for (Exp child : b.operands()) flattenOp(child, op, out);
        } else out.add(exp);
    }

    private static boolean isConverse(BinaryOp a, BinaryOp b) {
        return a == BinaryOp.LT && b == BinaryOp.GT || a == BinaryOp.GT && b == BinaryOp.LT
                || a == BinaryOp.LE && b == BinaryOp.GE || a == BinaryOp.GE && b == BinaryOp.LE;
    }

    private static boolean containsProduct(Node node) {
        if (node instanceof Unary u && (u.op() == UnaryOp.PRODUCT || u.op() == UnaryOp.PRODUCT_VALUES))
            return true;
        for (Node child : Core.children(node)) if (containsProduct(child)) return true;
        return false;
    }

    private boolean isAssociativeCommutative(Binary x, Type selfType, Map<String, Type> localTypes,
            boolean preserveUnionOrder) {
        if (x.op() == BinaryOp.AND || x.op() == BinaryOp.OR) return true;
        if (x.op() == BinaryOp.UNION || x.op() == BinaryOp.INTER) {
            if (preserveUnionOrder) return false;
            // Reassociating UNION/INTER is unsound when DOUBLE is involved:
            // common(INTEGER, DOUBLE) = DOUBLE rounds integers > 2^53 whereas
            // common(INTEGER, DECIMAL/REAL) is exact, and INTER before vs after
            // DOUBLE -> REAL conversion can change NaN/Infinity definedness.
            Type t = staticDefinedType(x, selfType, localTypes);
            return t != null && t.kind() != Kind.DOUBLE;
        }
        if (x.op() == BinaryOp.ADD) {
            Type t = staticDefinedType(x, selfType, localTypes);
            return t != null && isExactNumeric(t.kind());
        }
        return false;
    }

    private boolean isBinaryCommutative(Binary x, Type selfType, Map<String, Type> localTypes,
            boolean preserveUnionOrder) {
        return switch (x.op()) {
            case EQ, NE, IFF, XOR, MUL, DECIMAL_MUL -> true;
            case UNION, INTER -> !preserveUnionOrder;
            case ADD -> {
                // BinaryOp.ADD is non-commutative on strings (concatenation), commutative on exact numbers.
                Type t = staticDefinedType(x, selfType, localTypes);
                yield t != null && isExactNumeric(t.kind());
            }
            default -> false;
        };
    }

    private static boolean sameNames(List<Name> a, List<Name> b) {
        if (a.size() != b.size()) return false;
        for (int i = 0; i < a.size(); i++) if (!a.get(i).text().equals(b.get(i).text())) return false;
        return true;
    }
}
