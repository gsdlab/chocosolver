package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.Core;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Lexer;
import org.clafer.z3.SlotAllocator.Slot;

/** Lex-leader constraints for actual slot automorphisms, including incoming object references. */
@SuppressWarnings({"rawtypes", "unchecked"})
final class SymmetryBreaking {
    private static final int MAX_RENAMED_REFERENCES = 16;

    static boolean fixedIdentities(Ir.Node node) {
        return node instanceof Ir.ConstantSet c && c.type().stream().anyMatch(n -> SlotAllocator.kind(n.text()) == SlotAllocator.Kind.OBJECT)
                || Core.children(node).stream().anyMatch(SymmetryBreaking::fixedIdentities);
    }

    static void encode(SolverSession session, SlotAllocator slots, Ir.Model model) {
        // Explicit object tables name particular allocated atoms; those are not interchangeable.
        if (slots.fixedIdentities) return;
        Context ctx = session.context;
        StringKeys strings = new StringKeys(ctx, slots, model);
        // Slot/declaration record hashes recursively visit parent and declaration
        // trees. Stable slot IDs avoid repeatedly hashing a large feature model.
        Map<Integer, List<Slot>> children = new LinkedHashMap<>();
        for (Slot slot : slots.slots) children.computeIfAbsent(slot.parent().id(), ignored -> new ArrayList<>()).add(slot);
        // Multi-sibling slots are prefix-ordered by StructuralEncoder. Placing their
        // presence bits in Tier 0 of a single global lex vector keeps every generator
        // compatible with prefix ordering and interchangeable reference leaves.
        Set<Integer> prefixOrdered = new HashSet<>();
        for (List<Slot> siblings : children.values()) {
            Map<Ir.ClaferDecl, Integer> counts = new IdentityHashMap<>();
            for (Slot s : siblings) counts.merge(s.declaration(), 1, Integer::sum);
            for (Slot s : siblings) if (counts.get(s.declaration()) > 1) prefixOrdered.add(s.id());
        }
        int nextChain = 0;
        for (List<Slot> siblings : children.values()) {
            Map<Ir.ClaferDecl, Slot> previous = new IdentityHashMap<>();
            for (Slot slot : siblings) {
                Slot before = previous.put(slot.declaration(), slot);
                if (before == null) continue;
                if (slots.interchangeableReferenceLeaves(slot.declaration())) {
                    boolean unique = slots.hierarchy(slot.declaration()).stream().flatMap(d -> d.ref().stream())
                            .anyMatch(Ir.RefDecl::isSet);
                    // Set-reference leaves already have strict adjacent ordering in the
                    // structural search encoding. Bags permit repeated target values.
                    if (!unique) session.enumeration.add(ctx.mkImplies(ctx.mkAnd(before.alive(), slot.alive()),
                            ctx.mkLe((IntExpr) before.reference(), (IntExpr) slot.reference())));
                    continue;
                }
                Map<Integer, Integer> permutation = new LinkedHashMap<>();
                swap(before, slot, children, permutation);
                Set<Integer> mandatoryUnderRoot = new HashSet<>();
                collectMandatory(before, children, mandatoryUnderRoot);

                // Global lex vector W = (Tier 0: prefix-ordered !alive, Tier 1: primitive refs,
                // Tier 2: remaining !alive, Tier 3: object refs). Every generator compares W(x) <= W(p(x)),
                // or a sound prefix of W when Tier 3 has too many renamed incoming references.
                // Because p is an involution, pairs with source.id > moved.id are redundant once
                // the matching source.id < moved.id entry ties.
                List<BoolExpr> leStep = new ArrayList<>(), eqStep = new ArrayList<>();

                // Tier 0: prefix-ordered presence bits (compatible with StructuralEncoder slot ordering).
                for (Slot source : slots.slots) {
                    if (!prefixOrdered.contains(source.id())) continue;
                    Slot moved = movedSlot(slots, permutation, source);
                    if (source == moved || source.id() > moved.id()) continue;
                    // (!source.alive <= !moved.alive) is (moved.alive => source.alive)
                    leStep.add(ctx.mkImplies(moved.alive(), source.alive()));
                    eqStep.add(ctx.mkEq(source.alive(), moved.alive()));
                }

                // Tier 1: non-OBJECT (primitive) references, before single-sibling optional flags so
                // indexed attributes (e.g., index/pos/key) propagate at decision level 0.
                for (Slot source : slots.slots) {
                    if (source.reference() == null || source.kind() == SlotAllocator.Kind.OBJECT) continue;
                    Slot moved = movedSlot(slots, permutation, source);
                    if (source == moved || source.id() > moved.id()) continue;
                    Expr<?> leftVal = normalizeValue(ctx, strings.key(source, source.reference()));
                    Expr<?> rightVal = normalizeValue(ctx, strings.key(moved, moved.reference()));
                    if (mandatoryUnderRoot.contains(source.id())) {
                        // Under Tier-0 prefix equality, before.alive == slot.alive, so
                        // source.alive == moved.alive; guard directly without ITEs.
                        leStep.add(ctx.mkImplies(source.alive(), lessOrEqual(ctx, leftVal, rightVal)));
                        eqStep.add(ctx.mkImplies(source.alive(), ctx.mkEq(leftVal, rightVal)));
                    } else {
                        Expr<?> a = observable(ctx, source.alive(), leftVal);
                        Expr<?> b = observable(ctx, moved.alive(), rightVal);
                        leStep.add(lessOrEqual(ctx, a, b));
                        eqStep.add(ctx.mkEq(a, b));
                    }
                }

                // Tier 2: single-sibling presence bits.
                for (Slot source : slots.slots) {
                    if (prefixOrdered.contains(source.id())) continue;
                    Slot moved = movedSlot(slots, permutation, source);
                    if (source == moved || source.id() > moved.id()) continue;
                    leStep.add(ctx.mkImplies(moved.alive(), source.alive()));
                    eqStep.add(ctx.mkEq(source.alive(), moved.alive()));
                }

                // Tier 3: OBJECT references (omitted as a sound prefix truncation if incoming
                // renamed references exceed MAX_RENAMED_REFERENCES, while preserving Tiers 0-2).
                List<BoolExpr> objLe = new ArrayList<>(), objEq = new ArrayList<>();
                int renamedReferences = 0;
                for (Slot source : slots.slots) {
                    if (source.reference() == null || source.kind() != SlotAllocator.Kind.OBJECT) continue;
                    Slot moved = movedSlot(slots, permutation, source);
                    if (source != moved && source.id() > moved.id()) continue;
                    Ir.ClaferDecl target = slots.declarations.get(slots.reference(source.declaration()).target().text());
                    List<Slot> affected = slots.extent(target).stream().filter(s -> permutation.containsKey(s.id())).toList();
                    if (source == moved && affected.isEmpty()) continue;
                    if (!affected.isEmpty() && ++renamedReferences > MAX_RENAMED_REFERENCES) break;
                    Expr<?> value = moved.reference();
                    for (Slot s : affected) value = ctx.mkITE(ctx.mkEq(moved.reference(), ctx.mkInt(s.id())),
                            ctx.mkInt(permutation.get(s.id())), (Expr) value);
                    if (source == moved) {
                        objLe.add(ctx.mkImplies(source.alive(), lessOrEqual(ctx, source.reference(), value)));
                        objEq.add(ctx.mkImplies(source.alive(), ctx.mkEq(source.reference(), value)));
                    } else if (mandatoryUnderRoot.contains(source.id())) {
                        objLe.add(ctx.mkImplies(source.alive(), lessOrEqual(ctx, source.reference(), value)));
                        objEq.add(ctx.mkImplies(source.alive(), ctx.mkEq(source.reference(), value)));
                    } else {
                        Expr<?> a = observable(ctx, source.alive(), source.reference());
                        Expr<?> b = observable(ctx, moved.alive(), value);
                        objLe.add(lessOrEqual(ctx, a, b));
                        objEq.add(ctx.mkEq(a, b));
                    }
                }
                if (renamedReferences <= MAX_RENAMED_REFERENCES) {
                    leStep.addAll(objLe);
                    eqStep.addAll(objEq);
                }

                // Conjunctive prefix-equality encoding (Plaisted-Greenbaum one-way chain):
                // step 0 is asserted directly as a top-level clause; each later step fires
                // only when all earlier steps tied. Search-only: assertions and cores keep
                // the original domain.
                BoolExpr prefix = ctx.mkTrue();
                int steps = leStep.size();
                for (int i = 0; i < steps; i++) {
                    BoolExpr le = leStep.get(i);
                    session.enumeration.add(prefix.isTrue() ? le : ctx.mkImplies(prefix, le));
                    if (i + 1 < steps) {
                        BoolExpr eq = eqStep.get(i);
                        if (prefix.isTrue()) {
                            prefix = eq;
                        } else {
                            BoolExpr next = ctx.mkBoolConst("sym!" + nextChain++);
                            session.enumeration.add(ctx.mkImplies(ctx.mkAnd(prefix, eq), next));
                            prefix = next;
                        }
                    }
                }
            }
        }
    }

    private static Slot movedSlot(SlotAllocator slots, Map<Integer, Integer> permutation, Slot source) {
        return slots.slots.get(permutation.getOrDefault(source.id(), source.id()) - 1);
    }

    /** Collect slots under root whose presence is unconditionally equivalent to root's presence. */
    private static void collectMandatory(Slot node, Map<Integer, List<Slot>> children, Set<Integer> out) {
        out.add(node.id());
        Map<Ir.ClaferDecl, List<Slot>> byDecl = new IdentityHashMap<>();
        for (Slot child : children.getOrDefault(node.id(), List.of()))
            byDecl.computeIfAbsent(child.declaration(), ignored -> new ArrayList<>()).add(child);
        for (var entry : byDecl.entrySet()) {
            Ir.ClaferDecl d = entry.getKey();
            List<Slot> group = entry.getValue();
            // A concrete declaration with multiplicity low == group.size() (e.g. 1..1 with 1 slot)
            // has every slot live iff its parent is live.
            if (d.card().low() >= group.size()) {
                for (Slot child : group) collectMandatory(child, children, out);
            }
        }
    }

    /** A deterministic preorder, not a restriction to the literals appearing in the model. */
    private static final class StringKeys {
        private final Context ctx;
        private final List<SeqExpr<CharSort>> literals = new ArrayList<>();
        private final Map<Integer, Expr<?>> keys = new HashMap<>();

        StringKeys(Context ctx, SlotAllocator slots, Ir.Model model) {
            this.ctx = ctx;
            if (slots.slots.stream().noneMatch(s -> s.kind() == SlotAllocator.Kind.STRING)) return;
            Set<String> values = new LinkedHashSet<>();
            collect(model, values);
            values.forEach(value -> literals.add(ExpressionEncoder.stringLiteral(ctx, value)));
        }

        private void collect(Ir.Node node, Set<String> values) {
            if (node instanceof Ir.StringLit literal) values.add(Lexer.unescape(literal.text()));
            for (Ir.Node child : Core.children(node)) collect(child, values);
        }

        Expr<?> key(Slot slot, Expr<?> value) {
            if (slot.kind() != SlotAllocator.Kind.STRING) return value;
            // Integer keys avoid the expensive general string ordering theory. Known
            // literals have distinct ranks; every other string shares a final bucket.
            // This does not bound strings or collapse values: exact graph comparison
            // still removes any duplicates left within that bucket.
            return keys.computeIfAbsent(slot.id(), ignored -> {
                Expr<?> rank = ctx.mkInt(literals.size());
                for (int i = literals.size() - 1; i >= 0; i--)
                    rank = ctx.mkITE(ctx.mkEq(value, literals.get(i)), ctx.mkInt(i), (Expr) rank);
                return rank;
            });
        }
    }

    private static void swap(Slot a, Slot b, Map<Integer, List<Slot>> children, Map<Integer, Integer> permutation) {
        permutation.put(a.id(), b.id()); permutation.put(b.id(), a.id());
        List<Slot> as = children.getOrDefault(a.id(), List.of()), bs = children.getOrDefault(b.id(), List.of());
        if (as.size() != bs.size()) throw new IllegalStateException("Unequal sibling slot layouts");
        for (int i = 0; i < as.size(); i++) swap(as.get(i), bs.get(i), children, permutation);
    }

    private static Expr<?> normalizeValue(Context ctx, Expr<?> value) {
        if (value instanceof FPExpr fp) {
            return ctx.mkITE(ctx.mkFPIsNaN(fp), ctx.mkBV(0x7ff8000000000000L, 64), ctx.mkFPToIEEEBV(fp));
        }
        return value;
    }

    private static Expr<?> observable(Context ctx, BoolExpr alive, Expr<?> value) {
        if (alive.isTrue()) return value;
        Expr zero = value instanceof IntExpr ? ctx.mkInt(0) : value instanceof RealExpr ? ctx.mkReal(0)
                : value instanceof BitVecExpr bv ? ctx.mkBV(0, bv.getSortSize()) : ctx.mkString("");
        return ctx.mkITE(alive, (Expr) value, zero);
    }

    private static BoolExpr lessOrEqual(Context ctx, Expr a, Expr b) {
        if (a instanceof BoolExpr) return ctx.mkImplies(a, b);
        if (a instanceof BitVecExpr) return ctx.mkBVULE(a, b);
        if (a instanceof ArithExpr) return ctx.mkLe(a, b);
        return ctx.mkOr(ctx.MkStringLt(a, b), ctx.mkEq(a, b));
    }
}
