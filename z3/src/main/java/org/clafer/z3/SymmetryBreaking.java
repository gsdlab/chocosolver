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
                List<Expr<?>> left = new ArrayList<>(), right = new ArrayList<>();
                for (Slot source : slots.slots) {
                    Slot moved = slots.slots.get(permutation.getOrDefault(source.id(), source.id()) - 1);
                    if (source != moved) {
                        left.add(ctx.mkNot(source.alive())); right.add(ctx.mkNot(moved.alive()));
                    }
                }
                int renamedReferences = 0;
                // Compare all presence bits before references. This agrees with the
                // existing per-parent prefix ordering even when incoming edges precede
                // the atoms being swapped in allocation order.
                for (Slot source : slots.slots) {
                    Slot moved = slots.slots.get(permutation.getOrDefault(source.id(), source.id()) - 1);
                    if (source.reference() == null) continue;
                    if (source == moved && source.kind() != SlotAllocator.Kind.OBJECT) continue;
                    Expr<?> value = moved.reference();
                    if (source.kind() == SlotAllocator.Kind.OBJECT) {
                        Ir.ClaferDecl target = slots.declarations.get(slots.reference(source.declaration()).target().text());
                        List<Slot> affected = slots.extent(target).stream().filter(s -> permutation.containsKey(s.id())).toList();
                        if (source == moved && affected.isEmpty()) continue;
                        if (!affected.isEmpty() && ++renamedReferences > 16) break;
                        for (Slot s : affected) value = ctx.mkITE(ctx.mkEq(moved.reference(), ctx.mkInt(s.id())),
                                ctx.mkInt(permutation.get(s.id())), (Expr) value);
                    }
                    left.add(observable(ctx, source.alive(), strings.key(source, source.reference())));
                    right.add(observable(ctx, moved.alive(), strings.key(moved, value)));
                }
                // Large incoming-reference permutations can make reciprocal graphs
                // harder to solve than the original problem. This is only a search
                // heuristic: omit costly generators, then let the exact graph matcher
                // remove their residual duplicates. No semantic bound is introduced.
                if (renamedReferences > 16) continue;
                BoolExpr le = ctx.mkTrue();
                for (int i = left.size() - 1; i >= 0; i--) {
                    Expr a = left.get(i), b = right.get(i);
                    le = ctx.mkOr(less(ctx, a, b), ctx.mkAnd(ctx.mkEq(a, b), le));
                }
                // Search-only: assertions and source-mapped cores retain the original domain.
                session.enumeration.add(le);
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

    private static Expr<?> observable(Context ctx, BoolExpr alive, Expr<?> value) {
        if (value instanceof FPExpr fp) {
            value = ctx.mkITE(ctx.mkFPIsNaN(fp), ctx.mkBV(0x7ff8000000000000L, 64), ctx.mkFPToIEEEBV(fp));
        }
        Expr zero = value instanceof IntExpr ? ctx.mkInt(0) : value instanceof RealExpr ? ctx.mkReal(0)
                : value instanceof BitVecExpr ? ctx.mkBV(0, 64) : ctx.mkString("");
        return ctx.mkITE(alive, (Expr) value, zero);
    }

    private static BoolExpr less(Context ctx, Expr a, Expr b) {
        if (a instanceof BoolExpr) return ctx.mkAnd(ctx.mkNot(a), b);
        if (a instanceof BitVecExpr) return ctx.mkBVULT(a, b);
        if (a instanceof ArithExpr) return ctx.mkLt(a, b);
        return ctx.MkStringLt(a, b);
    }
}
