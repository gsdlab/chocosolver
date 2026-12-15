package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.Ir;
import org.clafer.z3.ExpressionEncoder.Value;
import org.clafer.z3.SlotAllocator.Slot;

/**
 * Equality in the existing canonical order of interchangeable set-reference leaves.
 * A live prefix with strictly increasing targets equals a set precisely when its
 * ith reference is the ith present target. This is only a search representation;
 * assertion checks and cores retain the unordered equality.
 */
final class ReferenceSetEquality {
    private final Context ctx;
    private final SlotAllocator slots;
    private final Map<Expr<?>, Slot> references = new HashMap<>();
    private final Set<Slot> assigned = new HashSet<>();
    private final Set<Expr<?>> presence = new HashSet<>();

    ReferenceSetEquality(Context ctx, SlotAllocator slots) {
        this.ctx = ctx; this.slots = slots;
        for (Slot slot : slots.slots) {
            presence.add(slot.alive());
            if (slot.reference() != null) references.put(slot.reference(), slot);
        }
    }

    record Rewrite(BoolExpr equality, List<Slot> heads, IntExpr[] selected, IntExpr padding, boolean presenceOnly) {}

    Rewrite equal(Value a, Value b) {
        List<Slot> heads = heads(a);
        SortedMap<Integer, BoolExpr> targets = constants(b);
        if (heads == null || targets == null) {
            heads = heads(b); targets = constants(a);
        }
        if (heads == null || targets == null) return null;
        IntExpr absent = ctx.mkInt(-1);
        // Keep one extra position to detect more targets than available heads.
        IntExpr[] selected = new IntExpr[heads.size() + 1];
        Arrays.fill(selected, absent);
        var entries = new ArrayList<>(targets.entrySet());
        for (int i = entries.size() - 1; i >= 0; i--) {
            EncodingBudget.check();
            var target = entries.get(i);
            IntExpr[] next = new IntExpr[selected.length];
            for (int k = 0; k < next.length; k++) {
                IntExpr present = k == 0 ? ctx.mkInt(target.getKey()) : selected[k - 1];
                next[k] = present.equals(selected[k]) ? present
                        : (IntExpr) ctx.mkITE(target.getValue(), present, selected[k]);
            }
            selected = next;
        }
        List<BoolExpr> clauses = new ArrayList<>();
        for (int i = 0; i < heads.size(); i++) {
            Slot head = heads.get(i);
            clauses.add(ctx.mkIff(head.alive(), ctx.mkNot(ctx.mkEq(selected[i], absent))));
            clauses.add(ctx.mkImplies(head.alive(), ctx.mkEq(head.reference(), selected[i])));
        }
        clauses.add(ctx.mkEq(selected[heads.size()], absent));
        return new Rewrite(ctx.mkAnd(clauses.toArray(BoolExpr[]::new)), heads, selected, targets.isEmpty() ? absent : ctx.mkInt(targets.lastKey()),
                targets.values().stream().allMatch(this::onlyPresence));
    }

    List<BoolExpr> assignments(BoolExpr constraint, BoolExpr equality, Rewrite rewrite) {
        if (!rewrite.presenceOnly() || !required(constraint, equality, rewrite.heads())) return List.of();
        List<BoolExpr> assignments = new ArrayList<>();
        for (int i = 0; i < rewrite.heads().size(); i++) {
            Slot head = rewrite.heads().get(i);
            // The equality already determines every live reference. Pick its otherwise
            // unobservable value once when absent. Padding with a possible target lets
            // singleton definitions become constants, so Z3 can eliminate the variable.
            // Never define an absent reference twice from different equalities.
            if (assigned.add(head)) assignments.add(ctx.mkEq(head.reference(),
                    rewrite.selected()[i].substitute(ctx.mkInt(-1), rewrite.padding()).simplify()));
        }
        return assignments;
    }

    private boolean required(Expr<?> expression, BoolExpr equality, List<Slot> heads) {
        if (expression.equals(equality)) return true;
        if (expression.isAnd()) {
            for (Expr<?> arg : expression.getArgs()) if (required(arg, equality, heads)) return true;
        } else if (expression.isImplies()) {
            Expr<?>[] args = expression.getArgs();
            if (heads.stream().allMatch(head -> presenceGuard(args[0], head))) return required(args[1], equality, heads);
        }
        return false;
    }

    private boolean onlyPresence(Expr<?> expression) {
        if (expression.isTrue() || expression.isFalse()) return true;
        if (expression.isAnd() || expression.isOr() || expression.isNot()) {
            for (Expr<?> arg : expression.getArgs()) if (!onlyPresence(arg)) return false;
            return true;
        }
        return presence.contains(expression);
    }

    private List<Slot> heads(Value value) {
        if (value.terms().isEmpty()) return null;
        List<Slot> heads = new ArrayList<>();
        for (var term : value.terms()) {
            Slot head = references.get(term.value());
            if (head == null || !presenceGuard(term.active(), head) || !contains(term.active(), head.alive())) return null;
            heads.add(head);
        }
        Slot first = heads.getFirst();
        if (!slots.interchangeableReferenceLeaves(first.declaration())
                || slots.hierarchy(first.declaration()).stream().flatMap(d -> d.ref().stream()).noneMatch(Ir.RefDecl::isSet)) return null;
        List<Slot> siblings = slots.childrenOf(first.parent()).stream()
                .filter(s -> s.declaration() == first.declaration()).toList();
        if (heads.size() != siblings.size() || new HashSet<>(heads).size() != heads.size()
                || !new HashSet<>(heads).equals(new HashSet<>(siblings))) return null;
        return siblings;
    }

    private boolean presenceGuard(Expr<?> guard, Slot head) {
        if (guard.isTrue()) return true;
        if (guard.isAnd()) {
            for (Expr<?> arg : guard.getArgs()) if (!presenceGuard(arg, head)) return false;
            return true;
        }
        for (Slot parent = head; parent != null; parent = parent.parent()) if (guard.equals(parent.alive())) return true;
        return false;
    }

    private boolean contains(Expr<?> guard, BoolExpr alive) {
        if (guard.equals(alive)) return true;
        if (guard.isAnd()) for (Expr<?> arg : guard.getArgs()) if (contains(arg, alive)) return true;
        return false;
    }

    private SortedMap<Integer, BoolExpr> constants(Value value) {
        SortedMap<Integer, BoolExpr> targets = new TreeMap<>();
        for (var term : value.terms()) {
            if (!(term.value() instanceof IntNum id) || id.getBigInteger().signum() < 0
                    || id.getBigInteger().bitLength() > 31) return null;
            targets.merge(id.getInt(), term.active(), (a, b) -> ctx.mkOr(a, b));
        }
        return targets;
    }
}
