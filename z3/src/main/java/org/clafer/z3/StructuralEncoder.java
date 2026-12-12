package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.Ir;
import org.clafer.z3.SlotAllocator.Slot;

/** The structural clauses and attached constraints, each with Clafer provenance. */
final class StructuralEncoder {
    private final SolverSession session;
    private final Context ctx;
    private final SlotAllocator slots;
    private final ExpressionEncoder expressions;

    StructuralEncoder(SolverSession session, SlotAllocator slots, ExpressionEncoder expressions) {
        this.session = session;
        ctx = session.context;
        this.slots = slots;
        this.expressions = expressions;
    }

    void encode(Ir.Model model, BigInteger minInt, BigInteger maxInt) {
        for (Slot s : slots.slots) {
            Ir.ClaferDecl d = s.declaration();
            track(ctx.mkImplies(s.alive(), s.parent().alive()), d, "parent presence");
            List<Slot> children = slots.slots.stream().filter(t -> t.parent() == s).toList();
            bound(children, d.groupCard(), s.alive(), d, "group cardinality");
            if (s.reference() == null) continue;
            for (Ir.ClaferDecl ancestor : slots.hierarchy(d)) if (ancestor.ref().isPresent()) {
                SlotAllocator.Kind kind = SlotAllocator.kind(ancestor.ref().get().target().text());
                var converted = expressions.numbers.convert(expressions.numbers.scalar(s.kind(), s.reference()), kind);
                track(ctx.mkImplies(s.alive(), converted.defined()), d, "reference refinement domain");
            }
            if (s.kind() == SlotAllocator.Kind.INTEGER) {
                if (minInt != null) track(ctx.mkImplies(s.alive(), ctx.mkGe((IntExpr) s.reference(),
                        ctx.mkInt(minInt.toString()))), d, "integer lower bound");
                if (maxInt != null) track(ctx.mkImplies(s.alive(), ctx.mkLe((IntExpr) s.reference(),
                        ctx.mkInt(maxInt.toString()))), d, "integer upper bound");
            }
            if (s.kind() == SlotAllocator.Kind.OBJECT) {
                String target = slots.reference(d).target().text();
                Ir.ClaferDecl targetDecl = slots.declarations.get(target);
                if (targetDecl == null) throw new UnsupportedModel(d.span(), "reference target " + target);
                List<BoolExpr> choices = slots.extent(targetDecl).stream().map(t -> ctx.mkAnd(t.alive(),
                        ctx.mkEq(s.reference(), ctx.mkInt(t.id())))).toList();
                track(ctx.mkImplies(s.alive(), expressions.any(choices)), d, "live reference target");
            }
        }
        List<Slot> parents = new ArrayList<>(slots.slots);
        parents.add(slots.root);
        for (Ir.ClaferDecl d : slots.declarations.values()) {
            List<Slot> extent = slots.extent(d);
            long scope = slots.scopes.getOrDefault(d.name().text(), 1L);
            track(ctx.mkLe(count(extent), ctx.mkInt(scope)), d, "scope of " + d.name().text());
            for (Slot parent : parents) {
                if (!slots.under(d, parent)) continue;
                List<Slot> local = extent.stream().filter(s -> s.parent() == parent).toList();
                bound(local, d.card(), parent.alive(), d, "multiplicity");
                if (!d.isAbstract() && !slots.temporal) {
                    List<Slot> direct = local.stream().filter(s -> s.declaration() == d).toList();
                    for (int i = 1; i < direct.size(); i++)
                        track(ctx.mkImplies(direct.get(i).alive(), direct.get(i - 1).alive()), d, "slot ordering");
                }
                List<Ir.RefDecl> keys = slots.hierarchy(d).stream().flatMap(t -> t.ref().stream())
                        .filter(Ir.RefDecl::isSet).toList();
                if (!(d.isAbstract() && slots.parents.get(d.name().text()) == null)) {
                    // A set reference is an injection into its live target extent.
                    // Make the cardinality consequence explicit, avoiding a purely
                    // pairwise pigeonhole proof when there are too few targets.
                    for (Ir.RefDecl key : keys) if (SlotAllocator.kind(key.target().text()) == SlotAllocator.Kind.OBJECT) {
                        Ir.ClaferDecl target = slots.declarations.get(key.target().text());
                        if (target != null) track(ctx.mkLe(count(local), count(slots.extent(target))),
                                d, "set reference target capacity");
                    }
                    for (Ir.RefDecl key : keys) for (int i = 0; i < local.size(); i++) for (int j = i + 1; j < local.size(); j++) {
                        Slot a = local.get(i), b = local.get(j);
                        SlotAllocator.Kind kind = SlotAllocator.kind(key.target().text());
                        track(ctx.mkImplies(ctx.mkAnd(a.alive(), b.alive()), ctx.mkNot(ctx.mkEq(
                                expressions.numbers.convert(expressions.numbers.scalar(a.kind(), a.reference()), kind).value(),
                                expressions.numbers.convert(expressions.numbers.scalar(b.kind(), b.reference()), kind).value()))),
                                d, "set reference uniqueness");
                    }
                }
            }
        }
        if (!slots.temporal) constraints(model.elements(), null);
    }

    private IntExpr count(List<Slot> members) {
        IntExpr sum = ctx.mkInt(0);
        for (Slot s : members) sum = (IntExpr) ctx.mkAdd(sum, (IntExpr) ctx.mkITE(s.alive(), ctx.mkInt(1), ctx.mkInt(0)));
        return sum;
    }

    private void bound(List<Slot> members, Ir.Card card, BoolExpr parent, Ir.ClaferDecl d, String what) {
        IntExpr n = count(members);
        if (card.low() > 0) track(ctx.mkImplies(parent, ctx.mkGe(n, ctx.mkInt(card.low()))), d, what + " lower bound");
        if (!card.isUnbounded()) track(ctx.mkImplies(parent, ctx.mkLe(n, ctx.mkInt(card.high()))), d, what + " upper bound");
    }

    private void track(BoolExpr clause, Ir.ClaferDecl d, String description) {
        session.track(clause, d.span(), d.origin(), description);
    }

    private void constraints(List<Ir.Element> elements, Ir.ClaferDecl attachment) {
        for (Ir.Element element : elements) {
            switch (element) {
                case Ir.ClaferDecl d -> constraints(d.elements(), d);
                case Ir.Constraint c -> {
                    List<Slot> contexts = attachment == null ? List.of(slots.root) : slots.extent(attachment);
                    for (Slot self : contexts) {
                        expressions.beginConstraint();
                        var value = expressions.evaluate(c.exp(), new ExpressionEncoder.Environment(self, Map.of()));
                        if (!value.defined().isTrue()) session.track(ctx.mkImplies(self.alive(), value.defined()),
                                c.span(), c.origin(), expressions.definednessDescription());
                        session.track(ctx.mkImplies(self.alive(), expressions.truth(value)), c.span(), c.origin(), "constraint");
                    }
                }
                case Ir.RootBlock r -> constraints(new ArrayList<Ir.Element>(r.constraints()), null);
                case Ir.EnumDecl e -> throw new IllegalStateException("Unlowered enumeration");
            }
        }
    }
}
