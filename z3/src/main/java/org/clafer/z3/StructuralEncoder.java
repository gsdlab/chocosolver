package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.Ir;
import org.clafer.z3.SlotAllocator.Slot;

/** The structural clauses and attached constraints, each with Clafer provenance. */
final class StructuralEncoder {
    private final SolverSession session;
    private final java.util.function.Consumer<BoolExpr> sink;
    private final Context ctx;
    private final SlotAllocator slots;
    private final ExpressionEncoder expressions;

    StructuralEncoder(SolverSession session, SlotAllocator slots, ExpressionEncoder expressions) {
        this.session = session;
        this.sink = null;
        ctx = session.context;
        this.slots = slots;
        this.expressions = expressions;
    }

    StructuralEncoder(Context ctx, SlotAllocator slots, ExpressionEncoder expressions,
            java.util.function.Consumer<BoolExpr> sink) {
        this.session = null;
        this.sink = sink;
        this.ctx = ctx;
        this.slots = slots;
        this.expressions = expressions;
    }

    void encode(Ir.Model model, BigInteger minInt, BigInteger maxInt) {
        for (Slot s : slots.slots) {
            Ir.ClaferDecl d = s.declaration();
            if (!s.parent().alive().isTrue())
                track(ctx.mkImplies(s.alive(), s.parent().alive()), d, "parent presence");
            List<Slot> children = slots.childrenOf(s);
            bound(children, d.groupCard(), s.alive(), d, "group cardinality");
            if (s.reference() == null) continue;
            for (Ir.ClaferDecl ancestor : slots.hierarchy(d)) if (ancestor.ref().isPresent()) {
                String targetName = ancestor.ref().get().target().text();
                SlotAllocator.Kind kind = SlotAllocator.kind(targetName);
                var converted = expressions.numbers.convert(
                        expressions.numbers.scalar(s.kind(), s.bitWidth(), s.reference()),
                        kind, SlotAllocator.bitWidth(targetName));
                if (!converted.defined().isTrue())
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
        for (Ir.ClaferDecl d : slots.declarations.values()) {
            List<Slot> extent = slots.extent(d);
            long scope = slots.scopes.getOrDefault(d.name().text(), 1L);
            if (extent.size() > scope)
                track(atMost(extent, scope), d, "scope of " + d.name().text());
            List<Slot> validParents = slots.validParents(d);
            if (validParents.isEmpty()) continue;
            Map<Slot, List<Slot>> byParent = null;
            if (validParents.size() > 1) {
                byParent = new IdentityHashMap<>();
                for (Slot s : extent) byParent.computeIfAbsent(s.parent(), k -> new ArrayList<>()).add(s);
            }
            List<Ir.RefDecl> keys = slots.hierarchy(d).stream().flatMap(t -> t.ref().stream())
                    .filter(Ir.RefDecl::isSet).toList();
            boolean checkKeys = !keys.isEmpty() && !(d.isAbstract() && slots.parents.get(d.name().text()) == null);
            for (Slot parent : validParents) {
                // A subtype may be declared under a different parent. Even with one
                // valid parent, its global extent is not necessarily the local extent.
                List<Slot> local = validParents.size() == 1
                        ? extent.stream().filter(s -> s.parent() == parent).toList()
                        : byParent.getOrDefault(parent, List.of());
                bound(local, d.card(), parent.alive(), d, "multiplicity");
                if (!d.isAbstract() && !slots.temporal && local.size() > 1) {
                    List<Slot> direct = local.stream().filter(s -> s.declaration() == d).toList();
                    for (int i = 1; i < direct.size(); i++)
                        track(ctx.mkImplies(direct.get(i).alive(), direct.get(i - 1).alive()), d, "slot ordering");
                }
                if (checkKeys) {
                    // A set reference is an injection into its live target extent.
                    // Make the cardinality consequence explicit, avoiding a purely
                    // pairwise pigeonhole proof when there are too few targets.
                    for (Ir.RefDecl key : keys) if (SlotAllocator.kind(key.target().text()) == SlotAllocator.Kind.OBJECT) {
                        Ir.ClaferDecl target = slots.declarations.get(key.target().text());
                        if (target != null) track(ctx.mkLe(count(local), count(slots.extent(target))),
                                d, "set reference target capacity");
                    }
                    for (Ir.RefDecl key : keys) {
                        SlotAllocator.Kind kind = SlotAllocator.kind(key.target().text());
                        if (kind == SlotAllocator.Kind.OBJECT) {
                            // Live object references are positive slot IDs. Distinct negative
                            // padding values make inactive slots irrelevant to uniqueness.
                            Expr<?>[] values = new Expr<?>[local.size()];
                            for (int i = 0; i < local.size(); i++) {
                                Slot slot = local.get(i);
                                values[i] = ctx.mkITE(slot.alive(), (IntExpr) slot.reference(), ctx.mkInt(-slot.id()));
                            }
                            if (values.length > 1) {
                                BoolExpr distinct = ctx.mkDistinct(values);
                                if (slots.interchangeableReferenceLeaves(d)) {
                                    List<BoolExpr> ordered = new ArrayList<>();
                                    for (int i = 1; i < local.size(); i++) {
                                        Slot a = local.get(i - 1), b = local.get(i);
                                        ordered.add(ctx.mkImplies(ctx.mkAnd(a.alive(), b.alive()),
                                                ctx.mkLt((IntExpr) a.reference(), (IntExpr) b.reference())));
                                    }
                                    // Presence is a prefix for concrete static siblings. Sorting
                                    // interchangeable leaf targets therefore enforces uniqueness
                                    // with adjacent comparisons, retaining every isomorphism class.
                                    session.track(distinct, ctx.mkAnd(ordered.toArray(BoolExpr[]::new)),
                                            d.span(), d.origin(), "set reference uniqueness");
                                } else if (!slots.temporal) {
                                    // Inactive references are unobservable. Fix them only in
                                    // static search so Distinct can use plain variables instead
                                    // of conditional terms. Checks and cores retain free values;
                                    // temporal frames may share references and keep their old path.
                                    List<BoolExpr> canonical = new ArrayList<>();
                                    Expr<?>[] references = new Expr<?>[local.size()];
                                    for (int i = 0; i < local.size(); i++) {
                                        Slot slot = local.get(i);
                                        references[i] = slot.reference();
                                        canonical.add(ctx.mkImplies(ctx.mkNot(slot.alive()),
                                                ctx.mkEq(slot.reference(), ctx.mkInt(-slot.id()))));
                                    }
                                    canonical.add(ctx.mkDistinct(references));
                                    session.track(distinct, ctx.mkAnd(canonical.toArray(BoolExpr[]::new)),
                                            d.span(), d.origin(), "set reference uniqueness");
                                } else track(distinct, d, "set reference uniqueness");
                            }
                        } else {
                            int keyWidth = SlotAllocator.bitWidth(key.target().text());
                            for (int i = 0; i < local.size(); i++) for (int j = i + 1; j < local.size(); j++) {
                                Slot a = local.get(i), b = local.get(j);
                                track(ctx.mkImplies(ctx.mkAnd(a.alive(), b.alive()), ctx.mkNot(ctx.mkEq(
                                        expressions.numbers.convert(expressions.numbers.scalar(a.kind(), a.bitWidth(), a.reference()), kind, keyWidth).value(),
                                        expressions.numbers.convert(expressions.numbers.scalar(b.kind(), b.bitWidth(), b.reference()), kind, keyWidth).value()))),
                                        d, "set reference uniqueness");
                            }
                        }
                    }
                }
            }
        }
        if (!slots.temporal) {
            if (session != null) expressions.attachDefinitions(session::define);
            expressions.analyzeStaticConstants(model);
            constraints(model.elements(), null);
            if (session != null) expressions.finishSearch(session.enumeration);
        }
    }

    private IntExpr count(List<Slot> members) {
        if (members.isEmpty()) return ctx.mkInt(0);
        IntExpr one = ctx.mkInt(1), zero = ctx.mkInt(0);
        if (members.size() == 1) return (IntExpr) ctx.mkITE(members.getFirst().alive(), one, zero);
        IntExpr[] addends = new IntExpr[members.size()];
        for (int i = 0; i < members.size(); i++)
            addends[i] = (IntExpr) ctx.mkITE(members.get(i).alive(), one, zero);
        return (IntExpr) ctx.mkAdd(addends);
    }

    private BoolExpr[] aliveArray(List<Slot> members) {
        BoolExpr[] out = new BoolExpr[members.size()];
        for (int i = 0; i < members.size(); i++) out[i] = members.get(i).alive();
        return out;
    }

    private BoolExpr atLeast(List<Slot> members, long low) {
        if (low <= 0) return ctx.mkTrue();
        if (low > members.size()) return ctx.mkFalse();
        if (low == 1) return members.size() == 1 ? members.getFirst().alive() : ctx.mkOr(aliveArray(members));
        if (low == members.size()) return ctx.mkAnd(aliveArray(members));
        return ctx.mkGe(count(members), ctx.mkInt(low));
    }

    private BoolExpr atMost(List<Slot> members, long high) {
        if (members.size() <= high) return ctx.mkTrue();
        if (high == 0) {
            BoolExpr[] neg = new BoolExpr[members.size()];
            for (int i = 0; i < members.size(); i++) neg[i] = ctx.mkNot(members.get(i).alive());
            return neg.length == 1 ? neg[0] : ctx.mkAnd(neg);
        }
        if (high == 1 && members.size() == 2)
            return ctx.mkNot(ctx.mkAnd(members.get(0).alive(), members.get(1).alive()));
        // Keep larger bounds in the arithmetic theory used by model cardinalities.
        // Mixing native pseudo-Boolean at-most clauses into that encoding can
        // make repeated checks with instance-blocking clauses much more expensive.
        return ctx.mkLe(count(members), ctx.mkInt(high));
    }

    private BoolExpr guard(BoolExpr parent, BoolExpr body) {
        if (parent.isTrue()) return body;
        if (body.isTrue()) return ctx.mkTrue();
        if (body.isFalse()) return ctx.mkNot(parent);
        return ctx.mkImplies(parent, body);
    }

    private void bound(List<Slot> members, Ir.Card card, BoolExpr parent, Ir.ClaferDecl d, String what) {
        if (card.low() > 0) track(guard(parent, atLeast(members, card.low())), d, what + " lower bound");
        if (!card.isUnbounded() && members.size() > card.high())
            track(guard(parent, atMost(members, card.high())), d, what + " upper bound");
    }

    private void track(BoolExpr clause, Ir.ClaferDecl d, String description) {
        if (sink != null) {
            EncodingBudget.check();
            if (!clause.isTrue()) sink.accept(clause);
            return;
        }
        session.track(clause, d.span(), d.origin(), description);
    }

    private void constraints(List<Ir.Element> elements, Ir.ClaferDecl attachment) {
        for (Ir.Element element : elements) {
            switch (element) {
                case Ir.ClaferDecl d -> constraints(d.elements(), d);
                case Ir.Constraint c -> {
                    List<Slot> contexts = attachment == null ? List.of(slots.root) : slots.extent(attachment);
                    for (Slot self : contexts) {
                        expressions.beginConstraint(c, self);
                        var env = new ExpressionEncoder.Environment(self, Map.of());
                        var value = expressions.evaluate(c.exp(), env);
                        boolean usedRefDomain = expressions.finiteSets.usedReferenceDomain();
                        var coreValue = usedRefDomain || expressions.usedNonWeakeningPruning()
                                ? expressions.coreValue(c.exp(), env) : null;
                        if (!value.defined().isTrue() || usedRefDomain) {
                            BoolExpr defined = guard(self.alive(), value.defined());
                            session.track(defined, defined,
                                    coreValue == null ? null : () -> guard(self.alive(), coreValue.get().defined()),
                                    c.span(), c.origin(), expressions.definednessDescription());
                        }
                        session.track(guard(self.alive(), expressions.truth(value)),
                                expressions.searchConstraint(value, self.alive()),
                                coreValue == null ? null : () -> guard(self.alive(), expressions.truth(coreValue.get())),
                                c.span(), c.origin(), "constraint");
                    }
                }
                case Ir.RootBlock r -> constraints(new ArrayList<Ir.Element>(r.constraints()), null);
                case Ir.EnumDecl e -> throw new IllegalStateException("Unlowered enumeration");
            }
        }
    }
}
