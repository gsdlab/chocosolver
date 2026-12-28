package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.clafer.z3.ExpressionEncoder.Environment;
import org.clafer.z3.SlotAllocator.Slot;

/** A bounded identity inventory, state frames and a symbolic lasso edge. */
final class TemporalEncoding {
    record Assertion(Ir.Assertion source, BoolExpr defined, BoolExpr truth) {}
    record Attached(String type, Ir.Exp body) {}
    final List<SlotAllocator> frames = new ArrayList<>();
    final List<Assertion> assertions = new ArrayList<>();
    final BoolExpr[] loopAt;
    private final List<ModelDecoder> decoders = new ArrayList<>();
    private final List<TemporalFormula> formulas = new ArrayList<>();
    private final SolverSession session;
    private final Context ctx;
    private Model last;
    private final Map<Integer, InstanceIsomorphism> traces = new HashMap<>();
    private final boolean fixedIdentities;
    private final StaticFinality finality;

    TemporalEncoding(SolverSession session, ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            NumericEncoding numeric, Z3Options options, int length, BigInteger low, BigInteger high,
            SlotAllocator.Metadata metadata) {
        if (length < 1) throw new IllegalArgumentException("Trace length must be positive");
        if (length > 1000) throw new UnsupportedModel(core.span(), "trace lengths above 1000");
        this.session = session; ctx = session.context;
        fixedIdentities = SymmetryBreaking.fixedIdentities(core);
        Set<String> statics = new HashSet<>();
        staticNames(source.model(), statics);
        for (int t = 0; t < length; t++) {
            SlotAllocator slots = new SlotAllocator(ctx, core, source.scopes().orElseThrow(), options,
                    true, t, t == 0 ? null : frames.getFirst(), statics, t == 0 ? metadata : null);
            frames.add(slots);
            new StructuralEncoder(session, slots, new ExpressionEncoder(ctx, slots, numeric, lowering)).encode(core, low, high);
            decoders.add(new ModelDecoder(ctx, slots, numeric));
        }
        SlotAllocator first = frames.getFirst();
        finality = new StaticFinality(first);
        // Scopes bound distinct identities across the complete trace, including all parent partitions.
        for (Ir.ClaferDecl declaration : first.declarations.values()) {
            List<Slot> extent = first.extent(declaration);
            long scope = first.scopes.getOrDefault(declaration.name().text(), 1L);
            if (extent.size() <= scope) continue;
            ArithExpr<?> count = ctx.mkInt(0);
            for (Slot s : extent) {
                BoolExpr[] used = frames.stream().map(f -> f.slots.get(s.id() - 1).alive()).toArray(BoolExpr[]::new);
                count = ctx.mkAdd(count, (IntExpr) ctx.mkITE(ctx.mkOr(used), ctx.mkInt(1), ctx.mkInt(0)));
            }
            session.track(ctx.mkLe(count, ctx.mkInt(scope)),
                    declaration.span(), declaration.origin(), "identity scope of " + declaration.name().text());
        }
        loopAt = new BoolExpr[length];
        for (int k = 0; k < length; k++) loopAt[k] = ctx.mkBoolConst("loopAt!" + k);
        session.track(ctx.mkAnd(ctx.mkOr(loopAt), ctx.mkAtMost(loopAt, 1)), core.span(), Optional.empty(), "lasso loop");
        int depth = finality.pastDepth(core, lowering);
        for (int k = 0; k < length; k++) formulas.add(new TemporalFormula(ctx, frames, numeric, lowering, k, depth));
        constraints(core.elements(), null);
        for (Ir.Assertion assertion : core.assertions()) {
            Attached attached = attached(assertion);
            BoolExpr[] pair = interpret(attached.body(), attached.type());
            assertions.add(new Assertion(assertion, pair[0], pair[1]));
        }
        if (!fixedIdentities) encodeSiblingSlotOrder();
    }

    /**
     * Canonicalize sibling slot allocation across a temporal trace: for any two
     * sibling slots of the same concrete declaration under the same parent, the
     * second slot cannot appear before the first has appeared in at least one
     * state. Search-only (added to {@code session.enumeration}): assertions and
     * unsat cores keep the unrestricted identity space.
     */
    private void encodeSiblingSlotOrder() {
        SlotAllocator first = frames.getFirst();
        Map<Integer, List<Slot>> byParent = new LinkedHashMap<>();
        for (Slot slot : first.slots)
            byParent.computeIfAbsent(slot.parent().id(), ignored -> new ArrayList<>()).add(slot);
        for (List<Slot> siblings : byParent.values()) {
            Map<Ir.ClaferDecl, Slot> previous = new IdentityHashMap<>();
            for (Slot slot : siblings) {
                Slot before = previous.put(slot.declaration(), slot);
                if (before == null) continue;
                List<BoolExpr> seenBefore = new ArrayList<>(frames.size());
                for (int t = 0; t < frames.size(); t++) {
                    BoolExpr prevAlive = frames.get(t).slots.get(before.id() - 1).alive();
                    BoolExpr currAlive = frames.get(t).slots.get(slot.id() - 1).alive();
                    if (!seenBefore.contains(prevAlive)) seenBefore.add(prevAlive);
                    BoolExpr appeared = seenBefore.size() == 1 ? seenBefore.getFirst()
                            : ctx.mkOr(seenBefore.toArray(BoolExpr[]::new));
                    session.enumeration.add(ctx.mkImplies(currAlive, appeared));
                }
            }
        }
    }

    static void staticNames(Ir.Node node, Set<String> names) {
        if (node instanceof Ir.ClaferDecl d && d.modifiers().stream().anyMatch(m -> m.kind() == Ir.ModifierKind.FINAL))
            names.add(d.name().text());
        if (node instanceof Ir.EnumDecl e) {
            names.add(e.name().text());
            e.literals().forEach(n -> names.add(n.text()));
        }
        for (Ir.Node child : Core.children(node)) staticNames(child, names);
    }

    private void constraints(List<Ir.Element> elements, String attachment) {
        for (Ir.Element element : elements) switch (element) {
            case Ir.ClaferDecl d -> constraints(d.elements(), d.name().text());
            case Ir.Constraint c -> {
                BoolExpr[] pair = interpret(c.exp(), finality.contexts(c, attachment));
                session.track(ctx.mkAnd(pair), c.span(), c.origin(), "temporal constraint");
            }
            case Ir.RootBlock r -> constraints(new ArrayList<Ir.Element>(r.constraints()), null);
            case Ir.EnumDecl e -> throw new IllegalStateException("Unlowered enumeration");
        };
    }

    private BoolExpr[] interpret(Ir.Exp expression, String attachment) {
        return interpret(expression, finality.contexts(attachment));
    }

    private BoolExpr[] interpret(Ir.Exp expression, List<Slot> contexts) {
        List<BoolExpr> domains = new ArrayList<>(), truths = new ArrayList<>();
        for (int k = 0; k < formulas.size(); k++) {
            TemporalFormula evaluator = formulas.get(k);
            for (int t = 0; t < evaluator.length; t++) for (Slot self : contexts) {
                BoolExpr present = self.id() == 0 ? ctx.mkTrue() : frames.get(evaluator.physical(t)).slots.get(self.id() - 1).alive();
                var value = evaluator.evaluate(expression, new Environment(self, Map.of()), t, true);
                BoolExpr guard = ctx.mkAnd(loopAt[k], present);
                domains.add(ctx.mkImplies(guard, value.defined()));
                truths.add(ctx.mkImplies(guard, (BoolExpr) value.terms().getFirst().value()));
            }
        }
        return new BoolExpr[]{ctx.mkAnd(domains.toArray(BoolExpr[]::new)), ctx.mkAnd(truths.toArray(BoolExpr[]::new))};
    }

    /** Recover the original attachment of the wrapper introduced by ToIr for a nested assertion. */
    static Attached attached(Ir.Assertion assertion) {
        if (assertion.exp() instanceof Ir.Quantified q && q.quantifier() == Ir.Quantifier.ALL
                && q.span().equals(assertion.span()) && q.decls().size() == 1) {
            Ir.Decl d = q.decls().getFirst();
            if (!d.disjoint() && d.locals().size() == 1 && d.locals().getFirst().text().matches("this_+")
                    && d.span().equals(assertion.span())) {
                String name = lastName(d.set());
                if (name != null) return new Attached(name, restoreThis(q.body(), d.locals().getFirst().text()));
            }
        }
        return new Attached(null, assertion.exp());
    }
    private static String lastName(Ir.Exp expression) {
        return switch (expression) {
            case Ir.NameExp n -> n.name();
            case Ir.Join j -> lastName(j.right());
            default -> null;
        };
    }
    private static Ir.Exp restoreThis(Ir.Exp expression, String local) {
        if (expression instanceof Ir.NameExp n && n.name().equals(local)) return new Ir.This(n.span());
        if (expression instanceof Ir.Join j) {
            return new Ir.Join(j.span(), restoreThis(j.left(), local),
                    j.right() instanceof Ir.NameExp ? j.right() : restoreThis(j.right(), local));
        }
        if (expression instanceof Ir.Call c && c.isLet() && ((Ir.NameExp) c.args().getFirst()).name().equals(local))
            return new Ir.Call(c.span(), c.function(), List.of(c.args().getFirst(),
                    restoreThis(c.args().get(1), local), c.args().get(2)));
        return ToCore.mapChildren(expression, e -> restoreThis(e, local));
    }

    Solution.Trace decode(Model model, Sugarer.Naming naming) {
        int loop = 0;
        while (!model.eval(loopAt[loop], true).isTrue()) loop++;
        return new Solution.Trace(Sugarer.sugarStates(naming, decoders.stream().map(d -> d.decode(model)).toList()), loop);
    }

    NumericEncoding.Scalar objective(Ir.Objective source, Z3Options.TemporalObjectivePolicy policy) {
        NumericEncoding.Scalar selected = null;
        List<BoolExpr> domains = new ArrayList<>();
        for (int k = 0; k < formulas.size(); k++) {
            TemporalFormula formula = formulas.get(k);
            var value = formula.scalar(source.exp(), 0);
            if (value.kind() != SlotAllocator.Kind.INTEGER && value.kind() != SlotAllocator.Kind.DECIMAL
                    && value.kind() != SlotAllocator.Kind.REAL && value.kind() != SlotAllocator.Kind.BITVEC)
                throw new UnsupportedModel(source.span(), "objectives must be integer, decimal, real or bitvector");
            List<BoolExpr> defined = new ArrayList<>(List.of(value.defined()));
            if (policy == Z3Options.TemporalObjectivePolicy.WORST) for (int t = 1; t < formula.length; t++) {
                var next = formula.scalar(source.exp(), t);
                defined.add(next.defined());
                BoolExpr worse = value.kind() == SlotAllocator.Kind.BITVEC
                        ? (source.maximize() ? ctx.mkBVULT((BitVecExpr) next.value(), (BitVecExpr) value.value())
                                : ctx.mkBVUGT((BitVecExpr) next.value(), (BitVecExpr) value.value()))
                        : (source.maximize() ? ctx.mkLt((ArithExpr<?>) next.value(), (ArithExpr<?>) value.value())
                                : ctx.mkGt((ArithExpr<?>) next.value(), (ArithExpr<?>) value.value()));
                value = new NumericEncoding.Scalar(value.kind(), value.bitWidth(), ctx.mkITE(worse, next.value(), value.value()), ctx.mkTrue());
            }
            domains.add(ctx.mkImplies(loopAt[k], ctx.mkAnd(defined.toArray(BoolExpr[]::new))));
            selected = new NumericEncoding.Scalar(value.kind(), value.bitWidth(), selected == null ? value.value()
                    : ctx.mkITE(loopAt[k], value.value(), selected.value()), ctx.mkTrue());
        }
        return new NumericEncoding.Scalar(selected.kind(), selected.bitWidth(), selected.value(), ctx.mkAnd(domains.toArray(BoolExpr[]::new)));
    }

    private int loop(Model model) {
        for (int k = 0; k < loopAt.length; k++) if (model.eval(loopAt[k], true).isTrue()) return k;
        throw new IllegalStateException("No selected lasso loop");
    }

    private List<ClaferModel> states(Model model) {
        return decoders.stream().map(d -> d.decode(model)).toList();
    }

    BoolExpr assignment(Model model) {
        List<BoolExpr> values = new ArrayList<>();
        for (ModelDecoder decoder : decoders) values.add(decoder.assignment(model));
        // Intern complete states before comparing words: equivalent loop choices
        // must agree on identities, primitive values and containment/reference edges.
        Map<ClaferModel, Integer> letters = new HashMap<>();
        List<Integer> word = states(model).stream().map(state ->
                letters.computeIfAbsent(state, ignored -> letters.size())).toList();
        Lasso<Integer> canonical = Lasso.canonical(word, loop(model));
        List<BoolExpr> equivalentLoops = new ArrayList<>();
        for (int k = 0; k < loopAt.length; k++)
            if (canonical.equals(Lasso.canonical(word, k))) equivalentLoops.add(loopAt[k]);
        values.add(ctx.mkOr(equivalentLoops.toArray(BoolExpr[]::new)));
        return ctx.mkAnd(values.toArray(BoolExpr[]::new));
    }

    private Model find() { return session.sat(session.enumeration) ? session.enumeration.getModel() : null; }

    // Block every representation of this word, but only change the exploration
    // anchor when a distinct behavior is actually emitted to the caller.
    Model remember(Model model) {
        if (model == null) return null;
        session.enumeration.add(ctx.mkNot(assignment(model)));
        Lasso<ClaferModel> word = Lasso.canonical(states(model), loop(model));
        if (!traces.computeIfAbsent(word.loop(), ignored -> new InstanceIsomorphism(fixedIdentities))
                .add(word.states())) return null;
        last = model;
        return model;
    }
    boolean hasLast() { return last != null; }

    Model next() {
        Model found;
        while ((found = find()) != null) if (remember(found) != null) return found;
        return null;
    }
    Model fork(int state) {
        BoolExpr restriction = forkRestriction(state);
        while (true) {
            Model found;
            session.enumeration.push();
            try {
                session.enumeration.add(restriction);
                found = find();
            } finally { session.enumeration.pop(); }
            if (found == null || remember(found) != null) return found;
        }
    }
    BoolExpr forkRestriction(int state) {
        if (state < 0 || state >= frames.size()) throw new IllegalArgumentException("Fork state is outside the trace");
        if (last == null) throw new IllegalStateException("Generate a trace before forking");
        List<BoolExpr> values = new ArrayList<>();
        for (int t = 0; t < state; t++) values.add(decoders.get(t).assignment(last));
        values.add(ctx.mkNot(decoders.get(state).assignment(last)));
        return ctx.mkAnd(values.toArray(BoolExpr[]::new));
    }
    Model configuration() {
        session.enumeration.add(configurationRestriction());
        return next();
    }
    BoolExpr configurationRestriction() {
        if (last == null) throw new IllegalStateException("Generate a trace before requesting another configuration");
        List<BoolExpr> values = new ArrayList<>();
        SlotAllocator first = frames.getFirst();
        for (int id : first.staticIds) {
            Slot s = first.slots.get(id - 1);
            boolean alive = last.eval(s.alive(), true).isTrue();
            values.add(alive ? s.alive() : ctx.mkNot(s.alive()));
            if (alive && s.reference() != null) values.add(ctx.mkEq(s.reference(), last.eval(s.reference(), true)));
        }
        return ctx.mkNot(ctx.mkAnd(values.toArray(BoolExpr[]::new)));
    }
}
