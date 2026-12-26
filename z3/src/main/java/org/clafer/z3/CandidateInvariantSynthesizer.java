package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;

/**
 * Lightweight 1-inductive candidate invariant synthesis (template Houdini) over
 * state-local {@link SlotState} predicates.
 *
 * <p>Soundness: every returned {@link LemmaTemplate} is proved to hold in every initial state
 * ({@code Base(0)}) and to be mutually preserved across every 1-step transition ({@code Step(1)})
 * on the over-approximating {@link TemporalTester}. Because every template depends solely on
 * live slot state at frame {@code t} (never constraining {@code reference(i)} when
 * {@code !alive(i)}, and introducing zero extra latches), strengthening {@code Step},
 * {@link SpacerChcChecker}, or {@link L2SChecker} (on both {@code cur} and {@code saved}
 * snapshots) preserves {@code FairObsCongruence} / {@code ObsCongruence} and every infinite run
 * of the model.
 */
final class CandidateInvariantSynthesizer {
    /**
     * Read-only view of a single state's observable slot presence and reference expressions,
     * shared by {@link SlotAllocator} frames ({@code cur} / {@code prev}) and
     * {@link L2SChecker}'s frozen loop-entry shadow snapshots ({@code saved} / {@code savePrev}).
     */
    interface SlotState {
        BoolExpr alive(int slotIndex);
        Expr<?> reference(int slotIndex);

        static SlotState of(SlotAllocator frame) {
            return new SlotState() {
                @Override public BoolExpr alive(int slotIndex) { return frame.slots.get(slotIndex).alive(); }
                @Override public Expr<?> reference(int slotIndex) { return frame.slots.get(slotIndex).reference(); }
            };
        }
    }

    /**
     * Frame-parametric, observable-state-invariant ({@code FairObsCongruence}-preserving)
     * predicate over a single {@link SlotState}. Implementations must only inspect
     * {@link SlotState#alive(int)} and live-guarded {@link SlotState#reference(int)} expressions
     * ({@code alive(i) => ... reference(i) ...}), never constraining dead-slot references.
     */
    @FunctionalInterface
    interface LemmaTemplate {
        BoolExpr instantiate(Context ctx, SlotState state);

        default BoolExpr instantiate(Context ctx, SlotAllocator frame) {
            return instantiate(ctx, SlotState.of(frame));
        }
    }

    private static final int MAX_CANDIDATES = 96;
    private static final int MAX_UNARY_NUMERIC_SLOTS = 12;
    private static final int MAX_PAIRWISE_NUMERIC_SLOTS = 8;
    private static final int MAX_PRESENCE_SLOTS = 16;
    private static final int MAX_MODEL_INT_CONSTANTS = 3;

    private final ToIr.Result source;
    private final Ir.Model core;
    private final GuardedLowering lowering;
    private final Z3Options options;
    private final BigInteger low;
    private final BigInteger high;

    CandidateInvariantSynthesizer(ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            Z3Options options, BigInteger low, BigInteger high) {
        this.source = source;
        this.core = core;
        this.lowering = lowering;
        this.options = options;
        this.low = low;
        this.high = high;
    }

    /**
     * Synthesizes a maximal 1-inductive subset of state-local candidate lemmas.
     * Never throws on Z3 {@code UNKNOWN} / timeout / resource limits; returns an empty list
     * whenever synthesis cannot conclusively verify a 1-inductive fixpoint.
     */
    List<LemmaTemplate> synthesize() {
        List<LemmaTemplate> candidates = buildCandidates();
        if (candidates.isEmpty()) return List.of();

        try {
            // Step 1: Base(0) pruning — keep only candidates holding in every initial state.
            List<LemmaTemplate> active = pruneAtInit(candidates);
            if (active.isEmpty()) return List.of();

            // Step 2: Step(1) Houdini fixpoint — shrink until the remaining conjunction is 1-inductive.
            return pruneByStepFixpoint(active);
        } catch (Z3Backend.Inconclusive | UnsupportedModel e) {
            return List.of();
        }
    }

    private List<LemmaTemplate> buildCandidates() {
        List<LemmaTemplate> out = new ArrayList<>();
        try (Context ctx = new Context()) {
            NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
            TemporalTester probe = new TemporalTester(ctx, source, core, lowering, numeric, options, 0, true, low, high);
            SlotAllocator f0 = probe.frames.getFirst();

            List<Integer> numericIndices = new ArrayList<>();
            List<Kind> numericKinds = new ArrayList<>();
            List<Integer> presenceIndices = new ArrayList<>();
            for (int i = 0; i < f0.slots.size(); i++) {
                Slot s = f0.slots.get(i);
                if (s.reference() != null && (s.kind() == Kind.INTEGER || s.kind() == Kind.DECIMAL || s.kind() == Kind.REAL)) {
                    numericIndices.add(i);
                    numericKinds.add(s.kind());
                } else if (s.reference() == null && !f0.staticIds.contains(s.id())) {
                    presenceIndices.add(i);
                }
            }

            List<BigInteger> intConstants = collectSmallIntConstants();

            // 1. Unary numeric sign & model-constant bounds (live-guarded for FairObsCongruence).
            int unaryLimit = Math.min(numericIndices.size(), MAX_UNARY_NUMERIC_SLOTS);
            for (int k = 0; k < unaryLimit && out.size() < MAX_CANDIDATES; k++) {
                final int idx = numericIndices.get(k);
                final Kind kind = numericKinds.get(k);
                if (kind == Kind.INTEGER) {
                    for (BigInteger c : intConstants) {
                        if (out.size() + 2 > MAX_CANDIDATES) break;
                        final String lit = c.toString();
                        out.add((cCtx, state) -> cCtx.mkImplies(state.alive(idx),
                                cCtx.mkGe((IntExpr) state.reference(idx), cCtx.mkInt(lit))));
                        out.add((cCtx, state) -> cCtx.mkImplies(state.alive(idx),
                                cCtx.mkLe((IntExpr) state.reference(idx), cCtx.mkInt(lit))));
                    }
                } else if (kind == Kind.DECIMAL) {
                    // Decimal references are scaled integers; 0 is scale-invariant.
                    if (out.size() + 2 <= MAX_CANDIDATES) {
                        out.add((cCtx, state) -> cCtx.mkImplies(state.alive(idx),
                                cCtx.mkGe((IntExpr) state.reference(idx), cCtx.mkInt(0))));
                        out.add((cCtx, state) -> cCtx.mkImplies(state.alive(idx),
                                cCtx.mkLe((IntExpr) state.reference(idx), cCtx.mkInt(0))));
                    }
                } else if (kind == Kind.REAL) {
                    if (out.size() + 2 <= MAX_CANDIDATES) {
                        out.add((cCtx, state) -> cCtx.mkImplies(state.alive(idx),
                                cCtx.mkGe((RealExpr) state.reference(idx), cCtx.mkReal(0))));
                        out.add((cCtx, state) -> cCtx.mkImplies(state.alive(idx),
                                cCtx.mkLe((RealExpr) state.reference(idx), cCtx.mkReal(0))));
                    }
                }
            }

            // 2. Pairwise ordering templates between live numeric slots of the same kind
            // (surviving both <= and >= automatically captures exact equality x = y;
            // guarded by both slots' alive flags for FairObsCongruence).
            if (numericIndices.size() <= MAX_PAIRWISE_NUMERIC_SLOTS) {
                for (int a = 0; a < numericIndices.size(); a++) {
                    for (int b = a + 1; b < numericIndices.size(); b++) {
                        if (numericKinds.get(a) != numericKinds.get(b)) continue;
                        if (out.size() + 2 > MAX_CANDIDATES) break;
                        final int idxA = numericIndices.get(a);
                        final int idxB = numericIndices.get(b);
                        out.add((cCtx, state) -> cCtx.mkImplies(
                                cCtx.mkAnd(state.alive(idxA), state.alive(idxB)),
                                cCtx.mkLe((ArithExpr<?>) state.reference(idxA), (ArithExpr<?>) state.reference(idxB))));
                        out.add((cCtx, state) -> cCtx.mkImplies(
                                cCtx.mkAnd(state.alive(idxA), state.alive(idxB)),
                                cCtx.mkGe((ArithExpr<?>) state.reference(idxA), (ArithExpr<?>) state.reference(idxB))));
                    }
                }
            }

            // 3. Boolean presence invariants for non-static object slots (mode/flag stability).
            int presLimit = Math.min(presenceIndices.size(), MAX_PRESENCE_SLOTS);
            for (int k = 0; k < presLimit && out.size() + 2 <= MAX_CANDIDATES; k++) {
                final int idx = presenceIndices.get(k);
                out.add((cCtx, state) -> state.alive(idx));
                out.add((cCtx, state) -> cCtx.mkNot(state.alive(idx)));
            }
        } catch (UnsupportedModel e) {
            return List.of();
        }
        return out;
    }

    private List<BigInteger> collectSmallIntConstants() {
        LinkedHashSet<BigInteger> vals = new LinkedHashSet<>();
        vals.add(BigInteger.ZERO);
        for (Ir.Element element : core.elements()) collectIntLits(element, vals);
        List<BigInteger> out = new ArrayList<>(vals);
        if (out.size() > 1 + MAX_MODEL_INT_CONSTANTS) {
            return out.subList(0, 1 + MAX_MODEL_INT_CONSTANTS);
        }
        return out;
    }

    private static void collectIntLits(Ir.Node node, Set<BigInteger> out) {
        if (out.size() >= 1 + MAX_MODEL_INT_CONSTANTS) return;
        if (node instanceof Ir.IntLit lit) {
            BigInteger v = BigInteger.valueOf(lit.value());
            if (v.abs().compareTo(BigInteger.valueOf(1000)) <= 0) out.add(v);
            return;
        }
        if (node instanceof Ir.Unary u && u.op() == Ir.UnaryOp.MINUS && u.arg() instanceof Ir.IntLit lit) {
            BigInteger v = BigInteger.valueOf(lit.value()).negate();
            if (v.abs().compareTo(BigInteger.valueOf(1000)) <= 0) out.add(v);
            return;
        }
        for (Ir.Node child : Core.children(node)) {
            collectIntLits(child, out);
            if (out.size() >= 1 + MAX_MODEL_INT_CONSTANTS) return;
        }
    }

    private List<LemmaTemplate> pruneAtInit(List<LemmaTemplate> candidates) {
        List<LemmaTemplate> active = new ArrayList<>(candidates);
        try (Context ctx = new Context()) {
            NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
            TemporalTester tester = new TemporalTester(ctx, source, core, lowering, numeric, options, 0, true, low, high);
            Solver solver = TemporalTester.newSolver(ctx, options,
                    TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS);
            tester.assertModel(solver);

            SlotAllocator f0 = tester.frames.getFirst();
            List<BoolExpr> exprs = new ArrayList<>(active.size());
            for (LemmaTemplate t : active) exprs.add(t.instantiate(ctx, f0));

            while (!active.isEmpty()) {
                EncodingBudget.check();
                List<BoolExpr> negs = new ArrayList<>(active.size());
                for (BoolExpr e : exprs) negs.add(tester.not1(e));
                solver.push();
                try {
                    solver.add(tester.any(negs));
                    if (!TemporalTester.checkSat(solver, options,
                            TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS)) return active;
                    Model model = solver.getModel();
                    List<LemmaTemplate> nextActive = new ArrayList<>(active.size());
                    List<BoolExpr> nextExprs = new ArrayList<>(exprs.size());
                    int removed = 0;
                    for (int i = 0; i < active.size(); i++) {
                        if (model.eval(exprs.get(i), true).isTrue()) {
                            nextActive.add(active.get(i));
                            nextExprs.add(exprs.get(i));
                        } else {
                            removed++;
                        }
                    }
                    if (removed == 0) return List.of();
                    active = nextActive;
                    exprs = nextExprs;
                } finally {
                    solver.pop();
                }
            }
        }
        return List.of();
    }

    private List<LemmaTemplate> pruneByStepFixpoint(List<LemmaTemplate> candidates) {
        List<LemmaTemplate> active = new ArrayList<>(candidates);
        try (Context ctx = new Context()) {
            NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
            TemporalTester tester = new TemporalTester(ctx, source, core, lowering, numeric, options, 1, false, low, high);
            Solver solver = TemporalTester.newSolver(ctx, options,
                    TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS);
            tester.assertModel(solver);

            SlotAllocator f0 = tester.frames.get(0);
            SlotAllocator f1 = tester.frames.get(1);
            List<BoolExpr> exprs0 = new ArrayList<>(active.size());
            List<BoolExpr> exprs1 = new ArrayList<>(active.size());
            for (LemmaTemplate t : active) {
                exprs0.add(t.instantiate(ctx, f0));
                exprs1.add(t.instantiate(ctx, f1));
            }

            while (!active.isEmpty()) {
                EncodingBudget.check();
                List<BoolExpr> negs1 = new ArrayList<>(active.size());
                for (BoolExpr e : exprs1) negs1.add(tester.not1(e));
                solver.push();
                try {
                    for (BoolExpr e : exprs0) solver.add(e);
                    solver.add(tester.any(negs1));
                    if (!TemporalTester.checkSat(solver, options,
                            TemporalTester.MAX_HOUDINI_TIMEOUT_MS, TemporalTester.MAX_HOUDINI_TIMEOUT_MS)) return active;
                    Model model = solver.getModel();
                    List<LemmaTemplate> nextActive = new ArrayList<>(active.size());
                    List<BoolExpr> nextExprs0 = new ArrayList<>(exprs0.size());
                    List<BoolExpr> nextExprs1 = new ArrayList<>(exprs1.size());
                    int removed = 0;
                    for (int i = 0; i < active.size(); i++) {
                        if (model.eval(exprs1.get(i), true).isTrue()) {
                            nextActive.add(active.get(i));
                            nextExprs0.add(exprs0.get(i));
                            nextExprs1.add(exprs1.get(i));
                        } else {
                            removed++;
                        }
                    }
                    if (removed == 0) return List.of();
                    active = nextActive;
                    exprs0 = nextExprs0;
                    exprs1 = nextExprs1;
                } finally {
                    solver.pop();
                }
            }
        }
        return List.of();
    }
}
