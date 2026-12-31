package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import java.util.function.Function;
import org.clafer.frontend.Ir;
import org.clafer.ig.ClaferModel.Value;

/** Exact Pareto search. Only an UNSAT dominator query certifies an emitted point. */
final class ParetoSearch {
    private record Objective(boolean maximize, NumericEncoding.Scalar scalar) {}
    record NativeOutcome(Status status, Model model, String reasonUnknown, boolean exception, String exceptionMessage) {
        static NativeOutcome ofStatus(Status status, Model model, String reasonUnknown) {
            return new NativeOutcome(status, model, reasonUnknown, false, null);
        }
        static NativeOutcome ofException(String message) {
            return new NativeOutcome(null, null, null, true, message);
        }
    }
    @FunctionalInterface
    interface NativeStep {
        NativeOutcome check();
    }
    private final SolverSession session;
    private final Context ctx;
    private final ModelDecoder decoder;
    private final Function<Model, BoolExpr> assignment;
    private final List<Objective> objectives = new ArrayList<>();
    private final BoolExpr[] constraints;
    private final Solver remaining;
    private final Solver dominators;
    private Optimize nativeSearch;
    private NativeStep nativeStep;
    private Solver ties;
    private Model firstTie;
    private BoolExpr batchCut;
    private List<Value> values = List.of();
    private boolean exhausted;
    private long generation;
    private String nativeTimeoutReason;
    private String nativeFallbackDetail;

    ParetoSearch(SolverSession session, ModelDecoder decoder, ExpressionEncoder expressions,
            SlotAllocator slots, List<Ir.Objective> source) {
        this(session, decoder, source, objective -> expressions.scalar(expressions.evaluate(objective.exp(),
                new ExpressionEncoder.Environment(slots.root, Map.of()))), decoder::assignment,
                slots.slots.stream().anyMatch(s -> s.kind() == SlotAllocator.Kind.OBJECT && s.reference() != null));
    }

    ParetoSearch(SolverSession session, ModelDecoder decoder, List<Ir.Objective> source,
            Function<Ir.Objective, NumericEncoding.Scalar> evaluate, Function<Model, BoolExpr> assignment) {
        this(session, decoder, source, evaluate, assignment, false);
    }

    private ParetoSearch(SolverSession session, ModelDecoder decoder, List<Ir.Objective> source,
            Function<Ir.Objective, NumericEncoding.Scalar> evaluate, Function<Model, BoolExpr> assignment,
            boolean objectReferences) {
        this.session = session; this.ctx = session.context; this.decoder = decoder;
        this.assignment = assignment;
        List<BoolExpr> domain = new ArrayList<>(List.of(session.enumeration.getAssertions()));
        for (Ir.Objective objective : source) {
            var scalar = evaluate.apply(objective);
            switch (scalar.kind()) {
                case INTEGER, DECIMAL, REAL, BITVEC -> { }
                default -> throw new UnsupportedModel(objective.span(), "objective type " + scalar.kind()
                        + "; objectives must be integer, decimal, real or bitvector");
            }
            objectives.add(new Objective(objective.maximize(), scalar));
            domain.add(scalar.defined());
        }
        constraints = domain.toArray(BoolExpr[]::new);
        remaining = session.optimizationSolver(constraints);
        dominators = session.optimizationSolver(constraints);
        List<Expr<?>> terms = new ArrayList<>(domain);
        objectives.forEach(o -> terms.add(o.scalar().value()));
        if (linear(terms) || pureBitVec(terms)) {
            try {
                nativeSearch = ctx.mkOptimize();
                Params params = session.optimizationParameters();
                params.add("priority", "pareto");
                // Preserve static reference equalities for incremental arithmetic
                // search. Eager Optimize preprocessing can expand them into costly
                // bit-vector searches. Other models keep the default preprocessing.
                if (objectReferences) params.add("incremental", true);
                nativeSearch.setParameters(params);
                nativeSearch.Add(constraints);
                for (Objective o : objectives) {
                    if (o.maximize()) nativeSearch.MkMaximize(o.scalar().value());
                    else nativeSearch.MkMinimize(o.scalar().value());
                }
                nativeStep = this::checkNativeOptimize;
            } catch (Z3Exception unsupported) {
                recordNativeException(unsupported.getMessage());
                nativeSearch = null;
                nativeStep = null;
            }
        }
    }

    /** Test hook to simulate deterministic native Optimize outcomes without wall-clock races. */
    void setNativeStepForTest(NativeStep step) {
        this.nativeSearch = null;
        this.nativeStep = step;
        this.nativeTimeoutReason = null;
        this.nativeFallbackDetail = null;
    }

    private NativeOutcome checkNativeOptimize() {
        try {
            Status status = nativeSearch.Check();
            if (status == Status.SATISFIABLE) {
                return NativeOutcome.ofStatus(status, nativeSearch.getModel(), null);
            }
            if (status == Status.UNSATISFIABLE) {
                return NativeOutcome.ofStatus(status, null, null);
            }
            return NativeOutcome.ofStatus(status, null, nativeSearch.getReasonUnknown());
        } catch (Z3Exception e) {
            return NativeOutcome.ofException(e.getMessage());
        }
    }

    private void recordNativeException(String message) {
        if (session.isOptimizationTimeout(message)) {
            nativeTimeoutReason = message;
        } else {
            nativeFallbackDetail = "native optimization failed with Z3Exception"
                    + (message == null || message.isBlank() ? "" : ": " + message);
        }
    }

    private void recordNativeUnknown(Status status, String reason) {
        if (session.isOptimizationTimeout(reason)) {
            nativeTimeoutReason = reason;
        } else {
            String statusText = status == null ? "UNKNOWN" : status.toString();
            nativeFallbackDetail = "native optimization returned " + statusText
                    + (reason == null || reason.isBlank() ? "" : " (" + reason + ")");
        }
    }

    List<Value> values() { return values; }
    long generation() { return generation; }

    /** Skip any remaining ties and find the next certified objective vector. */
    boolean advance() {
        if (ties != null) {
            // Discard this batch's equalities and instance blockers before excluding
            // its objective vector. Later dominance proofs still use their own solver.
            ties.pop();
            if (batchCut != null) remaining.add(batchCut);
            batchCut = null;
        }
        ties = null;
        firstTie = null;
        ++generation;
        if (exhausted) return false;
        Model candidate = null;
        boolean candidateFromNative = false;
        String nativeCandidateReason = null;
        if (nativeStep != null) {
            NativeOutcome outcome = nativeStep.check();
            if (outcome.exception()) {
                recordNativeException(outcome.exceptionMessage());
                nativeSearch = null;
                nativeStep = null;
            } else if (outcome.status() == Status.UNSATISFIABLE) {
                exhausted = true;
                return false;
            } else if (outcome.status() == Status.SATISFIABLE && outcome.model() != null) {
                candidate = outcome.model();
                candidateFromNative = true;
                nativeCandidateReason = outcome.reasonUnknown();
            } else {
                recordNativeUnknown(outcome.status(), outcome.reasonUnknown());
                nativeSearch = null;
                nativeStep = null;
            }
        }
        if (candidate == null) {
            if (!session.satOptimization(remaining)) { exhausted = true; return false; }
            candidate = remaining.getModel();
        }
        // Strict improvements retain every previous no-worse bound. The check is always against
        // the original feasible domain, never a domain reduced by enumeration or previous fronts.
        for (int step = 0; ; step++) {
            Expr<?>[] vector = vector(candidate);
            dominators.push();
            try {
                dominators.add(dominates(vector));
                if (!session.satOptimization(dominators)) {
                    List<Value> copied = new ArrayList<>();
                    for (int i = 0; i < objectives.size(); i++) {
                        var scalar = objectives.get(i).scalar();
                        copied.add(decoder.value(candidate, scalar.kind(), scalar.bitWidth(), vector[i]));
                    }
                    values = List.copyOf(copied);
                    // For one objective, this proof excludes every better vector.
                    // Enumerate its ties, then stop without another Optimize check.
                    if (objectives.size() == 1) exhausted = true;
                    // The candidate is feasible and has just been certified nondominated.
                    // Reuse it as the first tie instead of solving the same vector again.
                    firstTie = candidate;
                    // Keep the feasible search's learned state. Previous front cuts
                    // cannot exclude a tie at this newly certified objective vector.
                    ties = remaining;
                    ties.push();
                    for (int i = 0; i < vector.length; i++)
                        ties.add(ctx.mkEq(objectives.get(i).scalar().value(), vector[i]));
                    if (!exhausted) {
                        BoolExpr cut = improves(vector);
                        batchCut = cut;
                        if (nativeSearch != null) {
                            try { nativeSearch.Add(cut); }
                            catch (Z3Exception unsupported) {
                                recordNativeException(unsupported.getMessage());
                                nativeSearch = null;
                                nativeStep = null;
                            }
                        }
                    }
                    return true;
                }
                if (candidateFromNative && step == 0) {
                    // Optimize returned SATISFIABLE with a dominated (non-optimal) model; check
                    // whether a timeout/reason was recorded on the native Optimize instance and
                    // disable native search before any potential Inconclusive throw.
                    String reason = nativeCandidateReason;
                    if (reason == null && nativeSearch != null) {
                        try { reason = nativeSearch.getReasonUnknown(); }
                        catch (Z3Exception e) { reason = e.getMessage(); }
                    }
                    nativeSearch = null;
                    nativeStep = null;
                    if (session.isOptimizationTimeout(reason)) {
                        nativeTimeoutReason = reason;
                    } else {
                        nativeFallbackDetail = "native optimization returned SATISFIABLE with an uncertified candidate"
                                + (reason == null || reason.isBlank() ? "" : " (" + reason + ")");
                    }
                }
                if (step == session.options.maxImprovementSteps()) {
                    String base = "Pareto improvement limit reached; no attained optimum was certified"
                            + " (the objective may be unbounded or have an unattained bound)";
                    if (nativeTimeoutReason != null) {
                        throw new Z3Backend.Inconclusive(base + "; native optimization earlier timed out: "
                                + session.optimizationTimeoutDetail(nativeTimeoutReason));
                    }
                    if (nativeFallbackDetail != null) {
                        throw new Z3Backend.Inconclusive(base + "; " + nativeFallbackDetail);
                    }
                    throw new Z3Backend.Inconclusive(base);
                }
                candidate = dominators.getModel();
                // Optimize can return a bound without an attained optimum. Continue with exact
                // solver improvements; no heuristic/native result is exposed as optimal.
                nativeSearch = null;
                nativeStep = null;
            } finally { dominators.pop(); }
        }
    }

    Model nextInBatch() {
        if (ties == null) return null;
        Model model = firstTie;
        firstTie = null;
        if (model == null) {
            if (!session.satOptimization(ties)) return null;
            model = ties.getModel();
        }
        ties.add(ctx.mkNot(assignment.apply(model)));
        return model;
    }

    Model next() {
        Model model = nextInBatch();
        if (model != null) return model;
        return advance() ? nextInBatch() : null;
    }

    private Expr<?>[] vector(Model model) {
        return objectives.stream().map(o -> model.eval(o.scalar().value(), true)).toArray(Expr<?>[]::new);
    }

    private BoolExpr better(int i, Expr<?> bound, boolean strict) {
        Objective o = objectives.get(i);
        if (o.scalar().value() instanceof BitVecExpr value) {
            BitVecExpr other = (BitVecExpr) bound;
            return o.maximize() ? (strict ? ctx.mkBVUGT(value, other) : ctx.mkBVUGE(value, other))
                    : (strict ? ctx.mkBVULT(value, other) : ctx.mkBVULE(value, other));
        }
        ArithExpr<?> value = (ArithExpr<?>) o.scalar().value(), other = (ArithExpr<?>) bound;
        return o.maximize() ? (strict ? ctx.mkGt(value, other) : ctx.mkGe(value, other))
                : (strict ? ctx.mkLt(value, other) : ctx.mkLe(value, other));
    }

    private BoolExpr improves(Expr<?>[] vector) {
        BoolExpr[] better = new BoolExpr[vector.length];
        for (int i = 0; i < vector.length; i++) better[i] = better(i, vector[i], true);
        return ctx.mkOr(better);
    }

    private BoolExpr dominates(Expr<?>[] vector) {
        List<BoolExpr> all = new ArrayList<>();
        for (int i = 0; i < vector.length; i++) all.add(better(i, vector[i], false));
        all.add(improves(vector));
        return ctx.mkAnd(all.toArray(BoolExpr[]::new));
    }

    /** Native Optimize also supports quantifier-free pure BitVec + Bool objectives cleanly. */
    private static boolean pureBitVec(List<Expr<?>> roots) {
        Set<Integer> seen = new HashSet<>();
        Deque<Expr<?>> pending = new ArrayDeque<>(roots);
        boolean sawBitVec = false;
        while (!pending.isEmpty()) {
            Expr<?> e = pending.pop();
            if (!seen.add(e.getId())) continue;
            if ((seen.size() & 255) == 0) EncodingBudget.check();
            if (e instanceof Quantifier) return false;
            if (e instanceof BitVecExpr) sawBitVec = true;
            else if (!(e instanceof BoolExpr)) return false;
            Collections.addAll(pending, e.getArgs());
        }
        return sawBitVec;
    }

    /** Conservative eligibility: arbitrary Boolean combinations of linear integer/real arithmetic. */
    private static boolean linear(List<Expr<?>> roots) {
        Set<Integer> seen = new HashSet<>();
        Map<Integer, Boolean> constants = new HashMap<>();
        Deque<Expr<?>> pending = new ArrayDeque<>(roots);
        while (!pending.isEmpty()) {
            Expr<?> e = pending.pop();
            if (!seen.add(e.getId())) continue;
            if ((seen.size() & 255) == 0) EncodingBudget.check();
            // The Java wrappers already identify these sorts. Avoid repeatedly
            // creating native sort/declaration wrappers for each node in the DAG.
            if (!(e instanceof BoolExpr || e instanceof ArithExpr<?>) || e instanceof Quantifier)
                return false;
            var kind = e.getFuncDecl().getDeclKind();
            switch (kind) {
                case Z3_OP_POWER, Z3_OP_MOD, Z3_OP_REM -> { return false; }
                default -> { }
            }
            Expr<?>[] args = e.getArgs();
            switch (kind) {
                case Z3_OP_MUL -> {
                    int variables = 0;
                    for (Expr<?> arg : args) if (!constant(arg, constants) && ++variables > 1) return false;
                }
                case Z3_OP_DIV, Z3_OP_IDIV -> {
                    if (args.length != 2 || !constant(args[1], constants)) return false;
                }
                default -> { }
            }
            Collections.addAll(pending, args);
        }
        return true;
    }

    private static boolean constant(Expr<?> root, Map<Integer, Boolean> memo) {
        Boolean known = memo.get(root.getId());
        if (known != null) return known;
        Deque<Expr<?>> stack = new ArrayDeque<>();
        Set<Integer> expanded = new HashSet<>();
        stack.push(root);
        while (!stack.isEmpty()) {
            Expr<?> e = stack.peek();
            int id = e.getId();
            if (memo.containsKey(id)) { stack.pop(); continue; }
            if ((memo.size() & 255) == 0) EncodingBudget.check();
            if (e.isNumeral() || e.isTrue() || e.isFalse()) {
                memo.put(id, true);
                stack.pop();
                continue;
            }
            if (!(e instanceof BoolExpr || e instanceof ArithExpr<?>) || e instanceof Quantifier) {
                memo.put(id, false);
                stack.pop();
                continue;
            }
            var kind = e.getFuncDecl().getDeclKind();
            Expr<?>[] args = e.getArgs();
            if (args.length == 0) {
                memo.put(id, false);
                stack.pop();
                continue;
            }
            switch (kind) {
                case Z3_OP_UNINTERPRETED, Z3_OP_POWER, Z3_OP_MOD, Z3_OP_REM -> {
                    memo.put(id, false);
                    stack.pop();
                    continue;
                }
                default -> { }
            }
            if (expanded.add(id)) {
                for (Expr<?> arg : args) if (!memo.containsKey(arg.getId())) stack.push(arg);
            } else {
                boolean all = true;
                for (Expr<?> arg : args) if (!Boolean.TRUE.equals(memo.get(arg.getId()))) { all = false; break; }
                memo.put(id, all);
                stack.pop();
            }
        }
        return Boolean.TRUE.equals(memo.get(root.getId()));
    }
}
