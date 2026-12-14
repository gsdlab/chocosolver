package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import java.util.function.Function;
import org.clafer.frontend.Ir;
import org.clafer.ig.ClaferModel.Value;

/** Exact Pareto search. Only an UNSAT dominator query certifies an emitted point. */
final class ParetoSearch {
    private record Objective(boolean maximize, NumericEncoding.Scalar scalar) {}
    private final SolverSession session;
    private final Context ctx;
    private final ModelDecoder decoder;
    private final Function<Model, BoolExpr> assignment;
    private final List<Objective> objectives = new ArrayList<>();
    private final BoolExpr[] constraints;
    private final Solver remaining;
    private final Solver dominators;
    private Optimize nativeSearch;
    private Solver ties;
    private List<Value> values = List.of();
    private boolean exhausted;
    private long generation;

    ParetoSearch(SolverSession session, ModelDecoder decoder, ExpressionEncoder expressions,
            SlotAllocator slots, List<Ir.Objective> source) {
        this(session, decoder, source, objective -> expressions.scalar(expressions.evaluate(objective.exp(),
                new ExpressionEncoder.Environment(slots.root, Map.of()))), decoder::assignment);
    }

    ParetoSearch(SolverSession session, ModelDecoder decoder, List<Ir.Objective> source,
            Function<Ir.Objective, NumericEncoding.Scalar> evaluate, Function<Model, BoolExpr> assignment) {
        this.session = session; this.ctx = session.context; this.decoder = decoder;
        this.assignment = assignment;
        List<BoolExpr> domain = new ArrayList<>(List.of(session.enumeration.getAssertions()));
        for (Ir.Objective objective : source) {
            var scalar = evaluate.apply(objective);
            switch (scalar.kind()) {
                case INTEGER, DECIMAL, REAL -> { }
                default -> throw new UnsupportedModel(objective.span(), "objective type " + scalar.kind()
                        + "; objectives must be integer, decimal or real");
            }
            objectives.add(new Objective(objective.maximize(), scalar));
            domain.add(scalar.defined());
        }
        constraints = domain.toArray(BoolExpr[]::new);
        remaining = session.optimizationSolver(constraints);
        dominators = session.optimizationSolver(constraints);
        List<Expr<?>> terms = new ArrayList<>(domain);
        objectives.forEach(o -> terms.add(o.scalar().value()));
        if (linear(terms)) {
            try {
                nativeSearch = ctx.mkOptimize();
                Params params = session.optimizationParameters();
                params.add("priority", "pareto");
                nativeSearch.setParameters(params);
                nativeSearch.Add(constraints);
                for (Objective o : objectives) {
                    if (o.maximize()) nativeSearch.MkMaximize(o.scalar().value());
                    else nativeSearch.MkMinimize(o.scalar().value());
                }
            } catch (Z3Exception unsupported) { nativeSearch = null; }
        }
    }

    List<Value> values() { return values; }
    long generation() { return generation; }

    /** Skip any remaining ties and find the next certified objective vector. */
    boolean advance() {
        ties = null;
        ++generation;
        if (exhausted) return false;
        Model candidate = null;
        if (nativeSearch != null) {
            try {
                Status status = nativeSearch.Check();
                if (status == Status.UNSATISFIABLE) { exhausted = true; return false; }
                if (status == Status.SATISFIABLE) candidate = nativeSearch.getModel();
                else nativeSearch = null;
            } catch (Z3Exception unsupported) { nativeSearch = null; }
        }
        if (candidate == null) {
            if (!session.sat(remaining)) { exhausted = true; return false; }
            candidate = remaining.getModel();
        }
        // Strict improvements retain every previous no-worse bound. The check is always against
        // the original feasible domain, never a domain reduced by enumeration or previous fronts.
        for (int step = 0; ; step++) {
            Expr<?>[] vector = vector(candidate);
            dominators.push();
            try {
                dominators.add(dominates(vector));
                if (!session.sat(dominators)) {
                    List<Value> copied = new ArrayList<>();
                    for (int i = 0; i < objectives.size(); i++)
                        copied.add(decoder.value(candidate, objectives.get(i).scalar().kind(), vector[i]));
                    values = List.copyOf(copied);
                    ties = session.optimizationSolver(constraints);
                    for (int i = 0; i < vector.length; i++)
                        ties.add(ctx.mkEq(objectives.get(i).scalar().value(), vector[i]));
                    BoolExpr cut = improves(vector);
                    remaining.add(cut);
                    if (nativeSearch != null) {
                        try { nativeSearch.Add(cut); }
                        catch (Z3Exception unsupported) { nativeSearch = null; }
                    }
                    return true;
                }
                if (step == session.options.maxImprovementSteps())
                    throw new Z3Backend.Inconclusive("Pareto improvement limit reached; no attained optimum was certified"
                            + " (the objective may be unbounded or have an unattained bound)");
                candidate = dominators.getModel();
                // Optimize can return a bound without an attained optimum. Continue with exact
                // solver improvements; no heuristic/native result is exposed as optimal.
                nativeSearch = null;
            } finally { dominators.pop(); }
        }
    }

    Model nextInBatch() {
        if (ties == null || !session.sat(ties)) return null;
        Model model = ties.getModel();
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

    /** Conservative eligibility: arbitrary Boolean combinations of linear integer/real arithmetic. */
    private static boolean linear(List<Expr<?>> roots) {
        Set<Expr<?>> seen = new HashSet<>();
        Deque<Expr<?>> pending = new ArrayDeque<>(roots);
        while (!pending.isEmpty()) {
            Expr<?> e = pending.pop();
            if (!seen.add(e)) continue;
            if (!(e.getSort() instanceof BoolSort || e.getSort() instanceof IntSort || e.getSort() instanceof RealSort))
                return false;
            if (e.isQuantifier() || e.getFuncDecl().getDeclKind() == com.microsoft.z3.enumerations.Z3_decl_kind.Z3_OP_POWER
                    || e.isModulus() || e.isRemainder()) return false;
            Expr<?>[] args = e.getArgs();
            if (e.isMul() && Arrays.stream(args).filter(a -> !a.isNumeral()).count() > 1) return false;
            if ((e.isDiv() || e.isIDiv()) && (args.length != 2 || !args[1].isNumeral())) return false;
            Collections.addAll(pending, args);
        }
        return true;
    }
}
