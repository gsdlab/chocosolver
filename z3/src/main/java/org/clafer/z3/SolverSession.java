package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import org.clafer.frontend.Ir;
import org.clafer.frontend.SourceSpan;

/** Owns all native objects and keeps enumeration separate from assertion checking. */
final class SolverSession implements AutoCloseable {
    private record Tracked(String name, BoolExpr condition) {}
    final Context context = new Context();
    final Solver enumeration = context.mkSolver();
    final Z3Options options;
    private Solver base;
    private final List<Tracked> tracked = new ArrayList<>();
    private final Map<String, Z3Backend.CoreItem> sources = new LinkedHashMap<>();

    SolverSession(Z3Options options) {
        this.options = options;
        enumeration.setParameters(solverParameters());
    }

    private Params solverParameters() {
        Params params = context.mkParams();
        params.add("timeout", options.timeoutMillis());
        params.add("rlimit", options.resourceLimit());
        return params;
    }

    Solver base() {
        if (base == null) {
            base = context.mkSolver();
            base.setParameters(solverParameters());
            for (Tracked t : tracked) base.assertAndTrack(t.condition(), context.mkBoolConst(t.name()));
        }
        return base;
    }

    Params optimizationParameters() {
        Params params = context.mkParams();
        params.add("timeout", optimizationTimeout());
        params.add("rlimit", options.resourceLimit());
        return params;
    }

    Solver optimizationSolver(BoolExpr[] constraints) {
        Solver solver = context.mkSolver();
        solver.setParameters(optimizationParameters());
        solver.add(constraints);
        return solver;
    }

    void track(BoolExpr condition, SourceSpan span, Optional<Ir.Origin> origin, String description) {
        track(condition, condition, span, origin, description);
    }

    /** A canonical search restriction may replace a clause; checks and cores keep the original. */
    void track(BoolExpr condition, BoolExpr searchCondition, SourceSpan span, Optional<Ir.Origin> origin, String description) {
        EncodingBudget.check();
        if (condition.isTrue()) return;
        String name = "constraint!" + sources.size();
        sources.put(name, new Z3Backend.CoreItem(span, origin, description));
        tracked.add(new Tracked(name, condition));
        if (base != null) base.assertAndTrack(condition, context.mkBoolConst(name));
        enumeration.add(searchCondition);
    }

    boolean sat(Solver solver) { return sat(solver, options.timeoutMillis()); }

    boolean satOptimization(Solver solver) { return sat(solver, optimizationTimeout()); }

    private boolean sat(Solver solver, int millis) {
        Status status = solver.check();
        String reason = solver.getReasonUnknown();
        if (status == Status.UNKNOWN && reason.toLowerCase(java.util.Locale.ROOT).contains("timeout")) {
            throw new Z3Backend.Inconclusive("UNKNOWN: " + reason + " (solver-check timeout=" + millis
                    + " ms). Raise --timeout (milliseconds) to allow more time per check; "
                    + "this is not a limit on total encoding or enumeration time.");
        }
        return Z3Backend.isSat(status, reason);
    }

    private int optimizationTimeout() { return options.timeoutMillis() == 0 ? 10000 : options.timeoutMillis(); }

    boolean hasNonTrivialDefinedness() {
        List<Tracked> defs = new ArrayList<>();
        for (Tracked t : tracked) {
            if (sources.get(t.name()).description().startsWith("definedness of constraint")) defs.add(t);
        }
        if (defs.isEmpty()) return false;
        java.util.Set<Expr<?>> unitTrue = new java.util.HashSet<>();
        for (Tracked t : tracked) {
            if (!sources.get(t.name()).description().startsWith("definedness of constraint")) {
                collectUnitTrue(t.condition(), unitTrue);
            }
        }
        for (Tracked d : defs) {
            if (!isImpliedByUnitTrue(d.condition(), unitTrue)) return true;
        }
        return false;
    }

    private static void collectUnitTrue(Expr<?> expr, java.util.Set<Expr<?>> out) {
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) collectUnitTrue(arg, out);
        } else if (expr.isConst() && expr.isBool() && !expr.isTrue() && !expr.isFalse()) {
            out.add(expr);
        }
    }

    private static boolean isImpliedByUnitTrue(Expr<?> expr, java.util.Set<Expr<?>> unitTrue) {
        if (expr.isTrue() || unitTrue.contains(expr)) return true;
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) if (!isImpliedByUnitTrue(arg, unitTrue)) return false;
            return true;
        }
        if (expr.isImplies()) return isImpliedByUnitTrue(expr.getArgs()[1], unitTrue);
        return false;
    }

    List<Z3Backend.CoreItem> unsatCore() {
        Solver b = base();
        if (sat(b)) return List.of();
        List<Z3Backend.CoreItem> out = new ArrayList<>();
        for (BoolExpr label : b.getUnsatCore()) out.add(sources.get(label.toString()));
        return List.copyOf(out);
    }

    @Override public void close() { context.close(); }
}
