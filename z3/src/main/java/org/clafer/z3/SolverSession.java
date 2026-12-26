package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.function.Supplier;
import org.clafer.frontend.Ir;
import org.clafer.frontend.SourceSpan;

/** Owns all native objects and keeps enumeration separate from assertion checking. */
final class SolverSession implements AutoCloseable {
    private record Tracked(String name, BoolExpr condition, Supplier<BoolExpr> coreCondition) {}
    final Context context = new Context();
    final Solver enumeration = context.mkSolver();
    final Z3Options options;
    private Solver base;
    private final List<BoolExpr> definitions = new ArrayList<>();
    private final List<Tracked> tracked = new ArrayList<>();
    private final Map<String, Z3Backend.CoreItem> sources = new LinkedHashMap<>();
    private boolean hasLazyCoreConditions;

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
            for (BoolExpr def : definitions) base.add(def);
            for (Tracked t : tracked) base.assertAndTrack(t.condition(), context.mkBoolConst(t.name()));
        }
        return base;
    }

    /** Definitional auxiliary equivalence shared by enumeration and base (untracked in unsat cores). */
    void define(BoolExpr definition) {
        EncodingBudget.check();
        if (definition.isTrue()) return;
        definitions.add(definition);
        enumeration.add(definition);
        if (base != null) base.add(definition);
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
        track(condition, searchCondition, null, span, origin, description);
    }

    /**
     * Tracks a clause with an optional lazy core condition restoring assumptions that are tracked
     * separately in the model (e.g. non-weakening constant-reference pruning or finite-set reference domains).
     */
    void track(BoolExpr condition, BoolExpr searchCondition, Supplier<BoolExpr> coreCondition,
            SourceSpan span, Optional<Ir.Origin> origin, String description) {
        EncodingBudget.check();
        if (condition.isTrue() && coreCondition == null) return;
        String name = "constraint!" + sources.size();
        sources.put(name, new Z3Backend.CoreItem(span, origin, description));
        tracked.add(new Tracked(name, condition, coreCondition));
        if (coreCondition != null) hasLazyCoreConditions = true;
        if (base != null) base.assertAndTrack(condition, context.mkBoolConst(name));
        enumeration.add(searchCondition);
    }

    boolean sat(Solver solver) { return sat(solver, options.timeoutMillis(), false); }

    boolean satOptimization(Solver solver) { return sat(solver, optimizationTimeout(), true); }

    private boolean sat(Solver solver, int millis, boolean optimization) {
        Status status = solver.check();
        String reason = solver.getReasonUnknown();
        if (status == Status.UNKNOWN && isTimeoutReason(reason, millis, options.resourceLimit())) {
            throw timeoutInconclusive(reason, millis, optimization, options.timeoutMillis() == 0);
        }
        return Z3Backend.isSat(status, reason);
    }

    boolean isOptimizationTimeout(String reason) {
        return isTimeoutReason(reason, optimizationTimeout(), options.resourceLimit());
    }

    String optimizationTimeoutDetail(String reason) {
        return timeoutDetail(reason, optimizationTimeout(), true, options.timeoutMillis() == 0);
    }

    static boolean isTimeoutReason(String reason, int millis, int rlimit) {
        if (reason == null || millis <= 0) return false;
        String lower = reason.toLowerCase(java.util.Locale.ROOT);
        if (lower.contains("timeout")) return true;
        return rlimit == 0 && (lower.contains("canceled") || lower.contains("cancelled"));
    }

    static Z3Backend.Inconclusive timeoutInconclusive(String reason, int millis, boolean optimization,
            boolean isDefault) {
        return new Z3Backend.Inconclusive(timeoutDetail(reason, millis, optimization, isDefault));
    }

    private static String timeoutDetail(String reason, int millis, boolean optimization, boolean isDefault) {
        if (optimization && isDefault) {
            return "UNKNOWN: " + reason
                    + " (default optimization solver-check timeout=" + millis
                    + " ms). Pass --timeout <ms> (e.g. --timeout 60000) to allow more time per check; "
                    + "this is not a limit on total encoding or enumeration time.";
        }
        return "UNKNOWN: " + reason + " (solver-check timeout=" + millis
                + " ms). Raise --timeout (milliseconds) to allow more time per check; "
                + "this is not a limit on total encoding or enumeration time.";
    }

    int optimizationTimeout() { return options.effectiveOptimizationTimeoutMillis(); }

    boolean hasNonTrivialDefinedness() {
        List<Tracked> defs = new ArrayList<>();
        for (Tracked t : tracked) {
            if (sources.get(t.name()).description().startsWith("definedness of constraint")) defs.add(t);
        }
        if (defs.isEmpty()) return false;
        // Definedness obligations must never be premises of their own redundancy proof.
        List<BoolExpr> premises = new ArrayList<>(definitions);
        for (Tracked t : tracked) {
            if (!sources.get(t.name()).description().startsWith("definedness of constraint")) {
                premises.add(t.condition());
            }
        }
        Set<Expr<?>> unitTrue = new HashSet<>();
        propagateUnitTrue(premises, unitTrue);
        for (Tracked d : defs) {
            if (!isImpliedByUnitTrue(d.condition(), unitTrue, premises)) return true;
        }
        return false;
    }

    /** Positive Horn closure, including mandatory descendants of known-present clafers. */
    private static void propagateUnitTrue(List<BoolExpr> premises, Set<Expr<?>> unitTrue) {
        int previousSize;
        do {
            previousSize = unitTrue.size();
            for (BoolExpr premise : premises) collectUnitTrue(premise, unitTrue);
        } while (unitTrue.size() != previousSize);
    }

    private static void collectUnitTrue(Expr<?> expr, Set<Expr<?>> out) {
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) collectUnitTrue(arg, out);
        } else if (expr.isImplies()) {
            Expr<?>[] args = expr.getArgs();
            if (isKnownTrue(args[0], out)) collectUnitTrue(args[1], out);
        } else if (expr.isConst() && expr.isBool() && !expr.isTrue() && !expr.isFalse()) {
            out.add(expr);
        }
    }

    private static boolean isKnownTrue(Expr<?> expr, Set<Expr<?>> unitTrue) {
        if (expr.isTrue() || unitTrue.contains(expr)) return true;
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) if (!isKnownTrue(arg, unitTrue)) return false;
            return true;
        }
        return false;
    }

    private static boolean isImpliedByUnitTrue(Expr<?> expr, Set<Expr<?>> unitTrue, List<BoolExpr> premises) {
        if (isKnownTrue(expr, unitTrue)) return true;
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) if (!isImpliedByUnitTrue(arg, unitTrue, premises)) return false;
            return true;
        }
        if (expr.isImplies()) {
            // An optional parent's presence is available only while proving this consequent.
            Expr<?>[] args = expr.getArgs();
            if (isKnownTrue(args[1], unitTrue)) return true;
            Set<Expr<?>> assumedTrue = new HashSet<>(unitTrue);
            collectUnitTrue(args[0], assumedTrue);
            if (assumedTrue.size() != unitTrue.size()) propagateUnitTrue(premises, assumedTrue);
            return isImpliedByUnitTrue(args[1], assumedTrue, premises);
        }
        return false;
    }

    List<Z3Backend.CoreItem> unsatCore() {
        Solver b = base();
        if (sat(b)) return List.of();
        Solver coreSolver = b;
        if (hasLazyCoreConditions) {
            // Rebuild only for core extraction; assertions and search retain the fast encoding.
            try (var budget = EncodingBudget.start(options.encodingTimeoutMillis())) {
                coreSolver = context.mkSolver();
                coreSolver.setParameters(solverParameters());
                for (Tracked t : tracked) {
                    EncodingBudget.check();
                    coreSolver.assertAndTrack(t.coreCondition() == null ? t.condition() : t.coreCondition().get(),
                            context.mkBoolConst(t.name()));
                }
                for (BoolExpr def : definitions) coreSolver.add(def);
                EncodingBudget.check();
            }
            if (sat(coreSolver)) return List.of();
        }
        List<Z3Backend.CoreItem> out = new ArrayList<>();
        for (BoolExpr label : coreSolver.getUnsatCore()) out.add(sources.get(label.toString()));
        return List.copyOf(out);
    }

    @Override public void close() { context.close(); }
}
