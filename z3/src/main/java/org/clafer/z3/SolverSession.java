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
        params.add("timeout", options.timeoutMillis() == 0 ? 10000 : options.timeoutMillis());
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
        EncodingBudget.check();
        if (condition.isTrue()) return;
        String name = "constraint!" + sources.size();
        sources.put(name, new Z3Backend.CoreItem(span, origin, description));
        tracked.add(new Tracked(name, condition));
        if (base != null) base.assertAndTrack(condition, context.mkBoolConst(name));
        enumeration.add(condition);
    }

    boolean sat(Solver solver) {
        return Z3Backend.isSat(solver.check(), solver.getReasonUnknown());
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
