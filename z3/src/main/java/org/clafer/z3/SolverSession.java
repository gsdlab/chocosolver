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
    final Context context = new Context();
    final Solver base = context.mkSolver();
    final Solver enumeration = context.mkSolver();
    final Z3Options options;
    private final Map<String, Z3Backend.CoreItem> sources = new LinkedHashMap<>();

    SolverSession(Z3Options options) {
        this.options = options;
        Params params = context.mkParams();
        params.add("timeout", options.timeoutMillis());
        params.add("rlimit", options.resourceLimit());
        base.setParameters(params);
        enumeration.setParameters(params);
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
        String name = "constraint!" + sources.size();
        sources.put(name, new Z3Backend.CoreItem(span, origin, description));
        base.assertAndTrack(condition, context.mkBoolConst(name));
        enumeration.add(condition);
    }

    boolean sat(Solver solver) {
        return Z3Backend.isSat(solver.check(), solver.getReasonUnknown());
    }

    List<Z3Backend.CoreItem> unsatCore() {
        if (sat(base)) return List.of();
        List<Z3Backend.CoreItem> out = new ArrayList<>();
        for (BoolExpr label : base.getUnsatCore()) out.add(sources.get(label.toString()));
        return List.copyOf(out);
    }

    @Override public void close() { context.close(); }
}
