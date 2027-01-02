package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashMap;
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
    record DefinednessStats(int visitedNodes, int guardComputations) {}
    private DefinednessStats lastDefinednessStats = new DefinednessStats(0, 0);

    // Package-private diagnostics for deterministic precheck regression tests.
    DefinednessStats lastDefinednessStats() { return lastDefinednessStats; }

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
        lastDefinednessStats = new DefinednessStats(0, 0);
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
        // Fast path: check obligations against unconditional `and`-only unit facts first (never
        // descending into `=>` consequents), matching the base precheck cost on large models.
        Set<Expr<?>> shallowUnits = new HashSet<>();
        for (BoolExpr premise : premises) {
            HornClosure.collectShallowUnits(premise, shallowUnits);
        }
        List<Tracked> unresolved = null;
        for (Tracked d : defs) {
            if (!HornClosure.isShallowlyImplied(d.condition(), shallowUnits)) {
                if (unresolved == null) unresolved = new ArrayList<>();
                unresolved.add(d);
            }
        }
        if (unresolved == null) return false;

        HornClosure closure = new HornClosure(
                new HashSet<>(), new ArrayList<>(), new ArrayList<>(), new HashMap<>(), 0);
        try {
            closure.build(premises);
            for (Tracked d : unresolved) {
                if (!closure.isImplied(d.condition())) return true;
            }
            return false;
        } catch (HornClosure.BudgetExceeded e) {
            // Fall back conservatively to unsat-core extraction when the AST budget is exceeded.
            return true;
        } finally {
            lastDefinednessStats = new DefinednessStats(closure.visitedNodes, closure.guardComputations);
        }
    }

    /**
     * Lazy, budgeted positive Horn closure for definedness redundancy checks.
     *
     * <p>Implication consequents are deferred until all of their antecedent atoms become true,
     * so untriggered guarded premises are never traversed. Global facts are closed once via an
     * indexed worklist; scoped guards ({@code => guard body}) propagate only from newly assumed
     * atoms using a sparse delta overlay, and top-level guard closures are memoized by guard.
     */
    private static final class HornClosure {
        private static final int MAX_VISITED_NODES = 250_000;

        private static final class BudgetExceeded extends RuntimeException {
            private static final long serialVersionUID = 1L;
            static final BudgetExceeded INSTANCE = new BudgetExceeded();

            private BudgetExceeded() { super(null, null, false, false); }
        }

        private record ScopedState(
                Set<Expr<?>> added,
                Map<Integer, Integer> remaining,
                List<Expr<?>> localConsequents,
                List<Integer> localRemaining,
                Map<Expr<?>, List<Integer>> localByAntecedent) {
            static final ScopedState EMPTY = new ScopedState(Set.of(), Map.of(), List.of(), List.of(), Map.of());
        }

        private final Set<Expr<?>> baseTrue;
        private final List<Expr<?>> ruleConsequents;
        private final List<Integer> baseRemaining;
        private final Map<Expr<?>, List<Integer>> rulesByAntecedent;
        private final Map<Expr<?>, ScopedState> guardCache = new HashMap<>();
        private int visitedNodes;
        private int guardComputations;

        private HornClosure(Set<Expr<?>> baseTrue, List<Expr<?>> ruleConsequents,
                List<Integer> baseRemaining, Map<Expr<?>, List<Integer>> rulesByAntecedent, int visitedNodes) {
            this.baseTrue = baseTrue;
            this.ruleConsequents = ruleConsequents;
            this.baseRemaining = baseRemaining;
            this.rulesByAntecedent = rulesByAntecedent;
            this.visitedNodes = visitedNodes;
        }

        private void countNode() {
            if (++visitedNodes > MAX_VISITED_NODES) throw BudgetExceeded.INSTANCE;
        }

        static void collectShallowUnits(Expr<?> expr, Set<Expr<?>> out) {
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) collectShallowUnits(arg, out);
            } else if (isBoolAtom(expr)) {
                out.add(expr);
            }
        }

        static boolean isShallowlyImplied(Expr<?> expr, Set<Expr<?>> units) {
            if (units.contains(expr) || isKnownLiteralTrue(expr)) return true;
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) if (!isShallowlyImplied(arg, units)) return false;
                return true;
            }
            if (expr.isImplies()) {
                return isShallowlyImplied(expr.getArgs()[1], units);
            }
            return false;
        }

        void build(List<BoolExpr> premises) {
            ArrayDeque<Expr<?>> queue = new ArrayDeque<>();
            for (BoolExpr premise : premises) {
                ingestGlobal(premise, queue);
            }
            while (!queue.isEmpty()) {
                Expr<?> atom = queue.poll();
                List<Integer> triggers = rulesByAntecedent.get(atom);
                if (triggers == null) continue;
                // Index-based loop: firing a deferred rule may append new triggers to the list.
                for (int i = 0; i < triggers.size(); i++) {
                    int ruleIdx = triggers.get(i);
                    int rem = baseRemaining.get(ruleIdx) - 1;
                    baseRemaining.set(ruleIdx, rem);
                    if (rem == 0) {
                        ingestGlobal(ruleConsequents.get(ruleIdx), queue);
                    }
                }
            }
        }

        private void ingestGlobal(Expr<?> expr, ArrayDeque<Expr<?>> queue) {
            countNode();
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) ingestGlobal(arg, queue);
            } else if (expr.isImplies()) {
                Expr<?>[] args = expr.getArgs();
                Set<Expr<?>> req = new HashSet<>();
                if (!collectRequiredAtoms(args[0], req)) return;
                List<Expr<?>> pending = null;
                for (Expr<?> ant : req) {
                    if (!baseTrue.contains(ant)) {
                        if (pending == null) pending = new ArrayList<>();
                        pending.add(ant);
                    }
                }
                if (pending == null) {
                    ingestGlobal(args[1], queue);
                    return;
                }
                int ruleIdx = ruleConsequents.size();
                ruleConsequents.add(args[1]);
                baseRemaining.add(pending.size());
                for (Expr<?> ant : pending) {
                    rulesByAntecedent.computeIfAbsent(ant, ignored -> new ArrayList<>()).add(ruleIdx);
                }
            } else if (isBoolAtom(expr)) {
                if (baseTrue.add(expr)) queue.add(expr);
            }
        }

        private boolean collectRequiredAtoms(Expr<?> expr, Set<Expr<?>> out) {
            countNode();
            if (isKnownLiteralTrue(expr)) return true;
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) if (!collectRequiredAtoms(arg, out)) return false;
                return true;
            }
            if (isBoolAtom(expr)) {
                out.add(expr);
                return true;
            }
            return false;
        }

        boolean isImplied(Expr<?> expr) {
            return isImplied(expr, ScopedState.EMPTY);
        }

        private boolean isImplied(Expr<?> expr, ScopedState state) {
            countNode();
            if (isKnownTrue(expr, state)) return true;
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) if (!isImplied(arg, state)) return false;
                return true;
            }
            if (expr.isImplies()) {
                // An optional parent's presence is available only while proving this consequent.
                Expr<?>[] args = expr.getArgs();
                if (isKnownTrue(args[1], state)) return true;
                ScopedState next = assumeGuard(args[0], state);
                return isImplied(args[1], next);
            }
            return false;
        }

        private boolean isKnownTrue(Expr<?> expr, ScopedState state) {
            if (baseTrue.contains(expr) || state.added.contains(expr) || isKnownLiteralTrue(expr)) return true;
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) if (!isKnownTrue(arg, state)) return false;
                return true;
            }
            return false;
        }

        private boolean isKnownTrue(Expr<?> expr, ScopedState state, Set<Expr<?>> pending) {
            if (baseTrue.contains(expr) || state.added.contains(expr) || pending.contains(expr)
                    || isKnownLiteralTrue(expr)) {
                return true;
            }
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) if (!isKnownTrue(arg, state, pending)) return false;
                return true;
            }
            return false;
        }

        private void collectGuardAtoms(Expr<?> expr, ScopedState parent, Set<Expr<?>> newAtoms) {
            countNode();
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) collectGuardAtoms(arg, parent, newAtoms);
            } else if (expr.isImplies()) {
                Expr<?>[] args = expr.getArgs();
                if (isKnownTrue(args[0], parent, newAtoms)) collectGuardAtoms(args[1], parent, newAtoms);
            } else if (isBoolAtom(expr) && !baseTrue.contains(expr) && !parent.added.contains(expr)) {
                newAtoms.add(expr);
            }
        }

        private ScopedState assumeGuard(Expr<?> guard, ScopedState parent) {
            boolean topLevel = parent == ScopedState.EMPTY;
            if (topLevel) {
                ScopedState cached = guardCache.get(guard);
                if (cached != null) return cached;
            }

            guardComputations++;
            Set<Expr<?>> seeds = new HashSet<>();
            collectGuardAtoms(guard, parent, seeds);
            if (seeds.isEmpty()) {
                if (topLevel) guardCache.put(guard, ScopedState.EMPTY);
                return parent;
            }

            Set<Expr<?>> added = parent.added.isEmpty() ? new HashSet<>(seeds) : new HashSet<>(parent.added);
            added.addAll(seeds);
            Map<Integer, Integer> remaining = parent.remaining.isEmpty()
                    ? new HashMap<>() : new HashMap<>(parent.remaining);
            List<Expr<?>> localConsequents = parent.localConsequents.isEmpty()
                    ? null : new ArrayList<>(parent.localConsequents);
            List<Integer> localRemaining = parent.localRemaining.isEmpty()
                    ? null : new ArrayList<>(parent.localRemaining);
            Map<Expr<?>, List<Integer>> localByAntecedent = null;
            if (!parent.localByAntecedent.isEmpty()) {
                localByAntecedent = new HashMap<>(parent.localByAntecedent.size() * 2);
                for (var entry : parent.localByAntecedent.entrySet()) {
                    localByAntecedent.put(entry.getKey(), new ArrayList<>(entry.getValue()));
                }
            }

            ArrayDeque<Expr<?>> queue = new ArrayDeque<>(seeds);
            while (!queue.isEmpty()) {
                Expr<?> atom = queue.poll();
                List<Integer> triggers = rulesByAntecedent.get(atom);
                if (triggers != null) {
                    for (int ruleIdx : triggers) {
                        int cur = remaining.getOrDefault(ruleIdx, baseRemaining.get(ruleIdx));
                        if (cur <= 0) continue;
                        int next = cur - 1;
                        remaining.put(ruleIdx, next);
                        if (next == 0) {
                            if (localConsequents == null) {
                                localConsequents = new ArrayList<>();
                                localRemaining = new ArrayList<>();
                                localByAntecedent = new HashMap<>();
                            }
                            expandScoped(ruleConsequents.get(ruleIdx), added, queue,
                                    localConsequents, localRemaining, localByAntecedent);
                        }
                    }
                }
                if (localByAntecedent != null) {
                    List<Integer> localTriggers = localByAntecedent.get(atom);
                    if (localTriggers != null) {
                        for (int i = 0; i < localTriggers.size(); i++) {
                            int localIdx = localTriggers.get(i);
                            int rem = localRemaining.get(localIdx) - 1;
                            localRemaining.set(localIdx, rem);
                            if (rem == 0) {
                                expandScoped(localConsequents.get(localIdx), added, queue,
                                        localConsequents, localRemaining, localByAntecedent);
                            }
                        }
                    }
                }
            }
            ScopedState result = new ScopedState(
                    added,
                    remaining,
                    localConsequents == null || localConsequents.isEmpty() ? List.of() : localConsequents,
                    localRemaining == null || localRemaining.isEmpty() ? List.of() : localRemaining,
                    localByAntecedent == null || localByAntecedent.isEmpty() ? Map.of() : localByAntecedent);
            if (topLevel) guardCache.put(guard, result);
            return result;
        }

        private void expandScoped(Expr<?> expr, Set<Expr<?>> added, ArrayDeque<Expr<?>> queue,
                List<Expr<?>> localConsequents, List<Integer> localRemaining,
                Map<Expr<?>, List<Integer>> localByAntecedent) {
            countNode();
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) {
                    expandScoped(arg, added, queue, localConsequents, localRemaining, localByAntecedent);
                }
            } else if (expr.isImplies()) {
                Expr<?>[] args = expr.getArgs();
                Set<Expr<?>> req = new HashSet<>();
                if (!collectRequiredAtoms(args[0], req)) return;
                List<Expr<?>> pending = null;
                for (Expr<?> ant : req) {
                    if (!baseTrue.contains(ant) && !added.contains(ant)) {
                        if (pending == null) pending = new ArrayList<>();
                        pending.add(ant);
                    }
                }
                if (pending == null) {
                    expandScoped(args[1], added, queue, localConsequents, localRemaining, localByAntecedent);
                    return;
                }
                int localIdx = localConsequents.size();
                localConsequents.add(args[1]);
                localRemaining.add(pending.size());
                for (Expr<?> ant : pending) {
                    localByAntecedent.computeIfAbsent(ant, ignored -> new ArrayList<>()).add(localIdx);
                }
            } else if (isBoolAtom(expr)) {
                if (!baseTrue.contains(expr) && added.add(expr)) queue.add(expr);
            }
        }

        private static boolean isBoolAtom(Expr<?> expr) {
            return expr.isConst() && expr.isBool() && !expr.isTrue() && !expr.isFalse();
        }

        private static boolean isKnownLiteralTrue(Expr<?> expr) {
            if (expr.isTrue()) return true;
            if (expr.isNot()) {
                Expr<?> inner = expr.getArgs()[0];
                if (inner.isEq()) {
                    Expr<?>[] args = inner.getArgs();
                    if (args.length == 2) return areDistinctNumerals(args[0], args[1]);
                }
            }
            return false;
        }

        private static boolean areDistinctNumerals(Expr<?> left, Expr<?> right) {
            if (left instanceof IntNum a && right instanceof IntNum b) {
                return !a.getBigInteger().equals(b.getBigInteger());
            }
            if (left instanceof BitVecNum a && right instanceof BitVecNum b) {
                return a.getSortSize() == b.getSortSize() && !a.getBigInteger().equals(b.getBigInteger());
            }
            if (left instanceof RatNum a && right instanceof RatNum b) {
                return !a.getBigIntNumerator().multiply(b.getBigIntDenominator())
                        .equals(b.getBigIntNumerator().multiply(a.getBigIntDenominator()));
            }
            return false;
        }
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
