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
        HornClosure closure = HornClosure.build(premises);
        for (Tracked d : defs) {
            if (!closure.isImplied(d.condition())) return true;
        }
        return false;
    }

    /**
     * Linear-time positive Horn closure built in one JNI pass over premises.
     *
     * <p>Global facts are closed once via an indexed worklist. Scoped guards ({@code => guard body})
     * propagate only from newly assumed atoms using a sparse delta overlay over global counts, and
     * top-level guard closures are memoized by guard expression so repeated clauses under the same
     * optional parent reuse the closure in O(1).
     */
    private static final class HornClosure {
        private record ScopedState(Set<Expr<?>> added, Map<Integer, Integer> remaining) {
            static final ScopedState EMPTY = new ScopedState(Set.of(), Map.of());
        }

        private final Set<Expr<?>> baseTrue;
        private final int[] baseRemaining;
        private final List<List<Expr<?>>> ruleConsequents;
        private final Map<Expr<?>, List<Integer>> rulesByAntecedent;
        private final Map<Expr<?>, ScopedState> guardCache = new HashMap<>();

        private HornClosure(Set<Expr<?>> baseTrue, int[] baseRemaining,
                List<List<Expr<?>>> ruleConsequents, Map<Expr<?>, List<Integer>> rulesByAntecedent) {
            this.baseTrue = baseTrue;
            this.baseRemaining = baseRemaining;
            this.ruleConsequents = ruleConsequents;
            this.rulesByAntecedent = rulesByAntecedent;
        }

        static HornClosure build(List<BoolExpr> premises) {
            Set<Expr<?>> baseFacts = new HashSet<>();
            List<List<Expr<?>>> ruleConsequents = new ArrayList<>();
            List<Integer> ruleCounts = new ArrayList<>();
            Map<Expr<?>, List<Integer>> rulesByAntecedent = new HashMap<>();

            for (BoolExpr premise : premises) {
                extractRules(premise, List.of(), baseFacts, ruleConsequents, ruleCounts, rulesByAntecedent);
            }

            int[] baseRemaining = new int[ruleCounts.size()];
            for (int i = 0; i < baseRemaining.length; i++) baseRemaining[i] = ruleCounts.get(i);

            Set<Expr<?>> baseTrue = new HashSet<>(baseFacts.size() * 2);
            ArrayDeque<Expr<?>> queue = new ArrayDeque<>(baseFacts.size());
            for (Expr<?> fact : baseFacts) {
                if (baseTrue.add(fact)) queue.add(fact);
            }
            while (!queue.isEmpty()) {
                Expr<?> atom = queue.poll();
                List<Integer> triggers = rulesByAntecedent.get(atom);
                if (triggers == null) continue;
                for (int ruleIdx : triggers) {
                    if (--baseRemaining[ruleIdx] == 0) {
                        for (Expr<?> cons : ruleConsequents.get(ruleIdx)) {
                            if (baseTrue.add(cons)) queue.add(cons);
                        }
                    }
                }
            }
            return new HornClosure(baseTrue, baseRemaining, ruleConsequents, rulesByAntecedent);
        }

        private static void extractRules(Expr<?> expr, List<Expr<?>> antPrefix,
                Set<Expr<?>> baseFacts, List<List<Expr<?>>> ruleConsequents,
                List<Integer> ruleCounts, Map<Expr<?>, List<Integer>> rulesByAntecedent) {
            List<Expr<?>> directAtoms = antPrefix.isEmpty() ? null : new ArrayList<>();
            collectConsequent(expr, antPrefix, directAtoms, baseFacts, ruleConsequents, ruleCounts, rulesByAntecedent);
            if (directAtoms == null || directAtoms.isEmpty()) return;

            Set<Expr<?>> antSet = new HashSet<>(antPrefix);
            List<Expr<?>> filtered = new ArrayList<>(directAtoms.size());
            for (Expr<?> atom : directAtoms) {
                if (!antSet.contains(atom)) filtered.add(atom);
            }
            if (filtered.isEmpty()) return;

            int ruleIdx = ruleConsequents.size();
            ruleConsequents.add(filtered);
            ruleCounts.add(antSet.size());
            for (Expr<?> ant : antSet) {
                rulesByAntecedent.computeIfAbsent(ant, ignored -> new ArrayList<>()).add(ruleIdx);
            }
        }

        private static void collectConsequent(Expr<?> expr, List<Expr<?>> antPrefix,
                List<Expr<?>> directAtoms, Set<Expr<?>> baseFacts,
                List<List<Expr<?>>> ruleConsequents, List<Integer> ruleCounts,
                Map<Expr<?>, List<Integer>> rulesByAntecedent) {
            if (expr.isAnd()) {
                for (Expr<?> arg : expr.getArgs()) {
                    collectConsequent(arg, antPrefix, directAtoms, baseFacts, ruleConsequents, ruleCounts, rulesByAntecedent);
                }
            } else if (expr.isImplies()) {
                Expr<?>[] args = expr.getArgs();
                List<Expr<?>> req = new ArrayList<>();
                if (!collectRequiredAtoms(args[0], req)) return;
                List<Expr<?>> nextPrefix;
                if (req.isEmpty()) {
                    nextPrefix = antPrefix;
                } else if (antPrefix.isEmpty()) {
                    nextPrefix = req;
                } else {
                    nextPrefix = new ArrayList<>(antPrefix.size() + req.size());
                    nextPrefix.addAll(antPrefix);
                    nextPrefix.addAll(req);
                }
                extractRules(args[1], nextPrefix, baseFacts, ruleConsequents, ruleCounts, rulesByAntecedent);
            } else if (isBoolAtom(expr)) {
                if (directAtoms == null) baseFacts.add(expr);
                else directAtoms.add(expr);
            }
        }

        private static boolean collectRequiredAtoms(Expr<?> expr, List<Expr<?>> out) {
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
            ArrayDeque<Expr<?>> queue = new ArrayDeque<>(seeds);
            while (!queue.isEmpty()) {
                Expr<?> atom = queue.poll();
                List<Integer> triggers = rulesByAntecedent.get(atom);
                if (triggers == null) continue;
                for (int ruleIdx : triggers) {
                    int cur = remaining.getOrDefault(ruleIdx, baseRemaining[ruleIdx]);
                    if (cur <= 0) continue;
                    int next = cur - 1;
                    remaining.put(ruleIdx, next);
                    if (next == 0) {
                        for (Expr<?> cons : ruleConsequents.get(ruleIdx)) {
                            if (!baseTrue.contains(cons) && added.add(cons)) queue.add(cons);
                        }
                    }
                }
            }
            ScopedState result = new ScopedState(added, remaining);
            if (topLevel) guardCache.put(guard, result);
            return result;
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
