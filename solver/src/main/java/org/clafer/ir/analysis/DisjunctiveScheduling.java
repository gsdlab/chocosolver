package org.clafer.ir.analysis;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.ir.*;

/** Recognizes unconditional, fixed positive duration non-overlap cliques. */
public final class DisjunctiveScheduling {
    private DisjunctiveScheduling() {}

    public record Activity(IrIntVar start, int duration) {}
    private record Term(IrIntVar variable, int offset) {}
    private record Before(IrIntVar first, IrIntVar second, int duration) {}

    private static Term term(IrIntExpr expr) {
        if (expr instanceof IrIntVar var) return new Term(var, 0);
        if (expr instanceof IrAdd add && add.getAddends().length == 1
                && add.getAddends()[0] instanceof IrIntVar var)
            return new Term(var, add.getOffset());
        return null;
    }

    private static Before before(IrBoolExpr expr) {
        if (!(expr instanceof IrCompare cmp) || cmp.getOp() != IrCompare.Op.LessThanEqual) return null;
        Term left = term(cmp.getLeft()), right = term(cmp.getRight());
        if (left == null || right == null || left.variable.equals(right.variable)) return null;
        long duration = (long) left.offset - right.offset;
        if (duration <= 0 || duration > Integer.MAX_VALUE) return null;
        // Task end views must fit Choco-solver's integer representation throughout the domain.
        if ((long) left.variable.getHighBound() + duration > Integer.MAX_VALUE) return null;
        return new Before(left.variable, right.variable, (int) duration);
    }

    /**
     * LCG is restricted to integer difference constraints and binary ordering
     * disjunctions. Other Clafer propagators do not all provide explanations.
     */
    public static boolean supportsLearning(IrModule module) {
        return supportsLearningOptimized(Optimizer.optimize(module));
    }

    public static boolean supportsLearningOptimized(IrModule optimized) {
        if (find(optimized).isEmpty()) return false;
        for (IrBoolExpr constraint : optimized.getConstraints()) {
            if (constraint instanceof IrRegister register && register.getVariable() instanceof IrIntVar) continue;
            if (constraint instanceof IrCompare cmp && term(cmp.getLeft()) != null && term(cmp.getRight()) != null) continue;
            if (constraint instanceof IrOr or && or.getOperands().length == 2
                    && before(or.getOperands()[0]) != null && before(or.getOperands()[1]) != null) continue;
            return false;
        }
        return true;
    }

    public static List<List<Activity>> find(IrModule module) {
        Map<Activity, Set<Activity>> graph = new LinkedHashMap<>();
        for (IrBoolExpr constraint : module.getConstraints()) {
            // Never descend into implications, reifications, or larger disjunctions.
            if (!(constraint instanceof IrOr or) || or.getOperands().length != 2) continue;
            Before a = before(or.getOperands()[0]), b = before(or.getOperands()[1]);
            if (a == null || b == null || !a.first.equals(b.second) || !a.second.equals(b.first)) continue;
            Activity x = new Activity(a.first, a.duration), y = new Activity(b.first, b.duration);
            graph.computeIfAbsent(x, k -> new LinkedHashSet<>()).add(y);
            graph.computeIfAbsent(y, k -> new LinkedHashSet<>()).add(x);
        }
        List<List<Activity>> cliques = new ArrayList<>();
        Map<Activity, Set<Activity>> remaining = new LinkedHashMap<>();
        graph.forEach((v, neighbors) -> remaining.put(v, new LinkedHashSet<>(neighbors)));
        // Greedy edge covering is polynomial; maximal-clique enumeration can be exponential.
        for (var entry : remaining.entrySet()) {
            Activity first = entry.getKey();
            while (!entry.getValue().isEmpty()) {
                Activity second = entry.getValue().iterator().next();
                List<Activity> clique = new ArrayList<>(List.of(first, second));
                for (Activity candidate : graph.get(first)) {
                    if (!candidate.equals(second) && clique.stream().allMatch(v -> graph.get(v).contains(candidate)))
                        clique.add(candidate);
                }
                for (Activity x : clique) for (Activity y : clique) remaining.get(x).remove(y);
                if (clique.size() >= 3) cliques.add(List.copyOf(clique));
            }
        }
        return cliques;
    }
}
