package org.clafer.compiler;

import java.util.Arrays;
import org.chocosolver.solver.Solution;
import org.chocosolver.solver.Solver;
import org.clafer.choco.ResetKeepsLimits;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.SetVar;
import org.chocosolver.solver.variables.Variable;
import org.clafer.common.Check;
import org.clafer.instance.InstanceModel;

/**
 * Takes an improvement-style optimizer that only returns one solution per
 * Pareto point and extends it to find all solutions per Pareto point.
 *
 * @author jimmy
 */
public class EquivalentParetoSolver implements ClaferOptimizer {

    private final AbstractImprovementOptimizer optimizer;
    private final ReferenceInstanceFilter instances;
    private int count = 0;
    private boolean more = true;
    private Solution paretoSolution = null;
    private int paretoCount = 0;
    private Constraint[] equivalentConstraint;

    public EquivalentParetoSolver(AbstractImprovementOptimizer optimizer) {
        this(optimizer, null);
    }

    EquivalentParetoSolver(AbstractImprovementOptimizer optimizer, ReferenceInstanceFilter instances) {
        this.optimizer = Check.notNull(optimizer);
        this.instances = instances;
    }

    @Override
    public boolean find() {
        if (!more) {
            return false;
        }
        try {
            while (advance()) {
                InstanceModel instance = instances == null ? null
                        : paretoCount == 1 ? optimizer.instance() : optimizer.getSolutionMap().getInstance();
                boolean fresh;
                try {
                    fresh = instances == null || instances.add(instance);
                } catch (ReachedLimitException e) {
                    // Optimization has already established this feasible Pareto
                    // candidate; a limit during graph comparison must retain it.
                    throw new ReachedLimitBestKnownException(instance, optimizer.optimalValues());
                }
                if (fresh) {
                    count++;
                    return true;
                }
            }
            more = false;
            if (instances != null) instances.clear();
            return false;
        } catch (ReachedLimitException e) {
            more = false;
            if (instances != null) instances.clear();
            throw e;
        }
    }

    private boolean advance() {
        Solver solver = getInternalSolver();
        while (true) {
            if (paretoSolution == null) {
                if (!optimizer.find()) return false;
                paretoCount = 1;
                paretoSolution = optimizer.solution();
                return true;
            }
            if (paretoCount == 1) {
                ResetKeepsLimits.reset(solver);
                solver.getModel().clearObjective();
                IntVar[] scores = optimizer.getScores();
                int[] paretoPoint = optimizer.optimalValues();
                equivalentConstraint = new Constraint[paretoPoint.length];
                for (int i = 0; i < scores.length; i++) {
                    equivalentConstraint[i] = solver.getModel().arithm(scores[i], "=", paretoPoint[i]);
                    equivalentConstraint[i].post();
                }
            }
            boolean next = solver.solve();
            if (solver.isStopCriterionMet()) throw new ReachedLimitException();
            if (next) {
                paretoCount++;
                if (!duplicateSolution()) return true;
            } else {
                for (Constraint c : equivalentConstraint) {
                    if (c != null) solver.getModel().unpost(c);
                }
                paretoSolution = null;
            }
        }
    }

    @Override
    public InstanceModel instance() {
        if (count == 0 || !more) {
            throw new IllegalStateException("No instances. Did you forget to call find?");
        }
        return paretoCount == 1 ? optimizer.instance() : optimizer.getSolutionMap().getInstance();
    }

    @Override
    public int[] optimalValues() {
        return optimizer.optimalValues();
    }

    @Override
    public int instanceCount() {
        return count;
    }

    @Override
    public Solver getInternalSolver() {
        return optimizer.getInternalSolver();
    }

    private boolean duplicateSolution() {
        if (paretoSolution == null) {
            return false;
        }
        for (IntVar var : optimizer.getSolutionMap().getIrSolution().getIntVars()) {
            if ((var.getTypeAndKind() & Variable.CSTE) == 0) {
                if (var.getValue() != paretoSolution.getIntVal(var)) {
                    return false;
                }
            }
        }
        for (SetVar var : optimizer.getSolutionMap().getIrSolution().getSetVars()) {
            if ((var.getTypeAndKind() & Variable.CSTE) == 0) {
                if (!Arrays.equals(var.getLB().toArray(), paretoSolution.getSetVal(var))) {
                    return false;
                }
            }
        }
        return true;
    }
}
