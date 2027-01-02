package org.clafer.compiler;

import gnu.trove.impl.Constants;
import gnu.trove.map.TObjectIntMap;
import gnu.trove.map.hash.TObjectIntHashMap;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Optional;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.Solver;
import org.chocosolver.solver.SettingsBuilder;
import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.search.limits.FailCounter;
import org.clafer.ir.analysis.DisjunctiveScheduling;
import org.clafer.ir.analysis.Optimizer;
import org.chocosolver.solver.search.limits.NodeCounter;
import org.chocosolver.solver.search.loop.monitors.IMonitorContradiction;
import org.chocosolver.solver.search.strategy.Search;
import org.chocosolver.solver.search.strategy.selectors.values.IntDomainMin;
import org.chocosolver.solver.search.strategy.selectors.variables.VariableSelector;
import org.chocosolver.solver.search.strategy.strategy.AbstractStrategy;
import org.chocosolver.solver.variables.BoolVar;
import org.chocosolver.solver.variables.IntVar;
import org.clafer.assertion.Assertion;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstRef;
import org.clafer.ast.AstStringClafer;
import org.clafer.ast.AstUtil;
import org.clafer.ast.analysis.Format;
import org.clafer.ast.analysis.UnsatAnalyzer;
import org.clafer.ast.compiler.AstCompiler;
import org.clafer.ast.compiler.AstSolutionMap;
import org.clafer.collection.Either;
import org.clafer.common.Check;
import org.clafer.common.UnsatisfiableException;
import org.clafer.common.Util;
import org.clafer.graph.GraphUtil;
import org.clafer.graph.KeyGraph;
import org.clafer.graph.Vertex;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrStringVar;
import org.clafer.ir.compiler.IrCompiler;
import org.clafer.ir.compiler.IrSolutionMap;
import org.clafer.objective.Objective;
import org.clafer.scope.Scopable;

/**
 * Compiles from AST -> Choco-solver
 *
 * @author jimmy
 */
public class ClaferCompiler {

    /**
     * For benchmarking only: when set, replaces the integer search strategy of
     * each branching group, ignoring the strategy of the ClaferOption.
     */
    static Function<IntVar[], AbstractStrategy<IntVar>> intStrategyOverride = null;

    private ClaferCompiler() {
    }

    private static TObjectIntMap<AstClafer> getBranchingPriorities(ClaferOption option) {
        int size = 0;
        for (Set<AstClafer> clafers : option.getBranchingPriority()) {
            size += clafers.size();
        }
        TObjectIntMap<AstClafer> priorities = new TObjectIntHashMap<>(size, Constants.DEFAULT_LOAD_FACTOR, option.getBranchingPriority().length);
        int priority = 0;
        for (Set<AstClafer> clafers : option.getBranchingPriority()) {
            for (AstClafer clafer : clafers) {
                priorities.put(clafer, priority);
            }
            priority++;
        }
        return priorities;
    }

    private static List<IntVar> getDecisionVars(AstClafer clafer, ClaferSolutionMap map) {
        List<IntVar> vars = new ArrayList<>();
        if (clafer instanceof AstConcreteClafer) {
            if (Format.TargetGroup.equals(map.getAstSolution().getAnalysis().getFormat(clafer))) {
                for (IrIntVar parentVar : map.getAstSolution().getParentVars(clafer)) {
                    Either<Integer, IntVar> var = map.getIrSolution().getVar(parentVar);
                    if (var.isRight()) {
                        assert !var.getRight().isInstantiated();
                        vars.add(var.getRight());
                    }
                }
                return vars;
            }
            IrIntVar[] siblingBounds = map.getAstSolution().getSiblingBounds(clafer);
            if (siblingBounds == null) {
                for (IrBoolVar memberVar : map.getAstSolution().getMemberVars(clafer)) {
                    Either<Boolean, BoolVar> var = map.getIrSolution().getVar(memberVar);
                    if (var.isRight()) {
                        assert !var.getRight().isInstantiated();
                        vars.add(var.getRight());
                    }
                }
                if (((AstConcreteClafer) clafer).hasParent()
                        && Format.LowGroup.equals(map.getAstSolution().getAnalysis().getFormat(clafer))) {
                    Set<IntVar> seen = new HashSet<>(vars);
                    for (IrIntVar parentVar : map.getAstSolution().getParentVars(clafer)) {
                        Either<Integer, IntVar> var = map.getIrSolution().getVar(parentVar);
                        if (var.isRight() && seen.add(var.getRight())) {
                            assert !var.getRight().isInstantiated();
                            vars.add(var.getRight());
                        }
                    }
                }
            } else {
                for (IrIntVar boundVar : siblingBounds) {
                    Either<Integer, IntVar> var = map.getIrSolution().getVar(boundVar);
                    if (var.isRight()) {
                        assert !var.getRight().isInstantiated();
                        vars.add(var.getRight());
                    }
                }
            }
        }
        if (clafer.hasRef()) {
            AstRef ref = clafer.getRef();
            if (ref.getTargetType() instanceof AstStringClafer) {
                for (IrStringVar stringVar : map.getAstSolution().getRefStrings(ref.getSourceType())) {
                    Either<Integer, IntVar> lengthVar = map.getIrSolution().getVar(stringVar.getLengthVar());
                    if (lengthVar.isRight()) {
                        assert !lengthVar.getRight().isInstantiated();
                        vars.add(lengthVar.getRight());
                    }
                    for (IrIntVar charVar : stringVar.getCharVars()) {
                        Either<Integer, IntVar> var = map.getIrSolution().getVar(charVar);
                        if (var.isRight()) {
                            assert !var.getRight().isInstantiated();
                            vars.add(var.getRight());
                        }
                    }
                }
            } else {
                for (IrIntVar intVar : map.getAstSolution().getRefVars(ref.getSourceType())) {
                    Either<Integer, IntVar> var = map.getIrSolution().getVar(intVar);
                    if (var.isRight()) {
                        assert !var.getRight().isInstantiated();
                        vars.add(var.getRight());
                    }
                }
            }
        }
        return vars;
    }

    private static List<IntVar> getDecisionVars(List<AstClafer> clafers, ClaferSolutionMap map) {
        var analysis = map.getAstSolution().getAnalysis();
        Map<AstClafer, List<AstConcreteClafer>> singletonGroupsByParent = null;
        for (AstClafer clafer : clafers) {
            if (clafer instanceof AstConcreteClafer concrete
                    && Format.SingletonGroup.equals(analysis.getFormat(concrete))) {
                if (singletonGroupsByParent == null) {
                    singletonGroupsByParent = new HashMap<>();
                }
                singletonGroupsByParent
                        .computeIfAbsent(concrete.getParent(), unused -> new ArrayList<>())
                        .add(concrete);
            }
        }
        Map<AstClafer, IntVar[][]> ownerMajorGrids = null;
        if (singletonGroupsByParent != null) {
            for (Entry<AstClafer, List<AstConcreteClafer>> entry : singletonGroupsByParent.entrySet()) {
                IntVar[][] grid = buildOwnerMajorGridIfCoupled(entry.getKey(), entry.getValue(), map);
                if (grid != null) {
                    if (ownerMajorGrids == null) {
                        ownerMajorGrids = new HashMap<>();
                    }
                    ownerMajorGrids.put(entry.getKey(), grid);
                }
            }
        }
        Set<IntVar> addedVars = Collections.newSetFromMap(new IdentityHashMap<>());
        List<IntVar> vars = new ArrayList<>();
        if (ownerMajorGrids == null) {
            for (AstClafer clafer : clafers) {
                appendUniqueDecisionVars(getDecisionVars(clafer, map), vars, addedVars);
            }
            return vars;
        }
        Set<AstClafer> emittedParents = new HashSet<>();
        for (AstClafer clafer : clafers) {
            if (clafer instanceof AstConcreteClafer concrete
                    && Format.SingletonGroup.equals(analysis.getFormat(concrete))
                    && ownerMajorGrids.containsKey(concrete.getParent())) {
                AstClafer parent = concrete.getParent();
                if (emittedParents.add(parent)) {
                    for (IntVar[] row : ownerMajorGrids.get(parent)) {
                        for (IntVar iv : row) {
                            if (iv != null && addedVars.add(iv)) {
                                vars.add(iv);
                            }
                        }
                    }
                }
            } else {
                appendUniqueDecisionVars(getDecisionVars(clafer, map), vars, addedVars);
            }
        }
        return vars;
    }

    private static void appendUniqueDecisionVars(List<IntVar> candidates, List<IntVar> out, Set<IntVar> added) {
        for (IntVar iv : candidates) {
            if (added.add(iv)) {
                out.add(iv);
            }
        }
    }

    /**
     * Checks whether a parent's 2D {@link Format#SingletonGroup} grid ({@code >= 2} owners
     * and {@code >= 2} fields) has strictly stronger intra-owner multi-variable constraints
     * than intra-field multi-variable constraints. When so, returns the grid in natural
     * declaration order for owner-major emission (without degree sorting); otherwise returns
     * {@code null} so the grid stays in Clafer's default field-major declaration order
     * (#320, #334, #350).
     */
    private static IntVar[][] buildOwnerMajorGridIfCoupled(
            AstClafer parent, List<AstConcreteClafer> group, ClaferSolutionMap map) {
        int ownerCount = map.getAstSolution().getAnalysis().getScope(parent);
        int fieldCount = group.size();
        if (ownerCount <= 1 || fieldCount <= 1) {
            return null;
        }
        List<AstConcreteClafer> parentChildren = parent.getChildren();
        Map<AstConcreteClafer, Integer> declOrder = new HashMap<>(parentChildren.size());
        for (int i = 0; i < parentChildren.size(); i++) {
            declOrder.put(parentChildren.get(i), i);
        }
        List<AstConcreteClafer> ordered = new ArrayList<>(group);
        ordered.sort(Comparator.comparingInt(c -> declOrder.getOrDefault(c, Integer.MAX_VALUE)));

        IrBoolVar[][] memberArrays = new IrBoolVar[fieldCount][];
        for (int i = 0; i < fieldCount; i++) {
            memberArrays[i] = map.getAstSolution().getMemberVars(ordered.get(i));
            if (memberArrays[i].length != ownerCount) {
                return null;
            }
        }

        IntVar[][] grid = new IntVar[ownerCount][fieldCount];
        Map<IntVar, List<int[]>> positions = new IdentityHashMap<>();
        Set<Propagator<?>> seenProps = Collections.newSetFromMap(new IdentityHashMap<>());
        List<Propagator<?>> orderedProps = new ArrayList<>();
        for (int owner = 0; owner < ownerCount; owner++) {
            for (int field = 0; field < fieldCount; field++) {
                Either<Boolean, BoolVar> var = map.getIrSolution().getVar(memberArrays[field][owner]);
                if (var.isRight()) {
                    assert !var.getRight().isInstantiated();
                    IntVar iv = var.getRight();
                    grid[owner][field] = iv;
                    List<int[]> coords = positions.computeIfAbsent(iv, unused -> new ArrayList<>());
                    boolean firstSeen = coords.isEmpty();
                    coords.add(new int[]{owner, field});
                    if (firstSeen) {
                        iv.forEachPropagator((v, prop) -> {
                            if (seenProps.add(prop)) {
                                orderedProps.add(prop);
                            }
                        });
                    }
                }
            }
        }

        return strictlyOwnerCoupled(orderedProps, positions) ? grid : null;
    }

    /**
     * Returns {@code true} iff single-owner multi-variable constraints ({@code >= 3} distinct
     * grid variables within one owner row, weighted by {@code 1 / propagatorArity}) strictly
     * outweigh single-field multi-variable constraints within one field column.
     */
    private static boolean strictlyOwnerCoupled(
            List<Propagator<?>> orderedProps, Map<IntVar, List<int[]>> positions) {
        double rowTight = 0.0;
        double colTight = 0.0;
        Set<Integer> rows = new HashSet<>();
        Set<Integer> cols = new HashSet<>();
        Set<IntVar> distinctGridVars = Collections.newSetFromMap(new IdentityHashMap<>());
        for (Propagator<?> prop : orderedProps) {
            var pVars = prop.getVars();
            if (pVars == null || pVars.length < 3) {
                continue;
            }
            rows.clear();
            cols.clear();
            distinctGridVars.clear();
            for (var v : pVars) {
                if (v instanceof IntVar iv) {
                    List<int[]> coords = positions.get(iv);
                    if (coords != null) {
                        distinctGridVars.add(iv);
                        for (int[] rc : coords) {
                            rows.add(rc[0]);
                            cols.add(rc[1]);
                        }
                    }
                }
            }
            if (distinctGridVars.size() < 3) {
                continue;
            }
            if (rows.size() == 1 && cols.size() >= 3) {
                rowTight += 1.0 / (double) pVars.length;
            } else if (cols.size() == 1 && rows.size() >= 3) {
                colTight += 1.0 / (double) pVars.length;
            }
        }
        return rowTight > colTight + 1e-9;
    }

    private static List<List<IntVar>> getDecisionVars(AstModel model, ClaferOption option, ClaferSolutionMap map) {
        KeyGraph<AstClafer> dependency = new KeyGraph<>();
        for (AstAbstractClafer abstractClafer : model.getAbstracts()) {
            Vertex<AstClafer> node = dependency.getVertex(abstractClafer);
            for (AstClafer sub : abstractClafer.getSubs()) {
                node.addNeighbour(dependency.getVertex(sub));
            }
            if (abstractClafer.hasRef()) {
                node.addNeighbour(dependency.getVertex(abstractClafer.getRef().getTargetType()));
            }
        }
        for (AstConcreteClafer concreteClafer : AstUtil.getConcreteClafers(model)) {
            Vertex<AstClafer> node = dependency.getVertex(concreteClafer);
            if (concreteClafer.hasParent()) {
                node.addNeighbour(dependency.getVertex(concreteClafer.getParent()));
            }
            if (concreteClafer.hasRef()) {
                node.addNeighbour(dependency.getVertex(concreteClafer.getRef().getTargetType()));
            }
        }
        TObjectIntMap<AstClafer> priorities = getBranchingPriorities(option);
        return GraphUtil.computeStronglyConnectedComponents(dependency).stream()
                .flatMap(Set::stream)
                .collect(Collectors.groupingBy(priorities::get))
                .entrySet().stream()
                .sorted(Comparator.comparing(Entry::getKey))
                .map(Entry::getValue).map(x -> getDecisionVars(x, map)).collect(Collectors.toList());
    }

    private static void set(Solver solver, List<AbstractStrategy<?>> strategies) {
        AbstractStrategy<?>[] strats = strategies.toArray(new AbstractStrategy[strategies.size()]);
        if (strats.length > 0) {
            solver.setSearch(strats);
        } else {
            // Give the solver a dummy strategy for trivial problems so the underlying Choco-solver
            // framework does not warn of no search strategy.
            // TODO
//            solver.set(ISF.lexico_LB(solver.ZERO()));
        }
    }

    private static Optional<AbstractStrategy<?>> intStrategy(IntVar[] vars, ClaferOption options) {
        if (vars.length == 0) {
            return Optional.empty();
        }
        if (intStrategyOverride != null) {
            return Optional.of(intStrategyOverride.apply(vars));
        }
        switch (options.getStrategy()) {
            case PreferSmallerInstances:
                return failureRateInDomainMin(vars);
            case PreferLargerInstances:
                return firstFailInDomainMax(vars);
            case Random:
                return Optional.of(Search.randomSearch(vars, System.nanoTime()));
            default:
                throw new IllegalArgumentException();
        }
    }

    private static List<AbstractStrategy<?>> intStrategies(List<List<IntVar>> vars, ClaferOption options) {
        List<AbstractStrategy<?>> strategies = new ArrayList<>();
        for (List<IntVar> ivars : vars) {
            intStrategy(ivars.toArray(new IntVar[ivars.size()]), options).ifPresent(strategies::add);
        }
        return strategies;
    }

    private static void restartPolicy(Solver solver, ClaferOption options) {
        switch (options.getStrategy()) {
            case Random:
                solver.setLubyRestart(16, new NodeCounter(solver, 16), Integer.MAX_VALUE);
        }
    }

    private static Optional<AbstractStrategy<?>> firstFailInDomainMax(IntVar[] vars) {
        if (vars.length == 0) {
            return Optional.empty();
        }
        return Optional.of(Search.minDomUBSearch(vars));
    }

    /**
     * Branches first on the variables whose decisions failed most often
     * recently, smallest value first. Benchmarked faster than first fail
     * (minDomLB) on hard models and as fast on the others, see
     * src/test/benchmark.
     */
    private static Optional<AbstractStrategy<?>> failureRateInDomainMin(IntVar[] vars) {
        if (vars.length == 0) {
            return Optional.empty();
        }
        return Optional.of(failureRateBasedSearch(vars));
    }

    /**
     * Choco-solver's failureRateBased search (FRBA), with deterministic tie-breaking:
     * before the first contradiction ({@code failCount == 0}, when all variables
     * share the same initial FRBA numerator), prefer non-Boolean {@link IntVar}s
     * over {@link BoolVar}s (a non-Boolean variable reduced to domain size 2
     * reflects active propagation, whereas an untouched Boolean starts at size 2,
     * #351); once failures occur, break ties by array order (gsdlab/chocosolver#46).
     */
    static AbstractStrategy<IntVar> failureRateBasedSearch(IntVar[] vars) {
        return Search.intVarSearch(new FailureRateSelector(vars), new IntDomainMin(), vars);
    }

    private static final class FailureRateSelector implements VariableSelector<IntVar>, IMonitorContradiction {
        private final Solver solver;
        private final double[] failures;
        private final double[] assignTimes;
        private final double[] lastFailure;
        private final boolean[] isBool;
        private int currentVarIndex = -1;
        private long prevFailCount = 0;

        FailureRateSelector(IntVar[] vars) {
            this.solver = vars[0].getModel().getSolver();
            this.solver.plugMonitor(this);
            int n = vars.length;
            this.failures = new double[n];
            this.assignTimes = new double[n];
            this.lastFailure = new double[n];
            this.isBool = new boolean[n];
            for (int i = 0; i < n; i++) {
                failures[i] = 0.5;
                assignTimes[i] = 1.0;
                isBool[i] = vars[i] instanceof BoolVar;
            }
        }

        @Override
        public void onContradiction(ContradictionException cex) {
            if (currentVarIndex != -1) {
                long f = solver.getFailCount();
                lastFailure[currentVarIndex] = f;
                if (f > prevFailCount) {
                    prevFailCount = f;
                }
                failures[currentVarIndex] += 1.0;
                currentVarIndex = -1;
            }
        }

        @Override
        public IntVar getVariable(IntVar[] vars) {
            long fails = solver.getFailCount();
            if (fails < prevFailCount) {
                // solver.reset() restarted the fail clock; clear stale timestamps while
                // preserving learned failure rates (failures / assignTimes).
                Arrays.fill(lastFailure, 0.0);
            }
            prevFailCount = fails;
            double bestWeight = Double.NEGATIVE_INFINITY;
            int bestIdx = -1;
            boolean bestIsBool = true;
            for (int i = 0; i < vars.length; i++) {
                int dom = vars[i].getDomainSize();
                if (dom <= 1) {
                    continue;
                }
                double w = (failures[i] / assignTimes[i]
                        + 1.0 / (fails - lastFailure[i] + 1.0)) / dom;
                if (w > bestWeight || (w == bestWeight && fails == 0 && bestIsBool && !isBool[i])) {
                    bestWeight = w;
                    bestIdx = i;
                    bestIsBool = isBool[i];
                }
            }
            if (bestIdx == -1) {
                currentVarIndex = -1;
                return null;
            }
            currentVarIndex = bestIdx;
            assignTimes[bestIdx] += 1.0;
            return vars[bestIdx];
        }

        @Override
        public boolean init() {
            currentVarIndex = -1;
            if (!solver.getSearchMonitors().contains(this)) {
                solver.plugMonitor(this);
            }
            return true;
        }

        @Override
        public void remove() {
            if (solver.getSearchMonitors().contains(this)) {
                solver.unplugMonitor(this);
            }
        }
    }

    public static ClaferSolver compile(AstModel in, Scopable scope) {
        return compile(in, scope, ClaferOption.Default);
    }

    public static ClaferSolver compile(AstModel in, Scopable scope, ClaferOption options) {
        try {
            IrModule module = new IrModule();

            AstSolutionMap astSolution = AstCompiler.compile(in, scope.toScope(), module,
                    options.isFullSymmetryBreaking());
            IrModule optimized = Optimizer.optimize(module);
            boolean learning = intStrategyOverride == null
                    && options.getStrategy() == ClaferSearchStrategy.PreferSmallerInstances
                    && options.getBranchingPriority().length == 0
                    && options.isFullOptimizations()
                    && DisjunctiveScheduling.supportsLearningOptimized(optimized);
            Model model = learning ? new Model(SettingsBuilder.init().setLCG(true)) : new Model();
            IrSolutionMap irSolution = IrCompiler.compileOptimized(optimized, model, options.isFullOptimizations());
            ClaferSolutionMap solution = new ClaferSolutionMap(astSolution, irSolution);

            Solver solver = model.getSolver();
            if (learning) {
                // Decide resource orders first; LCG learns conflicts across restarts.
                BoolVar[] orders = model.retrieveBoolVars();
                if (orders.length > 0) {
                    solver.setSearch(Search.lastConflict(Search.domOverWDegSearch(orders)),
                            Search.domOverWDegSearch(model.retrieveIntVars(true)));
                }
                solver.setLubyRestart(50, new FailCounter(solver, 50), 5000);
                // LCG does not record blocking clauses for reported solutions, so stop
                // restarting once the first solution is found to keep enumeration duplicate-free.
                solver.onSolution(solver::clearRestarter);
            } else {
                set(solver, intStrategies(getDecisionVars(in, options, solution), options));
                restartPolicy(solver, options);
            }
            return new ClaferSolver(solver, solution, options.getStrategy() == ClaferSearchStrategy.Random,
                    ReferenceInstanceFilter.create(solution, options, solver));
        } catch (UnsatisfiableException e) {
            return new ClaferSolver();
        }
    }

    public static ClaferOptimizer compile(AstModel in, Scopable scope, Objective... objectives) {
        return compile(in, scope, objectives, ClaferOption.Default);
    }

    public static ClaferOptimizer compile(AstModel in, Scopable scope, Objective[] objectives, ClaferOption options) {
        Check.noNullsNotEmpty(objectives);
        try {
            Model model = new Model();
            IrModule module = new IrModule();

            AstSolutionMap astSolution = AstCompiler.compile(
                    in, scope.toScope(), objectives, module,
                    options.isFullSymmetryBreaking());
            IrSolutionMap irSolution = IrCompiler.compile(module, model, options.isFullOptimizations());
            ClaferSolutionMap solution = new ClaferSolutionMap(astSolution, irSolution);

            IrIntVar[] objectiveIrVars = new IrIntVar[objectives.length];
            for (int i = 0; i < objectiveIrVars.length; i++) {
                objectiveIrVars[i] = astSolution.getObjectiveVar(objectives[i]);
            }
            Either<Integer, IntVar>[] objectiveVars = irSolution.getVars(objectiveIrVars);

            boolean[] maximizes = new boolean[objectives.length];
            IntVar[] scores = new IntVar[objectives.length];
            int variableScores = 0;
            Integer[] fixedScores = new Integer[objectives.length];
            for (int i = 0; i < objectives.length; i++) {
                if (objectiveVars[i].isLeft()) {
                    fixedScores[i] = objectiveVars[i].getLeft();
                } else {
                    maximizes[variableScores] = objectives[i].isMaximize();
                    scores[variableScores] = objectiveVars[i].getRight();
                    variableScores++;
                }
            }
            maximizes = Arrays.copyOf(maximizes, variableScores);
            scores = Arrays.copyOf(scores, variableScores);

            Solver solver = model.getSolver();
            set(solver, intStrategies(getDecisionVars(in, options, solution), options));
            restartPolicy(solver, options);
            ReferenceInstanceFilter instances = ReferenceInstanceFilter.create(solution, options, solver);
            ClaferOptimizer optimizer = maximizes.length == 0
                    ? new ClaferNoObjectiveOptimizer(new ClaferSolver(solver, solution, false, instances))
                    : maximizes.length == 1
                            ? new EquivalentParetoSolver(new ClaferSingleObjectiveOptimizer(solver, solution, maximizes[0], scores[0]), instances)
                            : new EquivalentParetoSolver(new ClaferMultiObjectiveOptimizerGIA(solver, solution, maximizes, scores), instances);

            return variableScores < fixedScores.length
                    ? new PartiallyKnownOptimizer(optimizer, fixedScores)
                    : optimizer;
        } catch (UnsatisfiableException e) {
            return new ClaferNoObjectiveOptimizer(new ClaferSolver());
        }
    }

    public static ClaferAsserter compile(AstModel in, Scopable scope, Assertion... assertions) {
        return compile(in, scope, assertions, ClaferOption.Default);
    }

    public static ClaferAsserter compile(AstModel in, Scopable scope, Assertion[] assertions, ClaferOption options) {
        Check.noNullsNotEmpty(assertions);
        try {
            Model model = new Model();
            IrModule module = new IrModule();

            AstSolutionMap astSolution = AstCompiler.compile(
                    in, scope.toScope(), assertions, module,
                    options.isFullSymmetryBreaking());
            IrSolutionMap irSolution = IrCompiler.compile(module, model, options.isFullOptimizations());
            ClaferSolutionMap solution = new ClaferSolutionMap(astSolution, irSolution);

            Map<Assertion, Either<Boolean, BoolVar>> assertionMap = new HashMap<>(assertions.length);
            for (Assertion assertion : assertions) {
                assertionMap.put(assertion, irSolution.getVar(astSolution.getAssertionVar(assertion)));
            }

            Solver solver = model.getSolver();
            set(solver, intStrategies(getDecisionVars(in, options, solution), options));
            restartPolicy(solver, options);
            return new ClaferAsserter(solver, solution, assertionMap);
        } catch (UnsatisfiableException e) {
            return new ClaferAsserter();
        }
    }

    public static ClaferUnsat compileUnsat(AstModel in, Scopable scope) {
        return compileUnsat(in, scope.toScope(), ClaferOption.Default);
    }

    public static ClaferUnsat compileUnsat(AstModel in, Scopable scope, ClaferOption options) {
        try {
            Model model = new Model();
            IrModule module = new IrModule();

            AstSolutionMap astSolution = AstCompiler.compile(in, scope.toScope(), module,
                    Util.cons(new UnsatAnalyzer(), AstCompiler.DefaultAnalyzers),
                    options.isFullSymmetryBreaking());
            IrSolutionMap irSolution = IrCompiler.compile(module, model, options.isFullOptimizations());
            ClaferSolutionMap solution = new ClaferSolutionMap(astSolution, irSolution);

            Solver solver = model.getSolver();
            set(solver,
                    Util.maybeCons(firstFailInDomainMax(Either.filterRight(irSolution.getVars(astSolution.getSoftVars()))),
                            intStrategies(getDecisionVars(in, options, solution), options)));
            restartPolicy(solver, options);
            return new ClaferUnsat(solver, solution);
        } catch (UnsatisfiableException e) {
            return new ClaferUnsat();
        }
    }

//    public static ClaferSolver compilePartial(AstModel in, ScopeBuilder scope, AstConcreteClafer... concretize) {
//        return compilePartial(in, scope.toScope(), concretize);
//    }
//
//    public static ClaferSolver compilePartial(AstModel in, Scope scope, AstConcreteClafer... concretize) {
//        final Set<AstConcreteClafer> transitiveConcretize = new HashSet<>();
//        for (AstConcreteClafer clafer : concretize) {
//            concretize(clafer, transitiveConcretize);
//        }
//        final ClaferSolver solver = compile(in, scope);
//        final List<IntVar> intVars = new ArrayList<>();
//        final List<SetVar> setVars = new ArrayList<>();
//        for (AstConcreteClafer clafer : transitiveConcretize) {
//            IrSetVar[] siblingVars = solver.getSolutionMap().getAstSolution().getSiblingVars(clafer);
//            for (IrSetVar siblingVar : siblingVars) {
//                Either<int[], SetVar> var = solver.getSolutionMap().getIrSolution().getSetVar(siblingVar);
//                if (var.isRight()) {
//                    setVars.add(var.getRight());
//                }
//            }
//            AstRef ref = AstUtil.getInheritedRef(clafer);
//            if (ref != null) {
//                IrIntVar[] refVars = solver.getSolutionMap().getAstSolution().getRefVars(ref);
//                for (IrIntVar refVar : refVars) {
//                    Either<Integer, IntVar> var = solver.getSolutionMap().getIrSolution().getIntVar(refVar);
//                    if (var.isRight()) {
//                        intVars.add(var.getRight());
//                    }
//                }
//            }
//        }
//        solver.getInternalSolver().getSearchLoop().plugSearchMonitor(new IMonitorSolution() {
//            private static final long serialVersionUID = 1L;
//
//            @Override
//            public void onSolution() {
//                List<Constraint> constraints = new ArrayList<>();
//                for (IntVar var : intVars) {
//                    constraints.add(ICF.arithm(var, "!=", var.getValue()));
//                }
//                for (SetVar var : setVars) {
//                    constraints.add(Constraints.notEqual(var, var.getValue()));
//                }
//                solver.getInternalSolver().postCut(Constraints.or(
//                        constraints.toArray(new Constraint[constraints.size()])));
//            }
//        });
//        return solver;
//    }
//
//    private static void concretize(AstClafer clafer, Set<AstConcreteClafer> concretize) {
//        if (clafer instanceof AstAbstractClafer) {
//            concretize((AstAbstractClafer) clafer, concretize);
//        } else {
//            concretize((AstConcreteClafer) clafer, concretize);
//        }
//    }
//
//    private static void concretize(AstConcreteClafer clafer, Set<AstConcreteClafer> concretize) {
//        if (!AstUtil.isRoot(clafer) && concretize.add(clafer)) {
//            concretize(clafer.getParent(), concretize);
//            concretize(clafer.getSuperClafer(), concretize);
//        }
//    }
//
//    private static void concretize(AstAbstractClafer clafer, Set<AstConcreteClafer> concretize) {
//        if (!AstUtil.isTypeRoot(clafer)) {
//            for (AstClafer sub : clafer.getSubs()) {
//                concretize(sub, concretize);
//            }
//        }
//    }
}
