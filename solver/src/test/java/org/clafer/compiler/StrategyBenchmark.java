package org.clafer.compiler;

import java.io.File;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Function;
import org.chocosolver.solver.Solver;
import org.chocosolver.solver.search.strategy.Search;
import org.chocosolver.solver.search.strategy.strategy.AbstractStrategy;
import org.chocosolver.solver.variables.IntVar;
import org.clafer.cli.Frontend;
import org.clafer.javascript.Javascript;
import org.clafer.javascript.JavascriptFile;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;

/**
 * Compares Choco-solver search strategies on native Clafer models (.cfr).
 * Existing .js files remain accepted for comparing historical results.
 *
 * <pre>
 * java -cp ... org.clafer.compiler.StrategyBenchmark &lt;strategy&gt; &lt;n&gt; &lt;timeLimitMs&gt; &lt;model.cfr&gt;...
 * </pre>
 *
 * The strategy replaces the default search in each branching group. For each model, finds up to
 * n instances (or optimal instances) within the time limit, after one untimed
 * warm-up run, and prints one CSV row:
 * {@code model,strategy,status,instances,ms,nodes,fails,front}, where front
 * lists the distinct objective values of the optimal instances found.
 *
 * @author Michał Antkiewicz
 */
public class StrategyBenchmark {

    static final Map<String, Function<IntVar[], AbstractStrategy<IntVar>>> STRATEGIES = new LinkedHashMap<>();

    static {
        STRATEGIES.put("minDomLB", Search::minDomLBSearch);
        STRATEGIES.put("domOverWDeg", Search::domOverWDegSearch);
        STRATEGIES.put("domOverWDegRef", Search::domOverWDegRefSearch);
        STRATEGIES.put("activityBased", Search::activityBasedSearch);
        STRATEGIES.put("conflictHistory", Search::conflictHistorySearch);
        STRATEGIES.put("failureRateBased", Search::failureRateBasedSearch);
        // the default since 0.5.8: failureRateBased with the ties broken by the first variable
        STRATEGIES.put("failureRateBasedFirst", ClaferCompiler::failureRateBasedSearch);
        STRATEGIES.put("failureLengthBased", Search::failureLengthBasedSearch);
        STRATEGIES.put("pickOnDom", Search::pickOnDom);
    }

    public static void main(String[] args) throws Exception {
        if (args.length == 1 && args[0].equals("--strategies")) {
            STRATEGIES.keySet().forEach(System.out::println);
            return;
        }
        if (args.length == 2 && args[0].equals("--classify")) {
            try {
                System.out.println(read(new File(args[1])).getObjectives().length == 0
                        ? "satisfaction" : "optimization");
            } catch (Exception | StackOverflowError e) {
                System.err.println(args[1] + ": " + e);
                System.exit(1);
            }
            return;
        }
        boolean exhaustive = args.length > 0 && args[0].equals("--exhaustive");
        int offset = exhaustive ? 1 : 0;
        if (args.length - offset < 4 || !STRATEGIES.containsKey(args[offset])) {
            System.err.println("Usage: StrategyBenchmark [--exhaustive] <strategy> <n> <timeLimitMs> <model.cfr|model.js>...");
            System.err.println("       StrategyBenchmark --classify <model.cfr|model.js>");
            System.err.println("Strategies: " + STRATEGIES.keySet());
            System.exit(2);
        }
        String strategy = args[offset];
        int n = Integer.parseInt(args[offset + 1]);
        long timeLimit = Long.parseLong(args[offset + 2]);
        if (n <= 0 || timeLimit <= 0) {
            throw new IllegalArgumentException("Instance and time limits must be positive");
        }
        var previous = ClaferCompiler.intStrategyOverride;
        ClaferCompiler.intStrategyOverride = STRATEGIES.get(strategy);
        try {
            System.out.println("model,strategy,status,instances,ms,nodes,fails,front");
            for (int i = offset + 3; i < args.length; i++) {
                File file = new File(args[i]);
                String name = file.getName().replaceFirst("\\.(cfr|js)$", "");
                String row;
                try {
                    run(file, n, timeLimit, exhaustive);
                    row = run(file, n, timeLimit, exhaustive);
                } catch (Exception | StackOverflowError e) {
                    System.err.println(file + ": " + e);
                    row = "error,0,0,0,0," + e.getClass().getSimpleName();
                }
                System.out.println(csv(name) + "," + csv(strategy) + "," + row);
            }
        } finally {
            ClaferCompiler.intStrategyOverride = previous;
        }
    }

    static String csv(String value) {
        return value.matches("(?s).*[\",\r\n].*") ? "\"" + value.replace("\"", "\"\"") + "\"" : value;
    }

    static JavascriptFile read(File file) throws Exception {
        if (file.getName().endsWith(".cfr")) {
            // Deliberately bypass Frontend.read, whose legacy compatibility path
            // can invoke Haskell. Keep the original path for relative imports.
            return Frontend.readWithJava(file, List.of());
        }
        if (file.getName().endsWith(".js")) {
            return Javascript.readModel(file);
        }
        throw new IllegalArgumentException("Expected a .cfr or .js model: " + file);
    }

    static String run(File file, int n, long timeLimit) throws Exception {
        return run(file, n, timeLimit, false);
    }

    static String run(File file, int n, long timeLimit, boolean exhaustive) throws Exception {
        JavascriptFile model = read(file);
        Objective[] objectives = model.getObjectives();
        // The default integer range of the command line (see Utils.resolveScopes).
        Scope scope = model.getScope().toBuilder().intLow(-128).intHigh(127).toScope();
        ClaferSearch search = objectives.length == 0
                ? ClaferCompiler.compile(model.getModel(), scope, model.getOption())
                : ClaferCompiler.compile(model.getModel(), scope, objectives, model.getOption());
        search.limitTime(timeLimit);
        Solver solver = search.getInternalSolver();

        String status = "done";
        int instances = 0;
        Set<String> front = new TreeSet<>();
        long start = System.nanoTime();
        try {
            while (instances < n && search.find()) {
                instances++;
                if (search instanceof ClaferOptimizer) {
                    front.add(Arrays.toString(((ClaferOptimizer) search).optimalValues()).replace(", ", " "));
                }
            }
            if (exhaustive && instances == n && search.find()) {
                status = "limit";
            } else if (solver.isStopCriterionMet()) {
                status = "limit";
            }
        } catch (ReachedLimitException e) {
            status = "limit";
        }
        long ms = (System.nanoTime() - start) / 1_000_000;

        return status + "," + instances + "," + ms + ","
                + solver.getNodeCount() + "," + solver.getFailCount() + "," + String.join(" ", front);
    }
}
