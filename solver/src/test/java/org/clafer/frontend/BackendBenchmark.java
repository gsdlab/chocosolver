package org.clafer.frontend;

import java.math.*;
import java.nio.file.*;
import java.util.*;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ast.ToAst;
import org.clafer.ast.AstException;
import org.clafer.ast.analysis.InsufficientScopeException;
import org.clafer.compiler.*;
import org.clafer.ig.ClaferModel.*;
import org.clafer.scope.*;
import org.clafer.z3.*;
import edu.mit.csail.sdg.alloy4.A4Reporter;
import edu.mit.csail.sdg.ast.Command;
import edu.mit.csail.sdg.parser.CompUtil;
import edu.mit.csail.sdg.translator.*;
import kodkod.engine.satlab.SATFactory;
import org.alloytools.solvers.natv.minisatprover.FixedMiniSatProver;

/** One isolated benchmark trial; the Python runner imposes a whole-process deadline. */
public final class BackendBenchmark {
    private static final Map<String, Object> result = new LinkedHashMap<>();
    private static Path progress;
    private static long start, phaseStart;
    private static void phase(String name) throws Exception {
        long now = System.nanoTime();
        if (result.containsKey("phase")) result.put(result.get("phase") + "_ms", (now - phaseStart) / 1e6);
        result.put("phase", name); phaseStart = now;
        Files.writeString(progress, json(result));
    }
    private static String number(Value value) {
        return switch (value) {
            case BigIntValue v -> v.value().toString();
            case DecimalValue v -> v.value().stripTrailingZeros().toPlainString();
            case RationalValue v -> v.numerator() + "/" + v.denominator();
            case AlgebraicValue v -> v.exact();
            default -> value.toString();
        };
    }
    public static void main(String[] args) throws Exception {
        String backend = args[0], mode = args[5];
        int length = Integer.parseInt(args[2]), bits = Integer.parseInt(args[3]), limit = Integer.parseInt(args[4]);
        int scale = Integer.parseInt(args[7]);
        progress = Path.of(args[8]); start = System.nanoTime(); phaseStart = start;
        result.put("backend", backend); result.put("mode", mode); result.put("trace_bound", length);
        result.put("bits", bits); result.put("solutions", 0);
        try {
            if (backend.equals("alloy-file")) {
                if (!mode.equals("first") || limit != 1) throw new UnsupportedOperationException("Alloy file comparison is first feasibility only");
                phase("encoding");
                String source = Files.readString(Path.of(args[1]));
                String required = System.getProperty("benchmark.alloy.require", "");
                if (!required.isEmpty()) {
                    if (!required.matches("[A-Za-z_][A-Za-z_0-9]*")) throw new IllegalArgumentException("Invalid required signature");
                    source += "\nfact benchmarkNonempty { some " + required + " }\n";
                }
                result.put("required_signature", required);
                solveAlloy(source, bits, Map.of());
                return;
            }
            phase("frontend");
            var files = ModelFiles.read(args[1], List.of());
            // Preserve imported texts too: a wrapper hash alone cannot identify the workload.
            var captured = new LinkedHashMap<String, String>();
            files.files().forEach(file -> captured.put(file.path(), file.text()));
            Files.writeString(progress.resolveSibling(progress.getFileName() + ".inputs.json"), json(captured));
            ToIr.Result read = ToIr.toIr(files, ToIr.LetMode.CAPTURE);
            if (!read.messages().isEmpty()) throw new IllegalArgumentException(String.join("; ", read.messages()));
            var m = read.model();
            if (!mode.equals("pareto")) m = new Ir.Model(m.span(), m.options(), m.elements(), List.of(), List.of());
            var old = read.scopes().orElseThrow();
            long low = -(1L << (bits - 1)), high = (1L << (bits - 1)) - 1;
            var scopes = new Scopes(old.clafers(), low, high, old.stringLength(), old.decimalDigits());
            read = new ToIr.Result(m, read.diagnostics(), read.errors(), Optional.of(scopes), read.files(), read.names());
            result.put("scopes", scopes.clafers()); result.put("decimal_digits", scopes.decimalDigits());
            phase("encoding");
            Set<List<String>> vectors = new LinkedHashSet<>();
            int count = 0; boolean exhausted = false;
            switch (backend) {
                case "z3" -> {
                    var policy = Z3Options.TemporalObjectivePolicy.valueOf(args[6].toUpperCase(Locale.ROOT));
                    var options = new Z3Options(Map.of(), BigInteger.valueOf(low), BigInteger.valueOf(high),
                            0, 0, 50000, true, false, 10000, length, policy, 0);
                    try (var search = new Z3Backend(read, options)) {
                        phase("search");
                        while (count < limit) {
                            if (search.nextSolution() == null) { exhausted = true; break; }
                            if (count++ == 0) result.put("first_ms", (System.nanoTime() - phaseStart) / 1e6);
                            if (mode.equals("pareto")) vectors.add(search.objectiveValues().stream().map(BackendBenchmark::number).toList());
                        }
                    }
                }
                case "choco" -> {
                    if (length > 0) throw new UnsupportedOperationException("Choco-solver does not solve temporal models");
                    var ast = ToAst.toAst(m);
                    if (!ast.diagnostics().isEmpty()) throw new UnsupportedOperationException(ast.diagnostics().toString());
                    var scope = ScopeFile.parse(scopes.scopeFile(), "benchmark").applyTo(Scope.builder().toScope(), ast.model());
                    ClaferSearch search = mode.equals("pareto") ? ClaferCompiler.compile(ast.model(), scope, ast.objectives())
                            : ClaferCompiler.compile(ast.model(), scope);
                    phase("search");
                    while (count < limit) {
                        if (!search.find()) { exhausted = true; break; }
                        search.instance(); // Both backends decode each requested solution.
                        if (count++ == 0) result.put("first_ms", (System.nanoTime() - phaseStart) / 1e6);
                        if (search instanceof ClaferOptimizer optimizer) vectors.add(Arrays.stream(optimizer.optimalValues())
                                .mapToObj(v -> BigDecimal.valueOf(v, scale).stripTrailingZeros().toPlainString()).toList());
                    }
                    result.put("nodes", search.getInternalSolver().getNodeCount());
                    result.put("fails", search.getInternalSolver().getFailCount());
                }
                case "alloy", "alloy-static" -> {
                    if (mode.equals("pareto") || limit != 1) throw new UnsupportedOperationException("Alloy comparison is first feasibility only");
                    String source;
                    if (backend.equals("alloy-static")) {
                        if (length > 0 || m.options().traceLength().isPresent())
                            throw new UnsupportedOperationException("Static Alloy comparison requires a static model");
                        Path explicit = artifact(".explicit.cfr"), output = artifact(".compiler.als");
                        Files.writeString(explicit, ExplicitPrinter.print(m));
                        var compiler = new ProcessBuilder(System.getProperty("benchmark.clafer", "clafer"),
                                "-m", "alloy", "--explicit", "-k", "-s", "-o", explicit.toAbsolutePath().toString())
                                .redirectOutput(output.toFile()).redirectError(artifact(".compiler.stderr").toFile()).start();
                        if (compiler.waitFor() != 0) throw new IllegalArgumentException("Static Alloy compiler failed; see compiler stderr");
                        source = Files.readString(output);
                    } else source = AlloyGenerator.translate(m, scopes.clafers(), Math.max(1, length)).code();
                    solveAlloy(source, bits, backend.equals("alloy-static") ? scopes.clafers() : Map.of());
                    return;
                }
                default -> throw new IllegalArgumentException("Unknown backend " + backend);
            }
            result.put("solutions", count); result.put("exhausted", exhausted); result.put("vectors", vectors);
            result.put("status", count == 0 && exhausted ? "UNSAT" : "SAT");
        } catch (InsufficientScopeException e) {
            result.put("status", "UNSAT"); result.put("detail", e.getMessage()); result.put("exhausted", true);
        } catch (AstException e) {
            result.put("status", e.getMessage().startsWith("Cannot satisfy the cycle") ? "UNSAT" : "ERROR");
            result.put("detail", e.toString());
        } catch (UnsupportedModel | AlloyGenerator.UnsupportedModel | UnsupportedOperationException e) {
            result.put("status", "UNSUPPORTED"); result.put("detail", e.toString());
        } catch (Z3Backend.Inconclusive e) {
            result.put("status", "INCONCLUSIVE"); result.put("detail", e.toString());
        } catch (Throwable e) {
            result.put("status", e instanceof OutOfMemoryError ? "MEMORY_LIMIT"
                    : e instanceof StackOverflowError || e.toString().contains("StackOverflowError") ? "STACK_LIMIT"
                    : e.toString().contains("Translation capacity exceeded") ? "CAPACITY_LIMIT" : "ERROR");
            result.put("detail", e.toString()); e.printStackTrace(System.err);
        } finally {
            phase("done"); result.put("total_ms", (System.nanoTime() - start) / 1e6);
            Files.writeString(progress, json(result)); System.out.println(json(result));
        }
    }
    private static Path artifact(String suffix) {
        return progress.resolveSibling(progress.getFileName() + suffix);
    }
    private static void solveAlloy(String source, int bits, Map<String, Long> scopes) throws Exception {
        Files.writeString(artifact(".als"), source);
        var reporter = new A4Reporter() {
            @Override public void solve(int step, int primary, int variables, int clauses) {
                result.put("sat_step", step); result.put("primary_variables", primary);
                result.put("cnf_variables", variables); result.put("cnf_clauses", clauses);
                result.put("to_cnf_ms", (System.nanoTime() - phaseStart) / 1e6);
                try { Files.writeString(progress, json(result)); }
                catch (java.io.IOException e) { throw new java.io.UncheckedIOException(e); }
            }
        };
        var world = CompUtil.parseEverything_fromString(reporter, source);
        result.put("alloy_signatures", world.getAllReachableSigs().stream().filter(s -> !s.builtin).count());
        Command c = world.getAllCommands().get(0);
        boolean exactSteps = Boolean.getBoolean("benchmark.alloy.exactSteps") && ((Number) result.get("trace_bound")).intValue() > 0;
        c = new Command(c.pos, c.nameExpr, c.label, c.check, c.overall, bits, c.maxseq, exactSteps ? c.maxprefix : c.minprefix,
                c.maxprefix, c.expects, c.scope, c.additionalExactScopes, c.commandKeyword, c.formula, c.parent);
        // --explicit suppresses scope inference in the external compiler. Apply exactly
        // the common Java frontend's bounds; reject unmatched UIDs instead of guessing.
        var remaining = new HashSet<>(scopes.keySet());
        for (var sig : world.getAllReachableSigs()) {
            String uid = sig.label.replaceFirst("^this/", "");
            if (scopes.containsKey(uid)) {
                c = c.change(sig, false, Math.toIntExact(scopes.get(uid)));
                remaining.remove(uid);
            }
        }
        if (!remaining.isEmpty()) throw new IllegalArgumentException("Unmatched Alloy scope UIDs: " + remaining);
        var options = new A4Options();
        String solver = System.getProperty("benchmark.alloy.solver", "minisat.prover");
        options.solver = solver.equals("minisat.prover") ? new FixedMiniSatProver.Factory() : SATFactory.get(solver);
        if (!options.solver.isPresent()) throw new UnsupportedOperationException("SAT solver unavailable: " + solver);
        options.symmetry = Integer.getInteger("benchmark.alloy.symmetry", options.symmetry);
        options.skolemDepth = Integer.getInteger("benchmark.alloy.skolemDepth", options.skolemDepth);
        options.decompose_mode = Integer.getInteger("benchmark.alloy.decompose", options.decompose_mode);
        options.decompose_threads = Integer.getInteger("benchmark.alloy.threads", 2);
        options.inferPartialInstance = Boolean.parseBoolean(System.getProperty("benchmark.alloy.inferPartialInstance", "true"));
        options.coreMinimization = 2;
        options.noOverflow = true;
        result.put("sat_solver", options.solver.id()); result.put("alloy_no_overflow", true);
        result.put("alloy_symmetry", options.symmetry); result.put("alloy_skolem_depth", options.skolemDepth);
        result.put("alloy_decompose", options.decompose_mode); result.put("alloy_threads", options.decompose_threads);
        result.put("alloy_infer_partial_instance", options.inferPartialInstance);
        result.put("alloy_exact_steps", exactSteps);
        result.put("alloy_command", c.toString());
        phase("search");
        var answer = TranslateAlloyToKodkod.execute_command(reporter, world.getAllReachableSigs(), c, options);
        boolean sat = answer.satisfiable();
        String required = System.getProperty("benchmark.alloy.require", "");
        if (sat && !required.isEmpty()) {
            var sig = world.getAllReachableSigs().stream().filter(s -> s.label.equals("this/" + required)).findFirst().orElseThrow();
            result.put("required_signature_atoms", answer.eval(sig).size());
        }
        if (sat) result.put("first_ms", (System.nanoTime() - phaseStart) / 1e6);
        result.put("solutions", sat ? 1 : 0); result.put("exhausted", !sat);
        result.put("status", sat ? "SAT" : "UNSAT"); result.put("vectors", List.of());
        // No next(): that would measure a second solve, not first feasibility.
    }
    private static String json(Object object) {
        if (object == null) return "null";
        if (object instanceof Number || object instanceof Boolean) return object.toString();
        if (object instanceof Map<?, ?> map) return "{" + String.join(",", map.entrySet().stream()
                .map(e -> json(e.getKey().toString()) + ":" + json(e.getValue())).toList()) + "}";
        if (object instanceof Collection<?> list) return "[" + String.join(",", list.stream().map(BackendBenchmark::json).toList()) + "]";
        String text = object.toString(); StringBuilder out = new StringBuilder("\"");
        for (char c : text.toCharArray()) switch (c) {
            case '\\' -> out.append("\\\\"); case '"' -> out.append("\\\"");
            case '\n' -> out.append("\\n"); case '\r' -> out.append("\\r"); case '\t' -> out.append("\\t");
            default -> { if (c < 32) out.append(String.format("\\u%04x", (int)c)); else out.append(c); }
        }
        return out.append('"').toString();
    }
}
