import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.Map;
import edu.mit.csail.sdg.alloy4.A4Reporter;
import edu.mit.csail.sdg.alloy4compiler.ast.Command;
import edu.mit.csail.sdg.alloy4compiler.parser.CompUtil;
import edu.mit.csail.sdg.alloy4compiler.translator.A4Options;
import edu.mit.csail.sdg.alloy4compiler.translator.TranslateAlloyToKodkod;

/** Compile separately against Alloy 4.2; never load it alongside Alloy 6. */
public final class LegacyAlloyBenchmark {
    private static final Map<String, Object> result = new LinkedHashMap<>();
    private static Path progress;
    private static long start, search;

    private static void save() throws java.io.IOException {
        String text = "{" + String.join(",", result.entrySet().stream()
                .map(e -> quote(e.getKey()) + ":" + (e.getValue() instanceof Number || e.getValue() instanceof Boolean
                        ? e.getValue().toString() : quote(e.getValue().toString()))).toList()) + "}";
        Files.writeString(progress, text);
    }

    private static String quote(String s) {
        return "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\n", "\\n").replace("\r", "\\r").replace("\t", "\\t") + "\"";
    }

    public static void main(String[] args) throws Exception {
        // source, progress, solver, inferPartialInstance, bitwidth, required signature
        progress = Path.of(args[1]); start = System.nanoTime();
        result.put("phase", "encoding"); result.put("alloy_release", "4.2 (2015-02-22 distribution)"); save();
        try {
            String source = Files.readString(Path.of(args[0]));
            String required = args[5];
            if (!required.isEmpty()) {
                if (!required.matches("[A-Za-z_][A-Za-z_0-9]*")) throw new IllegalArgumentException("Invalid signature");
                source += "\nfact benchmarkNonempty { some " + required + " }\n";
            }
            Files.writeString(progress.resolveSibling(progress.getFileName() + ".als"), source);
            var reporter = new A4Reporter() {
                @Override public void solve(int primary, int variables, int clauses) {
                    result.put("primary_variables", primary); result.put("cnf_variables", variables); result.put("cnf_clauses", clauses);
                    result.put("to_cnf_ms", (System.nanoTime() - search) / 1e6);
                    try { save(); } catch (java.io.IOException e) { throw new java.io.UncheckedIOException(e); }
                }
            };
            var world = CompUtil.parseEverything_fromString(reporter, source);
            Command c = world.getAllCommands().get(0);
            c = new Command(c.pos, c.label, c.check, c.overall, Integer.parseInt(args[4]), c.maxseq,
                    c.expects, c.scope, c.additionalExactScopes, c.formula, c.parent);
            var options = new A4Options();
            options.solver = switch (args[2]) {
                case "minisat" -> A4Options.SatSolver.MiniSatJNI;
                case "minisat.prover" -> A4Options.SatSolver.MiniSatProverJNI;
                case "sat4j" -> A4Options.SatSolver.SAT4J;
                default -> throw new IllegalArgumentException("Unknown solver");
            };
            options.noOverflow = true;
            options.inferPartialInstance = Boolean.parseBoolean(args[3]);
            result.put("sat_solver", args[2]); result.put("alloy_infer_partial_instance", options.inferPartialInstance);
            result.put("alloy_no_overflow", true); result.put("alloy_symmetry", options.symmetry);
            result.put("alloy_skolem_depth", options.skolemDepth); result.put("alloy_command", c.toString());
            result.put("required_signature", required);
            search = System.nanoTime(); result.put("encoding_ms", (search - start) / 1e6); result.put("phase", "search"); save();
            var answer = TranslateAlloyToKodkod.execute_command(reporter, world.getAllReachableSigs(), c, options);
            result.put("search_ms", (System.nanoTime() - search) / 1e6);
            result.put("status", answer.satisfiable() ? "SAT" : "UNSAT");
            if (answer.satisfiable() && !required.isEmpty()) {
                for (var sig : world.getAllReachableSigs()) if (sig.label.equals("this/" + required))
                    result.put("required_signature_atoms", answer.eval(sig).size());
            }
        } catch (Throwable e) {
            result.put("status", "ERROR"); result.put("detail", e.toString()); e.printStackTrace(System.err);
        } finally {
            result.put("total_ms", (System.nanoTime() - start) / 1e6); result.put("phase", "done"); save();
        }
    }
}
