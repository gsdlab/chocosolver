package org.clafer.cli;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.*;
import joptsimple.OptionSet;
import org.clafer.ast.ToAst;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.*;

/** CLI adapter for the independent frontend-based Z3 backend. */
final class Z3Cli {
    private Z3Cli() {}

    private static ModelFiles files(File file, OptionSet options) throws Exception {
        if (!file.getName().endsWith(".cfr") || options.has("haskell-frontend"))
            throw new IllegalArgumentException("--backend z3 requires a .cfr model and the Java frontend");
        return CompilerOptions.read(file, options);
    }

    static ToIr.Result read(File file, OptionSet options) throws Exception {
        return read(file, options, files(file, options));
    }

    static ToIr.Result readFallback(File file, OptionSet options) throws Exception {
        return read(file, options, files(file, options), true);
    }

    private static ToIr.Result read(File file, OptionSet options, ModelFiles files) throws Exception {
        return read(file, options, files, false);
    }

    private static ToIr.Result read(File file, OptionSet options, ModelFiles files, boolean chocoRange) throws Exception {
        return read(file, options, files, chocoRange, new ReplScopes());
    }

    /**
     * The scopes and the integer bound that the commands of a REPL session set ({@code S}, {@code I},
     * {@code s}, {@code i}, {@code maxint}), as the Choco-solver and Alloy REPLs have them: the model is
     * read again with them, over the options and the .cfr-scope file.
     */
    static final class ReplScopes {
        Integer global;
        Integer maxInt;
        final Map<String, Integer> clafers = new LinkedHashMap<>();
    }

    private static ToIr.Result read(File file, OptionSet options, ModelFiles files, boolean chocoRange,
            ReplScopes overrides) throws Exception {
        if (!files.errors().isEmpty()) throw new IllegalArgumentException(String.join("\n", files.errors()));
        ToIr.Result input;
        if (Utils.isExplicitModel(file, options)) {
            var parsed = ExplicitParser.parse(files.text());
            long digits = files.options().decimalDigits().orElse(decimalDigits(parsed.model()));
            input = new ToIr.Result(parsed.model(), parsed.diagnostics(), List.of(),
                    Optional.of(new Scopes(Map.of(), -128, 127, 16, digits)), files, Names.None);
        } else input = ToIr.toIr(files, ToIr.LetMode.CAPTURE);
        if (!input.messages().isEmpty()) throw new IllegalArgumentException(String.join("\n", input.messages()));

        File scopePath = Utils.scopeFile(file, options);
        ScopeFile scopeFile = scopePath == null ? null : ScopeFile.parse(Files.readString(scopePath.toPath()), scopePath.getPath());
        Scopes initial = input.scopes().orElseThrow();
        Map<String, Long> scopes = new LinkedHashMap<>(initial.clafers());
        Integer global = overrides.global != null ? overrides.global
                : options.has("scope") ? (Integer) options.valueOf("scope")
                : scopeFile != null ? scopeFile.defaultScope()
                : options.has("all") ? (Integer) options.valueOf("all") : null;
        if (global != null) {
            if (global < 0) throw new IllegalArgumentException("Scope must be nonnegative");
        }
        // Compiler-inferred and scope-file entries are per-declaration bounds.
        // A global default must not replace them (e.g. A 3 with --scope 2).
        long defaultScope = global == null ? 1 : global.longValue();
        paths(input.model(), List.of(), new LinkedHashMap<>()).keySet()
                .forEach(uid -> scopes.putIfAbsent(uid, defaultScope));
        if (scopeFile != null || !overrides.clafers.isEmpty()) {
            Map<String, List<String>> paths = new LinkedHashMap<>();
            for (var c : input.names().clafers()) {
                List<String> path = new ArrayList<>();
                for (var at = c; at != null; at = at.parent().orElse(null)) path.addFirst(at.uid());
                paths.put(c.uid(), path);
            }
            if (paths.isEmpty()) paths(input.model(), List.of(), paths);
            if (scopeFile != null) for (var entry : scopeFile.claferScopes()) {
                String name = entry.getKey();
                // the root, which the Alloy REPL saves as root and the Choco-solver REPL with an empty name, has scope 1
                if (name.isEmpty() || name.equals("root")) continue;
                List<String> matched = ScopeFile.claferNamed(paths, name);
                if (matched.isEmpty()) throw new IllegalArgumentException(scopePath + ": the model has no clafer " + name);
                matched.forEach(uid -> scopes.put(uid, entry.getValue().longValue()));
            }
            for (var entry : overrides.clafers.entrySet()) {
                List<String> matched = ScopeFile.claferNamed(paths, entry.getKey());
                matched.forEach(uid -> scopes.put(uid, entry.getValue().longValue()));
            }
        }
        long digits = options.has("decimal-digits") ? (Integer) options.valueOf("decimal-digits")
                : scopeFile != null && scopeFile.decimalDigits() != null ? scopeFile.decimalDigits() : initial.decimalDigits();
        if (digits < 0) throw new IllegalArgumentException("Decimal digits must be nonnegative");
        var source = files.options();
        int[] range = scopeFile == null ? null : scopeFile.intRange();
        OptionalLong min = options.has("minint") ? OptionalLong.of((Integer) options.valueOf("minint"))
                : range != null ? OptionalLong.of(range[0]) : source.minInt();
        OptionalLong max = options.has("maxint") ? OptionalLong.of((Integer) options.valueOf("maxint"))
                : range != null ? OptionalLong.of(range[1]) : source.maxInt();
        if (chocoRange) {
            // Keep Choco-solver's effective reference domain, including its inferred lower
            // endpoint for --maxint. Recompute on reload instead of freezing old scopes.
            boolean hasRange = !Utils.isExplicitModel(file, options) || range != null;
            var effective = Utils.resolveIntegerBounds(hasRange ? range == null ? initial.intLow() : range[0] : -128,
                    hasRange ? range == null ? initial.intHigh() : range[1] : 127,
                    hasRange && (range != null || source.minInt().isPresent()),
                    hasRange && (range != null || source.maxInt().isPresent()), options);
            min = OptionalLong.of(effective.low());
            max = OptionalLong.of(effective.high());
        }
        if (overrides.maxInt != null) {
            // as the Choco-solver REPL's maxint: the integers from -(maxint + 1) to maxint
            min = OptionalLong.of(-(overrides.maxInt + 1L));
            max = OptionalLong.of(overrides.maxInt);
        }
        if (min.isPresent() && max.isPresent() && min.getAsLong() > max.getAsLong())
            throw new IllegalArgumentException("The integer lower bound exceeds the upper bound");
        var resolved = new ModelOptions(source.core(), source.traceLength(), min, max, source.decimalDigits(),
                source.simpleScopes(), source.imports(), source.others());
        return new ToIr.Result(input.model(), input.diagnostics(), input.errors(),
                Optional.of(new Scopes(scopes, initial.intLow(), initial.intHigh(), initial.stringLength(), digits)),
                new ModelFiles(files.files(), resolved, files.errors()), input.names(), input.warnings());
    }

    private static Map<String, List<String>> paths(Ir.Node node, List<String> parent, Map<String, List<String>> paths) {
        if (node instanceof Ir.ClaferDecl d) {
            parent = new ArrayList<>(parent);
            parent.add(d.name().text());
            paths.put(d.name().text(), parent);
        }
        for (Ir.Node child : Core.children(node)) paths(child, parent, paths);
        return paths;
    }

    private static int decimalDigits(Ir.Node node) {
        int digits = node instanceof Ir.DecimalLit d ? Math.max(0, new java.math.BigDecimal(d.text()).scale()) : 0;
        for (Ir.Node child : Core.children(node)) digits = Math.max(digits, decimalDigits(child));
        return digits;
    }

    static boolean numericHint(File file, OptionSet options) {
        try {
            ModelFiles files = files(file, options);
            if (ChocoEscapes.hasEscapes(files)) return false;
            // Most static models have neither type. Avoid another full frontend/AST
            // pass just to keep their existing Choco-solver selection. Imports are included.
            if (!java.util.regex.Pattern.compile("\\b(?:real|double)\\b|[0-9][eE][+-]?[0-9]").matcher(files.text()).find()) return false;
            ToIr.Result input = read(file, options, files);
            if (input.model().options().traceLength().isPresent()) return false;
            var diagnostics = ToAst.toAst(input.model()).diagnostics();
            return !diagnostics.isEmpty() && diagnostics.stream().allMatch(d ->
                    d.message().contains("does not solve real") || d.message().contains("does not solve double"));
        } catch (Exception ignored) { return false; }
    }

    static boolean bitVecHint(File file, OptionSet options) {
        try {
            ModelFiles files = files(file, options);
            if (ChocoEscapes.hasEscapes(files)) return false;
            if (!java.util.regex.Pattern.compile("\\bbv[1-9][0-9]*\\b").matcher(files.text()).find()) return false;
            ToIr.Result input = read(file, options, files);
            return containsBitVec(input.model());
        } catch (Exception ignored) { return false; }
    }

    private static boolean containsBitVec(Ir.Node node) {
        if (node instanceof Ir.RefDecl r && BitVec.isTypeName(r.target().text())) return true;
        if (node instanceof Ir.BitVecLit) return true;
        if (node instanceof Ir.Call c && BitVec.isIrCall(c.function())) return true;
        for (Ir.Node child : Core.children(node)) if (containsBitVec(child)) return true;
        return false;
    }

    static int run(File file, OptionSet options, PrintStream out) throws Exception {
        return run(file, options, out, false);
    }

    static int runFallback(File file, OptionSet options, PrintStream out) throws Exception {
        return run(file, options, out, true);
    }

    private static int run(File file, OptionSet options, PrintStream out, boolean chocoRange) throws Exception {
        if (options.has("search")) throw new IllegalArgumentException("--search configures Choco-solver; it is not supported by Z3");
        if (options.has("tl") && (Integer) options.valueOf("tl") < 1)
            throw new IllegalArgumentException("Trace length must be positive");
        int timeout = options.has("timeout") ? (Integer) options.valueOf("timeout") : 0;
        int improvements = options.has("z3-improvement-limit") ? (Integer) options.valueOf("z3-improvement-limit")
                : Z3Options.DEFAULT.maxImprovementSteps();
        int maxSlots = options.has("z3-max-slots") ? (Integer) options.valueOf("z3-max-slots") : Z3Options.DEFAULT.maxSlots();
        if (maxSlots < 1) throw new IllegalArgumentException("--z3-max-slots must be positive");
        if (options.has("n") && (Integer) options.valueOf("n") < 0)
            throw new IllegalArgumentException("-n must be nonnegative; use --z3-enumerate-all for exhaustive enumeration");
        var policy = options.has("z3-temporal-objectives") ? switch (options.valueOf("z3-temporal-objectives").toString()) {
            case "initial" -> Z3Options.TemporalObjectivePolicy.INITIAL;
            case "worst" -> Z3Options.TemporalObjectivePolicy.WORST;
            default -> throw new IllegalArgumentException("Temporal objective policy must be initial or worst");
        } : Z3Options.TemporalObjectivePolicy.REJECT;
        int feasibilityDepth = options.has("z3-check-feasibility") ? (Integer) options.valueOf("z3-check-feasibility") : 0;
        if (options.has("z3-check-feasibility")) {
            if (options.has("v") || options.has("all") || options.has("repl") || options.has("moo")
                    || options.has("z3-k-induction"))
                throw new IllegalArgumentException(
                        "--z3-check-feasibility cannot be combined with -v, --all, --repl, --moo, or --z3-k-induction");
            if (feasibilityDepth < 1)
                throw new IllegalArgumentException("--z3-check-feasibility depth must be positive");
        }
        int kInductionDepth = options.has("z3-k-induction") ? (Integer) options.valueOf("z3-k-induction") : 0;
        if (options.has("z3-k-induction") && !options.has("v"))
            throw new IllegalArgumentException("--z3-k-induction requires -v (assertion validation)");
        if (options.has("z3-k-induction") && kInductionDepth < 1)
            throw new IllegalArgumentException("--z3-k-induction depth must be positive");
        var limits = new Z3Options(Map.of(), null, null, timeout, 0, maxSlots,
                options.has("json") || options.has("useuids"), options.has("addtypes") && !options.has("json"), improvements,
                options.has("tl") ? (Integer) options.valueOf("tl") : 0, policy,
                options.has("z3-encoding-timeout") ? (Integer) options.valueOf("z3-encoding-timeout") : 0,
                // Choco-solver's text for --moo, which the web tools (ClaferMooVisualizer) parse; --useuids,
                // --addtypes and --json keep claferIG's names
                options.has("moo") && !options.has("useuids") && !options.has("addtypes") && !options.has("json"))
                .withKInductionDepth(kInductionDepth);
        ReplScopes overrides = new ReplScopes();
        try (var backend = new Z3Backend(() -> {
            ToIr.Result input = read(file, options, files(file, options), chocoRange, overrides);
            Frontend.reportWarnings(input, System.err);
            if (options.has("z3-check-feasibility") && !input.model().objectives().isEmpty()) {
                // Model feasibility ignores objectives, so temporal objectives need not require a policy.
                Ir.Model m = input.model();
                input = new ToIr.Result(new Ir.Model(m.span(), m.options(), m.elements(), List.of(), m.assertions()),
                        input.diagnostics(), input.errors(), input.scopes(), input.files(), input.names(), input.warnings());
            }
            return input;
        }, file.getName(), limits)) {
            Integer limit = enumerationLimit(backend, options);
            Repl.Io io = new Repl.Io(new BufferedReader(new InputStreamReader(System.in, StandardCharsets.UTF_8)), out, System.err);
            if (options.has("z3-check-feasibility")) {
                return backend.checkModelFeasibilityStatus(io, feasibilityDepth,
                        options.has("noprint") ? null : shown -> display(backend, shown.solution(), options, out, 1));
            } else if (options.has("v")) {
                return backend.checkStatus(io, null, shown -> display(backend, shown.solution(), options, out, 1));
            } else if (options.has("all")) {
                reportDefaultOptimizationTimeout(backend, limits);
                // An absolute input path must still save under --savedir.
                File saveName = options.has("savedir") ? new File(file.getName()) : file;
                All.Saver saver = new All.Saver(saveName, options, backend::jsonInfo, limit);
                boolean found = false;
                while (saver.more()) {
                    Solution instance = backend.nextSolution();
                    if (instance == null) break;
                    found = true;
                    saver.save(instance);
                }
                if (!found && (limit == null || limit != 0)) backend.definednessDiagnostics().forEach(System.err::println);
            } else if (options.has("repl")) {
                reportDefaultOptimizationTimeout(backend, limits);
                new Repl(new ScopedRepl(backend, overrides, file,
                        options.has("scope") ? (Integer) options.valueOf("scope") : 1), io, options.has("diff"),
                        REPL.view(options)).run();
            } else normal(backend, options, limits, out, limit);
            return 0;
        }
    }

    private static Integer enumerationLimit(Z3Backend backend, OptionSet options) {
        if (options.has("n")) return (Integer) options.valueOf("n");
        if (options.has("v") || options.has("z3-check-feasibility") || options.has("repl")
                || options.has("z3-enumerate-all") || !backend.needsEnumerationLimit()) return null;
        System.err.println("Z3 enumeration may be very large or infinite; limiting output to 100 instances. Use -n N to choose a limit"
                + " or --z3-enumerate-all to explicitly request exhaustive enumeration. Arithmetic domains are unchanged.");
        return 100;
    }

    private static void reportDefaultOptimizationTimeout(Z3Backend backend, Z3Options limits) {
        if (backend.hasObjectives() && limits.timeoutMillis() == 0) {
            System.err.println("Z3 optimization defaults to a " + limits.effectiveOptimizationTimeoutMillis()
                    + " ms timeout per solver check. Pass --timeout <ms> to change it.");
        }
    }

    private static void normal(Z3Backend backend, OptionSet options, Z3Options limits, PrintStream out, Integer limit) throws Exception {
        if (backend.hasObjectives()) {
            int effective = limits.effectiveOptimizationTimeoutMillis();
            System.out.println(limits.timeoutMillis() == 0
                    ? "Optimizing with Z3 (default solver-check timeout: " + effective + " ms; pass --timeout <ms> to change)..."
                    : "Optimizing with Z3 (solver-check timeout: " + effective + " ms)...");
        } else {
            System.out.println("Instantiating with Z3...");
        }
        int n = limit == null ? -1 : limit;
        int count = 0;
        long start = System.nanoTime();
        try (PrintStream data = options.has("dataFile") ? new PrintStream((File) options.valueOf("dataFile")) : null) {
            while (n < 0 || count < n) {
                Solution instance = backend.nextSolution();
                if (instance == null) break;
                count++;
                if (data != null) data.println((System.nanoTime() - start) / 1e9 + ", " + count);
                display(backend, instance, options, out, count);
            }
        }
        if (count == 0 && n != 0) backend.definednessDiagnostics().forEach(System.err::println);
        System.out.println("Generated " + count + (backend.hasObjectives() ? " Pareto-optimal" : "")
                + (backend.isDynamic() ? " trace(s) within the scopes and maximum trace length" : " instance(s) within the scopes") + (options.has("time") ? " in " + (System.nanoTime() - start) / 1e9 + " seconds" : ""));
    }

    private static void display(Z3Backend backend, Solution solution, OptionSet options, PrintStream out, int number) {
        if (options.has("json")) out.println(JsonGenerator.solutionJSON(solution, backend::jsonInfo));
        else if (!options.has("noprint")) out.println(options.has("dot")
                ? SolutionView.solutionDot(solution) : SolutionView.showSolution(number, solution));
    }
}
