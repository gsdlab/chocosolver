package org.clafer.frontend;

import java.io.IOException;
import java.io.InputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.OptionalInt;
import java.util.OptionalLong;
import java.util.Set;
import java.util.TreeMap;
import java.util.function.Function;
import org.clafer.alloy.AlloyGenerator;

/**
 * {@code claferc}: the Clafer compiler's {@code clafer -m clafer} and
 * {@code clafer -m alloy} in Java. With {@code -m alloy}, the default, it
 * prints the Alloy 6 model ({@code P.als}) of the port of the compiler's
 * temporal generator ({@link AlloyGenerator}), for static and temporal models
 * alike. With {@code -m clafer} it
 * prints the rich explicit model ({@code P.des.cfr}) or, with {@code --core},
 * the explicit core model ({@code P.core.cfr}, with {@code --record-provenance}
 * its provenance comments), and with {@code --meta-data} the explicit model's
 * scope file and the map of names ({@code P.cfr-map}), with the compiler's
 * file names, statistics and errors.
 * <p>
 * HTML and simplified/CVL model diagrams are generated natively by
 * {@link HtmlGenerator} and {@link ModelGraph}. {@code --wiki} provides their
 * versioned JSON interface for a page's fragments. {@code -m json} writes the
 * typed model JSON, retaining nested assertions, initializers and captured bindings.
 * Native modes can be combined in one invocation.
 * <p>
 * Unknown or malformed arguments and unsupported Alloy constructs fail natively.
 * Known legacy output modes are forwarded with the original arguments. The executable is
 * {@link ClaferExecutable#find()}: {@code -Dclafer.executable}, or {@code clafer} next to
 * {@code claferc.jar}, or on the {@code PATH}.
 */
public final class ClaferCommand {

    private final InputStream in;
    private final PrintStream out;
    private final String executable;

    /**
     * @param in the standard input, which holds the model if no file is given
     * @param out the standard output
     * @param executable the compiler that the other modes are forwarded to
     */
    public ClaferCommand(InputStream in, PrintStream out, String executable) {
        this.in = in;
        this.out = out;
        this.executable = executable;
    }

    public static void main(String[] args) {
        PrintStream out = new PrintStream(new java.io.FileOutputStream(java.io.FileDescriptor.out), false,
                StandardCharsets.UTF_8);
        int code = new ClaferCommand(System.in, out, ClaferExecutable.find())
                .run(List.of(args));
        out.flush();
        System.exit(code);
    }

    // ------------------------------------------------------------------
    // The arguments, as the compiler's cmdargs reads them
    // ------------------------------------------------------------------

    /**
     * The arguments of a command line or of an {@code //# OPTIONS} line, as
     * far as the Java side reads them.
     *
     * @param forward why the arguments are forwarded to the compiler, if
     * they are
     */
    record Args(List<String> modes, boolean console, boolean skipResolver, boolean explicit, boolean core,
            boolean provenance, boolean noStats, boolean metaData, boolean mapping, boolean keepUnused, boolean noLayout,
            boolean checkDuplicates, boolean checkAfm, boolean flatten, boolean validate, Optional<String> toolDir,
            OptionalInt traceLength, Optional<Boolean> simpleScopes, OptionalLong minInt, OptionalLong maxInt,
            Optional<Integer> decimalDigits, List<String> imports, List<String> files, boolean help,
            boolean version, boolean numericVersion, Optional<String> helpFormat, boolean ecore, boolean newLayout,
            List<String> importRoots, boolean publicImports, Optional<String> importBase,
            Optional<String> forward, Optional<String> usageError, Set<String> rendering) {
    }

    /**
     * The flags without a value that the Java side reads, by their long and
     * short names.
     */
    private static final Map<String, String> Flags = Map.ofEntries(
            Map.entry("--console-output", "o"), Map.entry("-o", "o"),
            Map.entry("--skip-resolver", "f"), Map.entry("-f", "f"),
            Map.entry("--explicit", "explicit"), Map.entry("--core", "core"),
            Map.entry("--record-provenance", "provenance"),
            Map.entry("--flatten-inheritance", "i"), Map.entry("-i", "i"),
            Map.entry("--keep-unused", "k"), Map.entry("-k", "k"),
            Map.entry("--no-stats", "s"), Map.entry("-s", "s"),
            Map.entry("--validate", "validate"), Map.entry("-v", "validate"),
            Map.entry("--alloy-mapping", "mapping"), Map.entry("-a", "mapping"),
            Map.entry("--meta-data", "meta"), Map.entry("--public-imports", "public"),
            Map.entry("--no-layout", "l"), Map.entry("-l", "l"),
            Map.entry("--check-duplicates", "c"), Map.entry("-c", "c"),
            Map.entry("--check-afm", "afm"), Map.entry("--afm", "afm"),
            Map.entry("--ecore2clafer", "ecore"), Map.entry("-e", "ecore"),
            Map.entry("--new-layout", "nl"), Map.entry("--nl", "nl"), Map.entry("-n", "nl"),
            Map.entry("--help", "help"), Map.entry("-?", "help"),
            Map.entry("--version", "version"), Map.entry("-V", "version"),
            Map.entry("--numeric-version", "numeric-version"),
            Map.entry("--self-contained", "self-contained"), Map.entry("--add-comments", "add-comments"),
            Map.entry("--add-graph", "add-graph"), Map.entry("--show-references", "show-references"),
            Map.entry("--sr", "show-references"));

    /**
     * The options with a value that the Java side reads.
     */
    private static final Map<String, String> Valued = Map.ofEntries(
            Map.entry("--mode", "m"), Map.entry("-m", "m"),
            Map.entry("--tl", "tl"), Map.entry("--trace-len", "tl"),
            Map.entry("--ss", "ss"), Map.entry("--scope-strategy", "ss"),
            Map.entry("--minint", "minint"), Map.entry("--maxint", "maxint"),
            Map.entry("--decimal-digits", "digits"), Map.entry("--import", "import"),
            Map.entry("--import-root", "root"), Map.entry("--import-base", "base"),
            Map.entry("--timeout-analysis", "timeout"), Map.entry("--tooldir", "tooldir"));

    // Explicit compatibility boundaries; everything else is a native usage error.
    // Native flags take precedence as the remaining ports land.
    private static final Set<String> LegacyFlags = Set.of("-i", "--flatten-inheritance",
            "-n", "--nl", "--new-layout", "-e", "--ecore2clafer");
    private static final List<String> LongOptions = java.util.stream.Stream
            .of(Flags.keySet(), Valued.keySet(), LegacyFlags)
            .flatMap(Set::stream)
            .filter(o -> o.startsWith("--"))
            .distinct()
            .sorted()
            .toList();
    private static final Set<String> KnownModes = Set.of("alloy", "alloyltl", "choco", "clafer", "json", "html", "graph", "cvlgraph");

    /**
     * Matches a long option by exact name first, then by prefix across native and
     * legacy long options (cmdargs compatibility). Returns one element when unique,
     * empty when unknown, or all sorted matches when ambiguous.
     */
    static List<String> matchLongOption(String name) {
        if (!name.startsWith("--") || name.length() <= 2) return List.of();
        if (Flags.containsKey(name) || Valued.containsKey(name) || LegacyFlags.contains(name)) {
            return List.of(name);
        }
        return LongOptions.stream().filter(o -> o.startsWith(name)).toList();
    }

    static Optional<String> resolveLongOption(String name) {
        List<String> matches = matchLongOption(name);
        return matches.size() == 1 ? Optional.of(matches.get(0)) : Optional.empty();
    }

    /**
     * Reads the arguments. Known legacy flags set {@link Args#forward};
     * unknown or malformed arguments set {@link Args#usageError}.
     *
     * @param inFile whether these are the options of a model file
     */
    static Args parse(List<String> args, boolean inFile) {
        List<String> modes = new ArrayList<>();
        Set<String> flags = new HashSet<>();
        OptionalInt tl = OptionalInt.empty();
        Optional<Boolean> simple = Optional.empty();
        OptionalLong minInt = OptionalLong.empty();
        OptionalLong maxInt = OptionalLong.empty();
        Optional<Integer> digits = Optional.empty();
        List<String> imports = new ArrayList<>();
        List<String> files = new ArrayList<>();
        List<String> roots = new ArrayList<>();
        Optional<String> base = Optional.empty();
        Optional<String> forward = Optional.empty();
        Optional<String> usageError = Optional.empty();
        Optional<String> toolDir = Optional.empty();
        Optional<String> helpFormat = Optional.empty();
        boolean onlyFiles = false;
        for (int i = 0; i < args.size() && usageError.isEmpty(); i++) {
            String arg = args.get(i);
            if (onlyFiles || !arg.startsWith("-") || arg.equals("-")) {
                files.add(arg);
                continue;
            }
            if (arg.equals("--")) {
                onlyFiles = true;
                continue;
            }
            // the flags and options, with their values
            List<String[]> given = new ArrayList<>();
            if (arg.startsWith("--")) {
                int eq = arg.indexOf('=');
                String name = eq < 0 ? arg : arg.substring(0, eq);
                List<String> matches = matchLongOption(name);
                if (matches.size() > 1) {
                    usageError = Optional.of("Ambiguous option " + name + "; matches " + String.join(", ", matches));
                } else if (matches.isEmpty()) {
                    usageError = Optional.of("Unknown option " + arg);
                } else {
                    String resolved = matches.get(0);
                    if (Flags.containsKey(resolved) && (eq < 0 || !Set.of("help", "version", "numeric-version").contains(Flags.get(resolved)))) {
                        String value = eq < 0 ? null : arg.substring(eq + 1);
                        if (value != null && !isBoolean(value)) usageError = Optional.of("Invalid boolean value for " + name + ": " + value);
                        else given.add(new String[]{Flags.get(resolved), value});
                    } else if (Valued.containsKey(resolved)) {
                        String value = eq >= 0 ? arg.substring(eq + 1) : i + 1 < args.size() ? args.get(++i) : null;
                        given.add(new String[]{Valued.get(resolved), value});
                    } else if (resolved.equals("--help") && eq >= 0) {
                        String value = arg.substring(eq + 1);
                        if (!isHelpFormat(value)) usageError = Optional.of("Invalid help format for --help: " + value);
                        else if (inFile) given.add(new String[]{"help", null});
                        else given.add(new String[]{"help", value});
                    } else if (LegacyFlags.contains(resolved)) {
                        if (eq >= 0 && !isBoolean(arg.substring(eq + 1)))
                            usageError = Optional.of("Invalid boolean value for " + name + ": " + arg.substring(eq + 1));
                        else given.add(new String[]{"legacy", arg});
                    } else {
                        usageError = Optional.of("Option " + name + " does not take a value");
                    }
                }
            } else {
                // short flags, which may be grouped (-so), and -mclafer or -m clafer
                for (int j = 1; j < arg.length() && usageError.isEmpty(); j++) {
                    String name = "-" + arg.charAt(j);
                    if (name.equals("-?") && arg.startsWith("=", j + 1)) {
                        given.add(new String[]{"help", arg.substring(j + 2)});
                        break;
                    } else if (Valued.containsKey(name)) {
                        String rest = arg.substring(j + 1);
                        boolean assigned = rest.startsWith("=");
                        if (assigned) {
                            rest = rest.substring(1);
                        }
                        String value = assigned || !rest.isEmpty() ? rest : i + 1 < args.size() ? args.get(++i) : null;
                        given.add(new String[]{Valued.get(name), value});
                        break;
                    } else if (Flags.containsKey(name)) {
                        given.add(new String[]{Flags.get(name), null});
                    } else if (LegacyFlags.contains(name)) {
                        given.add(new String[]{"legacy", name});
                    } else {
                        usageError = Optional.of("Unknown option " + name + " in " + arg);
                    }
                }
            }
            for (String[] g : given) {
                if (usageError.isPresent()) {
                    break;
                }
                String key = g[0];
                String value = g[1];
                if (Valued.containsValue(key) && (value == null || value.isEmpty())) {
                    usageError = Optional.of("Option " + arg + " requires a value");
                    break;
                }
                try {
                    switch (key) {
                        case "m" -> {
                            value = value.toLowerCase(Locale.ROOT);
                            if (!modes.contains(value)) {
                                modes.add(value);
                            }
                        }
                        case "tl" -> tl = OptionalInt.of(Integer.parseInt(value));
                        case "ss" -> {
                            value = value.toLowerCase(java.util.Locale.ROOT);
                            if (value.equals("none") || value.equals("simple")) {
                                simple = Optional.of(value.equals("simple"));
                            } else {
                                usageError = Optional.of("Unknown scope strategy " + value + "; expected none or simple");
                            }
                        }
                        case "minint" -> minInt = OptionalLong.of(Long.parseLong(value));
                        case "maxint" -> maxInt = OptionalLong.of(Long.parseLong(value));
                        case "digits" -> digits = Optional.of(Integer.parseInt(value));
                        case "import" -> {
                            if (!imports.contains(value)) {
                                imports.add(value);
                            }
                        }
                        case "legacy" -> forward = Optional.of("the option " + value);
                        case "timeout" -> Integer.parseInt(value);
                        case "root" -> roots.add(value);
                        case "base" -> base = Optional.of(value);
                        case "tooldir" -> toolDir = Optional.of(value);
                        case "help" -> { flags.add("help"); helpFormat = Optional.of(value == null ? "" : value); }
                        default -> {
                            if (booleanValue(value)) flags.add(key);
                            else flags.remove(key);
                        }
                    }
                } catch (NumberFormatException e) {
                    usageError = Optional.of("Invalid numeric value for " + arg + ": " + value);
                }
            }
        }
        if (usageError.isEmpty() && files.size() > 1) {
            usageError = Optional.of("Expected at most one model file; use --import for additional files");
        }
        return new Args(List.copyOf(modes), flags.contains("o"), flags.contains("f"), flags.contains("explicit"),
                flags.contains("core"), flags.contains("provenance"), flags.contains("s"), flags.contains("meta"),
                flags.contains("mapping"), flags.contains("k"), flags.contains("l"), flags.contains("c"), flags.contains("afm"),
                flags.contains("i"), flags.contains("validate"), toolDir, tl, simple, minInt, maxInt,
                digits, List.copyOf(imports), List.copyOf(files), flags.contains("help"), flags.contains("version"),
                flags.contains("numeric-version"), helpFormat, flags.contains("ecore"), flags.contains("nl"),
                List.copyOf(roots), flags.contains("public"), base, forward, usageError,
                flags.stream().filter(f -> Set.of("self-contained", "add-comments", "add-graph", "show-references").contains(f))
                        .collect(java.util.stream.Collectors.toUnmodifiableSet()));
    }

    /**
     * @return the arguments of the {@code //# OPTIONS} line of a model file
     */
    static Args fileArgs(String text) {
        String prefix = "//# OPTIONS ";
        if (!text.startsWith(prefix)) {
            return parse(List.of(), true);
        }
        int end = text.indexOf('\n');
        String line = (end < 0 ? text : text.substring(0, end)).substring(prefix.length()).replace("\r", "");
        return parse(ModelOptions.splitArgs(line), true);
    }

    // ------------------------------------------------------------------
    // The run
    // ------------------------------------------------------------------

    /**
     * Runs the command.
     *
     * @return the exit code
     */
    public int run(List<String> args) {
        if (args.contains("--wiki")) {
            if (!args.equals(List.of("--wiki"))) return error("--wiki reads a complete model from stdin and takes no other arguments");
            return WikiRenderer.run(in, out);
        }
        Args cli = parse(args, false);
        if (cli.usageError().isPresent()) return usageError(cli.usageError().get());
        Optional<String> invalidMode = unknownMode(cli.modes());
        if (invalidMode.isPresent()) return usageError("Unknown output mode " + invalidMode.get());
        if (cli.forward().isPresent()) {
            return forward(args, cli.forward().get());
        }
        if (cli.help()) {
            try { out.print(CompilerHelp.render(Help, cli.helpFormat().orElse(""))); out.flush(); return 0; }
            catch (IllegalArgumentException e) { return error(e.getMessage()); }
        }
        if (cli.version() || cli.numericVersion()) {
            out.println(cli.numericVersion() ? numericVersion() : version());
            return 0;
        }
        if (cli.ecore()) {
            if (cli.files().isEmpty()) return error("Provide a file name of an ECore model.");
            return EcoreConversion.run(Path.of(cli.files().getFirst()), Path.of(cli.toolDir().orElse(".")), out);
        }
        if (!cli.modes().isEmpty() && !isOwnMode(cli.modes())) {
            return forward(args, "the mode " + String.join(", ", cli.modes()));
        }
        String file = cli.files().isEmpty() ? "" : cli.files().get(0);
        String name = file.isEmpty() ? ModelFiles.Stdin : file;
        Optional<String> stdin = Optional.empty();
        if (file.isEmpty()) {
            try {
                stdin = Optional.of(new String(in.readAllBytes(), StandardCharsets.UTF_8));
            } catch (IOException e) {
                return error("cannot read the standard input: " + e.getMessage());
            }
        }
        Optional<String> stdinText = stdin;
        ModelFiles files = ModelFiles.read(name, cli.imports(),
                p -> file.isEmpty() && p.equals(name) ? stdinText : Optional.empty(),
                new ModelFiles.ImportOptions(cli.importRoots(), cli.publicImports(), cli.importBase(), true));
        if (!files.errors().isEmpty()) {
            return error(files.errors().get(0));
        }
        // the options of the files, which the command line's override
        List<String> modes = new ArrayList<>(cli.modes());
        boolean console = cli.console() || file.isEmpty();
        boolean core = cli.core();
        boolean provenance = cli.provenance();
        boolean noStats = cli.noStats();
        boolean metaData = cli.metaData();
        boolean mapping = cli.mapping();
        boolean validate = cli.validate();
        Optional<String> toolDir = cli.toolDir();
        boolean keepUnused = cli.keepUnused();
        boolean flatten = cli.flatten();
        boolean explicit = cli.explicit();
        boolean noLayout = cli.noLayout();
        boolean newLayout = cli.newLayout();
        Set<String> rendering = new LinkedHashSet<>(cli.rendering());
        ModelFiles.ModelFile root = files.files().get(files.files().size() - 1);
        List<String> fileModes = new ArrayList<>();
        for (ModelFiles.ModelFile f : files.files()) {
            Args a = fileArgs(f.text());
            if (a.usageError().isPresent()) return usageError(a.usageError().get() + " in " + f.path() + ":1");
            Optional<String> invalidFileMode = unknownMode(a.modes());
            if (invalidFileMode.isPresent()) return usageError("Unknown output mode " + invalidFileMode.get() + " in " + f.path() + ":1");
            if (!a.files().isEmpty() || a.help() || a.version() || a.numericVersion() || a.ecore()) {
                return usageError("File names, help and version queries are not allowed in the options of " + f.path() + ":1");
            }
            if (a.forward().isPresent()) {
                return forward(args, a.forward().get() + " in " + f.path(), stdinText);
            }
            a.modes().stream().filter(m -> !fileModes.contains(m)).forEach(fileModes::add);
            keepUnused |= a.keepUnused();
            flatten |= a.flatten();
            noLayout |= a.noLayout() && !a.explicit();
            newLayout |= a.newLayout();
            if (f == root) {
                console |= a.console();
                core |= a.core();
                provenance |= a.provenance();
                noStats |= a.noStats();
                metaData |= a.metaData();
                mapping |= a.mapping();
                validate |= a.validate();
                if (toolDir.isEmpty()) toolDir = a.toolDir();
                rendering.addAll(a.rendering());
            }
        }
        if (modes.isEmpty()) {
            modes = fileModes.isEmpty() ? List.of("alloy") : fileModes;
        }
        if (!isOwnMode(modes)) {
            return forward(args, "the mode " + String.join(", ", modes), stdinText);
        }
        boolean alloy = modes.contains("alloy");
        if (file.isEmpty() && metaData) {
            return error("--meta-data requires an input file");
        }
        if (file.isEmpty() && mapping) {
            return error("--alloy-mapping requires an input file");
        }
        ModelOptions o = files.options();
        Set<String> others = new LinkedHashSet<>(o.others());
        if (keepUnused) others.add("-k");
        if (flatten) others.add("-i");
        if (noLayout) others.add("-l");
        if (newLayout) others.add("--nl");
        if (cli.checkDuplicates()) others.add("-c");
        if (cli.checkAfm()) others.add("--check-afm");
        boolean simple = o.simpleScopes();
        if (cli.simpleScopes().isPresent() && !cli.simpleScopes().get()) {
            simple = false;
        }
        if (cli.skipResolver()) {
            others.add("-f");
        }
        if (explicit) {
            others.add("--explicit");
            others.add("-f");
            others.add("-l");
            simple = false;
        }
        OptionalInt tl = cli.traceLength().isPresent() && cli.traceLength().getAsInt() != 10
                ? cli.traceLength() : o.traceLength();
        ModelOptions options = new ModelOptions(core || o.core(), tl,
                cli.minInt().isPresent() ? cli.minInt() : o.minInt(),
                cli.maxInt().isPresent() ? cli.maxInt() : o.maxInt(),
                cli.decimalDigits().isPresent() ? cli.decimalDigits() : o.decimalDigits(),
                simple, o.imports(), Set.copyOf(others));
        files = new ModelFiles(files.files(), options, files.errors());
        ToIr.ResolvedModel[] resolved = new ToIr.ResolvedModel[1];
        ToIr.Result result = ToIr.toIr(files, ToIr.LetMode.CAPTURE,
                modes.contains("json") ? model -> resolved[0] = model : null);
        if ((isPresentation(modes) && !mapping && !validate) || (!result.messages().isEmpty() && modes.contains("html"))) {
            return presentation(result, modes, rendering, console, noStats, metaData, file);
        }
        if (!result.errors().isEmpty()) {
            // a ClaferErr of the compiler, after a blank line, unlike the errors of reading the files
            return error("\n" + result.errors().get(0));
        }
        if (!result.diagnostics().isEmpty()) {
            Diagnostic d = result.diagnostics().get(0);
            boolean parse = !ClaferParser.parse(files.text(), files.options()).diagnostics().isEmpty();
            ModelFiles.Position p = files.position(d.span().line());
            String at = p.path() + ":" + p.line() + ":" + d.span().column();
            out.print("\n" + (parse ? "Parse failed at " : "Compile error at ") + at + "...\n");
            out.print(d.message() + "\n");
            return 1;
        }
        if (modes.size() > 1 || modes.contains("json") || mapping || validate || alloy && metaData) {
            return combined(args, result, modes, rendering, console, noStats, metaData, mapping, provenance,
                    validate, toolDir.orElse("."), file, stdinText, resolved[0]);
        }
        Ir.Model model = result.model();
        if (alloy) {
            return alloy(args, result, files, options, console, noStats, file);
        }
        ModelFiles theFiles = files;
        String code;
        if (options.core()) {
            Function<SourceSpan, Ir.Position> position = span -> {
                ModelFiles.Position p = theFiles.position(span.line());
                return new Ir.Position(sourceName(p.path()), p.line(), span.column());
            };
            Ir.Model lowered = ToCore.toCore(model, position, clocklessValues(files.text()));
            code = ExplicitPrinter.print(lowered, provenance);
        } else {
            code = ExplicitPrinter.print(model, false);
        }
        if (!noStats) {
            Syntax.Model source = ClaferParser.parse(files.text(), files.options()).model();
            out.print(Statistics.of(result) + Warnings.of(result, source, options.skipResolver()) + "\n");
        }
        String base = dropExtension(file.isEmpty() ? "" : ModelFiles.localName(file));
        String extension = options.core() ? "core.cfr" : "des.cfr";
        try {
            if (console) {
                out.print(code + "\n");
            } else {
                write(base + "." + extension, code);
            }
            if (metaData) {
                write(base + ".cfr-map", nameMap(result.names()));
                write(base + "." + extension + "-scope", result.scopes().orElseThrow().scopeFile());
            }
        } catch (IOException e) {
            return error(e.getMessage());
        }
        out.flush();
        return 0;
    }

    static boolean isBoolean(String value) {
        return Set.of("true", "false", "yes", "no", "on", "off", "1", "0")
                .contains(value.toLowerCase(java.util.Locale.ROOT));
    }

    static boolean isBooleanFlag(String name) {
        if (name.startsWith("--")) name = resolveLongOption(name).orElse(name);
        return Flags.containsKey(name) && !Set.of("help", "version", "numeric-version").contains(Flags.get(name))
                || LegacyFlags.contains(name);
    }

    static boolean booleanValue(String value) {
        return value == null || Set.of("true", "yes", "on", "1").contains(value.toLowerCase(java.util.Locale.ROOT));
    }

    private static boolean isHelpFormat(String value) {
        if (value.isEmpty()) return false;
        for (String part : value.split(",", -1)) {
            String lower = part.toLowerCase(java.util.Locale.ROOT);
            if (!Set.of("all", "one", "def", "html", "text").contains(lower) && !lower.matches("[0-9]+")) return false;
        }
        return true;
    }

    private static Optional<String> unknownMode(List<String> modes) {
        return modes.stream().filter(m -> !KnownModes.contains(m.toLowerCase(java.util.Locale.ROOT))).findFirst();
    }

    private int usageError(String message) {
        return error(message + ". Use --help for usage.");
    }

    private int unsupportedAlloy(AlloyGenerator.UnsupportedModel failure, ModelFiles files) {
        String message = "Alloy generation does not support " + failure.getMessage() + ".";
        if (failure.span().isEmpty()) return error(message);
        SourceSpan span = failure.span().get();
        ModelFiles.Position position = files.position(span.line());
        out.print("\nCompile error at " + position.path() + ":" + position.line() + ":" + span.column() + "...\n");
        out.print(message + "\n");
        out.flush();
        return 1;
    }

    private static boolean isOwnMode(List<String> modes) {
        return !modes.isEmpty()
                && modes.stream().allMatch(Set.of("clafer", "alloy", "json", "html", "graph", "cvlgraph")::contains);
    }

    private static boolean isPresentation(List<String> modes) {
        return !modes.isEmpty() && modes.stream().allMatch(Set.of("html", "graph", "cvlgraph")::contains);
    }

    private int presentation(ToIr.Result result, List<String> modes, Set<String> options,
            boolean console, boolean noStats, boolean metaData, String file) {
        boolean success = result.messages().isEmpty();
        String base = dropExtension(file.isEmpty() ? "" : ModelFiles.localName(file));
        String name = base.isEmpty() ? "model" : Path.of(base).getFileName().toString();
        try {
            Map<String, String> outputs = new java.util.LinkedHashMap<>();
            String stats = success ? Statistics.of(result) : "";
            outputs.putAll(presentationOutputs(result, modes, options, name, stats));
            if (!noStats && success) out.print(stats + "\n");
            for (var entry : outputs.entrySet()) {
                if (console) out.print(entry.getValue() + "\n");
                else write(base + "." + entry.getKey(), entry.getValue());
            }
            if (metaData && success) write(base + ".cfr-map", nameMap(result.names()));
        } catch (IOException e) {
            return error(e.getMessage());
        }
        if (!success) result.messages().forEach(out::println);
        out.flush();
        return success ? 0 : 1;
    }

    private Map<String, String> presentationOutputs(ToIr.Result result, List<String> modes,
            Set<String> options, String name, String stats) throws IOException {
        if (!modes.contains("html") && !modes.contains("graph") && !modes.contains("cvlgraph")) {
            return Map.of();
        }
        // Presentation depicts authored declarations; copied UIDs share positions
        // and must not replace the original HTML anchors or diagram nodes.
        if (result.messages().isEmpty() && result.files().options().others().contains("-i")) {
            ModelFiles files = result.files();
            ModelOptions o = files.options();
            Set<String> flags = new HashSet<>(o.others());
            flags.remove("-i");
            result = ToIr.toIr(new ModelFiles(files.files(), new ModelOptions(o.core(), o.traceLength(),
                    o.minInt(), o.maxInt(), o.decimalDigits(), o.simpleScopes(), o.imports(), flags), files.errors()));
        }
        boolean success = result.messages().isEmpty();
        Map<String, String> outputs = new java.util.LinkedHashMap<>();
        String graph = success && (modes.contains("graph") || options.contains("add-graph"))
                ? ModelGraph.simple(result, name, options.contains("show-references")) : "";
        if (modes.contains("html")) {
            String code = HtmlGenerator.render(result, options.contains("add-comments"));
            boolean addGraph = success && options.contains("add-graph");
            String svg = addGraph
                    && (code.contains("<!-- # GRAPH /-->") || code.contains("<!-- # SUMMARY /-->"))
                    ? Graphviz.svg(graph) : "";
            String cvl = addGraph && code.contains("<!-- # CVLGRAPH /-->")
                    ? Graphviz.svg(ModelGraph.cvl(result, name)) : "";
            code = htmlDirectives(code, stats, addGraph, svg, cvl);
            if (options.contains("self-contained")) code = HtmlGenerator.document(code);
            outputs.put("html", code);
        }
        if (success && modes.contains("graph")) outputs.put("dot", graph);
        if (success && modes.contains("cvlgraph")) outputs.put("cvl.dot", ModelGraph.cvl(result, name));
        return outputs;
    }

    /** Generate every requested artifact before writing, so fallback cannot leave a partial Java result. */
    private int combined(List<String> args, ToIr.Result result, List<String> modes, Set<String> rendering,
            boolean console, boolean noStats, boolean metaData, boolean mapping, boolean provenance,
            boolean validate, String toolDir, String file,
            Optional<String> stdin, ToIr.ResolvedModel resolved) {
        ModelFiles files = result.files();
        ModelOptions options = files.options();
        String base = dropExtension(file.isEmpty() ? "" : ModelFiles.localName(file));
        String name = base.isEmpty() ? "model" : Path.of(base).getFileName().toString();
        String stats = Statistics.of(result)
                + (modes.contains("alloy") ? largeScopes(result, files) : "")
                + Warnings.of(result, ClaferParser.parse(files.text(), files.options()).model(), options.skipResolver());
        Map<String, String> outputs = new java.util.LinkedHashMap<>();
        Map<String, String> sidecars = new java.util.LinkedHashMap<>();
        try {
            // The compiler emits modes in this order, regardless of argument order.
            if (modes.contains("alloy")) {
                boolean keepUnused = options.others().contains("-k") || options.others().contains("--keep-unused");
                AlloyGenerator.CompilerOutput generated = AlloyGenerator.compile(result.model(), result.scopes().orElseThrow().clafers(),
                        options.traceLength().orElse(10), keepUnused, validate, AlloyGenerator.escapes(files.text(), files.options()));
                String prefix = noStats ? "" : "/*\n" + stats + "*/\n";
                outputs.put("als", prefix + generated.code());
                if (metaData) sidecars.put("cfr-scope", AlloyMetadata.scopes(generated.scopes()));
                if (mapping) {
                    sidecars.put("map", AlloyMetadata.legacy(generated.mapping()));
                    sidecars.put("map.json", AlloyMetadata.sources(generated.sourceMapping(), result, prefix));
                }
            }
            if (modes.contains("json")) outputs.put("json", ModelJson.generate(resolved, files, provenance));
            String explicitExtension = options.core() ? "core.cfr" : "des.cfr";
            if (modes.contains("clafer")) {
                Ir.Model model = result.model();
                if (options.core()) model = ToCore.toCore(model, span -> {
                    ModelFiles.Position position = files.position(span.line());
                    return new Ir.Position(sourceName(position.path()),
                            position.line(), span.column());
                }, clocklessValues(files.text()));
                outputs.put(explicitExtension, ExplicitPrinter.print(model, options.core() && provenance));
            }
            outputs.putAll(presentationOutputs(result, modes, rendering, name, stats));
            if (mapping && !modes.contains("alloy")) sidecars.put("map", "[]");
            if (validate) CompilerValidation.validate(outputs, Path.of(toolDir));
            if (!noStats) out.print(stats + "\n");
            for (var entry : outputs.entrySet()) {
                if (console) out.print(entry.getValue() + "\n");
                else write(base + "." + entry.getKey(), entry.getValue());
            }
            for (var entry : sidecars.entrySet()) write(base + "." + entry.getKey(), entry.getValue());
            if (metaData) {
                write(base + ".cfr-map", nameMap(result.names()));
                if (modes.contains("clafer"))
                    write(base + "." + explicitExtension + "-scope", result.scopes().orElseThrow().scopeFile());
            }
        } catch (AlloyGenerator.UnsupportedModel e) {
            return unsupportedAlloy(e, files);
        } catch (IOException e) {
            return error(e.getMessage());
        }
        out.flush();
        return 0;
    }

    static String htmlDirectives(String html, String stats, boolean addGraph, String svg, String cvl) {
        String statistics = "<pre class=\"statistics\">" + HtmlGenerator.escape(stats) + "</pre>";
        html = html.replace("<!-- # STATS /-->", statistics);
        if (addGraph) {
            html = html.replace("<!-- # GRAPH /-->", svg)
                    .replace("<!-- # SUMMARY /-->", svg + statistics)
                    .replace("<!-- # CVLGRAPH /-->", cvl);
        }
        return html;
    }

    /**
     * {@code -m alloy}: the Alloy 6 code of the port of the compiler's
     * {@code AlloyLtl.hs}, for every model, static or temporal, with the
     * statistics as a comment; unsupported constructs report native diagnostics.
     */
    private int alloy(List<String> args, ToIr.Result result, ModelFiles files, ModelOptions options,
            boolean console, boolean noStats, String file) {
        boolean keepUnused = options.others().contains("-k") || options.others().contains("--keep-unused");
        String code;
        try {
            code = AlloyGenerator.generate(result.model(), result.scopes().orElseThrow().clafers(),
                    options.traceLength().orElse(10), keepUnused, false, AlloyGenerator.escapes(files.text(), files.options()));
        } catch (AlloyGenerator.UnsupportedModel e) {
            return unsupportedAlloy(e, files);
        }
        String stats = "";
        if (!noStats) {
            Syntax.Model source = ClaferParser.parse(files.text(), files.options()).model();
            stats = Statistics.of(result) + largeScopes(result, files)
                    + Warnings.of(result, source, options.skipResolver());
            out.print(stats + "\n");
            code = "/*\n" + stats + "*/\n" + code;
        }
        String base = dropExtension(file.isEmpty() ? "" : ModelFiles.localName(file));
        try {
            if (console) {
                out.print(code + "\n");
            } else {
                write(base + ".als", code);
            }
        } catch (IOException e) {
            return error(e.getMessage());
        }
        out.flush();
        return 0;
    }

    /**
     * The warnings of the compiler about the large scopes of references in
     * the Alloy output ({@code showLargeScopes} of
     * {@code largeReferenceScopes}): a reference with an unbounded
     * multiplicity to a clafer, whose scope is above 100.
     */
    static String largeScopes(ToIr.Result result, ModelFiles files) {
        Map<String, Long> scopes = result.scopes().orElseThrow().clafers();
        Map<String, String> names = new HashMap<>();
        for (Symbols.ClaferSymbol c : result.names().clafers()) {
            names.put(c.uid(), c.name());
        }
        StringBuilder out = new StringBuilder();
        largeScopes(result.model().elements(), scopes, names, files, out);
        return out.toString();
    }

    private static void largeScopes(List<Ir.Element> elements, Map<String, Long> scopes, Map<String, String> names,
            ModelFiles files, StringBuilder out) {
        for (Ir.Element e : elements) {
            if (!(e instanceof Ir.ClaferDecl c)) {
                continue;
            }
            String uid = c.name().text();
            long scope = scopes.getOrDefault(uid, 1L);
            if (c.card().isUnbounded() && c.ref().isPresent() && names.containsKey(c.ref().get().target().text())
                    && scope > 100) {
                String target = c.ref().get().target().text();
                String name = names.getOrDefault(uid, uid);
                String refText = name + " -> " + names.get(target);
                ModelFiles.Position p = files.position(c.span().line());
                out.append("Warning: ").append(p.path()).append(':').append(p.line()).append(':')
                        .append(c.span().column()).append(": the scope of ").append(refText).append(' ')
                        .append(c.card()).append(" is ").append(scope).append(", since ").append(name)
                        .append(" may point to all ").append(scopes.getOrDefault(target, 1L)).append(' ')
                        .append(names.get(target)).append(" in each of its parents. If fewer suffice, give it an")
                        .append(" upper bound, e.g., ").append(refText).append(' ').append(c.card().low())
                        .append("..10, to make the instance generation faster.\n");
            }
            largeScopes(c.elements(), scopes, names, files, out);
        }
    }

    private static void write(String path, String text) throws IOException {
        Files.writeString(Path.of(path), text, StandardCharsets.UTF_8);
    }

    private int error(String message) {
        out.print("\nError...\n" + message + "\n");
        out.flush();
        return 1;
    }

    private static String sourceName(String path) {
        if (path.equals(ModelFiles.Stdin)) return path;
        return Path.of(ModelFiles.localName(path)).getFileName().toString();
    }

    /**
     * {@code System.FilePath.dropExtension}: the path without the extension
     * of its file name.
     */
    static String dropExtension(String path) {
        int slash = path.lastIndexOf('/');
        int dot = path.lastIndexOf('.');
        return dot > slash ? path.substring(0, dot) : path;
    }

    /**
     * The spans of the values of the {@code :=} written without a clock.
     */
    private static Set<SourceSpan> clocklessValues(String text) {
        Set<SourceSpan> spans = new HashSet<>();
        ClaferParser.Result parsed = ClaferParser.parse(text);
        for (Syntax.Declaration d : parsed.model().declarations()) {
            if (d instanceof Syntax.Element e) {
                clocklessValues(e, spans);
            }
        }
        return spans;
    }

    private static void clocklessValues(Syntax.Element e, Set<SourceSpan> spans) {
        Optional<Syntax.Elements> elements = Optional.empty();
        if (e instanceof Syntax.Clafer c) {
            c.init().filter(i -> i.how() == Syntax.InitHow.Default).ifPresent(i -> spans.add(i.exp().span()));
            elements = c.elements();
        } else if (e instanceof Syntax.ClaferUse u) {
            elements = u.elements();
        }
        elements.ifPresent(es -> es.elements().forEach(x -> clocklessValues(x, spans)));
    }

    /**
     * The map of names, {@code P.cfr-map}, as {@code generateJSONnameUIDMap}
     * writes it: each clafer's fully qualified name, its least-partially
     * qualified name and its UID, sorted by the first.
     */
    static String nameMap(Names names) {
        TreeMap<String, String> byFqName = new TreeMap<>();
        for (Symbols.ClaferSymbol c : names.clafers()) {
            StringBuilder fq = new StringBuilder(c.name());
            for (Optional<Symbols.ClaferSymbol> p = c.parent(); p.isPresent(); p = p.get().parent()) {
                fq.insert(0, p.get().name() + "__");
            }
            byFqName.put("root__" + fq, c.uid());
        }
        StringBuilder sb = new StringBuilder("[");
        boolean first = true;
        for (Map.Entry<String, String> e : byFqName.entrySet()) {
            sb.append(first ? "" : ",");
            first = false;
            sb.append("{\"fqName\":").append(json(e.getKey())).append(",\"lpqName\":").append(json(e.getValue()))
                    .append(",\"uid\":").append(json(e.getValue())).append('}');
        }
        sb.append(']');
        // prettyPrintJSON: a newline after [, { and , and before ] and }
        StringBuilder pretty = new StringBuilder();
        for (char ch : sb.toString().toCharArray()) {
            switch (ch) {
                case '[', '{', ',' -> pretty.append(ch).append('\n');
                case ']', '}' -> pretty.append('\n').append(ch);
                default -> pretty.append(ch);
            }
        }
        return pretty.toString();
    }

    static String json(String s) {
        StringBuilder sb = new StringBuilder("\"");
        for (char ch : s.toCharArray()) {
            switch (ch) {
                case '"' -> sb.append("\\\"");
                case '\\' -> sb.append("\\\\");
                case '\b' -> sb.append("\\b");
                case '\f' -> sb.append("\\f");
                case '\n' -> sb.append("\\n");
                case '\r' -> sb.append("\\r");
                case '\t' -> sb.append("\\t");
                default -> {
                    if (ch < 0x20) sb.append(String.format("\\u%04x", (int) ch));
                    else sb.append(ch);
                }
            }
        }
        return sb.append('"').toString();
    }

    // ------------------------------------------------------------------
    // Forwarding
    // ------------------------------------------------------------------

    /**
     * Runs the compiler with the arguments, its output on this one's.
     */
    private int forward(List<String> args, String why) {
        return forward(args, why, Optional.empty());
    }

    private int forward(List<String> args, String why, Optional<String> stdin) {
        List<String> command = new ArrayList<>();
        command.add(executable);
        command.addAll(args);
        try {
            ProcessBuilder builder = new ProcessBuilder(command).redirectError(ProcessBuilder.Redirect.INHERIT);
            if (stdin.isEmpty()) builder.redirectInput(ProcessBuilder.Redirect.INHERIT);
            Process p = builder.start();
            if (stdin.isPresent()) Thread.startVirtualThread(() -> {
                try (var target = p.getOutputStream()) {
                    target.write(stdin.get().getBytes(StandardCharsets.UTF_8));
                } catch (IOException ignored) {
                    // The compiler may reject arguments before reading its input.
                }
            });
            p.getInputStream().transferTo(out);
            out.flush();
            return p.waitFor();
        } catch (IOException e) {
            out.print("\nError...\nThe Java frontend does not implement " + why + ", which needs the compiler "
                    + executable + ", but it cannot be run: " + e.getMessage() + "\n");
            out.flush();
            return 1;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return 1;
        }
    }

    /**
     * @return the name, the version and the build date, as the other Clafer
     * tools print them: {@code claferc v0.6.0.2026-11-26}
     */
    static String version() {
        return "claferc v" + numericVersion();
    }

    static String numericVersion() {
        java.util.Properties p = new java.util.Properties();
        try (java.io.InputStream in = ClaferCommand.class.getResourceAsStream("version.properties")) {
            p.load(in);
        } catch (java.io.IOException | NullPointerException e) {
            return "unknown";
        }
        return p.getProperty("version") + "." + p.getProperty("releasedate");
    }

    private static final String Help = """
            claferc [OPTIONS] [FILE]

            The Clafer compiler in Java: explicit models, Alloy, HTML and model diagrams.

                 --numeric-version    Print the version and build date without the tool name.
              -V --version            Print the tool name, version and build date.
              -m alloy                The Alloy 6 model, static or temporal, written to FILE.als (the
                                      default mode; unsupported constructs report a native diagnostic).
                 --wiki               Read page fragments from stdin and return versioned JSON
                                      (HTML, DOT, statistics and diagnostics), without Haskell.
              -m graph                The simplified model diagram, written to FILE.dot.
              -m cvlgraph             The CVL model diagram, written to FILE.cvl.dot.
                 --sr                 Show reference edges in simplified diagrams.
              -m html                 The source model as linked HTML, written to FILE.html.
                 --self-contained     Include the document header and stylesheet.
                 --add-comments       Preserve source comments and HTML directives.
                 --add-graph          Render GRAPH/CVLGRAPH/SUMMARY directives with Graphviz (dot).
              -m json                 The typed model, written to FILE.json; --core lowers rich constructs.
              -m clafer               The explicit model, written to FILE.des.cfr.
                 --core               The core model, written to FILE.core.cfr or FILE.json.
                 --record-provenance  With --core, source origins in explicit comments and JSON.

            Mode names are case-insensitive (e.g., -m HTML). Repeat -m to combine JSON, explicit,
            Alloy, HTML and diagram outputs.

              -a --alloy-mapping      Write Alloy traces (FILE.map) and source locations (FILE.map.json).
                 --meta-data          The name map (FILE.cfr-map), Alloy scopes (FILE.cfr-scope),
                                      and explicit scopes (FILE.des.cfr-scope or FILE.core.cfr-scope).
              -o --console-output     Print the output instead of writing it.
              -s --no-stats           Don't print the statistics.
              -c --check-duplicates   Reject duplicate declaration names.
                 --check-afm          Check attributed feature model cardinalities.
              -e --ecore2clafer       Run ecore2clafer.jar directly with Java on the input file.
              -n --nl --new-layout    Use the legacy experimental character-based layout resolver.
              -? --help[=FORMAT]      Help as html, text, all, one, def, or a wrap width; combine with commas.
              -l --no-layout          Read explicit braces; indentation does not create blocks.
              -v --validate           Validate generated outputs before writing them.
                 --tooldir=DIR        Directory containing alloy6.2.0.jar or ecore2clafer.jar.
              -f --skip-resolver      The names are the UIDs.
                 --explicit           The model is an explicit model: -f -l --ss=none.
                 --ss=none|simple     The scope strategy.
                 --tl=INT             The trace length.
                 --minint=INT, --maxint=INT, --decimal-digits=INT
                                      The ranges of the scope file.
                 --import=FILE        Compile the model with the model in FILE (a path or an http/https
                                      URL). Can be repeated. FILE may also be a URL.
                 --import-root=DIR    Allow only local imports inside DIR. Can be repeated.
                 --public-imports     Allow only URL imports from public addresses.
                 --import-base=URL    The URL from which the model's text was read.
              -i --flatten-inheritance
                                      Inline concrete specializations; preserve recursive or referenced types.
              -k --keep-unused        Keep the abstract clafers that nothing needs in the Alloy model.
                 --timeout-analysis=INT
                                      Accepted; it changes nothing.

            Known legacy modes/options are forwarded to clafer. Unknown options and unsupported Alloy
            constructs report native errors before any output artifacts are written.
            """;
}
