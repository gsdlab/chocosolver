package org.clafer.cli;


import java.io.File;
import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.Optional;
import java.util.Properties;
import joptsimple.OptionException;
import joptsimple.OptionParser;
import joptsimple.OptionSet;
import joptsimple.OptionSpec;
import org.clafer.ast.AstException;
import org.clafer.ast.analysis.AnalysisException;
import org.clafer.compiler.ClaferSearchStrategy;
import org.clafer.frontend.ToIr;
import org.clafer.javascript.JavascriptFile;

public class Main
{
    /**
     * @return the parser of the command line options
     */
    static OptionParser optionParser() {
        return new OptionParser() {
            {
                accepts( "all", "Save the instances, or the traces of a temporal model, to <model>.1.data, <model>.2.data, ... (at most -n of them), as claferIG's --all: with the scopes of the model's .cfr-scope file, if it exists, otherwise with the given global scope (default 1)." )
                    .withOptionalArg().ofType( Integer.class ).defaultsTo( 1 ).describedAs( "global scope" );
                acceptsAll(java.util.List.of("alloysolution", "alloy-solution"),
                        "Import a saved Alloy XML solution using --file model.cfr, without solving.")
                    .withRequiredArg().ofType(File.class).describedAs("Alloy XML file");
                accepts( "addtypes", "Add the super clafer of each clafer to the prettified output (the default output always has them)." );
                accepts("backend", "Solver: auto (Choco-solver for static, Z3 for real/double/bitvector, Alloy for temporal), choco, alloy, or z3.")
                    .withRequiredArg().defaultsTo("auto").describedAs("auto|choco|alloy|z3");
                accepts( "dataFile", "Text file to store time (in seconds) to find each instance.").withRequiredArg()
                        .ofType( File.class ).describedAs("text file");
                accepts( "decimal-digits", "Specify the number of fractional digits of decimals (overrides the model's)." )
                    .withRequiredArg().ofType( Integer.class );
                accepts( "diff", "In the REPL, show each next instance, or state of a trace, as its changes from the previous one ('d' toggles it), as claferIG's --diff." );
                accepts( "dot", "Show the solutions as Graphviz graphs, and save them to <model>.<n>.dot with --all, as claferIG's --dot." );
                acceptsAll(java.util.List.of("i", "flatten-inheritance"), "Expand safe inheritance using the Java compiler.");
                acceptsAll(java.util.List.of("l", "no-layout"), "Ignore indentation and use explicit braces.");
                acceptsAll(java.util.List.of("c", "check-duplicates"), "Require unique declaration names, including imports.");
                acceptsAll(java.util.List.of("f", "skip-resolver"), "Treat declaration names as UIDs; require unique names without apostrophes.");
                acceptsAll(java.util.List.of("ss", "scope-strategy"), "Compiler scope analysis: none or simple; overrides file options.")
                        .withRequiredArg().describedAs("none|simple");
                accepts("exit-code", "With -v, exit with 2 if any assertion fails or is undefined, 3 if inconclusive (k-induction), or 0 if all hold. With --z3-check-feasibility, exit with 0 if feasible (HAS_RUN), 2 if proved empty (NO_RUN), or 3 if inconclusive (UNKNOWN).");
                accepts( "explicit", "The .cfr model is an explicit model (as 'clafer -m clafer' prints it): read it directly, without the Clafer compiler. A model whose first line is '//# OPTIONS --explicit' is one without this option." );
                accepts( "haskell-frontend", "Retired: remove this option to compile .cfr with Java." );
                accepts( "import-root", "Allow only local imports inside DIR (repeatable), as clafer's --import-root." )
                    .withRequiredArg().describedAs( "DIR" );
                accepts( "public-imports", "Allow only URL imports from public addresses, as clafer's --public-imports." );
                accepts( "import-base", "The URL from which the model's text was read, as clafer's --import-base." )
                    .withRequiredArg().describedAs( "URL" );
                accepts( "file", "Input file in .cfr or .js format" ).withRequiredArg().ofType( File.class )
                    .describedAs( "Clafer model file (.cfr), explicit or not, or Clafer Javascript file (.js)." );
                accepts( "help", "Show help.").forHelp();
                accepts( "import", "Compile the .cfr model together with the given Clafer file or URL, relative to the current directory (repeatable); a model also imports files with --import in its //# OPTIONS directive." )
                    .withRequiredArg().describedAs( "Clafer file or URL" );
                acceptsAll( java.util.List.of( "json", "j" ), "Show the solutions as JSON, one line for each, and save them so with --all, as claferIG's --json (which implies --useuids)." );
                acceptsAll(java.util.List.of("b", "bitwidth"), "Alloy integer bitwidth (4..30, default 4); raised when literals or scopes require it.")
                    .withRequiredArg().ofType(Integer.class);
                accepts( "maxint", "Specify maximum integer value." ).withRequiredArg().ofType( Integer.class );
                accepts( "minint", "Specify minimum integer value." ).withRequiredArg().ofType( Integer.class );
                accepts( "moo", "Run in multi-objective optimization mode." );
                accepts( "n", "Specify the maximum number of instances." ).withRequiredArg().ofType( Integer.class );
                accepts( "noprint", "Don't print the instances to the console or a file");
                accepts( "output", "Output instances to the given file." ).withRequiredArg().ofType( File.class ).describedAs( "text file" );
                accepts( "prettify", "Use simple and pretty output format (not formal)." );
                accepts( "repl", "Run in REPL (interactive) mode." );
                accepts( "scope", "Override the default global scope value." ).withRequiredArg().ofType( Integer.class );
                accepts( "scope-file", "Read the scopes of clafers from the given .cfr-scope file (by default, from the model's .cfr-scope file, e.g., model.cfr-scope, if it exists)." ).withRequiredArg().ofType( File.class ).describedAs( "scope file" );
                accepts( "savedir", "The directory under which --all saves the solutions, as claferIG's --savedir." )
                    .withRequiredArg().describedAs( "DIR" );
                accepts( "search", "PreferSmallerInstances/PreferLargerInstances/Random" ).withRequiredArg().ofType( ClaferSearchStrategy.class );
                accepts( "time", "Time how long it takes to find all instances (and print if it is turned on");
                accepts("tl", "Maximum trace length for Alloy temporal models or --backend z3.").withRequiredArg().ofType(Integer.class);
                accepts("timeout", "Z3 timeout per solver check, in milliseconds (default: unlimited for bounded solving, 10000 for optimization, k-induction, and unbounded feasibility; 0 uses defaults).")
                    .withRequiredArg().ofType(Integer.class);
                accepts("z3-max-slots", "Maximum Z3 candidate slots (default 10000); raise this or lower scopes for larger models.")
                    .withRequiredArg().ofType(Integer.class);
                accepts("z3-enumerate-all", "Explicitly allow exhaustive Z3 enumeration, even when primitive domains may be infinite.");
                accepts("z3-improvement-limit", "Maximum guided Pareto improvements before reporting inconclusive (default 256).")
                    .withRequiredArg().ofType(Integer.class);
                accepts("z3-temporal-objectives", "Explicit temporal objective policy: initial or worst.").withRequiredArg();
                accepts("z3-encoding-timeout", "Cooperative Z3 encoding timeout in milliseconds (under --z3-k-induction, total encoding/checking budget that preserves decided results). Does not interrupt an active solver query; use --timeout for each query (default: unlimited).")
                    .withRequiredArg().ofType(Integer.class);
                accepts("z3-k-induction", "Check temporal assertions via unbounded k-induction up to depth MAX_K (default 20; requires --backend z3 and -v).")
                    .withOptionalArg().ofType(Integer.class).defaultsTo(20).describedAs("MAX_K");
                accepts("z3-check-feasibility", "Check unbounded temporal model feasibility (whether an infinite trace exists) up to depth MAX_K without checking assertions (default 20; requires --backend z3).")
                    .withOptionalArg().ofType(Integer.class).defaultsTo(20).describedAs("MAX_K");
                acceptsAll( java.util.List.of( "useuids", "u" ), "Show qualified instance names throughout the tree (e.g., Car__name); JSON includes declarationUid." );
                accepts( "v", "Run in validation mode; checks all assertions." );
                accepts( "version", "Display the tool version" );
            }
        };
    }

    /**
     * Reports a wrong command line, e.g., an unknown option, without a stack trace, and exits with 1.
     */
    private static void usageError(String message) {
        System.err.println("clafersg: " + message);
        System.err.println("Run clafersg --help to see the options.");
        System.exit(1);
    }

    public static void main(String[] args) throws Exception {
        if (!StandardCharsets.UTF_8.equals(System.out.charset())) {
            System.setOut(new PrintStream(new FileOutputStream(FileDescriptor.out), true, StandardCharsets.UTF_8));
        }
        if (!StandardCharsets.UTF_8.equals(System.err.charset())) {
            System.setErr(new PrintStream(new FileOutputStream(FileDescriptor.err), true, StandardCharsets.UTF_8));
        }
        try {
            run(args);
        } catch (AstException | AnalysisException e) {
            String message = e.getMessage();
            System.err.println("clafersg: " + (message == null || message.isBlank()
                    ? "Choco-solver could not compile this model." : message));
            System.exit(1);
        }
    }

    private static void run(String[] args) throws Exception {
        OptionParser parser = optionParser();
        OptionSet options;
        try {
            options = parser.parse(args);
            // jopt-simple converts the values only when they are read, e.g., "-n abc"
            for (OptionSpec<?> spec : options.specs())
                options.valuesOf(spec);
        } catch (OptionException e) { // unknown option, missing or wrong argument
            usageError(e.getMessage());
            return;
        }

        if (options.has("version")) {
            Properties configFile = new Properties();
            try {
                configFile.load(Main.class.getClassLoader().getResourceAsStream("version.properties"));
                String name = configFile.getProperty("name");
                String releaseDate = configFile.getProperty("releasedate");
                String version = configFile.getProperty("version");
                System.out.println(name + " v" + version + "." + releaseDate);
            } catch (IOException e) {
                e.printStackTrace();
            }
            return;
        }
        if (options.has("help")) {
            parser.printHelpOn(System.out);
            return;
        }
        if (options.has("haskell-frontend")) {
            usageError(Frontend.LegacyFrontendMessage);
            return;
        }
        if (!options.has( "file" )) {
            usageError("use --file to provide the input file");
            return;
        }

        File inputFile = (File) options.valueOf("file");

        if (!inputFile.exists()) {
            usageError("the input file does not exist: " + inputFile.getPath());
            return;
        }

        try {
            CompilerOptions.validate(inputFile, options);
        } catch (Exception e) {
            usageError(e.getMessage());
            return;
        }

        if (options.has("alloysolution")) {
            try {
                AlloyImport.run(inputFile, options);
            } catch (Exception e) {
                System.err.println("clafersg: " + e.getMessage());
                System.exit(1);
            }
            return;
        }

        String backend = (String) options.valueOf("backend");
        if (!java.util.Set.of("auto", "choco", "alloy", "z3").contains(backend)) {
            usageError("unknown backend " + backend + "; choose auto, choco, alloy, or z3");
            return;
        }
        boolean autoZ3Numeric = backend.equals("auto") && Z3Cli.numericHint(inputFile, options);
        boolean autoZ3BitVec = backend.equals("auto") && !autoZ3Numeric && Z3Cli.bitVecHint(inputFile, options);
        boolean autoZ3 = autoZ3Numeric || autoZ3BitVec;
        if (autoZ3) {
            backend = "z3";
        }
        if (!backend.equals("z3") && (options.has("timeout") || options.has("z3-improvement-limit")
                || options.has("z3-temporal-objectives") || options.has("z3-encoding-timeout")
                || options.has("z3-max-slots") || options.has("z3-enumerate-all")
                || options.has("z3-k-induction") || options.has("z3-check-feasibility"))) {
            usageError("--timeout and --z3-* options require the Z3 backend");
            return;
        }
        if (options.has("exit-code") && !options.has("v") && !options.has("z3-check-feasibility")) {
            usageError("--exit-code requires -v (assertion validation) or --z3-check-feasibility");
            return;
        }
        if (options.has("z3-check-feasibility")) {
            if (options.has("v") || options.has("all") || options.has("repl") || options.has("moo")
                    || options.has("z3-k-induction")) {
                usageError("--z3-check-feasibility cannot be combined with -v, --all, --repl, --moo, or --z3-k-induction");
                return;
            }
            if ((Integer) options.valueOf("z3-check-feasibility") < 1) {
                usageError("--z3-check-feasibility depth must be positive");
                return;
            }
        }
        if (options.has("z3-k-induction") && !options.has("v")) {
            usageError("--z3-k-induction requires -v (assertion validation)");
            return;
        }
        Optional<ToIr.Result> temporal = backend.equals("auto") || backend.equals("choco")
                ? Temporal.read(inputFile, options) : Optional.empty();
        boolean alloySelected = backend.equals("alloy") || backend.equals("auto") && temporal.isPresent();
        boolean autoAlloy = backend.equals("auto") && temporal.isPresent();
        if (options.has("bitwidth")) {
            if (!alloySelected) {
                usageError("--bitwidth requires the Alloy backend; select --backend alloy for static models");
                return;
            }
            int bitwidth = (int) options.valueOf("bitwidth");
            if (bitwidth < 4 || bitwidth > 30) {
                usageError("--bitwidth must be between 4 and 30");
                return;
            }
        }
        if (options.has("tl")) {
            if (!alloySelected && !backend.equals("z3")) {
                usageError("--tl requires an Alloy temporal model or --backend z3");
                return;
            }
            if (!backend.equals("z3") && (int) options.valueOf("tl") < 1) {
                usageError("--tl must be positive");
                return;
            }
        }
        if (backend.equals("z3") || backend.equals("alloy")) {
            int validationStatus = 0;
            try (PrintStream output = options.has("output") ? new PrintStream((File) options.valueOf("output")) : null) {
                PrintStream destination = output == null ? System.out : output;
                if (backend.equals("z3")) {
                    if (autoZ3BitVec) {
                        System.out.println("Solving with Z3 (the model has bitvector values)...");
                    } else if (autoZ3Numeric) {
                        System.out.println("Solving with Z3 (the static model has real or double values)...");
                    }
                    validationStatus = Z3Cli.run(inputFile, options, destination);
                } else validationStatus = Temporal.runSelected(inputFile, options, destination);
            } catch (Exception e) {
                System.err.println("clafersg: " + e.getMessage());
                System.exit(1);
            }
            if (options.has("exit-code") && validationStatus != 0) System.exit(validationStatus);
            return;
        }
        if (backend.equals("choco") && temporal.isPresent()) {
            usageError("Choco-solver does not solve temporal models; use --backend auto or alloy, or --backend z3");
            return;
        }

        // auto names the backend it chooses, as it does for Z3 above
        if (autoAlloy)
            System.out.println("Solving with Alloy (the model is temporal)...");
        else if (backend.equals("auto"))
            System.out.println("Solving with Choco-solver (the static model has no real or double values)...");

        String fileName = inputFile.toString();
        // a .cfr file that is not an explicit model is compiled first, by the Java frontend
        boolean explicit = Utils.isExplicitModel(inputFile, options);
        // the REPL of a temporal model says it, as claferIG's
        if (fileName.endsWith(".cfr") && !explicit && !(temporal.isPresent() && options.has("repl")))
            System.out.println("Compiling the Clafer model...");

        PrintStream outStream = System.out;

        if (options.has("output"))
        {
            File outputFile = (File) options.valueOf("output");
            outStream = new PrintStream(outputFile);
        }

        if (!inputFile.exists())
        {
            throw new Exception("File does not exist: " + inputFile.getPath());
        }

        if (temporal.isPresent()) {
            int validationStatus = 0;
            try {
                if (options.has("v"))
                    validationStatus = Temporal.runSelected(inputFile, options, outStream);
                else if (options.has("all"))
                    All.runTemporal(inputFile, temporal.get(), options);
                else if (options.has("repl"))
                    Temporal.runREPL(inputFile, temporal.get(), options);
                else
                    Temporal.runNormal(inputFile, temporal.get(), options, outStream);
            } catch (Exception e) {
                System.err.println("clafersg: " + e.getMessage());
                System.exit(1);
            } finally {
                if (outStream != System.out) outStream.close();
            }
            if (options.has("exit-code") && validationStatus != 0) System.exit(validationStatus);
            return;
        }

        // run the different modes
        JavascriptFile javascriptFile = null;
        try {
            if (options.has( "v"))
                System.out.println("=========== Parsing+Typechecking " + fileName + "  =============");
            javascriptFile = Utils.readModel(inputFile, options);
        }
        catch(Frontend.ModelException e) {
            // the errors of a .cfr model, with their positions
            System.out.println(e.getMessage());
            if (Z3Cli.numericHint(inputFile, options))
                System.out.println("For static models with real or double values, use --backend z3.");
            else if (Z3Cli.bitVecHint(inputFile, options))
                System.out.println("For models with bitvector values, use --backend z3.");
            System.exit(1);
            return;
        }
        catch(IllegalArgumentException e) {
            if (!explicit)
                throw e;
            // the errors of an explicit model, with their positions
            System.out.println(e.getMessage());
            if (Z3Cli.numericHint(inputFile, options))
                System.out.println("For static models with real or double values, use --backend z3.");
            else if (Z3Cli.bitVecHint(inputFile, options))
                System.out.println("For models with bitvector values, use --backend z3.");
            System.exit(1);
            return;
        }
        catch(AstException | AnalysisException e) {
            throw e; // Report known compiler diagnostics at the CLI boundary.
        }
        catch(Exception e) {
            System.out.println("Unhandled compilation error occured. Please report this problem.");
            System.out.println(e.getMessage());
            System.exit(1);
            return;
        }

        // A backend switch must not discard an already-started interactive session.
        boolean[] fallbackAllowed = {backend.equals("auto") && fileName.endsWith(".cfr")
                && !options.has("haskell-frontend") && !javascriptFile.hasChocoEscapes()};
        int validationStatus = 0;
        try {
            if (options.has("v"))
                validationStatus = Validate.runValidateStatus(inputFile, javascriptFile, options, outStream);
            else if (options.has("all"))
                All.runStatic(inputFile, javascriptFile, options);
            else if (options.has("repl"))
                REPL.runREPL(inputFile, javascriptFile, options, () -> fallbackAllowed[0] = false);
            else
                Normal.runNormal(inputFile, javascriptFile, options, outStream);
        } catch (org.clafer.common.IntegerRangeException e) {
            System.err.println(e.getMessage());
            if (fallbackAllowed[0]) {
                System.err.println("clafersg: Falling back to Z3 for these integer bounds.");
                try {
                    validationStatus = Z3Cli.runFallback(inputFile, options, outStream);
                    if (outStream != System.out) outStream.close();
                    if (options.has("exit-code") && validationStatus != 0) System.exit(validationStatus);
                    return;
                } catch (Exception fallback) {
                    System.err.println("clafersg: " + fallback.getMessage());
                }
            }
            if (outStream != System.out) outStream.close();
            System.exit(1);
        }
        if (outStream != System.out) outStream.close();
        if (options.has("exit-code") && validationStatus != 0) System.exit(validationStatus);
    }
}
