package org.clafer.cli;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 * The command line: what chocosolver prints and its exit code. Main exits with System.exit, so
 * each test runs it in a JVM of its own, as a user or a script (Clafer's make test, clafer -v)
 * runs it.
 *
 * @author Michał Antkiewicz
 */
public class MainTest {

    private static final String MODEL
            = "defaultScope(1);\n"
            + "intRange(-8, 7);\n"
            + "stringLength(16);\n"
            + "\n"
            + "age = Clafer(\"age\").withCard(1, 1);\n"
            + "age.refTo(Int);\n"
            + "age.addConstraint(equal(joinRef($this()), constant(10)));\n"
            + "\n"
            + "assert(greaterThanEqual(joinRef(global(age)), constant(0)));\n";

    private record Run(int exitCode, String output) {
        Run {
            output = output.replace("\r\n", "\n");
        }
    }

    // runs chocosolver with the arguments in a new JVM, with the classpath of the tests
    private static Run chocosolver(String... args) throws IOException, InterruptedException {
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "-cp", System.getProperty("java.class.path"),
                Main.class.getName()));
        command.addAll(List.of(args));
        Process process = new ProcessBuilder(command).redirectErrorStream(true).start();
        String output = new String(process.getInputStream().readAllBytes());
        assertTrue("chocosolver did not end", process.waitFor(60, TimeUnit.SECONDS));
        return new Run(process.exitValue(), output);
    }

    // runs chocosolver with a stub clafer, alone on the path: it records its arguments in the file
    // calls next to it and, with js, writes the model's .js file and exits with 0, otherwise 1
    private static Run chocosolverWithStub(Path stubDir, String js, String... args)
            throws IOException, InterruptedException {
        boolean windows = File.separatorChar == '\\';
        Path stub = stubDir.resolve(windows ? "clafer.cmd" : "clafer");
        Path stubJs = stubDir.resolve("stub.js");
        if (js == null) {
            Files.deleteIfExists(stubJs);
        } else {
            Files.writeString(stubJs, js);
        }
        Files.writeString(stub, windows ? "@echo off\r\n"
                + "echo %*>>\"%~dp0calls\"\r\n"
                + ":last\r\n"
                + "if \"%~1\"==\"\" goto compile\r\n"
                + "set \"model=%~1\"\r\nshift\r\ngoto last\r\n"
                + ":compile\r\n"
                + "if not exist \"%~dp0stub.js\" goto failure\r\n"
                + "copy /y \"%~dp0stub.js\" \"%model:~0,-4%.js\" >nul\r\nexit /b 0\r\n"
                + ":failure\r\necho stub: the model has errors\r\nexit /b 1\r\n"
                : "#!/bin/bash\n"
                + "echo \"$@\" >> \"${0%/*}/calls\"\n"
                + "f=\"${@: -1}\"\n"
                + "if [ -n \"$STUB_JS\" ]; then printf '%s' \"$STUB_JS\" > \"${f%.cfr}.js\"; exit 0; fi\n"
                + "echo 'stub: the model has errors'; exit 1\n");
        stub.toFile().setExecutable(true);
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "-cp", System.getProperty("java.class.path"),
                Main.class.getName()));
        if (windows) {
            command.add(1, "-Dclafer.executable=" + stub);
        }
        command.addAll(List.of(args));
        ProcessBuilder builder = new ProcessBuilder(command).redirectErrorStream(true);
        builder.environment().put("PATH", stubDir.toString());
        if (js != null)
            builder.environment().put("STUB_JS", js);
        Process process = builder.start();
        String output = new String(process.getInputStream().readAllBytes());
        assertTrue("chocosolver did not end", process.waitFor(60, TimeUnit.SECONDS));
        return new Run(process.exitValue(), output);
    }

    // runs chocosolver with the arguments in a new JVM, with the input on its standard input
    private static Run chocosolverWithInput(String input, String... args) throws IOException, InterruptedException {
        return chocosolverWithInput(null, input, args);
    }

    // ... in the given working directory, e.g., where the REPL saves its files
    private static Run chocosolverWithInput(Path dir, String input, String... args)
            throws IOException, InterruptedException {
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"),
                Main.class.getName()));
        command.addAll(List.of(args));
        Process process = new ProcessBuilder(command).directory(dir == null ? null : dir.toFile())
                .redirectErrorStream(true).start();
        try (var in = process.getOutputStream()) {
            in.write(input.getBytes());
        }
        String output = new String(process.getInputStream().readAllBytes());
        assertTrue("chocosolver did not end", process.waitFor(60, TimeUnit.SECONDS));
        return new Run(process.exitValue(), output);
    }

    private static String calls(Path stubDir) throws IOException {
        Path calls = stubDir.resolve("calls");
        return Files.exists(calls) ? Files.readString(calls).replace("\r\n", "\n") : "";
    }

    private static File cfr(Path dir, String name, String text) throws IOException {
        Path file = dir.resolve(name);
        Files.writeString(file, text);
        return file.toFile();
    }

    private static File model(String text) throws IOException {
        File file = Files.createTempFile("model", ".js").toFile();
        file.deleteOnExit();
        Files.writeString(file.toPath(), text);
        return file;
    }

    // a wrong command line is one line and a pointer to --help, not a Java stack trace
    private static void assertUsageError(Run run, String message) {
        assertEquals(run.output(), 1, run.exitCode());
        assertTrue(run.output(), run.output().startsWith("clafersg: " + message + "\n"));
        assertTrue(run.output(), run.output().contains("Run clafersg --help to see the options."));
        assertFalse(run.output(), run.output().contains("Exception"));
        assertFalse(run.output(), run.output().contains("\tat "));
    }

    @Test
    public void testModel() throws Exception {
        Run run = chocosolver("--file", model(MODEL).getPath(), "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("age"));
    }

    // 28 bubbles map one-to-one onto 28 products: up to symmetry, there is one instance
    private static final String BUBBLES
            = "scope({$Bubble:28, $Product:28, $bubbles:28, $prod:28, $prods:28});\n"
            + "defaultScope(1);\n"
            + "stringLength(16);\n"
            + "\n"
            + "$Product = Abstract(\"Product\");\n"
            + "$Bubble = Abstract(\"Bubble\");\n"
            + "$prod = $Bubble.addChild(\"prod\").withCard(1, 1);\n"
            + "$prods = Clafer(\"prods\").withCard(28, 28);\n"
            + "$bubbles = Clafer(\"bubbles\").withCard(28, 28);\n"
            + "$prods.extending($Product);\n"
            + "$bubbles.extending($Bubble);\n"
            + "$prod.refToUnique($Product);\n"
            + "Constraint(all([disjDecl([$_b1 = local(\"b1\"), $_b2 = local(\"b2\")], global($Bubble))], "
            + "notEqual(joinRef(join($_b1, $prod)), joinRef(join($_b2, $prod)))));\n";

    // After the n-th instance, -n n searched for one more and dropped it: proving that the
    // bubbles have no second instance takes much longer than finding the first, so -n 1 printed
    // the instance and then did not end (gsdlab/chocosolver#46).
    @Test(timeout = 60000)
    public void testNInstancesStopsSearching() throws Exception {
        Run run = chocosolver("--file", model(BUBBLES).getPath(), "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("--- Instance 1 End ---"));
        assertTrue(run.output(), run.output().contains("Generated 1 instance(s) within the scope"));
    }

    // jopt-simple's OptionException ended in a stack trace
    @Test
    public void testUnknownOption() throws Exception {
        assertUsageError(chocosolver("--bogus"), "bogus is not a recognized option");
    }

    @Test
    public void testMissingArgument() throws Exception {
        assertUsageError(chocosolver("--file"), "Option file requires an argument");
    }

    // jopt-simple converts a value only when it is read: -n abc failed after the model was solved
    @Test
    public void testWrongArgument() throws Exception {
        Run run = chocosolver("--file", model(MODEL).getPath(), "-n", "abc");
        assertUsageError(run, "Cannot parse argument 'abc' of option n");
        assertFalse(run.output(), run.output().contains("age"));
    }

    @Test
    public void testNoFile() throws Exception {
        assertUsageError(chocosolver("-n", "1"), "use --file to provide the input file");
    }

    @Test
    public void testMissingFile() throws Exception {
        assertUsageError(chocosolver("--file", "missing.js"), "the input file does not exist: missing.js");
    }

    // a model that cannot be read exited with 0 after "Unhandled compilation error occured", also
    // with -v, so clafer -v and Clafer's make test missed it
    @Test
    public void testUnreadableModel() throws Exception {
        File file = model("age = Clafer(\"age\".withCard(1, 1);\n");
        Run run = chocosolver("--file", file.getPath());
        assertEquals(run.output(), 1, run.exitCode());
        assertTrue(run.output(), run.output().contains("Unhandled compilation error occured"));
    }

    @Test
    public void testUnreadableModelValidation() throws Exception {
        File file = model("age = Clafer(\"age\".withCard(1, 1);\n");
        Run run = chocosolver("--file", file.getPath(), "-v");
        assertEquals(run.output(), 1, run.exitCode());
        assertTrue(run.output(), run.output().contains("Unhandled compilation error occured"));
    }

    // a .cfr model is read by the Java frontend: the compiler is not run, and no .js is written
    @Test
    public void testJavaFrontend() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  b ?\n[some A.b]\n");
        Run run = chocosolverWithStub(dir, null, "--file", model.getPath(), "-n", "2");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().startsWith(
                "Solving with Choco-solver (the static model has no real or double values)...\nCompiling the Clafer model...\n"));
        assertTrue(run.output(), run.output().contains("A \n  b \n"));
        assertTrue(run.output(), run.output().contains("Generated 1 instance(s) within the scope"));
        assertEquals("", calls(dir));
        assertFalse(new File(dir.toFile(), "model.js").exists());
    }

    // Java errors retain their positions without consulting the legacy compiler.
    @Test
    public void testJavaFrontendErrors() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  b -> integer\n[b = c]\n");
        Run run = chocosolverWithStub(dir, null, "--file", model.getPath());
        assertEquals(run.output(), 1, run.exitCode());
        assertTrue(run.output(), run.output().contains(model.getPath() + ":3:6: Name resolver: 'c' not found"));
        assertFalse(run.output(), run.output().contains("stub"));
        assertEquals("", calls(dir));
        assertFalse(Files.exists(dir.resolve("model.js")));
    }

    // a temporal model: the Java frontend's message at its temporal construct
    // a temporal model: its traces, which Alloy finds
    @Test
    public void testTemporalModel() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "//# OPTIONS --tl=3\nA ?\n[always some A]\n");
        Run run = chocosolverWithStub(dir, null, "--file", model.getPath(), "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("=== Trace 1 Begin ===\n\n--- State 0 ---\nA$1\n"));
        assertTrue(run.output(), run.output().contains("Generated 1 trace(s)"));
        assertEquals(run.output(), "", calls(dir));
    }

    // a chosen backend is not announced: only auto says which backend it chose
    @Test
    public void testChosenBackendNotAnnounced() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  b ?\n");
        Run run = chocosolverWithStub(dir, null, "--file", model.getPath(), "--backend", "choco", "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertFalse(run.output(), run.output().contains("Solving with"));
        File temporal = cfr(dir, "temporal.cfr", "//# OPTIONS --tl=3\nA ?\n[always some A]\n");
        run = chocosolverWithStub(dir, null, "--file", temporal.getPath(), "--backend", "alloy", "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertFalse(run.output(), run.output().contains("Solving with"));
        run = chocosolverWithStub(dir, null, "--file", temporal.getPath(), "-n", "1");
        assertTrue(run.output(), run.output().startsWith("Solving with Alloy (the model is temporal)...\n"));
    }

    // the REPL of a temporal model: claferIG's, with Alloy
    @Test
    public void testTemporalRepl() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "//# OPTIONS --tl=3\nA ?\n[always some A]\n");
        Run run = chocosolverWithInput("n\nscope\nfork 1\nx A\nq\n", "--file", model.getPath(), "--repl");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().startsWith("Solving with Alloy (the model is temporal)...\n"
                + "Compiling the Clafer model...\n"
                + "Type 'h' for the list of available REPL commands\n\n=== Trace 1 Begin ===\n"));
        assertTrue(run.output(), run.output().contains("Alloy> Global scope = 1\n  A scope = 1\n"));
        assertTrue(run.output(), run.output().contains("No other trace has the states of the last trace before"
                + " state 1."));
        assertTrue(run.output(), run.output().contains("The command 'x' is for static models, which Choco-solver solves."));
    }

    // the REPL of a static model: clafersg's, with the views of the loop
    @Test
    public void testStaticRepl() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  b -> integer\n  [b > 2]\n");
        Run run = chocosolverWithInput("minimize b\nd\nn\nf b\ntl 3\nfoo\nq\n", "--file", model.getPath(),
                "--repl");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("Type 'help' for the list of available REPL commands\n\n"
                + "=== Instance 1 Begin ===\n\n"));
        // minimi'z'e, also by its name
        assertTrue(run.output(), run.output().matches("(?s).*Minimize: minimize b\n\n=== Instance 2 Begin ===\n\n"
                + "A \n  b -> int = 3 \n.*"));
        assertTrue(run.output(), run.output().contains("Each next instance or state is shown as its changes"));
        assertTrue(run.output(), run.output().contains("The command 'tl' is for temporal models, which Alloy"
                + " solves."));
        assertTrue(run.output(), run.output().contains("Unhandled command: foo"));
    }

    @Test
    public void testStaticReplPrettifyToggleUsesSharedNames() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  x -> integer\n  [ x >= 1 && x <= 3 ]\n");
        Run run = chocosolverWithInput("p\nn\np\nn\nq\n", "--file", model.getPath(), "--repl");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().matches("(?s).*=== Instance 1 Begin ===\n\nA \n  x -> int = [123] \n.*"));
        assertTrue(run.output(), run.output().matches("(?s).*=== Instance 2 Begin ===\n\nA\n  x -> [123]\n.*"));
        assertTrue(run.output(), run.output().matches("(?s).*=== Instance 3 Begin ===\n\nA \n  x -> int = [123] \n.*"));
    }

    // --diff: the REPL shows each next instance as its changes, and its graph too
    @Test
    public void testStaticReplDiff() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  xor B\n    C\n    D\n");
        Run run = chocosolverWithInput(dir, "n\ndot\nq\n", "--file", model.getPath(), "--repl", "--prettify", "--diff");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("=== Instance 1 Begin ===\n\n+ A\n"));
        assertTrue(run.output(), run.output().matches("(?s).*=== Instance 2 Begin ===\n\n-     [CD]\n\\+     [CD]\n.*"));
        String dot = Files.readString(dir.resolve("model.cfr.2.dot"));
        assertTrue(dot, dot.matches("(?s).*instance \\[label=\"-     [CD]\\\\l\\+     [CD]\\\\l\"\\];.*"));
    }

    // a temporal model's REPL takes --diff, --scope and --maxint, as a static model's
    @Test
    public void testTemporalReplOptions() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "//# OPTIONS --tl=3\nA *\n[always some A]\n");
        Run run = chocosolverWithInput("c\nq\n", "--file", model.getPath(), "--repl", "--diff", "--scope=3",
                "--maxint=127");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("--- State 0 ---\n+ A"));
        assertTrue(run.output(), run.output().contains("Integer range = -128..127 (bitwidth = 8)\nGlobal scope  = 3\n"));
    }

    // check in the REPL of a static model: each assertion on its own, with a counterexample of each that
    // fails, as the Alloy backend's check (claferIG's) prints them
    @Test
    public void testStaticReplCheck() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  B ?\n\nassert [ A.B ]\nassert [ some A ]\n");
        Run run = chocosolverWithInput(dir, "check\ncheck 5\ncheck 1\nq\n", "--file", "model.cfr", "--repl");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("Choco> Counterexample of: A.B (model.cfr:4:10)\n\n"
                + "=== Instance 2 Begin ===\n\nA \n\n--- Instance 2 End ---\n\n"
                + "No counterexample: some A (model.cfr:5:10)\n"
                + "2 assertion(s) checked within the scopes: 1 with a counterexample.\n"));
        assertTrue(run.output(), run.output().contains("Choco> No counterexample: some A (model.cfr:5:10)\n"
                + "1 assertion(s) checked within the scopes: 0 with a counterexample.\n"));
        assertTrue(run.output(), run.output().contains("The model has no assertion on line 1."));
    }

    // --useuids and --json, as claferIG's: the instances by the UIDs of their clafers, and as JSON
    @Test
    public void testStaticUseUidsAndJson() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "abstract P\n  name ?\nY : P\nA\n  name\n  r -> P\n  b -> integer\n"
                + "  [b = 3]\n  [no Y.name]\n");
        Run run = chocosolverWithInput("", "--file", model.getPath(), "--useuids", "--addtypes", "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("=== Instance 1 Begin ===\n\nY : P\nA\n  A__name\n"
                + "  r -> Y\n  b -> 3\n\n--- Instance 1 End ---\n"));
        run = chocosolverWithInput("", "--file", model.getPath(), "--json", "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("Instantiating...\n"
                + "{\"formatVersion\":2,\"elements\":[{\"ident\":\"Y\",\"uid\":\"Y\",\"declarationUid\":\"Y\",\"super\":\"P\",\"cardMin\":1,\"cardMax\":1,"
                + "\"elements\":[]},{\"ident\":\"A\",\"uid\":\"A\",\"declarationUid\":\"A\",\"cardMin\":1,\"cardMax\":1,\"elements\":["
                + "{\"ident\":\"name\",\"uid\":\"A__name\",\"declarationUid\":\"A__name\",\"cardMin\":1,\"cardMax\":1,\"elements\":[]},"
                + "{\"ident\":\"r\",\"uid\":\"r\",\"declarationUid\":\"r\",\"reference\":\"P\",\"cardMin\":1,\"cardMax\":1,\"value\":\"Y\","
                + "\"elements\":[]},"
                + "{\"ident\":\"b\",\"uid\":\"b\",\"declarationUid\":\"b\",\"reference\":\"integer\",\"cardMin\":1,\"cardMax\":1,\"value\":3,"
                + "\"elements\":[]}]}]}\nGenerated 1 instance(s) within the scope\n"));
    }

    // --all, as claferIG's: the instances saved to model.cfr.1.data, ..., at most -n of them, with the
    // global scope of --all when the model has no .cfr-scope file; as JSON with --json, under --savedir
    @Test
    public void testStaticAll() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n  B *\n  [#B <= 2]\n");
        Run run = chocosolverWithInput("", "--file", model.getPath(), "--all=2", "-n", "2");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("Using the provided global scope as a `.cfr-scope` file"
                + " does not exist. Use the command `saveScopes` to create one.\n"));
        assertTrue(Files.exists(dir.resolve("model.cfr.1.data")));
        assertTrue(Files.exists(dir.resolve("model.cfr.2.data")));
        assertFalse(Files.exists(dir.resolve("model.cfr.3.data")));
        // without -n, all the instances: the compiler's scope of B, 1, as claferIG's
        run = chocosolverWithInput("", "--file", model.getPath(), "--all=2");
        assertEquals(run.output(), 0, run.exitCode());
        assertEquals("A\n", Files.readString(dir.resolve("model.cfr.1.data")));
        assertEquals("A\n  B$1\n", Files.readString(dir.resolve("model.cfr.2.data")));
        assertFalse(Files.exists(dir.resolve("model.cfr.3.data")));
        // the model's path as given, under --savedir, as claferIG's
        run = chocosolverWithInput(dir, "", "--file", "model.cfr", "--all", "-n", "1", "--json", "--savedir",
                "saved");
        assertEquals(run.output(), 0, run.exitCode());
        String json = Files.readString(dir.resolve("saved").resolve("model.cfr.1.data"));
        assertTrue(json, json.startsWith("{\"formatVersion\":2,\"elements\":[{\"ident\":\"A\",\"uid\":\"A\""));
    }

    // the traces of a temporal model with --all, --json and --useuids, as claferIG saves them
    @Test
    public void testTemporalAll() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "//# OPTIONS --tl=2\nA ?\n[initially A]\n[X !A]\n");
        Run run = chocosolverWithInput("", "--file", model.getPath(), "--all", "-n", "1", "--json");
        assertEquals(run.output(), 0, run.exitCode());
        assertEquals("{\"states\": [{\"formatVersion\":2,\"elements\":[{\"ident\":\"A\",\"uid\":\"A$1\",\"declarationUid\":\"A\",\"cardMin\":0,\"cardMax\":1,"
                + "\"elements\":[]}]}, {\"formatVersion\":2,\"elements\":[]}], \"loop\": 1}",
                Files.readString(dir.resolve("model.cfr.1.data")));
        run = chocosolverWithInput("", "--file", model.getPath(), "--all", "-n", "1", "--useuids");
        assertEquals(run.output(), 0, run.exitCode());
        assertEquals("--- State 0 ---\nA$1\n\n--- State 1 ---\n\n--- Loop back to state 1 ---\n\n",
                Files.readString(dir.resolve("model.cfr.1.data")));
        assertFalse(Files.exists(dir.resolve("model.cfr.2.data")));
    }

    // Even a legacy compiler that would succeed cannot override a native diagnostic.
    @Test
    public void testNativeRejectionIsFinal() throws Exception {
        for (String backend : List.of("auto", "choco")) {
            for (String source : List.of("A\n  b -> integer\n[b = c]\n", "A {\n",
                    "[ let unused = missing in 1 = 1 ]\n", "r -> real\n")) {
                Path dir = Files.createTempDirectory("cfr");
                File model = cfr(dir, "model.cfr", source);
                // Auto intentionally selects Z3 for real models; force Choco-solver for that diagnostic.
                if (backend.equals("auto") && source.equals("r -> real\n")) continue;
                String diagnostic = frontendDiagnostic(model);
                Run run = chocosolverWithStub(dir, MODEL, "--backend", backend, "--file", model.getPath());
                assertEquals(run.output(), 1, run.exitCode());
                assertTrue(run.output(), run.output().contains(diagnostic));
                assertEquals("", calls(dir));
                assertFalse(Files.exists(dir.resolve("model.js")));
                assertFalse(run.output(), run.output().contains("Generated "));
            }
        }
    }

    private static String frontendDiagnostic(File model) throws Exception {
        try {
            Frontend.readWithJava(model, List.of());
            throw new AssertionError("Expected a native diagnostic");
        } catch (Frontend.ModelException e) {
            return e.getMessage();
        }
    }

    @Test
    public void testImportedRejectionDoesNotTouchLegacyOutput() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n");
        File library = cfr(dir, "lib.cfr", "[ missing ]\n");
        Path output = dir.resolve("model.js");
        Files.writeString(output, "Existing JavaScript must not be read or overwritten.");
        Run run = chocosolverWithStub(dir, MODEL, "--file", model.getPath(), "--import", library.getPath());
        assertEquals(run.output(), 1, run.exitCode());
        assertTrue(run.output(), run.output().contains(library.getPath() + ":1:3: Name resolver: 'missing' not found"));
        assertEquals("", calls(dir));
        assertEquals("Existing JavaScript must not be read or overwritten.", Files.readString(output));
        assertFalse(run.output(), run.output().contains("Generated "));
    }

    // Retired selection is rejected before touching source, old JavaScript or output files.
    @Test
    public void testRetiredHaskellFrontend() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n");
        Path js = dir.resolve("model.js");
        Files.writeString(js, MODEL);
        for (String backend : List.of("auto", "choco", "z3", "alloy")) {
            Run run = chocosolverWithStub(dir, MODEL, "--file", model.getPath(), "--backend", backend,
                    "--haskell-frontend", "--output", dir.resolve("output.txt").toString());
            assertEquals(run.output(), 1, run.exitCode());
            assertTrue(run.output(), run.output().contains("--haskell-frontend has been retired"));
            assertEquals("", calls(dir));
            assertEquals(MODEL, Files.readString(js));
            assertFalse(Files.exists(dir.resolve("output.txt")));
        }
        Run javascript = chocosolverWithStub(dir, MODEL, "--file", js.toString(), "--haskell-frontend");
        assertEquals(1, javascript.exitCode());
        assertEquals("", calls(dir));
        Run nativeJs = chocosolverWithStub(dir, null, "--file", js.toString(), "-n", "1");
        assertEquals(nativeJs.output(), 0, nativeJs.exitCode());
        assertTrue(nativeJs.output(), nativeJs.output().contains("age"));
        assertEquals("", calls(dir));
    }

    // A Choco-solver escape runs natively and must never invoke the compiler stub.
    @Test
    public void testChocoEscape() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n[choco|Constraint(none(global($A)));|]\n");
        Run run = chocosolverWithStub(dir, MODEL, "--file", model.getPath(), "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("Generated 0 instance(s)"));
        assertFalse(Files.exists(dir.resolve("calls")));
        assertFalse(Files.exists(dir.resolve("model.js")));
    }

    @Test
    public void testChocoTextInCommentsDoesNotRequireLegacyFrontend() throws Exception {
        Path dir = Files.createTempDirectory("cfr");
        File model = cfr(dir, "model.cfr", "A\n// [choco|not an escape|]\n/* [choco|also a comment|] */\n");
        Run run = chocosolverWithStub(dir, MODEL, "--file", model.getPath(), "-n", "1");
        assertEquals(run.output(), 0, run.exitCode());
        assertTrue(run.output(), run.output().contains("Generated 1 instance(s)"));
        assertEquals("", calls(dir));

        File temporal = cfr(dir, "temporal.cfr", "A ?\n[ G F A ]\n// [choco|not an escape|]\n");
        Run temporalRun = chocosolverWithStub(dir, MODEL, "--file", temporal.getPath(), "-n", "1");
        assertEquals(temporalRun.output(), 0, temporalRun.exitCode());
        assertTrue(temporalRun.output(), temporalRun.output().contains("Generated 1 trace(s)"));
        assertEquals("", calls(dir));

        cfr(dir, "escape_lib.cfr", "[choco|Clafer('added').withCard(1,1);|]\n");
        File imported = cfr(dir, "imported_escape.cfr", "//# OPTIONS --import=escape_lib.cfr\nA\n");
        Run jsonRun = chocosolverWithStub(dir, MODEL, "--file", imported.getPath(), "--json", "-n", "1");
        assertEquals(jsonRun.output(), 0, jsonRun.exitCode());
        assertTrue(jsonRun.output(), jsonRun.output().contains("\"ident\":\"added\",\"uid\":\"added\",\"declarationUid\":\"added\",\"cardMin\":1,\"cardMax\":1"));
        assertEquals("", calls(dir));
    }

    // serves the files of the map on 127.0.0.1, at /m/NAME; the others are 404
    private static com.sun.net.httpserver.HttpServer serve(java.util.Map<String, String> files) throws IOException {
        com.sun.net.httpserver.HttpServer server = com.sun.net.httpserver.HttpServer.create(
                new java.net.InetSocketAddress(java.net.InetAddress.getLoopbackAddress(), 0), 0);
        server.createContext("/m/", exchange -> {
            String text = files.get(exchange.getRequestURI().getPath().substring("/m/".length()));
            if (text == null) {
                exchange.sendResponseHeaders(404, -1);
            } else {
                byte[] body = text.getBytes(java.nio.charset.StandardCharsets.UTF_8);
                exchange.getResponseHeaders().add("Content-Type", "text/plain");
                exchange.sendResponseHeaders(200, body.length);
                exchange.getResponseBody().write(body);
            }
            exchange.close();
        });
        server.start();
        return server;
    }

    private static String base(com.sun.net.httpserver.HttpServer server) {
        return "http://127.0.0.1:" + server.getAddress().getPort() + "/m/";
    }

    private static final String Lib = "abstract L\n  age -> integer\n  [ age = 10 ]\n";

    // the web tools' restrictions of the imports, as the compiler has them, in the Java frontend
    @Test
    public void testImportRestrictions() throws Exception {
        com.sun.net.httpserver.HttpServer server = serve(java.util.Map.of("lib.cfr", Lib));
        try {
            Path dir = Files.createTempDirectory("cfr");
            Files.createDirectory(dir.resolve("models"));
            cfr(dir, "lib.cfr", Lib);
            File inside = cfr(dir.resolve("models"), "inside.cfr", "A : L\n");
            File imports = cfr(dir.resolve("models"), "imports.cfr", "//# OPTIONS --import=../lib.cfr\nA : L\n");
            // inside the root
            Run run = chocosolverWithStub(dir, MODEL, "--import-root=" + dir, "--file", imports.getPath(), "-n", "1");
            assertEquals(run.output(), 0, run.exitCode());
            assertTrue(run.output(), run.output().contains("10"));
            // outside it: the native import error, without consulting the legacy compiler
            run = chocosolverWithStub(dir, MODEL, "--import-root=" + dir.resolve("models"), "--file",
                    imports.getPath(), "-n", "1");
            assertEquals(run.output(), 1, run.exitCode());
            assertTrue(run.output(), run.output().contains(imports.getPath() + ": the import "
                    + dir.resolve("models/../lib.cfr") + " is outside the folders from which files can be imported"));
            // the model's imports relative to the URL of --import-base, from which only URLs can be imported
            run = chocosolverWithStub(dir, MODEL, "--import-base", base(server) + "inside.cfr", "--file",
                    imports.getPath(), "-n", "1");
            assertEquals(run.output(), 1, run.exitCode());
            assertTrue(run.output(), run.output().contains("cannot read " + base(server).replace("/m/", "/lib.cfr")
                    + ": HTTP 404 Not Found"));
            File relative = cfr(dir.resolve("models"), "relative.cfr", "//# OPTIONS --import=lib.cfr\nA : L\n");
            run = chocosolverWithStub(dir, MODEL, "--import-base", base(server) + "inside.cfr", "--file",
                    relative.getPath(), "-n", "1");
            assertEquals(run.output(), 0, run.exitCode());
            assertTrue(run.output(), run.output().contains("10"));
            // only public addresses, which 127.0.0.1 is not
            run = chocosolverWithStub(dir, MODEL, "--public-imports", "--import", base(server) + "lib.cfr", "--file",
                    inside.getPath(), "-n", "1");
            assertEquals(run.output(), 1, run.exitCode());
            assertTrue(run.output(), run.output().contains("cannot read " + base(server) + "lib.cfr: the host"
                    + " 127.0.0.1 has no public address"));
            assertEquals("", calls(dir));
        } finally {
            server.stop(0);
        }
    }

    // an import of a URL, in the model or on the command line, read by the Java frontend
    @Test
    public void testUrlImports() throws Exception {
        com.sun.net.httpserver.HttpServer server = serve(java.util.Map.of("lib.cfr", Lib));
        try {
            Path dir = Files.createTempDirectory("cfr");
            File model = cfr(dir, "model.cfr", "//# OPTIONS --import=" + base(server) + "lib.cfr\nA : L\n");
            Run run = chocosolverWithStub(dir, null, "--file", model.getPath(), "-n", "1");
            assertEquals(run.output(), 0, run.exitCode());
            assertTrue(run.output(), run.output().contains("10"));
            File plain = cfr(dir, "plain.cfr", "A : L\n");
            run = chocosolverWithStub(dir, null, "--file", plain.getPath(), "-n", "1", "--import",
                    base(server) + "lib.cfr");
            assertEquals(run.output(), 0, run.exitCode());
            assertTrue(run.output(), run.output().contains("10"));
            assertEquals("", calls(dir));
            run = chocosolverWithStub(dir, null, "--file", plain.getPath(), "-n", "1", "--import",
                    base(server) + "none.cfr");
            assertEquals(run.output(), 1, run.exitCode());
            assertTrue(run.output(), run.output().contains(plain.getPath() + ": cannot read " + base(server)
                    + "none.cfr: HTTP 404 Not Found"));
        } finally {
            server.stop(0);
        }
    }
}
