package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.List;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * {@code claferc} ({@link ClaferCommand}): its outputs, statistics and
 * errors, each as {@code clafer -m clafer} gives them, and what it forwards
 * to the compiler, here a stub that prints its arguments.
 * {@link ClaferCommandConformanceTest} compares it with the compiler.
 */
public class ClaferCommandTest {

    @Rule
    public TemporaryFolder folder = new TemporaryFolder();

    private File stub;

    @Before
    public void setUp() throws IOException {
        boolean windows = File.separatorChar == '\\';
        stub = folder.newFile(windows ? "clafer.cmd" : "clafer");
        Files.writeString(stub.toPath(), windows
                ? "@echo off\r\necho clafer %*\r\nexit /b 3\r\n"
                : "#!/bin/sh\necho \"clafer $*\"\nexit 3\n");
        assertTrue(stub.setExecutable(true));
    }

    @Test public void explicitGenerationReportsPrecedenceWithoutRejectingTheModel() throws IOException {
        String path = model("precedence.cfr", "A\n[ 1+1,3 = 5 ]\n");
        Run result = run("-m", "clafer", path);
        assertEquals(result.out(), 0, result.code());
        assertTrue(result.out(), result.out().contains("',' binds tighter than '+'"));
    }

    private record Run(int code, String out) {
    }

    private Run runWithInput(String stdin, String... args) {
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        PrintStream out = new PrintStream(bytes, true, StandardCharsets.UTF_8);
        int code = new ClaferCommand(new ByteArrayInputStream(stdin.getBytes(StandardCharsets.UTF_8)), out,
                stub.getPath()).run(List.of(args));
        return new Run(code, bytes.toString(StandardCharsets.UTF_8).replace("\r\n", "\n"));
    }

    private Run run(String... args) {
        return runWithInput("", args);
    }

    private String model(String name, String text) throws IOException {
        File f = new File(folder.getRoot(), name);
        Files.writeString(f.toPath(), text);
        return f.getPath();
    }

    private String read(String path) throws IOException {
        return Files.readString(new File(path).toPath());
    }

    private static final String Stats = "All clafers: 2 | Abstract: 0 | Concrete: 2 | Reference: 1\n"
            + "Constraints: 1\nGoals: 0\nGlobal scope: 3..3\nCan skip name resolver: yes\n\n";

    @Test
    public void testExplicitModel() throws IOException {
        String m = model("m.cfr", "A\n  b -> integer 3\n  [ b = 1 ]\n");
        String base = m.substring(0, m.length() - ".cfr".length());
        assertEquals(new Run(0, Stats), run("-m", "clafer", m));
        assertEquals("//# OPTIONS --explicit\n0..* A 1..1 {\n  0..* b -> int 3..3 {}\n  [this.b.dref = 1]\n}\n",
                read(base + ".des.cfr"));
        assertFalse(new File(base + ".cfr-map").exists());
        // the options are cmdargs': grouped short flags, -mclafer, --mode=clafer
        assertEquals(new Run(0, ""), run("-smclafer", "--meta-data", m));
        assertEquals("[\n{\n\"fqName\":\"root__A\",\n\"lpqName\":\"A\",\n\"uid\":\"A\"\n},\n{\n"
                + "\"fqName\":\"root__A__b\",\n\"lpqName\":\"b\",\n\"uid\":\"b\"\n}\n]", read(base + ".cfr-map"));
        assertTrue(read(base + ".des.cfr-scope").startsWith("[\n{\"lpqName\": \"A\", \"scope\": 1},\n"));
        assertEquals(new Run(0, ""), run("--mode=clafer", "-s", "--core", "--meta-data", m));
        assertTrue(new File(base + ".core.cfr").isFile());
        assertEquals(read(base + ".des.cfr-scope"), read(base + ".core.cfr-scope"));
    }

    @Test
    public void testVersionHasTheBuildDate() {
        Run r = run("--version");
        assertEquals(0, r.code());
        assertTrue(r.out(), r.out().matches("claferc v\\d+\\.\\d+\\.\\d+\\.\\d{4}-\\d{2}-\\d{2}\n"));
        assertEquals(r, run("-V"));
        assertEquals(new Run(0, r.out().substring("claferc v".length())), run("--numeric-version"));
    }

    @Test
    public void testCaseInsensitiveModes() throws IOException {
        for (String mode : List.of("alloy", "clafer", "json", "html", "graph", "cvlgraph")) {
            Run expected = runWithInput("A\n", "-m", mode, "-so");
            assertEquals(0, expected.code());
            assertEquals(expected, runWithInput("A\n", "--mode=" + mode.toUpperCase(java.util.Locale.ROOT), "-so"));
        }
        assertEquals(runWithInput("A\n", "-m", "html", "-so"),
                runWithInput("A\n", "-mHtMl", "-m", "HTML", "-so"));
        String m = model("uppercase.cfr", "//# OPTIONS -m HTML -m JsOn\nA\n");
        assertEquals(new Run(0, ""), run("-s", m));
        assertTrue(new File(folder.getRoot(), "uppercase.html").isFile());
        assertTrue(new File(folder.getRoot(), "uppercase.json").isFile());
    }

    @Test
    public void testConsoleAndStdin() throws IOException {
        String explicit = "//# OPTIONS --explicit\n0..* A 0..1 {}\n";
        String m = model("m.cfr", "A ?\n");
        assertEquals(new Run(0, explicit + "\n"), run("-m", "clafer", "-o", "-s", m));
        assertFalse(new File(folder.getRoot(), "m.des.cfr").exists());
        // the standard input is the model, and the output goes to the console
        assertEquals(new Run(0, explicit + "\n"), runWithInput("A ?\n", "-m", "clafer", "-s"));
    }

    @Test
    public void testCoreWithProvenance() throws IOException {
        String m = model("e.cfr", "enum C = r | g\nA\n  x -> C := r\n");
        assertEquals(0, run("-m", "clafer", "-s", "--core", "--record-provenance", m).code());
        String core = read(m.replace(".cfr", ".core.cfr"));
        assertTrue(core, core.contains("abstract 0..* C 0..* {} // enum, e.cfr:1:1\n"));
        assertTrue(core, core.contains(" // :=, e.cfr:3:3\n"));
        assertEquals(0, run("-m", "clafer", "-s", "--core", m).code());
        assertFalse(read(m.replace(".cfr", ".core.cfr")).contains("//"
                + " enum"));
    }

    @Test
    public void testOptionsOfTheModel() throws IOException {
        // the mode and the options in the model's first line
        String m = model("o.cfr", "//# OPTIONS -m clafer --core -s\nA ?\n");
        assertEquals(new Run(0, ""), run(m));
        assertTrue(read(m.replace(".cfr", ".core.cfr")).startsWith("//# OPTIONS --explicit --core\n"));
        String imported = model("i.cfr", "B\n");
        String importing = model("j.cfr", "//# OPTIONS --import=i.cfr\nA\n");
        assertEquals(new Run(0, ""), run("-m", "clafer", "-s", importing));
        assertEquals("//# OPTIONS --explicit\n0..* B 1..1 {}\n0..* A 1..1 {}\n",
                read(importing.replace(".cfr", ".des.cfr")));
        assertTrue(imported.endsWith("i.cfr"));
    }

    @Test
    public void testErrors() throws IOException {
        String m = model("x.cfr", "A\n  [ c ]\n");
        assertEquals(new Run(1, "\nCompile error at " + m + ":2:5...\nName resolver: 'c' not found within paths:A\n"
                + "in context of '\"A\"'\n"), run("-m", "clafer", m));
        assertEquals(new Run(1, "\nError...\nthe file " + folder.getRoot() + "/none.cfr does not exist\n"),
                run("-m", "clafer", folder.getRoot() + "/none.cfr"));
        String p = model("p.cfr", "A\n  [ ]]\n");
        assertTrue(run("-m", "clafer", p).out().startsWith("\nParse failed at " + p + ":2:6...\n"));
    }

    @Test public void usageErrorsNeverStartTheLegacyCompiler() throws IOException {
        String m = model("usage.cfr", "A\n");
        for (List<String> args : List.of(List.of("--unknown", m), List.of("-sx", m),
                List.of("--ss=other", m), List.of("--tl=nan", m), List.of("--tl=999999999999", m),
                List.of("--mode=missing", m), List.of("-m"), List.of("--mode="), List.of("-m=", m), List.of("--tl"),
                List.of("--version=false"), List.of("--help=bad"), List.of("--help="), List.of("--help=html,"),
                List.of("-?=bad"), List.of("-?="), List.of("-?=html,"),
                List.of("--console-output=bad", m), List.of("--nl=bad", m), List.of("--ecore2clafer=bad", m), List.of(m, m),
                List.of("--nl", "--unknown", m), List.of("-m", "choco", "--unknown", m))) {
            Run result = run(args.toArray(String[]::new));
            assertEquals(args + ": " + result.out(), 1, result.code());
            assertTrue(result.out(), result.out().contains("Use --help"));
            assertFalse(result.out(), result.out().contains("clafer -"));
        }
        assertTrue(run("-m=", m).out().contains("requires a value"));
        assertTrue(run("--help=bad").out().contains("Invalid help format"));
    }

    @Test public void booleanValuesAndScopeCaseRemainCompatible() throws IOException {
        String source = "A\n";
        for (String value : List.of("true", "yes", "on", "1", "True")) {
            assertEquals(runWithInput(source, "-m", "clafer", "--core", "-so"),
                    runWithInput(source, "-m", "clafer", "--core=" + value, "-so"));
        }
        for (String value : List.of("false", "no", "off", "0", "False")) {
            assertEquals(runWithInput(source, "-m", "clafer", "-so"),
                    runWithInput(source, "-m", "clafer", "--core", "--core=" + value, "-so"));
        }
        assertEquals(runWithInput(source, "-m", "clafer", "--ss=simple", "-so"),
                runWithInput(source, "-m", "clafer", "--ss=SIMPLE", "-so"));
        String m = model("bool-options.cfr", "//# OPTIONS --core=true --core=false --check-duplicates=true --check-duplicates=false\nA\n  x\nB\n  x\n");
        assertEquals(0, run("-m", "clafer", "-s", m).code());
        assertFalse(read(m.replace(".cfr", ".des.cfr")).contains("--core"));
        assertFalse(ModelOptions.of("//# OPTIONS --skip-resolver=false\n").skipResolver());
        assertTrue(ModelOptions.of("//# OPTIONS --tooldir=no\n").others().contains("--tooldir"));
        String unused = "abstract A\nB\n";
        assertEquals(runWithInput(unused, "-m", "alloy", "-so"),
                runWithInput(unused, "-k", "--keep-unused=false", "-m", "alloy", "-so"));
        assertEquals(runWithInput(unused, "-m", "alloy", "-so"),
                runWithInput("//# OPTIONS -k --keep-unused=false\n" + unused, "-m", "alloy", "-so"));
    }

    @Test public void fileOptionErrorsNameTheSource() throws IOException {
        for (String option : List.of("--unknown", "--add", "--mode=missing", "--tl=bad", "--help", "--help=html",
                "--he=html", "-?=html", "--numeric-version", "--num", "--import", "--import=", "-e", "--ecore2clafer",
                "--nl --help", "--nl --numeric-version", "--nl other.cfr", "--nl=bad")) {
            String m = model("options.cfr", "//# OPTIONS " + option + "\nA\n");
            Run result = run(m);
            assertEquals(option + ": " + result.out(), 1, result.code());
            assertTrue(option + ": " + result.out(), result.out().contains(m + ":1"));
            assertTrue(option + ": " + result.out(), result.out().contains("Use --help"));
        }
    }

    @Test public void abbreviatedLongOptionsMatchCmdargsAndRejectAmbiguousPrefixes() throws IOException {
        String htmlModel = model("abbr.cfr", "// a comment\nA\n");
        String base = htmlModel.substring(0, htmlModel.length() - ".cfr".length());
        // Examples reported against Haskell cmdargs
        assertEquals(0, run("--self", "-m", "html", htmlModel).code());
        assertTrue(read(base + ".html").contains("<!DOCTYPE html>"));
        assertEquals(0, run("--add-com", "-m", "html", htmlModel).code());
        assertTrue(read(base + ".html").contains("a comment"));
        Run cons = run("--cons", htmlModel);
        assertEquals(cons.out(), 0, cons.code());
        assertTrue(cons.out(), cons.out().contains("pred show"));
        assertFalse(new File(base + ".als").exists());
        assertEquals(0, run("--meta", htmlModel).code());
        assertTrue(new File(base + ".als").isFile());
        assertTrue(new File(base + ".cfr-map").isFile());
        assertTrue(new File(base + ".cfr-scope").isFile());

        // Unique prefixes for native flags, valued options, version and help
        assertEquals(run("--numeric-version"), run("--num"));
        assertEquals(run("--version"), run("--ver"));
        assertEquals(run("--help"), run("--he"));
        assertEquals(runWithInput("A\n", "-m", "HTML", "-so"),
                runWithInput("A\n", "--mo=HTML", "--no-s", "--cons"));
        assertTrue(runWithInput("A ?\n[ G F A ]\n", "--trace=5", "--cons", "--no-s").out()
                .contains("but 5 steps"));
        assertEquals(runWithInput("abstract A\nB\n", "-m", "alloy", "-so"),
                runWithInput("abstract A\nB\n", "-k", "--keep=false", "-m", "alloy", "-so"));
        String flatModel = "abstract A\n  child ?\nB : A\n";
        Run flatRun = runWithInput(flatModel, "--fl", "-m", "clafer", "-so");
        assertEquals(flatRun.out(), 0, flatRun.code());
        assertTrue(flatRun.out(), flatRun.out().contains("child__2"));
        assertFalse(flatRun.out(), flatRun.out().contains("B : A"));
        assertEquals(runWithInput(flatModel, "-m", "clafer", "-so"),
                runWithInput(flatModel, "-i", "--fl=false", "-m", "clafer", "-so"));
        assertEquals(runWithInput(flatModel, "-m", "clafer", "-so"),
                runWithInput("//# OPTIONS -i --fl=false\n" + flatModel, "-m", "clafer", "-so"));

        // Exact match takes precedence over longer options sharing the prefix
        model("lib.cfr", "B\n");
        String withImport = model("with-import.cfr", "A\n");
        assertEquals(0, run("--import=" + new File(folder.getRoot(), "lib.cfr").getPath(),
                "--mo=clafer", "--no-s", "--cons", withImport).code());

        // Abbreviated prefixes for formatted help, experimental layout and Ecore run natively
        Run htmlHelp = run("--he=html");
        assertEquals(htmlHelp.out(), 0, htmlHelp.code());
        assertTrue(htmlHelp.out(), htmlHelp.out().startsWith("<pre class=\"cmdargs\">"));
        assertEquals(runWithInput("A\nB\n", "-m", "clafer", "-so"),
                runWithInput("A\n\tB\n", "--new", "-m", "clafer", "-so"));
        assertEquals(runWithInput("A\n  B\n", "-m", "clafer", "-so"),
                runWithInput("A\n\tB\n", "--nl", "--new=false", "-m", "clafer", "-so"));
        Run missingEcore = run("--ec", "missing.ecore");
        assertEquals(missingEcore.out(), 1, missingEcore.code());
        assertTrue(missingEcore.out(), missingEcore.out().contains("ECore model not found"));
        assertFalse(missingEcore.out(), missingEcore.out().contains("clafer "));
        assertEquals(0, runWithInput("A\n", "--ec=false", "-m", "clafer", "-so").code());

        // Ambiguous prefixes and malformed forms fail natively without starting Haskell
        for (List<String> bad : List.of(List.of("--add", htmlModel), List.of("--co", htmlModel),
                List.of("--v", htmlModel), List.of("--check", htmlModel), List.of("--im", "lib.cfr", htmlModel),
                List.of("--no-", htmlModel), List.of("--=foo", htmlModel),
                List.of("--num=true"), List.of("--he=bad"), List.of("--fl=bad", htmlModel),
                List.of("--new=bad", htmlModel), List.of("--ec=bad", htmlModel))) {
            Run result = run(bad.toArray(String[]::new));
            assertEquals(bad + ": " + result.out(), 1, result.code());
            assertTrue(bad + ": " + result.out(), result.out().contains("Use --help"));
            assertFalse(bad + ": " + result.out(), result.out().contains("clafer -"));
        }
        Run ambiguous = run("--add", htmlModel);
        assertTrue(ambiguous.out(), ambiguous.out().contains("Ambiguous option --add"));
        assertTrue(ambiguous.out(), ambiguous.out().contains("--add-comments"));
        assertTrue(ambiguous.out(), ambiguous.out().contains("--add-graph"));

        // Abbreviated options in //# OPTIONS stay consistent between ModelOptions and ClaferCommand
        String fileOpts = model("file-abbr.cfr", "//# OPTIONS --meta --trace=4 --scope=none -k --keep=false\nA ?\n[ G F A ]\n");
        assertEquals(0, run("-s", fileOpts).code());
        assertTrue(read(fileOpts.replace(".cfr", ".als")).contains("but 4 steps"));
        assertTrue(new File(fileOpts.replace(".cfr", ".cfr-map")).isFile());
        assertTrue(new File(fileOpts.replace(".cfr", ".cfr-scope")).isFile());
        assertFalse(ModelOptions.of("//# OPTIONS --scope=none\n").simpleScopes());
        assertEquals(4, ModelOptions.of("//# OPTIONS --trace=4\n").traceLength().getAsInt());
        assertTrue(runWithInput("//# OPTIONS --val\nA\n", "-m", "clafer", "-so").out()
                .contains("can only be given on the command line"));
        String badImp = model("bad-imp.cfr", "//# OPTIONS --cons\nB\n");
        String rootImp = model("root-imp.cfr", "//# OPTIONS --import=bad-imp.cfr\nA\n");
        Run impErr = run("-m", "clafer", "-so", rootImp);
        assertEquals(1, impErr.code());
        assertTrue(impErr.out(), impErr.out().contains("not in an imported file"));
        assertTrue(badImp.endsWith("bad-imp.cfr"));
    }

    @Test public void unsupportedAlloyNamesTheImportedSource() throws IOException {
        String lib = model("numbers.cfr", "// imported declaration\nx -> decimal = 0.1\n");
        String root = model("main.cfr", "//# OPTIONS --import=numbers.cfr\nA\n");
        Run result = run("-m", "alloy", root);
        assertEquals(result.out(), 1, result.code());
        assertTrue(result.out(), result.out().contains("Compile error at " + lib + ":2:"));
        assertTrue(result.out(), result.out().contains("Alloy generation does not support a reference to a decimal"));
        assertFalse(new File(folder.getRoot(), "main.als").exists());
    }

    @Test
    public void retiredModesFailWithoutChangingArtifacts() throws IOException {
        String m = model("f.cfr", "A\n");
        String js = model("f.js", "preserved historical JavaScript\n");
        String html = model("f.html", "preserved previous output\n");
        for (List<String> args : List.of(List.of("-m", "choco", m), List.of("--mode=CHOCO", m),
                List.of("-m", "alloy", "-m", "choco", "-m", "html", m),
                List.of("-m", "AlloyLtl", m))) {
            Run result = run(args.toArray(String[]::new));
            assertEquals(result.out(), 1, result.code());
            assertTrue(result.out(), result.out().contains("retired"));
            assertFalse(result.out(), result.out().contains(".. Use --help"));
            assertFalse(new File(folder.getRoot(), "f.als").exists());
            assertEquals("preserved historical JavaScript\n", read(js));
            assertEquals("preserved previous output\n", read(html));
        }
        Run stdin = runWithInput("A\n", "-m", "choco", "-o");
        assertEquals(1, stdin.code());
        assertTrue(stdin.out(), stdin.out().contains("clafersg --file"));
        String options = model("g.cfr", "//# OPTIONS -m choco\nA\n");
        assertEquals(1, run(options).code());
        assertEquals(0, run("-m", "clafer", "-s", options).code());
        assertTrue(new File(folder.getRoot(), "g.des.cfr").isFile());
        model("library.cfr", "//# OPTIONS -m choco\nabstract Base\n");
        String imported = model("imported.cfr", "//# OPTIONS --import=library.cfr\nA : Base\n");
        assertTrue(run(imported).out().contains("retired"));
        assertEquals(0, run("-m", "json", imported).code());
    }

    @Test
    public void modelOptionsRespectImportRestrictions() throws IOException {
        String m = model("f.cfr", "A\n");
        String imports = model("r.cfr", "//# OPTIONS --import=f.cfr\nB\n");
        assertEquals(new Run(1, "\nError...\n" + imports + ": the import " + m
                + " is outside the folders from which files can be imported\n"),
                run("-m", "clafer", "--import-root=" + folder.getRoot() + "/none", "--public-imports", imports));
    }

    @Test
    public void testAlloy() throws IOException {
        // -m alloy, the default mode: the temporal generator, for a static model too
        String m = model("a.cfr", "A ?\n");
        Run r = run(m);
        assertEquals(0, r.code());
        String als = Files.readString(new File(folder.getRoot(), "a.als").toPath(), StandardCharsets.UTF_8);
        assertTrue(als, als.startsWith("/*\nAll clafers: 1 |"));
        assertTrue(als, als.contains("run show for 1 but 10 steps\n"));
        assertTrue(r.out(), r.out().startsWith("All clafers: 1 |"));
        // an [alloy| inside a comment is not an escape
        String c = model("c.cfr", "// [alloy| |]\nA\n");
        assertEquals(0, run("-m", "alloy", c).code());
        assertTrue(new File(folder.getRoot(), "c.als").isFile());
    }

    @Test
    public void testNoCompiler() throws IOException {
        String m = model("n.cfr", "A\n");
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(new byte[0]),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), folder.getRoot() + "/missing")
                .run(List.of("-m", "choco", m));
        assertEquals(1, code);
        assertTrue(bytes.toString(), bytes.toString().contains("Choco-solver JavaScript export (-m choco) has been retired"));
    }

    @Test
    public void testDropExtension() {
        assertEquals("a/b", ClaferCommand.dropExtension("a/b.cfr"));
        assertEquals("a.b/c", ClaferCommand.dropExtension("a.b/c"));
        assertEquals("m.des", ClaferCommand.dropExtension("m.des.cfr"));
        assertEquals("", ClaferCommand.dropExtension(""));
    }
    @Test public void temporalCaptureDoesNotFallBackToHaskellSubstitution() throws IOException {
        String path = model("capture.cfr", "v -> integer\n[ let old = v.dref in X (old = 1) ]\n");
        Run result = run("-m", "alloy", path);
        assertEquals(result.out(), 0, result.code());
        assertTrue(read(path.replace(".cfr", ".als")).contains("capture_"));
        assertFalse(result.out(), result.out().contains("clafer -m"));
    }

    @Test public void unsupportedCaptureDoesNotFallBackToSubstitution() throws IOException {
        String path = model("capture-product.cfr", "v -> integer = 1\n[ let old = v in product old = 1 ]\n");
        Run result = run("-m", "alloy", path);
        assertEquals(result.out(), 1, result.code());
        assertTrue(result.out(), result.out().contains("Alloy generation does not support the product operator"));
    }

}
