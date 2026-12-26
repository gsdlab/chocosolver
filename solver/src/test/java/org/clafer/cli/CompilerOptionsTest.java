package org.clafer.cli;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import joptsimple.OptionSet;
import org.clafer.frontend.ExplicitPrinter;
import org.clafer.frontend.ToIr;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class CompilerOptionsTest {
    @Rule public TemporaryFolder tmp = new TemporaryFolder();
    private Path file(String name, String source) throws Exception {
        return Files.writeString(tmp.getRoot().toPath().resolve(name), source);
    }
    private static OptionSet options(String... args) { return Main.optionParser().parse(args); }
    private record Run(int exit, String output) {}
    private Run run(String input, Path file, String... args) throws Exception {
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "-Dclafer.executable=missing-haskell-compiler", "--enable-native-access=ALL-UNNAMED",
                "-cp", System.getProperty("java.class.path"), Main.class.getName(), "--file", file.toString()));
        command.addAll(List.of(args));
        Path log = tmp.newFile().toPath();
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(log.toFile()).start();
        try {
            try (var stdin = process.getOutputStream()) { stdin.write(input.getBytes(java.nio.charset.StandardCharsets.UTF_8)); }
            assertTrue("solver timed out", process.waitFor(45, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(log).replace("\r\n", "\n"));
        } finally { process.destroyForcibly(); }
    }
    private static void success(Run run) { assertEquals(run.output(), 0, run.exit()); }

    @Test public void layoutSwitchChangesContainmentAndScopeOverridesFileOptions() throws Exception {
        Path model = file("model.cfr", "//# OPTIONS --ss=none\nA 3\n  B\n");
        var layout = ToIr.toIr(CompilerOptions.read(model.toFile(), options()));
        var noLayout = ToIr.toIr(CompilerOptions.read(model.toFile(), options("-l", "--scope-strategy=SIMPLE")));
        assertTrue(noLayout.messages().toString(), noLayout.messages().isEmpty());
        assertEquals(1, layout.names().clafers().stream().filter(c -> c.parent().isEmpty()).count());
        assertEquals(2, noLayout.names().clafers().stream().filter(c -> c.parent().isEmpty()).count());
        assertEquals(Long.valueOf(1), layout.scopes().orElseThrow().clafers().get("A"));
        assertEquals(Long.valueOf(3), noLayout.scopes().orElseThrow().clafers().get("A"));
        Files.writeString(model, "//# OPTIONS --ss=simple\nA 3\n");
        assertEquals(Long.valueOf(1), ToIr.toIr(CompilerOptions.read(model.toFile(), options("--ss=none")))
                .scopes().orElseThrow().clafers().get("A"));
        for (String backend : List.of("choco", "z3")) {
            Run result = run("", model, "--backend", backend, "--ss=simple", "--json", "-n", "1");
            success(result);
            assertTrue(result.output(), result.output().contains("A$3"));
        }
    }

    @Test public void duplicateAndUidChecksCoverImportsWithoutMovingDiagnostics() throws Exception {
        file("lib.cfr", "Parent\n  child\n");
        Path model = file("model.cfr", "//# OPTIONS --import=lib.cfr\nOther\n  child\n");
        for (String flag : List.of("-c", "--check-duplicates", "-f", "--skip-resolver")) {
            Run result = run("", model, flag, "-n", "1");
            assertEquals(result.output(), 1, result.exit());
            assertTrue(result.output(), result.output().contains(flag.contains("duplicates") || flag.equals("-c")
                    ? "Duplicate clafer names: child" : "names of the clafers are their UIDs"));
            assertFalse(result.output(), result.output().contains("missing-haskell-compiler"));
            assertFalse(result.output(), result.output().contains("Solving the Haskell"));
        }
        Path invalid = file("invalid.cfr", "A\n  B'\n");
        Run uid = run("", invalid, "-f");
        assertEquals(uid.output(), 1, uid.exit());
        assertTrue(uid.output(), uid.output().contains("invalid.cfr:2:3:"));
        Path valid = file("uids.cfr", "A { A__child }\n");
        success(run("", valid, "-flc", "-n", "1"));
    }

    @Test public void flatteningAndJsonMetadataUseTheSameCopiedDeclarations() throws Exception {
        Path model = file("model.cfr", "abstract A\n  child ?\n  [ some child ]\nB : A\nC : A\n");
        OptionSet args = options("--flatten-inheritance");
        var parsed = ToIr.toIr(CompilerOptions.read(model.toFile(), args));
        String explicit = ExplicitPrinter.print(parsed.model(), false);
        assertFalse(explicit, explicit.contains(" : A"));
        var js = Frontend.read(model.toFile(), args, new PrintStream(new ByteArrayOutputStream()));
        assertNotNull(js);
        var metadata = IgNames.ir(model.toFile(), args).orElseThrow();
        assertEquals(explicit, ExplicitPrinter.print(metadata.model(), false));
        for (String backend : List.of("choco", "z3")) {
            Run result = run("", model, "--backend", backend, "-i", "--json", "-n", "1");
            success(result);
            assertTrue(result.output(), result.output().contains("\"ident\":\"child\""));
            assertTrue(result.output(), result.output().contains("\"declarationUid\":\"child__2\""));
            assertTrue(result.output(), result.output().contains("\"declarationUid\":\"child__3\""));
        }
        Path temporal = file("temporal-flat.cfr",
                "//# OPTIONS --tl=2\nabstract A\n  child ?\n  [ G some child ]\nB : A\nC : A\n");
        Run alloyFlat = run("", temporal, "--backend", "alloy", "-i", "--json", "-n", "1");
        success(alloyFlat);
        assertTrue(alloyFlat.output(), alloyFlat.output().contains("\"ident\":\"child\""));
        assertTrue(alloyFlat.output(), alloyFlat.output().contains("\"declarationUid\":\"child__2\""));
        assertTrue(alloyFlat.output(), alloyFlat.output().contains("\"declarationUid\":\"child__3\""));

        Path escaped = file("escaped-flat.cfr",
                "abstract A\n  child ?\n  [ some child ]\nB : A\nC : A\n"
                + "[choco|var Extra = Clafer(\"Extra\"); Constraint(some(global(Extra)));|]\n");
        Run escapedJson = run("", escaped, "--backend", "choco", "-i", "--json", "-n", "1");
        success(escapedJson);
        assertTrue(escapedJson.output(), escapedJson.output().contains("\"ident\":\"child\",\"uid\":\"B__child\",\"declarationUid\":\"child__2\""));
        assertTrue(escapedJson.output(), escapedJson.output().contains("\"ident\":\"child\",\"uid\":\"C__child\",\"declarationUid\":\"child__3\""));
        assertTrue(escapedJson.output(), escapedJson.output().contains("\"ident\":\"Extra\",\"uid\":\"Extra$1\""));
        assertFalse(escapedJson.output(), escapedJson.output().contains("\"ident\":\"2\""));
    }

    @Test public void autoRoutingAppliesNoLayoutAndAlloyHonorsScopeStrategyOverride() throws Exception {
        Path realModel = file("real-nolayout.cfr", "A { x -> real }\n[ A.x = 1.5 ]\n");
        Run z3Auto = run("", realModel, "-l", "-n", "1");
        success(z3Auto);
        assertTrue(z3Auto.output(), z3Auto.output().contains("Solving with Z3"));
        assertTrue(z3Auto.output(), z3Auto.output().contains("x -> 1.5\n"));

        Path temporal = file("temporal-ss.cfr", "//# OPTIONS --tl=1 --ss=none\nA 3\n[ G some A ]\n");
        Run alloySimple = run("", temporal, "--backend", "alloy", "--ss=simple", "-n", "1");
        success(alloySimple);
        assertTrue(alloySimple.output(), alloySimple.output().contains("A$3"));
    }

    @Test public void solverReloadsRetainCompilerOptions() throws Exception {
        for (String backend : List.of("choco", "z3", "alloy")) {
            // Both become top-level with -l; without it #B is two and the model is UNSAT.
            String source = (backend.equals("alloy") ? "//# OPTIONS --tl=2\n" : "")
                    + "A 2\n  B\n[ #B = 1 ]\n" + (backend.equals("alloy") ? "[ initially some A ]\n" : "");
            Path model = file(backend + ".cfr", source);
            Run result = run("n\nr\nn\nq\n", model, "--backend", backend, "--no-layout", "--ss=simple", "--repl", "--json");
            success(result);
            long solutions = result.output().lines().filter(l -> l.contains("\"ident\":\"B\"")).count();
            assertTrue(result.output(), solutions >= 2);
        }
    }

    @Test public void invalidStrategiesAndNonSourceInputsFailBeforeWritingOutput() throws Exception {
        Path model = file("model.cfr", "A\n");
        Path output = file("saved.json", "keep me");
        for (String strategy : List.of("full", "typo")) {
            Run result = run("", model, "--ss", strategy, "--output", output.toString());
            assertEquals(result.output(), 1, result.exit());
            assertTrue(result.output(), result.output().contains("must be none or simple"));
            assertEquals("keep me", Files.readString(output));
        }
        for (String extra : List.of("--explicit", "--haskell-frontend")) {
            Run result = run("", model, "-i", extra, "--output", output.toString());
            assertEquals(result.output(), 1, result.exit());
            String diagnostic = extra.equals("--haskell-frontend")
                    ? "--haskell-frontend has been retired" : "require a rich .cfr model";
            assertTrue(result.output(), result.output().contains(diagnostic));
            assertEquals("keep me", Files.readString(output));
        }
        Run js = run("", file("model.js", "a = Clafer(\"a\");\n"), "-c");
        assertEquals(js.output(), 1, js.exit());
    }
}
