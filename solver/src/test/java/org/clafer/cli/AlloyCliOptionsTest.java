package org.clafer.cli;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.util.Optional;
import static org.junit.Assert.*;

/** Public command-line bounds must affect solving, including after REPL reloads. */
public class AlloyCliOptionsTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private record Run(int status, String output) {
        Run success() { assertEquals(output, 0, status); return this; }
        Run failure() { assertNotEquals(output, 0, status); return this; }
        Run contains(String text) { assertTrue(output, output.contains(text)); return this; }
        Run excludes(String text) { assertFalse(output, output.contains(text)); return this; }
    }
    private Path model(String source) throws Exception {
        return Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), source);
    }
    private Run run(Path model, String input, String... args) throws Exception {
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED",
                "-Dclafer.executable=" + temporary.getRoot().toPath().resolve("no-haskell-compiler"),
                "-cp", System.getProperty("java.class.path"), Main.class.getName(), "--file", model.toString()));
        command.addAll(List.of(args));
        Path output = temporary.newFile().toPath();
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(output.toFile()).start();
        try {
            try (var stdin = process.getOutputStream()) { stdin.write(input.getBytes(StandardCharsets.UTF_8)); }
            assertTrue("CLI did not finish", process.waitFor(60, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(output));
        } finally { process.destroyForcibly(); }
    }

    @Test public void bitwidthChangesTheIntegerDomainForExplicitAndAutomaticAlloy() throws Exception {
        Path file = model("//# OPTIONS --tl=1\nx -> integer\n[ G x > 7 ]\n");
        run(file, "", "--backend", "alloy", "-b", "4", "-n", "1")
                .success().contains("Generated 0 trace(s)");
        run(file, "", "--backend", "alloy", "--bitwidth", "5", "-n", "1")
                .success().contains("Generated 1 trace(s)");
        run(file, "", "-b", "5", "-n", "1").success().contains("Generated 1 trace(s)");
    }

    @Test public void literalsAndIntegerOptionsCanRaiseTheRequestedBitwidth() throws Exception {
        Path file = model("//# OPTIONS --tl=1\nx -> integer = 16\n[ G some x ]\n");
        run(file, "c\nq\n", "--backend", "alloy", "-b", "4", "--repl")
                .success().contains("Integer range = -32..31 (bitwidth = 6)");
        file = model("//# OPTIONS --tl=1\nx -> integer\n[ G some x ]\n");
        run(file, "c\nq\n", "--backend", "alloy", "-b", "4", "--maxint", "15", "--repl")
                .success().contains("Integer range = -16..15 (bitwidth = 5)");
        run(file, "c\nq\n", "--backend", "alloy", "-b", "4", "--minint", "-17", "--repl")
                .success().contains("Integer range = -32..31 (bitwidth = 6)");
    }

    @Test public void traceOverrideChangesSatisfiabilityWithoutChangingZ3Support() throws Exception {
        Path file = model("//# OPTIONS --tl=1\nx -> integer\n[ initially x = 0 ]\n[ eventually x = 1 ]\n");
        run(file, "", "--backend", "alloy", "-n", "1").success().contains("Generated 0 trace(s)");
        for (String backend : List.of("auto", "alloy", "z3")) {
            run(file, "", "--backend", backend, "--tl", "2", "-n", "1")
                    .success().contains("Generated 1 trace(s)");
        }
        file = model("//# OPTIONS --tl=2\nx -> integer\n[ initially x = 0 ]\n[ eventually x = 1 ]\n");
        run(file, "", "--backend", "alloy", "--tl", "1", "-n", "1")
                .success().contains("Generated 0 trace(s)");
    }

    @Test public void traceOverrideSurvivesReloadAndCaptureScopeRecompilation() throws Exception {
        Path file = model("//# OPTIONS --tl=1\nx -> integer\n[ initially x = 0 ]\n"
                + "[ initially (let old = x.dref in X (old = 0 && x = 1)) ]\n");
        Run result = run(file, "s x 2\nn\nr\nn\nq\n", "--backend", "alloy", "--tl", "2", "--repl", "--json")
                .success().contains("\"value\":1");
        assertFalse(result.output(), result.output().contains("No instances found"));
        assertTrue(result.output(), result.output().split("\\\"loop\\\"", -1).length >= 3);
    }

    @Test public void wrongBackendsAndInvalidBoundsFailClearly() throws Exception {
        Path file = model("A\n");
        for (String backend : List.of("auto", "choco", "z3")) {
            run(file, "", "--backend", backend, "-b", "5", "-n", "1")
                    .failure().contains("--bitwidth requires the Alloy backend");
        }
        for (String backend : List.of("auto", "choco")) {
            run(file, "", "--backend", backend, "--tl", "2", "-n", "1")
                    .failure().contains("--tl requires an Alloy temporal model or --backend z3");
        }
        file = model("//# OPTIONS --tl=1\nA\n");
        for (String width : List.of("0", "3", "31")) {
            run(file, "", "--backend", "alloy", "--bitwidth", width, "-n", "1")
                    .failure().contains("--bitwidth must be between 4 and 30");
        }
        run(file, "", "--backend", "alloy", "--tl", "0", "-n", "1")
                .failure().contains("--tl must be positive");
        run(file, "", "--backend", "alloy", "--timeout", "1", "-n", "1")
                .failure().contains("--timeout and --z3-* options require the Z3 backend");
        file = model("x -> real\n[ x = 1.5 ]\n");
        run(file, "", "-b", "5", "-n", "1")
                .failure().contains("--bitwidth requires the Alloy backend").excludes("Solving with Z3");
    }

    @Test public void traceOverrideAppliesToInitialAlloyModelAndAssertionChecking() throws Exception {
        Path file = model("//# OPTIONS --tl=1\nx -> integer\n[ initially x = 0 ]\nassert [ G x = 0 ]\n");
        run(file, "a\nq\n", "--backend", "alloy", "--tl", "5", "--repl")
                .success().contains("but 5 steps");
        run(file, "", "--backend", "alloy", "-v")
                .success().contains("No counterexample");
        for (String backend : List.of("auto", "alloy")) {
            run(file, "", "--backend", backend, "--tl", "2", "-v")
                    .success().contains("Counterexample of:");
        }
    }

    @Test public void failedReloadWithTraceOverridePreservesSessionAndReplValidatesBitwidth() throws Exception {
        String[] source = {"//# OPTIONS --tl=1\nx -> integer\n[ initially x = 0 ]\n[ eventually x = 1 ]\n"};
        AlloyBackend backend = new AlloyBackend(
                () -> ToIr.toIr(ModelFiles.read("model.cfr", List.of(), p -> Optional.of(source[0]))),
                "model.cfr", new AlloyBackend.Options(4, false, false, 2));
        ByteArrayOutputStream outBytes = new ByteArrayOutputStream();
        ByteArrayOutputStream errBytes = new ByteArrayOutputStream();
        Repl.Io io = new Repl.Io(null, new PrintStream(outBytes, true, StandardCharsets.UTF_8),
                new PrintStream(errBytes, true, StandardCharsets.UTF_8));
        try {
            backend.prepare();
            assertNotNull(backend.next(io));
            source[0] = "A ?\n";
            assertTrue(backend.command(io, "r", List.of("r"), null));
            assertTrue(errBytes.toString(StandardCharsets.UTF_8).contains("--tl requires a temporal Alloy model"));
            outBytes.reset();
            assertTrue(backend.command(io, "c", List.of("c"), null));
            String modelView = outBytes.toString(StandardCharsets.UTF_8);
            assertTrue(modelView, modelView.contains("initially x = 0"));
            assertFalse(modelView, modelView.contains("A ?"));
            for (List<String> invalid : List.of(List.of("b", "3"), List.of("b", "31"), List.of("m", "1000000000"))) {
                outBytes.reset();
                assertTrue(backend.command(io, String.join(" ", invalid), invalid, null));
                assertTrue(outBytes.toString(StandardCharsets.UTF_8).contains("Bitwidth must be between 4 and 30."));
            }
        } finally {
            backend.quit();
        }
    }
}
