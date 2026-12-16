package org.clafer.cli;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

/** Public command-line bounds must affect solving, including after REPL reloads. */
public class AlloyCliOptionsTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private record Run(int status, String output) {
        Run success() { assertEquals(output, 0, status); return this; }
        Run failure() { assertNotEquals(output, 0, status); return this; }
        Run contains(String text) { assertTrue(output, output.contains(text)); return this; }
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
    }
}
