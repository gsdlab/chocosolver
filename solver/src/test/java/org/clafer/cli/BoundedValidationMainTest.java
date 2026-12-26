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

/** Bounded vacuity is a warning about model feasibility, independent of assertion truth. */
public class BoundedValidationMainTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private record Run(int status, String output) {
        Run status(int expected) { assertEquals(output, expected, status); return this; }
        Run contains(String text) { assertTrue(output, output.contains(text)); return this; }
        Run nonvacuous() { assertFalse(output, output.contains("hold vacuously")); return this; }
    }

    private Run run(String backend, String source, String input, String... args) throws Exception {
        Path file = Files.writeString(temporary.newFile("model" + System.nanoTime() + ".cfr").toPath(), source);
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"),
                Main.class.getName(), "--backend", backend, "--file", file.toString()));
        command.addAll(List.of(args));
        Path output = temporary.newFile().toPath();
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(output.toFile()).start();
        try {
            try (var stdin = process.getOutputStream()) { stdin.write(input.getBytes(StandardCharsets.UTF_8)); }
            assertTrue("CLI did not finish", process.waitFor(60, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(output));
        } finally { process.destroyForcibly(); }
    }

    private static String warning(int length) {
        return "Model has no trace within the scopes and maximum trace length (tl=" + length
                + "); assertions hold vacuously.";
    }

    @Test public void tooShortLassosWarnOnceAndLargerBoundsRestoreMeaningfulChecks() throws Exception {
        String source = "//# OPTIONS --tl=1\nA ?\n[ initially some A ]\n"
                + "[ G ((some A) <=> X (no A)) ]\n"
                + "assert [ F some A ]\nassert [ G some A ]\n";
        for (String backend : List.of("alloy", "z3")) {
            Run empty = run(backend, source, "", "-v", "--exit-code").status(0).contains(warning(1));
            assertEquals(empty.output(), 1, empty.output().split("assertions hold vacuously", -1).length - 1);
            run(backend, source, "", "-v", "--exit-code", "--tl", "2").status(2).nonvacuous();
            Run repl = run(backend, source, "check\ntl 2\ncheck\ntl 1\ncheck\nq\n", "--repl")
                    .status(0).contains(warning(1));
            assertEquals(repl.output(), 2, repl.output().split("assertions hold vacuously", -1).length - 1);
            assertFalse(repl.output(), repl.output().contains(warning(2)));
        }
    }

    @Test public void contradictionsWarnButStaticAndAssertionFreeModelsDoNot() throws Exception {
        for (String backend : List.of("alloy", "z3")) {
            run(backend, "//# OPTIONS --tl=3\nA\n[ G (1 = 0) ]\nassert [ 1 = 0 ]\n", "",
                    "-v", "--exit-code").status(0).contains(warning(3));
            run(backend, "//# OPTIONS --tl=1\nA\n[ G (1 = 0) ]\n", "", "-v", "--exit-code")
                    .status(0).nonvacuous();
            run(backend, "A\n[ 1 = 0 ]\nassert [ 1 = 0 ]\n", "", "-v", "--exit-code")
                    .status(0).nonvacuous();
        }
    }

    @Test public void validTracesAndExhaustedEnumerationDoNotWarn() throws Exception {
        for (String backend : List.of("alloy", "z3")) {
            String source = "//# OPTIONS --tl=1\nA\nassert [ G some A ]\n";
            run(backend, source, "", "-v", "--exit-code").status(0).nonvacuous();
            run(backend, source, "n\nn\ncheck\nq\n", "--repl").status(0).nonvacuous()
                    .contains("No more traces found");
        }
    }

    @Test public void divergingZ3ModelWarnsWithoutClaimingInfiniteTraceEmptiness() throws Exception {
        Run result = run("z3", "x -> integer := 0\n[ let old = x.dref in X (x = old + 1) ]\n"
                + "assert [ x >= 0 ]\n", "", "--tl", "3", "-v", "--exit-code")
                .status(0).contains(warning(3));
        assertFalse(result.output(), result.output().contains("no infinite trace"));
    }

    @Test public void undefinedZ3ResultsAreNotVacuousPasses() throws Exception {
        run("z3", "//# OPTIONS --tl=1\nx -> integer = 0\nassert [ 1 / x = 1 ]\n", "",
                "-v", "--exit-code").status(2).nonvacuous().contains("undefined");
    }

    @Test public void escapedAlloyCommandsCannotTurnCounterexamplesIntoVacuousPasses() throws Exception {
        for (String command : List.of("run { no univ }", "assert True { some univ }\ncheck True")) {
            String source = "//# OPTIONS --tl=1\nA\n[ G some A ]\nassert [ no A ]\n"
                    + "[alloy|" + command + " for 1 but 1..1 steps|]\n";
            run("alloy", source, "", "-v", "--exit-code").status(2).nonvacuous()
                    .contains("Counterexample of:");
            run("alloy", source + "[alloy|fact Impossible { no A }|]\n", "", "-v", "--exit-code")
                    .status(0).contains(warning(1));
        }
    }

    @Test public void alloyWarningReportsTheActiveEscapedCommandBound() throws Exception {
        String source = "//# OPTIONS --tl=1\nA\n[ G some A ]\nassert [ no A ]\n"
                + "[alloy|fact Impossible { no A }\nrun {} for 1";
        run("alloy", source + " but 1..3 steps|]\n", "", "-v", "--exit-code")
                .status(0).contains(warning(3));
        Run unspecified = run("alloy", source + "|]\n", "", "-v", "--exit-code")
                .status(0).contains("assertions hold vacuously");
        assertFalse(unspecified.output(), unspecified.output().contains("(tl="));
    }
}
