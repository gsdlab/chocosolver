package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.clafer.ast.AstException;
import org.clafer.scope.Scope;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class SingleIntegerBoundCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    @Test public void missingOppositeBoundProducesActionableDiagnostic() throws Exception {
        for (String backend : List.of("choco", "auto")) {
            for (boolean inSource : List.of(false, true)) {
                for (boolean lower : List.of(false, true)) {
                    String option = lower ? "--minint=200" : "--maxint=-200";
                    String source = (inSource ? "//# OPTIONS " + option + "\n" : "")
                            + "x -> integer ?\n[ x = " + (lower ? "250" : "-250") + " || no x ]\n";
                    Run run = run(source, backend, inSource ? List.of() : List.of(option));
                    assertEquals(run.output(), 1, run.status());
                    assertTrue(run.output(), run.output().contains(lower
                            ? "Supply --maxint at least 200" : "Supply --minint at most -200"));
                    assertFalse(run.output(), run.output().contains("Exception"));
                    assertFalse(run.output(), run.output().contains("\tat "));
                    assertFalse(run.output(), run.output().contains("Generated"));
                }
            }
        }
    }

    @Test public void conflictingExplicitBoundsProduceNormalDiagnostic() throws Exception {
        for (boolean inSource : List.of(false, true)) {
            Run run = run((inSource ? "//# OPTIONS --minint=200 --maxint=127\n" : "")
                    + "x -> integer ?\n", "choco", inSource ? List.of()
                    : List.of("--minint=200", "--maxint=127"));
            assertEquals(run.output(), 1, run.status());
            assertTrue(run.output(), run.output().contains("Supply compatible --minint and --maxint"));
            assertFalse(run.output(), run.output().contains("Exception"));
            assertFalse(run.output(), run.output().contains("\tat "));
        }
    }

    @Test public void boundaryChecksAvoidOverflowAndKeepValidEndpointFlags() {
        for (boolean hasRange : List.of(false, true)) {
            Scope original = Scope.builder().defaultIntLow(-128).defaultIntHigh(127).toScope();
            for (int lower : new int[]{128, 200, Integer.MAX_VALUE}) {
                var error = assertThrows(AstException.class, () -> Utils.resolveScopes(original, hasRange,
                        Main.optionParser().parse("--minint=" + lower)));
                assertTrue(error.getMessage(), error.getMessage().contains("Supply --maxint at least " + lower));
            }
            for (int upper : new int[]{-1, -200, Integer.MIN_VALUE}) {
                var error = assertThrows(AstException.class, () -> Utils.resolveScopes(original, hasRange,
                        Main.optionParser().parse("--maxint=" + upper)));
                assertTrue(error.getMessage(), error.getMessage().contains("Supply --minint at most " + upper));
            }
            Scope lower = Utils.resolveScopes(original, hasRange, Main.optionParser().parse("--minint=127"));
            assertEquals(127, lower.getIntLow());
            assertEquals(127, lower.getIntHigh());
            assertTrue(lower.isIntLowExplicit());
            assertFalse(lower.isIntHighExplicit());
            Scope upper = Utils.resolveScopes(original, hasRange,
                    Main.optionParser().parse("--maxint=" + Integer.MAX_VALUE));
            assertEquals(Integer.MIN_VALUE, upper.getIntLow());
            assertEquals(Integer.MAX_VALUE, upper.getIntHigh());
            assertFalse(upper.isIntLowExplicit());
            assertTrue(upper.isIntHighExplicit());
        }
    }

    private record Run(int status, String output) {}

    private Run run(String source, String backend, List<String> args) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Path model = Files.writeString(dir.resolve("model.cfr"), source);
        Path output = dir.resolve("output.txt");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", model.toString(), "--backend", backend));
        command.addAll(args);
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(output.toFile()).start();
        try {
            process.getOutputStream().close();
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(output));
        } finally { process.destroyForcibly(); }
    }
}
