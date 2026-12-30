package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import org.clafer.ast.AstException;
import org.clafer.scope.Scope;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.mozilla.javascript.Context;
import org.mozilla.javascript.json.JsonParser;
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

    @Test public void commandLineCompletesSourceBoundsWithoutLosingEitherLimit() throws Exception {
        for (String backend : List.of("choco", "auto")) {
            assertWitnesses(List.of("EMPTY", "x=250"), run("//# OPTIONS --minint=200\n"
                    + "x -> integer ?\n[ x = 250 || x = 199 || no x ]\n", backend, List.of("--maxint=300")));
            assertWitnesses(List.of("EMPTY", "x=-250"), run("//# OPTIONS --maxint=-200\n"
                    + "x -> integer ?\n[ x = -250 || x = -199 || no x ]\n", backend, List.of("--minint=-300")));
            assertWitnesses(List.of("EMPTY", "x=250"), run("//# OPTIONS --minint=500 --maxint=100\n"
                    + "x -> integer ?\n[ x = 250 || no x ]\n", backend, List.of("--minint=200", "--maxint=300")));
            assertWitnesses(List.of("EMPTY", "x=250"), run("//# OPTIONS --minint=2147483648 --maxint=2147483649\n"
                    + "x -> integer ?\n[ x = 250 || no x ]\n", backend, List.of("--minint=200", "--maxint=300")));
        }
    }

    @Test public void scopeFileReplacesSourceBoundsBeforeCommandLineOverrides() throws Exception {
        String source = "//# OPTIONS --minint=200\nx -> integer ?\n[ x = 250 || x = 199 || no x ]\n";
        assertWitnesses(List.of("EMPTY", "x=199", "x=250"), run(source, "choco", List.of(), "[{\"int\":[0,300]}]"));
        // CLI max replaces only the upper endpoint, preserving the scope file's explicit minimum.
        assertWitnesses(List.of("EMPTY", "x=250"), run(source, "choco", List.of("--maxint=400"),
                "[{\"int\":[200,300]}]"));
        Path override = Files.writeString(temporary.newFile("override.cfr-scope").toPath(), "[{\"int\":[200,300]}]");
        assertWitnesses(List.of("EMPTY", "x=250"), run(source, "choco",
                List.of("--scope-file", override.toString(), "--maxint=400")));
    }

    @Test public void onlyInvalidFinalBoundsProduceDiagnostics() throws Exception {
        String source = "//# OPTIONS --minint=200\nx -> integer ?\n[ x = 250 || no x ]\n";
        for (Run run : List.of(run(source, "choco", List.of("--maxint=100")),
                run(source, "choco", List.of("--minint=400"), "[{\"int\":[0,300]}]"))) {
            assertEquals(run.output(), 1, run.status());
            assertTrue(run.output(), run.output().contains("Supply compatible --minint and --maxint"));
            assertFalse(run.output(), run.output().contains("Exception"));
            assertFalse(run.output(), run.output().contains("\tat "));
            assertEquals("", run.solutions());
        }
    }

    @Test public void escapeScopesStillPrecedeScopeFileAndCliOverrides() throws Exception {
        String source = "x -> integer ?\n[ x = 250 || x = 199 || no x ]\n[choco|intRange(200,300);|]\n";
        assertWitnesses(List.of("EMPTY", "x=250"), run(source, "choco", List.of("--minint=200")));
        assertWitnesses(List.of("EMPTY", "x=199", "x=250"), run(source, "choco", List.of(),
                "[{\"int\":[0,300]}]"));
        assertWitnesses(List.of("EMPTY"), run(source, "choco", List.of("--minint=200", "--maxint=249")));
    }

    @Test public void frontendConsumersAndFallbackSeeEffectiveBoundsAndUnchangedOtherDefaults() throws Exception {
        Path file = Files.writeString(temporary.newFile("effective.cfr").toPath(), "//# OPTIONS --minint=200\nx\n");
        var options = Main.optionParser().parse("--maxint=300");
        var read = Frontend.read(file.toFile(), options, System.out);
        for (Scope scope : List.of(read.getScope(), Utils.resolveScopes(file.toFile(), read, options))) {
            assertEquals(200, scope.getIntLow());
            assertEquals(300, scope.getIntHigh());
            assertTrue(scope.isIntLowExplicit());
            assertTrue(scope.isIntHighExplicit());
        }
        var fallback = Z3Cli.readFallback(file.toFile(), options).files().options();
        assertEquals(200, fallback.minInt().orElseThrow());
        assertEquals(300, fallback.maxInt().orElseThrow());
        Files.writeString(file, "//# OPTIONS --minint=-5 --maxint=20\nx\n");
        Scope scope = Frontend.read(file.toFile(), options, System.out).getScope();
        assertEquals(-5, scope.getIntLow());
        assertEquals(300, scope.getIntHigh());
        assertEquals(-5, scope.getMulLow());
        assertEquals(20, scope.getMulHigh());
        Files.writeString(file, "//# OPTIONS --minint=200\nx\n");
        Files.writeString(file.resolveSibling("effective.cfr-scope"), "[{\"int\":[200,300]},{\"mul\":[-1000,1000]}]");
        read = Frontend.read(file.toFile(), options, System.out);
        scope = Utils.resolveScopes(file.toFile(), read, options);
        assertEquals(-1000, scope.getMulLow());
        assertEquals(1000, scope.getMulHigh());
    }

    private static void assertWitnesses(List<String> expected, Run run) throws Exception {
        assertEquals(run.output(), 0, run.status());
        List<String> witnesses = new ArrayList<>();
        try (Context context = Context.enter()) {
            var parser = new JsonParser(context, context.initStandardObjects());
            for (String line : run.solutions().lines().toList()) {
                var model = (Map<?, ?>) parser.parseValue(line);
                var elements = (List<?>) model.get("elements");
                if (elements.isEmpty()) witnesses.add("EMPTY");
                else {
                    assertEquals(1, elements.size());
                    var x = (Map<?, ?>) elements.getFirst();
                    assertEquals("x", x.get("ident"));
                    witnesses.add("x=" + ((Number) x.get("value")).longValue());
                }
            }
        }
        Collections.sort(witnesses);
        assertEquals(run.output(), expected, witnesses);
    }

    private record Run(int status, String output, String solutions) {}

    private Run run(String source, String backend, List<String> args) throws Exception {
        return run(source, backend, args, null);
    }

    private Run run(String source, String backend, List<String> args, String scopeFile) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Path model = Files.writeString(dir.resolve("model.cfr"), source);
        if (scopeFile != null) Files.writeString(dir.resolve("model.cfr-scope"), scopeFile);
        Path output = dir.resolve("output.txt");
        Path solutions = dir.resolve("instances.json");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", model.toString(), "--backend", backend, "--json", "--output", solutions.toString()));
        command.addAll(args);
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(output.toFile()).start();
        try {
            process.getOutputStream().close();
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(output),
                    Files.exists(solutions) ? Files.readString(solutions) : "");
        } finally { process.destroyForcibly(); }
    }
}
