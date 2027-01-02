package org.clafer.cli;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class AutoIntegerRangeTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private static String model(int terms) {
        return "x -> integer\n[ x in 1, 2 ]\n[ "
                + String.join(" + ", Collections.nCopies(terms, "x.dref")) + " >= 0 ]\n";
    }

    @Test public void autoRetriesRangeFailureButKeepsOrdinarySolvingAndUnsat() throws Exception {
        var fallback = run(model(22), "", "--backend", "auto", "--noprint");
        assertEquals(fallback.toString(), 0, fallback.code());
        assertTrue(fallback.err(), fallback.err().contains("Falling back to Z3"));
        assertTrue(fallback.out(), fallback.out().contains("Generated 2 instance(s)"));
        for (String source : List.of(model(12), model(12) + "[ x = 3 ]\n")) {
            var ordinary = run(source, "", "--noprint");
            assertEquals(ordinary.toString(), 0, ordinary.code());
            assertFalse(ordinary.err(), ordinary.err().contains("Falling back"));
            assertTrue(ordinary.out(), ordinary.out().contains(source.contains("x = 3")
                    ? "Generated 0 instance(s)" : "Generated 2 instance(s)"));
        }
    }

    @Test public void escapeConstraintsAreNeverDiscardedByAutomaticFallback() throws Exception {
        var escaped = run(model(22) + "[choco|Constraint(some(global($x)));|]\n", "", "--backend", "auto", "--noprint");
        assertEquals(escaped.toString(), 1, escaped.code());
        assertTrue(escaped.err(), escaped.err().contains("outside the representable integer range"));
        assertFalse(escaped.err(), escaped.err().contains("Falling back"));

        var numeric = run("x -> real\n[choco|Constraint(none(global($x)));|]\n", "", "--backend", "auto", "--noprint");
        assertEquals(numeric.toString(), 1, numeric.code());
        assertTrue(numeric.out(), numeric.out().contains("does not solve real"));
        assertFalse(numeric.out(), numeric.out().contains("Solving with Z3"));
    }

    @Test public void explicitChocoAndUnsupportedZ3OptionsRemainErrors() throws Exception {
        var choco = run(model(22), "", "--backend", "choco", "--noprint");
        assertEquals(choco.toString(), 1, choco.code());
        assertTrue(choco.err(), choco.err().contains("outside the representable integer range"));
        assertFalse(choco.err(), choco.err().contains("Falling back"));
        var search = run(model(22), "", "--search", "PreferSmallerInstances");
        assertEquals(search.toString(), 1, search.code());
        assertTrue(search.err(), search.err().contains("--search configures Choco-solver"));
        assertFalse(search.out(), search.out().contains("Generated"));
    }

    @Test public void fallbackSupportsObjectivesAndAssertions() throws Exception {
        var optimal = run(model(22) + "<< maximize x >>\n", "", "--moo");
        assertEquals(optimal.toString(), 0, optimal.code());
        assertTrue(optimal.out(), optimal.out().contains("Generated 1 Pareto-optimal instance(s)"));
        // --moo prints Choco-solver's text whichever backend optimizes
        assertTrue(optimal.out(), optimal.out().contains("x -> int = 2 \n"));
        var assertions = run(model(22) + "assert [ x = 1 ]\nassert [ x >= 1 ]\n", "", "-v");
        assertEquals(assertions.toString(), 0, assertions.code());
        assertTrue(assertions.out(), assertions.out().contains("counterexample"));
        assertTrue(assertions.out(), assertions.out().contains("holds"));
    }

    @Test public void fallbackKeepsDiagnosticsOutOfSavedInstancesAndHandlesReplStartup() throws Exception {
        Path output = temporary.newFile("instances.jsonl").toPath();
        var saved = run(model(22), "", "--json", "--output", output.toString());
        assertEquals(saved.toString(), 0, saved.code());
        assertTrue(saved.err(), saved.err().contains("Falling back"));
        var lines = Files.readAllLines(output);
        assertEquals(2, lines.size());
        assertTrue(lines.toString(), lines.stream().allMatch(line -> line.startsWith("{")));
        var repl = run(model(22), "q\n", "--repl");
        assertEquals(repl.toString(), 0, repl.code());
        assertTrue(repl.err(), repl.err().contains("Falling back"));
        assertTrue(repl.out(), repl.out().contains("Z3"));
        assertTrue(repl.out(), repl.out().contains("x -> 1") || repl.out().contains("x -> 2"));
    }

    @Test public void automaticFallbackDoesNotRestartAnActiveRepl() throws Exception {
        var repl = run(model(12), "m 1000000000\nx x\nq\n", "--repl");
        assertTrue(repl.toString(), repl.out().contains("Choco>"));
        assertTrue(repl.toString(), (repl.out() + repl.err()).contains("integer addition requires bounds"));
        assertFalse(repl.toString(), repl.err().contains("Falling back"));
        assertFalse(repl.toString(), repl.out().contains("Z3>"));
    }

    @Test public void fallbackCarriesChocoIntegerBoundsIncludingTheInferredLowerEndpoint() throws Exception {
        Path file = Files.writeString(temporary.newFile("bounds.cfr").toPath(), model(22));
        var parser = Main.optionParser();
        var options = parser.parse("--file", file.toString(), "--maxint", "100000000");
        var bounds = Z3Cli.readFallback(file.toFile(), options).files().options();
        assertEquals(-100000001, bounds.minInt().orElseThrow());
        assertEquals(100000000, bounds.maxInt().orElseThrow());
        Path scope = Files.writeString(temporary.newFile("bounds.cfr-scope").toPath(), "[{\"int\":[-3,100000000]}]");
        options = parser.parse("--file", file.toString());
        bounds = Z3Cli.readFallback(file.toFile(), options).files().options();
        assertEquals(-3, bounds.minInt().orElseThrow());
        assertEquals(100000000, bounds.maxInt().orElseThrow());
        // A later REPL reload must reread the scope file, rather than freezing the first bounds.
        Files.writeString(scope, "[{\"int\":[-5,10]}]");
        bounds = Z3Cli.readFallback(file.toFile(), options).files().options();
        assertEquals(-5, bounds.minInt().orElseThrow());
        assertEquals(10, bounds.maxInt().orElseThrow());
    }

    @Test public void autoFallsBackToZ3OnScaledSetSumAndWideScopeRangeErrors() throws Exception {
        String scaled = """
                Item 3
                  w -> integer
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        var choco = runRaw(scaled, "", "--backend", "choco", "--minint=-300000000", "--maxint=300000000", "-n", "1");
        assertEquals(choco.toString(), 1, choco.code());
        assertTrue(choco.err(), choco.err().contains("outside the representable integer range"));

        var auto = runRaw(scaled, "", "--backend", "auto", "--minint=-300000000", "--maxint=300000000", "-n", "1");
        assertEquals(auto.toString(), 0, auto.code());
        assertTrue(auto.err(), auto.err().contains("Falling back to Z3"));
        assertTrue(auto.out(), auto.out().contains("Generated 1 instance(s)"));

        var wideScope = runRaw("w -> integer\n", "", "--backend", "auto", "--minint=-2000000000", "--maxint=2000000000", "-n", "1");
        assertEquals(wideScope.toString(), 0, wideScope.code());
        assertTrue(wideScope.err(), wideScope.err().contains("Falling back to Z3"));
        assertTrue(wideScope.out(), wideScope.out().contains("Generated 1 instance(s)"));
    }

    @Test public void productDisjunctionSolvesDirectlyOrFallsBackCleanlyOnCompoundOverflow() throws Exception {
        String reproducer = """
                x -> integer
                y -> integer
                [ x >= 60000 ]
                [ y = x * x || y = 5 ]
                """;
        var choco = runRaw(reproducer, "", "--backend", "choco", "--minint=-100000000", "--maxint=100000000", "-n", "1");
        assertEquals(choco.toString(), 0, choco.code());
        assertTrue(choco.out(), choco.out().contains("Generated 1 instance(s)"));
        assertTrue(choco.out(), choco.out().contains("y -> int = 5"));

        var auto = runRaw(reproducer, "", "--backend", "auto", "--minint=-100000000", "--maxint=100000000", "-n", "1");
        assertEquals(auto.toString(), 0, auto.code());
        assertFalse(auto.err(), auto.err().contains("Falling back"));
        assertTrue(auto.out(), auto.out().contains("Generated 1 instance(s)"));

        String compoundOverflow = """
                x -> integer
                y -> integer
                [ x >= 60000 ]
                [ y = x * x + 1 || y = 5 ]
                """;
        var chocoErr = runRaw(compoundOverflow, "", "--backend", "choco", "--minint=-100000000", "--maxint=100000000", "-n", "1");
        assertEquals(chocoErr.toString(), 1, chocoErr.code());
        assertTrue(chocoErr.err(), chocoErr.err().contains("outside the representable integer range"));

        var autoFallback = runRaw(compoundOverflow, "", "--backend", "auto", "--minint=-100000000", "--maxint=100000000", "-n", "1");
        assertEquals(autoFallback.toString(), 0, autoFallback.code());
        assertTrue(autoFallback.err(), autoFallback.err().contains("Falling back to Z3"));
        assertTrue(autoFallback.out(), autoFallback.out().contains("Generated 1 instance(s)"));
    }

    private record Result(int code, String out, String err) {}

    private Result run(String source, String input, String... options) throws Exception {
        var all = new ArrayList<String>(List.of("--maxint", "100000000", "-n", "3"));
        Collections.addAll(all, options);
        return runRaw(source, input, all.toArray(String[]::new));
    }

    private Result runRaw(String source, String input, String... options) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Path file = Files.writeString(dir.resolve("model.cfr"), source);
        Path stdout = dir.resolve("stdout.txt"), stderr = dir.resolve("stderr.txt");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", file.toString()));
        Collections.addAll(command, options);
        Process process = new ProcessBuilder(command).redirectOutput(stdout.toFile()).redirectError(stderr.toFile()).start();
        try {
            process.getOutputStream().write(input.getBytes(StandardCharsets.UTF_8));
            process.getOutputStream().close();
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            return new Result(process.exitValue(), Files.readString(stdout), Files.readString(stderr));
        } finally { process.destroyForcibly(); }
    }
}
