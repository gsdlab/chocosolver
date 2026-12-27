package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.mozilla.javascript.Context;
import org.mozilla.javascript.json.JsonParser;
import static org.junit.Assert.*;

public class ValidationOutputCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private static final String BOTH_CHOICES = "x ?\nassert [ no x ]\nassert [ x ]\n";
    private static final String EMPTY = "{\"formatVersion\":2,\"elements\":[]}";
    private static final String PRESENT = "{\"formatVersion\":2,\"elements\":[{\"ident\":\"x\",\"uid\":\"x\",\"declarationUid\":\"x\","
            + "\"cardMin\":0,\"cardMax\":1,\"elements\":[]}]}";

    @Test public void jsonWritesEmptyAndNonemptyCounterexamplesToOutputFile() throws Exception {
        Run run = run("cfr", BOTH_CHOICES, "--json");
        assertEquals(Set.of(EMPTY, PRESENT), jsonLines(run.counterexamples()));
        assertEquals(2, run.counterexamples().lines().count());
        assertEquals(2, run.stdout().lines().filter("Failed assertion(s):"::equals).count());
        assertTrue(run.stdout(), run.stdout().contains("Generated all 2 counterexample(s)"));
        assertFalse(run.stdout(), run.stdout().contains("\"elements\""));
    }

    @Test public void jsonPreservesHierarchyTypesReferencesAndDistinctNames() throws Exception {
        Run run = run("cfr", "abstract P\n  name ?\nY : P\nA\n  name\n  r -> P\n"
                + "  b -> integer\n  [ b = 3 ]\n[ no Y.name ]\nassert [ no A ]\n",
                "--json", "--prettify");
        String expected = "{\"formatVersion\":2,\"elements\":[{\"ident\":\"Y\",\"uid\":\"Y\",\"declarationUid\":\"Y\",\"super\":\"P\","
                + "\"cardMin\":1,\"cardMax\":1,\"elements\":[]},"
                + "{\"ident\":\"A\",\"uid\":\"A\",\"declarationUid\":\"A\",\"cardMin\":1,\"cardMax\":1,\"elements\":["
                + "{\"ident\":\"name\",\"uid\":\"A__name\",\"declarationUid\":\"A__name\",\"cardMin\":1,\"cardMax\":1,\"elements\":[]},"
                + "{\"ident\":\"r\",\"uid\":\"r\",\"declarationUid\":\"r\",\"reference\":\"P\",\"cardMin\":1,\"cardMax\":1,"
                + "\"value\":\"Y\",\"elements\":[]},"
                + "{\"ident\":\"b\",\"uid\":\"b\",\"declarationUid\":\"b\",\"reference\":\"integer\",\"cardMin\":1,\"cardMax\":1,"
                + "\"value\":3,\"elements\":[]}]}]}";
        assertEquals(Set.of(expected), jsonLines(run.counterexamples()));
        assertEquals(1, run.counterexamples().lines().count());
    }

    @Test public void jsonAlsoWorksForJavascriptInputAndShortOption() throws Exception {
        Run run = run("js", "defaultScope(1);\nx = Clafer(\"x\").withCard(0, 1);\n"
                + "assert(none(global(x)));\nassert(some(global(x)));\n", "-j");
        assertEquals(Set.of(EMPTY, PRESENT), jsonLines(run.counterexamples()));
        assertEquals(2, run.counterexamples().lines().count());
    }

    @Test public void passingAssertionsProduceNoJsonCounterexamples() throws Exception {
        Run run = run("cfr", "x\nassert [ x ]\n", "--json");
        assertEquals("", run.counterexamples());
        assertTrue(run.stdout(), run.stdout().contains("No counterexamples found within the scope."));
    }

    @Test public void modelsWithoutAssertionsProduceNoJsonCounterexamples() throws Exception {
        Run run = run("cfr", "x ?\n", "--json");
        assertEquals("", run.counterexamples());
        assertFalse(run.stdout(), run.stdout().contains("Failed assertion(s):"));
    }

    @Test public void textCounterexampleFormattingIsPreserved() throws Exception {
        for (String[] options : List.of(new String[0], new String[]{"--prettify"})) {
            Run run = run("cfr", BOTH_CHOICES, options);
            assertEquals(2, run.stdout().lines().filter("Failed assertion(s):"::equals).count());
            for (int i = 1; i <= 2; i++) {
                assertTrue(run.counterexamples(), run.counterexamples().contains("=== Counterexample " + i + " Begin ==="));
                assertTrue(run.counterexamples(), run.counterexamples().contains("--- Counterexample " + i + " End ---"));
            }
            assertFalse(run.counterexamples(), run.counterexamples().contains("\"elements\""));
            assertTrue(run.counterexamples(), run.counterexamples().lines().anyMatch(line -> line.strip().equals("x")));
        }
    }

    private static Set<String> jsonLines(String text) throws Exception {
        // Parse every line, so text banners or blank lines cannot masquerade as JSON output.
        Set<String> lines = new HashSet<>();
        try (Context context = Context.enter()) {
            JsonParser parser = new JsonParser(context, context.initStandardObjects());
            for (String line : text.lines().toList()) {
                parser.parseValue(line);
                assertTrue("Duplicate counterexample: " + line, lines.add(line));
            }
        }
        return lines;
    }

    private record Run(String stdout, String counterexamples) {}

    private Run run(String extension, String source, String... options) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Path model = Files.writeString(dir.resolve("model." + extension), source);
        Path stdout = dir.resolve("stdout.txt"), stderr = dir.resolve("stderr.txt"), output = dir.resolve("counterexamples.txt");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", model.toString(), "--backend", "choco", "-v", "--output", output.toString()));
        command.addAll(List.of(options));
        Process process = new ProcessBuilder(command).redirectOutput(stdout.toFile()).redirectError(stderr.toFile()).start();
        try {
            process.getOutputStream().close();
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            String diagnostics = Files.readString(stdout), errors = Files.readString(stderr);
            assertEquals(diagnostics + errors, 0, process.exitValue());
            assertEquals("", errors);
            return new Run(diagnostics, Files.readString(output));
        } finally {
            process.destroyForcibly();
        }
    }
}
