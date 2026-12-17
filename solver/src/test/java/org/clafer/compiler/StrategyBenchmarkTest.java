package org.clafer.compiler;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import org.clafer.cli.Frontend;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class StrategyBenchmarkTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private Path model(String name, String source) throws Exception {
        Path path = temporary.getRoot().toPath().resolve(name);
        Files.createDirectories(path.getParent());
        Files.writeString(path, source);
        return path;
    }

    @Test public void nativeCountsAndFrontsMatchExistingJavascriptInputs() throws Exception {
        for (boolean optimize : new boolean[]{false, true}) {
            Path nativeModel = model("model.cfr", "A ?\n" + (optimize ? "<< maximize #A >>\n" : ""));
            Path legacyModel = model("model.js", "defaultScope(1);\nA = Clafer('A').withCard(0, 1);\n"
                    + (optimize ? "max(card(global(A)));\n" : ""));
            String[] nativeRow = StrategyBenchmark.run(nativeModel.toFile(), 100, 5000).split(",", -1);
            String[] legacyRow = StrategyBenchmark.run(legacyModel.toFile(), 100, 5000).split(",", -1);
            assertEquals("done", nativeRow[0]);
            assertEquals(optimize ? "1" : "2", nativeRow[1]);
            assertEquals(legacyRow[0], nativeRow[0]);
            assertEquals(legacyRow[1], nativeRow[1]);
            assertEquals(legacyRow[5], nativeRow[5]);
            assertEquals(optimize ? "[1]" : "", nativeRow[5]);
        }
    }

    @Test public void importedObjectivesAndPathsWithSpacesWork() throws Exception {
        model("models with spaces/lib/objectives.cfr", "value -> integer\n"
                + "[ value >= 0 && value <= 2 ]\n<< maximize value >>\n");
        Path file = model("models with spaces/main.cfr",
                "//# OPTIONS --import=lib/objectives.cfr\nA\n");
        assertEquals(1, StrategyBenchmark.read(file.toFile()).getObjectives().length);
        String[] row = StrategyBenchmark.run(file.toFile(), 100, 5000).split(",", -1);
        assertEquals("done", row[0]);
        assertEquals("[2]", row[5]);
        assertFalse(Files.exists(file.resolveSibling("main.js")));
    }

    @Test public void invalidAndUnsupportedNativeModelsNeverReadAdjacentJavascript() throws Exception {
        for (String source : new String[]{"A : Missing\n", "A ?\n[ F A ]\n"}) {
            Path file = model("rejected.cfr", source);
            Path js = model("rejected.js", "defaultScope(1); A = Clafer('A').withCard(1, 1);\n");
            String preserved = Files.readString(js);
            assertThrows(Frontend.ModelException.class, () -> StrategyBenchmark.read(file.toFile()));
            assertEquals(preserved, Files.readString(js));
        }
    }

    @Test public void unsatisfiabilityAndInstanceCapsRemainDistinct() throws Exception {
        Path impossible = model("impossible.cfr", "A\n[ no A ]\n");
        assertTrue(StrategyBenchmark.run(impossible.toFile(), 100, 5000).startsWith("done,0,"));
        assertTrue(StrategyBenchmark.run(impossible.toFile(), 100, 5000, true).startsWith("done,0,"));
        Path two = model("two.cfr", "A ?\n");
        // First-N workload (A) completes once N instances are found.
        assertTrue(StrategyBenchmark.run(two.toFile(), 1, 5000, false).startsWith("done,1,"));
        // Exhaustive workloads (B/C) mark a cap as incomplete only when more instances remain.
        assertTrue(StrategyBenchmark.run(two.toFile(), 1, 5000, true).startsWith("limit,1,"));
        assertTrue(StrategyBenchmark.run(two.toFile(), 2, 5000, true).startsWith("done,2,"));
    }

    @Test public void commandReportsFailuresAndKeepsCsvNamesIntact() throws Exception {
        Path bad = model("invalid, model.cfr", "A : Missing\n");
        Path good = model("valid model.cfr", "A\n");
        var output = new ByteArrayOutputStream();
        var errors = new ByteArrayOutputStream();
        PrintStream previousOut = System.out, previousErr = System.err;
        var previousStrategy = ClaferCompiler.intStrategyOverride;
        try (var out = new PrintStream(output, true, StandardCharsets.UTF_8);
             var err = new PrintStream(errors, true, StandardCharsets.UTF_8)) {
            System.setOut(out);
            System.setErr(err);
            StrategyBenchmark.main(new String[]{"minDomLB", "100", "5000", bad.toString(), good.toString()});
        } finally {
            System.setOut(previousOut);
            System.setErr(previousErr);
        }
        String rows = output.toString(StandardCharsets.UTF_8);
        assertTrue(rows, rows.contains("\"invalid, model\",minDomLB,error,0,0,0,0,ModelException"));
        assertTrue(rows, rows.contains("valid model,minDomLB,done,1,"));
        assertTrue(errors.toString(StandardCharsets.UTF_8).contains("Missing"));
        assertSame(previousStrategy, ClaferCompiler.intStrategyOverride);
        assertEquals("\"a\"\"b,c\"", StrategyBenchmark.csv("a\"b,c"));
    }
}
