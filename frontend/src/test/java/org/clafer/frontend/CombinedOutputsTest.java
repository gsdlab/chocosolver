package org.clafer.frontend;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;
import static org.junit.Assume.assumeFalse;

public class CombinedOutputsTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private record Run(int code, String out) {}
    private Run run(String source, String executable, String... args) {
        var bytes = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), executable).run(List.of(args));
        return new Run(code, bytes.toString(StandardCharsets.UTF_8));
    }
    private Run nativeRun(String source, String... args) {
        return run(source, temporary.getRoot().toPath().resolve("unavailable-compiler").toString(), args);
    }
    private Path model(String source) throws IOException {
        return Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), source);
    }
    private String output(String extension) throws IOException {
        return Files.readString(temporary.getRoot().toPath().resolve("model." + extension));
    }
    @Test public void combinedArtifactsMatchIndividualNativeModes() throws Exception {
        Files.writeString(temporary.getRoot().toPath().resolve("lib.cfr"), "abstract T\n  child ?\n");
        Path source = model("//# OPTIONS --import=lib.cfr\nA : T\n[ G some A ]\n");
        var individual = new LinkedHashMap<String, String>();
        for (String mode : List.of("alloy", "clafer", "html", "graph", "cvlgraph")) {
            Run run = nativeRun("", "-m", mode, "-s", source.toString());
            assertEquals(run.out(), 0, run.code());
            String extension = switch (mode) { case "alloy" -> "als"; case "clafer" -> "des.cfr";
                case "graph" -> "dot"; case "cvlgraph" -> "cvl.dot"; default -> mode; };
            individual.put(extension, output(extension));
            Files.delete(temporary.getRoot().toPath().resolve("model." + extension));
        }
        Run run = nativeRun("", "-m", "cvlgraph", "-m", "clafer", "-m", "alloy", "-m", "html",
                "-m", "graph", "-m", "html", "-s", source.toString());
        assertEquals(run.out(), 0, run.code());
        assertEquals("", run.out());
        for (var entry : individual.entrySet()) assertEquals(entry.getValue(), output(entry.getKey()));
    }
    @Test public void explicitCoreMetadataAndHtmlDirectivesWorkTogether() throws Exception {
        Path source = model("//# STATS\nfinal A\n");
        Run run = nativeRun("", "-m", "html", "-m", "clafer", "--core", "--record-provenance",
                "--meta-data", "--add-comments", "--self-contained", source.toString());
        assertEquals(run.out(), 0, run.code());
        assertTrue(output("core.cfr").contains("--core"));
        assertTrue(output("core.cfr").contains("// final"));
        assertTrue(output("core.cfr-scope").contains("\"lpqName\": \"A\""));
        assertTrue(output("cfr-map").contains("\"uid\":\"A\""));
        assertTrue(output("html").contains("class=\"statistics\""));
        assertTrue(output("html").contains("<html"));
        assertEquals(1, run.out().lines().filter(l -> l.startsWith("All clafers:")).count());
    }
    @Test public void consoleUsesCompilerModeOrderAndStatisticsOnlyOnce() {
        Run run = nativeRun("A\n", "-m", "html", "-m", "graph", "-m", "clafer", "-m", "alloy");
        assertEquals(run.out(), 0, run.code());
        // One console statistics block, plus the established statistics comment in Alloy.
        assertEquals(2, run.out().lines().filter(l -> l.startsWith("All clafers:")).count());
        int alloy = run.out().indexOf("open util/integer");
        int explicit = run.out().indexOf("//# OPTIONS --explicit");
        int html = run.out().indexOf("class=\"claferDecl\"");
        int graph = run.out().indexOf("digraph");
        assertTrue(run.out(), alloy >= 0 && explicit > alloy && html > explicit && graph > html);
    }
    @Test public void invalidMixedRequestWritesOnlyTheHtmlErrorReport() throws Exception {
        Path source = model("A : Missing\n");
        Run run = nativeRun("", "-m", "clafer", "-m", "html", "-m", "graph", source.toString());
        assertNotEquals(0, run.code());
        assertTrue(output("html").contains("error"));
        assertFalse(Files.exists(temporary.getRoot().toPath().resolve("model.des.cfr")));
        assertFalse(Files.exists(temporary.getRoot().toPath().resolve("model.dot")));
    }
    @Test public void unsupportedAlloyFailsNativelyWithoutPartialArtifacts() throws Exception {
        Path source = model("x -> decimal = 0.1\n");
        Run run = nativeRun("", "-m", "clafer", "-m", "html", "-m", "alloy", source.toString());
        assertNotEquals(0, run.code());
        assertFalse(Files.exists(temporary.getRoot().toPath().resolve("model.des.cfr")));
        assertFalse(Files.exists(temporary.getRoot().toPath().resolve("model.html")));
        String input = "x -> decimal = 0.1\n";
        run = nativeRun(input, "-m", "clafer", "-m", "alloy", "-s");
        assertEquals(run.out(), 1, run.code());
        assertTrue(run.out(), run.out().contains("Compile error at <stdin>:1:"));
        assertTrue(run.out(), run.out().contains("Alloy generation does not support"));
    }
    @Test public void retiredRequestDoesNotForwardConsumedStdin() throws Exception {
        assumeFalse(File.separatorChar == '\\');
        Path stub = Files.writeString(temporary.getRoot().toPath().resolve("compiler"), "#!/bin/sh\ncat\n");
        assertTrue(stub.toFile().setExecutable(true));
        String input = "//# OPTIONS -m choco\nA\n";
        Run run = run(input, stub.toString(), "-s");
        assertEquals(run.out(), 1, run.code());
        assertTrue(run.out(), run.out().contains("Choco-solver JavaScript export (-m choco) has been retired"));
        assertFalse(run.out().contains(input));
    }
    @Test public void stdinCoreProvenanceWorksAndMetadataRequiresAnInputFile() {
        Run core = nativeRun("final A\n", "-m", "clafer", "-m", "html", "--core", "--record-provenance", "-s");
        assertEquals(core.out(), 0, core.code());
        assertTrue(core.out(), core.out().contains("<stdin>"));
        Run meta = nativeRun("A\n", "-m", "clafer", "-m", "html", "--meta-data", "-s");
        assertEquals(1, meta.code());
        assertTrue(meta.out(), meta.out().contains("--meta-data requires an input file"));
    }
}
