package org.clafer.frontend;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class ModelJsonTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private record Run(int code, String out) {}
    private Run run(String source, String... args) {
        var output = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(output, true, StandardCharsets.UTF_8),
                temporary.getRoot().toPath().resolve("unavailable-compiler").toString()).run(List.of(args));
        return new Run(code, output.toString(StandardCharsets.UTF_8));
    }
    @Test public void richJsonKeepsTypedCapturedBindingsAndNestedAssertions() {
        Run result = run("A 2\n  n -> integer\n  assert [ let old = n.dref in old = n.dref ]\n",
                "-m", "json", "-so");
        assertEquals(result.out(), 0, result.code());
        assertTrue(result.out(), result.out().startsWith("{\"iModule\":"));
        assertTrue(result.out(), result.out().contains("\"tag\":\"ILet\""));
        assertTrue(result.out(), result.out().contains("\"tag\":\"CapturedBind\""));
        assertTrue(result.out(), result.out().contains("\"tag\":\"TMap\""));
        assertTrue(result.out(), result.out().contains("\"_isHard\":false"));
    }
    @Test public void jsonAndOtherNativeModesShareArtifactsAndMetadata() throws Exception {
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), "A\n");
        Run result = run("", "-m", "html", "-m", "json", "-m", "clafer", "--meta-data", "-s", file.toString());
        assertEquals(result.out(), 0, result.code());
        assertEquals("", result.out());
        for (String extension : List.of("json", "html", "des.cfr", "des.cfr-scope", "cfr-map"))
            assertTrue(extension, Files.isRegularFile(file.resolveSibling("model." + extension)));
        result = run("A\n", "-m", "clafer", "-m", "json", "-so");
        assertEquals(result.out(), 0, result.code());
        assertTrue(result.out(), result.out().indexOf("\"iModule\"") < result.out().indexOf("//# OPTIONS"));
    }
    @Test public void importsAndTabsKeepOriginalFilePositions() throws Exception {
        Path library = Files.writeString(temporary.getRoot().toPath().resolve("lib.cfr"), "abstract T\n\tchild\n");
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"),
                "//# OPTIONS --import=lib.cfr\nA : T\n");
        Run result = run("", "-m", "json", "-so", file.toString());
        assertEquals(result.out(), 0, result.code());
        assertTrue(result.out(), result.out().contains("\"file\":" + ClaferCommand.json(library.toString())
                + ",\"start\":{\"line\":2,\"column\":9}"));
        assertTrue(result.out(), result.out().contains("\"file\":" + ClaferCommand.json(file.toString())
                + ",\"start\":{\"line\":2,\"column\":1}"));
    }
    @Test public void jsonEscapesRawControlCharactersInStrings() {
        Run result = run("s -> string = \"line1\n\tline2\"\n", "-m", "json", "-so");
        assertEquals(result.out(), 0, result.code());
        String json = result.out().strip();
        assertEquals(json, 1, json.lines().count());
        assertFalse(json, json.contains("\t"));
        assertTrue(json, json.contains("\"_istr\":\"\\\"line1\\n\\tline2\\\"\""));
        assertEquals("\"\\b\\f\\n\\r\\t\\u0000\\\"\\\\\"", ClaferCommand.json("\b\f\n\r\t\0\"\\"));
    }
    @Test public void coreLoweringWorksWithoutHaskellAndCombinesWithPresentation() throws Exception {
        Run result = run("A ?\n[ no A ]\n", "-m", "json", "--core", "-so");
        assertEquals(result.out(), 0, result.code());
        assertTrue(result.out(), result.out().contains("\"iModule\""));
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("rich.cfr"), "final A\n");
        result = run("", "-m", "json", "-m", "html", "--core", file.toString());
        assertEquals(result.out(), 0, result.code());
        assertTrue(Files.exists(file.resolveSibling("rich.html")));
        String json = Files.readString(file.resolveSibling("rich.json"));
        assertTrue(json, json.contains("\"_final\":false"));
        assertFalse(json, json.contains("_eOrigin"));
        assertTrue(json, json.contains("\"_op\":\"X\""));
    }

    @Test public void provenanceIsOptInAndPointsIntoImportedSource() throws Exception {
        Path library = Files.writeString(temporary.getRoot().toPath().resolve("lib.cfr"), "enum T = a | b\nfinal item -> T\n");
        Path model = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), "//# OPTIONS --import=lib.cfr\nA\n");
        Run result = run("", "-m", "json", "--core", "--record-provenance", "-so", model.toString());
        assertEquals(result.out(), 0, result.code());
        assertTrue(result.out(), result.out().contains("\"_cOrigin\":{\"_construct\":\"enum\""));
        assertTrue(result.out(), result.out().contains("\"_eOrigin\":{\"_construct\":\"final\""));
        assertTrue(result.out(), result.out().contains("\"_originPos\":{\"file\":" + ClaferCommand.json(library.toString())
                + ",\"start\":{\"line\":2,\"column\":1}"));
        result = run("final A\n", "-m", "json", "--record-provenance", "-so");
        assertEquals(result.out(), 0, result.code());
        assertFalse(result.out(), result.out().contains("_eOrigin"));
    }
}
