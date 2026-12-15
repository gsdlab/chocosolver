package org.clafer.frontend;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class AlloyMetadataTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private String run(Path model, String... options) {
        List<String> args = new ArrayList<>(List.of(options)); args.add(model.toString());
        var output = new ByteArrayOutputStream();
        int code = new ClaferCommand(InputStream.nullInputStream(), new PrintStream(output, true, StandardCharsets.UTF_8),
                temporary.getRoot().toPath().resolve("unavailable-compiler").toString()).run(args);
        assertEquals(output.toString(StandardCharsets.UTF_8), 0, code);
        return output.toString(StandardCharsets.UTF_8);
    }
    @Test public void metadataMatchesCompilerScopeContractAndPreservesExplicitScopes() throws Exception {
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), "A 1..2\n  B ?\n[ some A.B ]\n");
        assertEquals("", run(file, "-m", "alloy", "-m", "clafer", "--meta-data", "-s"));
        assertEquals("[{\"lpqName\":\"A\",\"scope\":2},{\"lpqName\":\"B\",\"scope\":2}]",
                Files.readString(file.resolveSibling("model.cfr-scope")));
        assertTrue(Files.readString(file.resolveSibling("model.des.cfr-scope")).contains("defaultScope"));
        assertTrue(Files.readString(file.resolveSibling("model.cfr-map")).contains("root__A__B"));
    }
    @Test public void unusedAbstractsAndRenamedAlloyIdentifiersKeepSourceUids() throws Exception {
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), "abstract Unused 0..3\nsig 2\n");
        run(file, "-m", "alloy", "--meta-data", "-s");
        String scopes = Files.readString(file.resolveSibling("model.cfr-scope"));
        assertFalse(scopes, scopes.contains("Unused"));
        assertTrue(scopes, scopes.contains("sig"));
        run(file, "-m", "alloy", "--meta-data", "-ks");
        assertTrue(Files.readString(file.resolveSibling("model.cfr-scope")).contains("Unused"));
    }
    @Test public void legacyMapRetainsCompilerTraceSyntaxAndCombinedModesDoNotOverwriteIt() throws Exception {
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), "A 1..2\n  B ?\n[ G some A.B ]\n");
        run(file, "-m", "alloy", "-m", "html", "-as");
        String expected = "[(Span (Pos 18 8) (Pos 18 73),ExactCard {pUid = \"B\", isGroup = False}),(Span (Pos 9 8) (Pos 9 41),IrPExp {pUid = \"e0_\"}),(Span (Pos 9 16) (Pos 9 41),IrPExp {pUid = \"e0_\"}),(Span (Pos 9 24) (Pos 9 41),IrPExp {pUid = \"e1_\"}),(Span (Pos 9 29) (Pos 9 41),IrPExp {pUid = \"e2_\"}),(Span (Pos 8 8) (Pos 8 33),UpperCard {pUid = \"A\", isGroup = False}),(Span (Pos 7 8) (Pos 7 32),LowerCard {pUid = \"A\", isGroup = False})]";
        assertEquals(expected, Files.readString(file.resolveSibling("model.map")));
        assertTrue(Files.readString(file.resolveSibling("model.map.json")).contains("\"source\":{\"file\":" + ClaferCommand.json(file.toString())));
    }
    @Test public void groupCardinalityTracesRemainAvailableToCompilerClients() throws Exception {
        ToIr.Result model = ToIr.toIr("xor A\n  B ?\n  C ?\n");
        var output = AlloyGenerator.compile(model.model(), model.scopes().orElseThrow().clafers(), 10, false, false);
        assertTrue(output.mapping().stream().anyMatch(m -> m.group() && m.uid().equals("A")));
    }
    @Test public void stdinSidecarOptionsRequireAnInputFile() {
        for (String flag : List.of("--meta-data", "-a")) {
            var output = new ByteArrayOutputStream();
            int code = new ClaferCommand(new ByteArrayInputStream("A\n".getBytes(StandardCharsets.UTF_8)),
                    new PrintStream(output, true, StandardCharsets.UTF_8),
                    temporary.getRoot().toPath().resolve("unavailable-compiler").toString())
                    .run(List.of("-m", "alloy", flag, "-s"));
            assertEquals(1, code);
            assertTrue(output.toString(StandardCharsets.UTF_8),
                    output.toString(StandardCharsets.UTF_8).contains("requires an input file"));
        }
    }
}
