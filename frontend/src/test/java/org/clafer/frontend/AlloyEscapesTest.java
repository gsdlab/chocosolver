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

public class AlloyEscapesTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private static final Path fixtures = Path.of("src/test/resources/alloy-escapes");
    private record Run(int code, String output) {}
    private Run run(String source, String... args) {
        var output = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(output, true, StandardCharsets.UTF_8), "unavailable-haskell")
                .run(List.of(args));
        return new Run(code, output.toString(StandardCharsets.UTF_8));
    }
    @Test public void importedBodiesAndLegacyMappingMatchPinnedHaskell() throws Exception {
        Path root = temporary.getRoot().toPath();
        for (String file : List.of("model.cfr", "lib.cfr")) Files.copy(fixtures.resolve(file), root.resolve(file));
        Run result = run("", "-m", "alloy", "-m", "html", "-aks", root.resolve("model.cfr").toString());
        assertEquals(result.output(), 0, result.code());
        assertEquals(Files.readString(fixtures.resolve("expected.als")), Files.readString(root.resolve("model.als")));
        assertEquals(Files.readString(fixtures.resolve("expected.map")).strip(), Files.readString(root.resolve("model.map")));
        assertFalse(Files.readString(root.resolve("model.map")).contains("AlloyEscape"));
        assertTrue(Files.readString(root.resolve("model.map.json")).contains("AlloyEscape"));
        assertTrue(Files.readString(root.resolve("model.html")).contains("claferDecl"));
    }
    @Test public void extractionIgnoresCommentStringAndChocoLookalikes() {
        String source = "// [alloy| not code |]\n/* [alloy| not code |] */\n"
                + "s -> string = \"[alloy| not code |]\"\n[choco|not Alloy|]\n"
                + "[alloy|fact { some s }|]\n[alloy||]\n";
        var escapes = AlloyGenerator.escapes(source);
        assertEquals(2, escapes.size());
        assertEquals("fact { some s }", escapes.get(0).code());
        assertEquals("", escapes.get(1).code());
    }
    @Test public void escapeAndConstraintMappingsAddressTheirActualText() throws Exception {
        String source = "A\n[ G some A ]\n[alloy|\n// leading newline\nfact Raw { some A }\n|]\n";
        ToIr.Result ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        var escapes = AlloyGenerator.escapes(source);
        var generated = AlloyGenerator.compile(ir.model(), ir.scopes().orElseThrow().clafers(), 10,
                false, false, escapes);
        var raw = generated.mapping().stream().filter(m -> m.kind().equals("AlloyEscape")).findFirst().orElseThrow();
        assertEquals(escapes.get(0).code(), slice(generated.code(), raw.line(), raw.column(), raw.endLine(), raw.endColumn()));
        assertEquals(new SourceSpan(3, 8, 6, 1), raw.source());
        assertTrue(generated.mapping().stream().filter(m -> m.kind().equals("IrPExp"))
                .anyMatch(m -> slice(generated.code(), m.line(), m.column(), m.endLine(), m.endColumn()).contains("always")));
        assertTrue(raw.line() < generated.mapping().stream().filter(m -> m.kind().equals("IrPExp")).findFirst().orElseThrow().line());
    }
    private static String slice(String text, long line, long column, long endLine, long endColumn) {
        String[] lines = text.split("\n", -1);
        int start = 0, end = 0;
        for (int i = 0; i < line - 1; i++) start += lines[i].length() + 1;
        for (int i = 0; i < endLine - 1; i++) end += lines[i].length() + 1;
        return text.substring(start + (int) column - 1, end + (int) endColumn - 1);
    }
    @Test public void stdinAndSingleOutputDoNotInvokeHaskell() {
        Run result = run("A\n[alloy|fact Raw { some A }|]\n", "-m", "alloy", "-so");
        assertEquals(result.output(), 0, result.code());
        assertTrue(result.output(), result.output().contains("fact Raw { some A }\npred show"));
    }
    @Test public void escapeMappingsPreserveLeadingAndTrailingBracketsAndNormalizeCrlf() throws Exception {
        String source = "A\n[alloy|open util/ordering[A]|]\n[alloy|(some A)|]\n[alloy|[]|]\n";
        ToIr.Result ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        var escapes = AlloyGenerator.escapes(source);
        var generated = AlloyGenerator.compile(ir.model(), ir.scopes().orElseThrow().clafers(), 10,
                false, false, escapes);
        var mapped = generated.mapping().stream().filter(m -> m.kind().equals("AlloyEscape"))
                .sorted(Comparator.comparing(AlloyGenerator.SourceMapping::id)).toList();
        assertEquals(escapes.size(), mapped.size());
        for (int i = 0; i < escapes.size(); i++) {
            var m = mapped.get(i);
            assertEquals(escapes.get(i).code(), slice(generated.code(), m.line(), m.column(), m.endLine(), m.endColumn()));
            assertEquals(escapes.get(i).source(), m.source());
        }

        String crlf = "A\r\n[alloy|\r\nfact Raw { some A }\r\n|]\r\n";
        ToIr.Result crlfIr = ToIr.toIr(crlf);
        assertTrue(crlfIr.messages().toString(), crlfIr.messages().isEmpty());
        var crlfEscapes = AlloyGenerator.escapes(crlf);
        var crlfGenerated = AlloyGenerator.compile(crlfIr.model(), crlfIr.scopes().orElseThrow().clafers(), 10,
                false, false, crlfEscapes);
        assertFalse(crlfGenerated.code().contains("\r"));
        var crlfRaw = crlfGenerated.mapping().stream().filter(m -> m.kind().equals("AlloyEscape")).findFirst().orElseThrow();
        assertEquals("\nfact Raw { some A }\n", slice(crlfGenerated.code(),
                crlfRaw.line(), crlfRaw.column(), crlfRaw.endLine(), crlfRaw.endColumn()));
        assertEquals(new SourceSpan(2, 8, 4, 1), crlfRaw.source());
    }
    @Test public void unclosedEscapeIsASourceDiagnostic() {
        Run result = run("A\n[alloy|fact { some A }\n", "-m", "alloy", "-so");
        assertEquals(result.output(), 1, result.code());
        assertFalse(result.output(), result.output().contains("unavailable-haskell"));
    }
}
