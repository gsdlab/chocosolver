package org.clafer.frontend;

import java.nio.file.*;
import java.util.*;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.alloy.AlloyGenerator.CompilerOutput;
import org.clafer.alloy.AlloyGenerator.SourceMapping;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.junit.Assume.assumeTrue;

public class AlloySourceMappingTest {
    private static CompilerOutput compile(String source) throws Exception {
        var model = ToIr.toIr(source);
        assertEquals(List.of(), model.messages());
        return AlloyGenerator.compile(model.model(), model.scopes().orElseThrow().clafers(), 10, false, false);
    }

    @Test public void dereferencesKeepTheirGroupingAndLegacySpans() throws Exception {
        var output = compile("A\n  x -> integer\n  y -> integer\n  [ this.y = x ]\n");
        var left = new SourceSpan(4, 5, 4, 11);
        var right = new SourceSpan(4, 14, 4, 15);
        var equality = new SourceSpan(4, 5, 4, 15);
        assertTrue(excerpts(output.code(), output.sourceMapping(), left).contains("((self_.@r_y).@y_ref)"));
        assertTrue(excerpts(output.code(), output.sourceMapping(), right).contains("((self_.@r_x).@x_ref)"));
        assertTrue(excerpts(output.code(), output.sourceMapping(), equality)
                .contains("(((self_.@r_y).@y_ref) = ((self_.@r_x).@x_ref))"));
        // The Haskell-compatible map deliberately keeps its historical trimming.
        assertTrue(excerpts(output.code(), output.mapping(), left).contains("self_.@r_y).@y_ref"));
        assertTrue(excerpts(output.code(), output.mapping(), right).contains("self_.@r_x).@x_ref"));
        assertTrue(excerpts(output.code(), output.mapping(), equality)
                .contains("self_.@r_y).@y_ref) = ((self_.@r_x).@x_ref"));
        assertCompleteMappings(output);
    }

    @Test public void arithmeticRetainsClosingFunctionBrackets() throws Exception {
        var output = compile("A\n  x -> integer\n  y -> integer\n  [ this.y = (x + 1) * 2 ]\n");
        assertTrue(excerpts(output.code(), output.sourceMapping(), new SourceSpan(4, 15, 4, 20))
                .contains("(((self_.@r_x).@x_ref).plus[1])"));
        assertTrue(excerpts(output.code(), output.sourceMapping(), new SourceSpan(4, 15, 4, 25))
                .contains("((((self_.@r_x).@x_ref).plus[1]).mul[2])"));
        assertCompleteMappings(output);
    }

    @Test public void functionArgumentsDoNotAbsorbTheEnclosingCallBrackets() throws Exception {
        var output = compile("A\n  x -> integer *\n  y -> integer\n  [ this.y = min x ]\n");
        assertEquals(Set.of("(self_.@r_x).@x_ref", "(self_.@r_x)"),
                new HashSet<>(excerpts(output.code(), output.sourceMapping(), new SourceSpan(4, 18, 4, 19))));
        assertTrue(excerpts(output.code(), output.sourceMapping(), new SourceSpan(4, 14, 4, 19))
                .contains("(min[(self_.@r_x).@x_ref])"));
        assertCompleteMappings(output);
    }

    @Test public void rawEscapesAndGeneratedExpressionsKeepDistinctSpans() throws Exception {
        String source = "A\n  x -> integer\n  y -> integer\n  [ this.y = x ]\n"
                + "[alloy|\n// ) ] ( are comment text\nfact Keep { some A }\n|]\n";
        var model = ToIr.toIr(source);
        assertEquals(List.of(), model.messages());
        var escapes = AlloyGenerator.escapes(source);
        var output = AlloyGenerator.compile(model.model(), model.scopes().orElseThrow().clafers(),
                10, false, false, escapes);
        var raw = output.sourceMapping().stream().filter(m -> m.kind().equals("AlloyEscape"))
                .findFirst().orElseThrow();
        assertEquals(escapes.getFirst().code(), excerpt(output.code(), raw));
        assertEquals(escapes.getFirst().source(), raw.source());
        assertTrue(output.mapping().contains(raw));
        assertTrue(excerpts(output.code(), output.sourceMapping(), new SourceSpan(4, 5, 4, 11))
                .contains("((self_.@r_y).@y_ref)"));
        assertCompleteMappings(output);
    }

    @Test public void completeMappingsCoverTheSupportedCorpus() throws Exception {
        Path positive = ClaferParserConformanceTest.clafer().toPath().resolve("test/positive");
        assumeTrue("Clafer conformance corpus available", Files.isDirectory(positive));
        try (var files = Files.list(positive)) {
            for (Path file : files.sorted().toList()) {
                String name = file.getFileName().toString();
                if (!name.endsWith(".cfr") || name.endsWith(".des.cfr") || name.endsWith(".core.cfr")) continue;
                var model = ToIr.toIr(ModelFiles.read(file.toString(), List.of()));
                assertEquals(name, List.of(), model.messages());
                try {
                    for (boolean keep : List.of(false, true)) {
                        assertCompleteMappings(AlloyGenerator.compile(model.model(), model.scopes().orElseThrow().clafers(),
                                model.model().options().traceLength().orElse(10), keep, false,
                                AlloyGenerator.escapes(model.files().text())));
                    }
                } catch (AlloyGenerator.UnsupportedModel ignored) {
                    // Decimal/real references and products are outside Alloy's supported input.
                } catch (AssertionError error) {
                    throw new AssertionError(name + ": " + error.getMessage(), error);
                }
            }
        }
    }

    private static List<String> excerpts(String code, List<SourceMapping> mappings, SourceSpan source) {
        return mappings.stream().filter(m -> source.equals(m.source())).map(m -> excerpt(code, m)).toList();
    }

    private static String excerpt(String code, SourceMapping m) {
        String[] lines = code.split("\n", -1);
        assertTrue(m.toString(), m.line() >= 1 && m.endLine() >= m.line() && m.endLine() <= lines.length);
        assertTrue(m.toString(), m.column() >= 1 && m.column() <= lines[(int) m.line() - 1].length() + 1);
        assertTrue(m.toString(), m.endColumn() >= 1 && m.endColumn() <= lines[(int) m.endLine() - 1].length() + 1);
        int start = (int) m.column() - 1, end = (int) m.endColumn() - 1;
        for (int i = 0; i < m.line() - 1; i++) start += lines[i].length() + 1;
        for (int i = 0; i < m.endLine() - 1; i++) end += lines[i].length() + 1;
        assertTrue(m.toString(), start <= end);
        return code.substring(start, end);
    }

    private static void assertCompleteMappings(CompilerOutput output) {
        assertEquals(output.mapping().size(), output.sourceMapping().size());
        for (int i = 0; i < output.mapping().size(); i++) {
            SourceMapping legacy = output.mapping().get(i), full = output.sourceMapping().get(i);
            assertEquals(legacy.kind(), full.kind());
            assertEquals(legacy.id(), full.id());
            assertEquals(legacy.group(), full.group());
            assertEquals(legacy.uid(), full.uid());
            assertEquals(legacy.source(), full.source());
            // Raw Alloy escapes can contain comments/string literals; these checks cover generated expressions.
            if (full.kind().equals("AlloyEscape")) continue;
            String text = excerpt(output.code(), full);
            Deque<Character> brackets = new ArrayDeque<>();
            for (char c : text.toCharArray()) {
                int open = "([{".indexOf(c), close = ")]}".indexOf(c);
                if (open >= 0) brackets.push(c);
                if (close >= 0) {
                    assertFalse(text, brackets.isEmpty());
                    assertEquals(text, "([{".charAt(close), (char) brackets.pop());
                }
            }
            assertTrue(text, brackets.isEmpty());
        }
    }
}
