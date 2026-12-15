package org.clafer.frontend;

import java.util.List;
import static org.junit.Assert.*;
import org.junit.Test;

public class ClaferUnicodeTest {

    @Test
    public void textTokensPreserveUnicode() {
        String boundaries = new String(new int[]{0x100, 0x7ff, 0x800, 0xffff, 0x10000, 0x10ffff}, 0, 6);
        for (String value : List.of("zażółć", "日本語", "e\u0301", "😀", boundaries)) {
            for (String text : List.of("\"" + value + "\"", "// " + value, "/* " + value + " */",
                    "[alloy| " + value + " |]", "[choco| " + value + " |]")) {
                ClaferLexer.Result result = ClaferLexer.lex(text);
                assertEquals(text, List.of(), result.diagnostics());
                Token token = text.startsWith("\"") ? result.tokens().get(0) : result.others().get(0);
                assertEquals(text, token.text());
                assertEquals(new SourceSpan(1, 1, 1, text.codePointCount(0, text.length()) + 1), token.span());
            }
        }
    }

    @Test
    public void positionsCountCodePointsAndExpandTabs() {
        ClaferLexer.Result result = ClaferLexer.lex("\"😀e\u0301\"\tA\n// ż😀\nB");
        assertEquals(List.of(), result.diagnostics());
        assertEquals(List.of(new SourceSpan(1, 1, 1, 6), new SourceSpan(1, 9, 1, 10),
                new SourceSpan(3, 1, 3, 2), SourceSpan.at(3, 2)),
                result.tokens().stream().map(Token::span).toList());
        assertEquals(new SourceSpan(2, 1, 2, 6), result.others().get(0).span());
        result = ClaferLexer.lex("/* 😀\nż */\tA");
        assertEquals(new SourceSpan(1, 1, 2, 5), result.others().get(0).span());
        assertEquals(new SourceSpan(2, 9, 2, 10), result.tokens().get(0).span());
    }

    @Test
    public void modelsAcceptUnicodeTextAndRetainSpelling() {
        for (String source : List.of("A // zażółć 😀\n", "/* ż😀 */\nA\n", "A -> string = \"zażółć 😀\"\n",
                "[alloy| // ż😀\n |]\nA\n", "[choco| // ż😀\n |]\nA\n",
                "A -> string = \"ż\\\"😀\\\\\\n\\t\"\n", "café\n")) {
            ClaferParser.Result result = ClaferParser.parse(source);
            assertEquals(source, List.of(), result.diagnostics());
            if (source.contains("-> string")) {
                String printed = SyntaxPrinter.print(result.model());
                assertTrue(printed, printed.contains(source.substring(source.indexOf('"')).strip()));
                assertEquals(List.of(), ClaferParser.parse(printed).diagnostics());
            }
        }
    }

    @Test
    public void identifierRulesAndStringEscapesAreUnchanged() {
        for (String source : List.of("ż\n", "A😀\n", "a×b\n", "a÷b\n", "a\u0301\n",
                "A -> string = \"ż\\q\"\n", "A -> string = \"ż😀", "/* ż😀", "[alloy| ż😀", "[choco| ż😀")) {
            assertFalse(source, ClaferParser.parse(source).diagnostics().isEmpty());
        }
        assertEquals(List.of("1:2: Unexpected character U+1F600", "1:3: Unexpected character '$'"),
                ClaferLexer.lex("A😀$").diagnostics().stream().map(Diagnostic::toString).toList());
    }

    @Test
    public void parserErrorsAfterUnicodeUseCompilerColumns() {
        assertEquals(SourceSpan.at(1, 12),
                ClaferParser.parse("[ \"ż\" = \"😀\"").diagnostics().get(0).span());
        Layout.Result layout = Layout.resolve(ClaferLexer.lex("A -> string = \"😀\"\nB\n"));
        assertEquals(SourceSpan.at(1, 19), layout.tokens().stream()
                .filter(t -> t.kind() == TokenKind.SEPARATOR).findFirst().orElseThrow().span());
        assertEquals(SourceSpan.at(1, 11),
                ClaferParser.parse("[ \"a\tb\"").diagnostics().get(0).span());
        assertEquals(SourceSpan.at(2, 3),
                ClaferParser.parse("[ \"a\n😀\"").diagnostics().get(0).span());
        Layout.Result multiline = Layout.resolve(ClaferLexer.lex("A -> string = \"a\n😀\"\nB\n"));
        assertEquals(SourceSpan.at(2, 4), multiline.tokens().stream()
                .filter(t -> t.kind() == TokenKind.SEPARATOR).findFirst().orElseThrow().span());
    }
}
