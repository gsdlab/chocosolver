package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.List;
import static org.junit.Assert.*;
import org.junit.Test;

public class WikiRendererTest {
    @Test public void oneCompilationResolvesForwardReferencesBetweenPageBlocks() {
        WikiRenderer.Result result = WikiRenderer.render("a : A\n//# FRAGMENT\nabstract A\n");
        assertTrue(result.errors().toString(), result.ok());
        assertEquals(2, result.fragments().size());
        assertTrue(result.fragments().get(0).contains("href=\"#A\""));
        assertTrue(result.fragments().get(1).contains("id=\"A\""));
        assertTrue(result.graph().contains("\"a\" -> \"A\""));
        assertFalse(result.statistics().isEmpty());
        assertTrue(result.document().startsWith("<!DOCTYPE html>"));
    }

    @Test public void pageBlocksShowTheirEscapes() {
        WikiRenderer.Result result = WikiRenderer.render("A\n[alloy|\nfact { some r_A }\n|]\n//# FRAGMENT\nB\n[choco|// x|]\n");
        assertTrue(result.errors().toString(), result.ok());
        assertTrue(result.fragments().get(0), result.fragments().get(0).contains("<pre class=\"escape\">[alloy|\nfact { some r_A }\n|]</pre>"));
        assertTrue(result.fragments().get(1), result.fragments().get(1).contains("<pre class=\"escape\">[choco|// x|]</pre>"));
        assertFalse(result.fragments().get(1), result.fragments().get(1).contains("comment"));
        assertTrue(result.css().contains(".escape {"));
    }

    @Test public void errorsHaveStructuredPositionsAndKeepAllPageBlocks() {
        WikiRenderer.Result result = WikiRenderer.render("A\n//# FRAGMENT\n[ missing ]\n//# FRAGMENT\n");
        assertFalse(result.ok());
        assertEquals(3, result.fragments().size());
        assertEquals(3, result.diagnostics().get(0).span().line());
        assertTrue(result.fragments().get(1).contains("class=\"error\""));
        assertEquals("", result.graph());
        assertEquals("", result.cvlgraph());

        WikiRenderer.Result crlf = WikiRenderer.render("A\r\n//# FRAGMENT\r\n[ missing ]\r\n//# FRAGMENT\r\n");
        assertFalse(crlf.ok());
        assertEquals(3, crlf.fragments().size());
    }

    @Test public void indentedOrTrailingSpaceFragmentCommentsDoNotSplitPageBlocks() {
        WikiRenderer.Result result = WikiRenderer.render("A\n  //# FRAGMENT\n  x ?\n//# FRAGMENT   \n//# FRAGMENT\nB\n");
        assertTrue(result.errors().toString(), result.ok());
        assertEquals(2, result.fragments().size());
    }

    @Test public void windowsLineEndingsPreserveFragmentsOnSuccessAndFailure() {
        for (boolean bad : List.of(false, true)) {
            String source = bad ? "A\n//# FRAGMENT\n[ missing ]\n//# FRAGMENT\n"
                    : "a : A\n//# FRAGMENT\nabstract A\n//# FRAGMENT\n";
            WikiRenderer.Result expected = WikiRenderer.render(source);
            WikiRenderer.Result actual = WikiRenderer.render(source.replace("\n", "\r\n"));
            assertEquals(expected.ok(), actual.ok());
            assertEquals(3, actual.fragments().size());
            assertEquals(expected.diagnostics(), actual.diagnostics());
            if (bad) assertTrue(actual.fragments().get(1).contains("class=\"error\""));
            else {
                assertTrue(actual.fragments().get(0).contains("href=\"#A\""));
                assertTrue(actual.fragments().get(1).contains("id=\"A\""));
            }
        }
    }

    @Test public void importsAreReportedAndNeverRead() {
        WikiRenderer.Result result = WikiRenderer.render("//# OPTIONS --import=/does/not/exist.cfr\nA\n");
        assertFalse(result.ok());
        assertTrue(result.errors().get(0).contains("imports are not read"));
    }

    @Test public void protocolQuotesControlCharacters() {
        assertEquals("\"a\\n\\r\\t\\u0000\\\"\\\\\"", WikiRenderer.quote("a\n\r\t\0\"\\"));
    }

    @Test public void cliEmitsOnlyProtocolWithoutFallback() {
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream("A\n".getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), "missing-haskell-compiler").run(List.of("--wiki"));
        String json = bytes.toString(StandardCharsets.UTF_8);
        assertEquals(0, code);
        assertTrue(json, json.startsWith("{\"version\":1,\"ok\":true,"));
        assertEquals(1, json.lines().count());
    }

    @Test public void invalidCliModelStillReturnsJson() {
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream("[ missing ]\n".getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), "missing-haskell-compiler").run(List.of("--wiki"));
        assertEquals(1, code);
        assertTrue(bytes.toString(StandardCharsets.UTF_8).startsWith("{\"version\":1,\"ok\":false,"));
    }
}
