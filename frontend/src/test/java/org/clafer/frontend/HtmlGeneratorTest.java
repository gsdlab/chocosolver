package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import static org.junit.Assert.*;
import org.junit.Test;
import static org.junit.Assume.assumeTrue;

public class HtmlGeneratorTest {
    private String html(String source, boolean comments) {
        ToIr.Result result = ToIr.toIr(source);
        assertTrue(result.messages().toString(), result.messages().isEmpty());
        return HtmlGenerator.render(result, comments);
    }

    @Test public void linksBetweenFragmentsAndRepeatedNames() {
        String source = "abstract A\n  x ?\na : A\n//# FRAGMENT\nb\n  x ?\n[ some a.x ]\n";
        String rendered = html(source, false);
        String[] fragments = rendered.split(Pattern.quote(HtmlGenerator.Fragment), -1);
        assertEquals(2, fragments.length);
        assertTrue(fragments[0], fragments[0].contains("id=\"A__x\""));
        assertTrue(fragments[1], fragments[1].contains("href=\"#A__x\""));
        assertTrue(fragments[1], fragments[1].contains("id=\"b__x\""));
    }

    @Test public void emptyFragmentsAreRetained() {
        String rendered = html("//# FRAGMENT\nA\n//# FRAGMENT\n//# FRAGMENT\n", false);
        assertEquals(4, rendered.split(Pattern.quote(HtmlGenerator.Fragment), -1).length);
    }

    @Test public void eachFragmentIsBalancedEvenInsideANestedBlock() throws Exception {
        String rendered = html("A\n  x ?\n//# FRAGMENT\n  y ?\n  [ x => y ]\n", true);
        for (String fragment : rendered.split(Pattern.quote(HtmlGenerator.Fragment), -1)) {
            parseHtml(fragment);
        }
    }

    @Test public void directivesCannotTerminateTheirHtmlComment() throws Exception {
        String rendered = html("//# --- ><script>\nA\n", true);
        parseHtml(rendered);
        assertFalse(rendered, rendered.contains("<script>"));
    }

    @Test public void importedDeclarationsKeepFileOriginsAndLinks() throws Exception {
        Path dir = Files.createTempDirectory("html-imports");
        try {
            Path imported = dir.resolve("types.cfr"), root = dir.resolve("model.cfr");
            Files.writeString(imported, "abstract A\n");
            Files.writeString(root, "//# OPTIONS --import=types.cfr\na : A\n");
            ToIr.Result result = ToIr.toIr(ModelFiles.read(root.toString(), List.of()));
            assertTrue(result.messages().toString(), result.messages().isEmpty());
            String rendered = HtmlGenerator.render(result, false);
            assertTrue(rendered, rendered.contains("types.cfr</div>"));
            assertTrue(rendered, rendered.contains("model.cfr</div>"));
            assertTrue(rendered, rendered.contains("href=\"#A\""));
            parseHtml(rendered);
        } finally {
            try (var paths = Files.walk(dir)) {
                for (Path path : paths.sorted(java.util.Comparator.reverseOrder()).toList()) Files.delete(path);
            }
        }
    }

    @Test public void commentsAndLiteralsAreEscaped() {
        String source = "// <script>alert(1)</script>\na -> string = \"<img src=x>\"\n";
        String rendered = html(source, true);
        assertFalse(rendered.contains("<script>"));
        assertFalse(rendered.contains("<img"));
        assertTrue(rendered.contains("&lt;script&gt;"));
        assertTrue(rendered.contains("&lt;img src=x&gt;"));
        assertFalse(html(source, false).contains("alert(1)"));
    }

    @Test public void expressionsKeepPrecedenceAndTemporalSyntax() {
        String rendered = html("a ?\nb ?\n[ next (a || b) ]\n", false);
        assertTrue(rendered, rendered.contains("class=\"tKeyword\">next "));
        assertTrue(rendered, rendered.contains("</span>(<a href=\"#a\""));
        assertTrue(rendered, rendered.contains(" || <a href=\"#b\""));
    }

    @Test public void errorsKeepFragmentPositionsAndEscapeSource() {
        ToIr.Result result = ToIr.toIr("A\n//# FRAGMENT\n[ Missing ]\n// <script>\n");
        assertFalse(result.diagnostics().isEmpty());
        String rendered = HtmlGenerator.render(result, true);
        assertEquals(2, rendered.split(Pattern.quote(HtmlGenerator.Fragment), -1).length);
        assertTrue(rendered, rendered.contains("class=\"error\""));
        assertTrue(rendered, rendered.contains("Missing"));
        assertFalse(rendered.contains("<script>"));
    }

    @Test public void standaloneDocumentIncludesStylesAndCloses() {
        String rendered = HtmlGenerator.document(html("A\n", false));
        assertTrue(rendered.startsWith("<!DOCTYPE html>"));
        assertTrue(rendered.contains(".keyword{font-weight: bold;}"));
        assertTrue(rendered.endsWith("</body>\n</html>\n"));
    }

    @Test public void htmlCliDoesNotInvokeHaskell() throws Exception {
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        int status = new ClaferCommand(new ByteArrayInputStream("A\n".getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), "missing-haskell-compiler")
                .run(List.of("-m", "html", "-s", "--self-contained"));
        assertEquals(bytes.toString(StandardCharsets.UTF_8), 0, status);
        assertTrue(bytes.toString(StandardCharsets.UTF_8).contains("id=\"A\""));
    }

    @Test public void commentsWithoutAddGraphKeepGraphDirectivesAndExpandStats() {
        String source = "//# STATS\n//# GRAPH\n//# SUMMARY\n//# CVLGRAPH\nA\n";
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        int status = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), "missing-haskell-compiler")
                .run(List.of("-m", "html", "-s", "--add-comments"));
        String out = bytes.toString(StandardCharsets.UTF_8);
        assertEquals(out, 0, status);
        assertTrue(out, out.contains("class=\"statistics\""));
        assertTrue(out, out.contains("<!-- # GRAPH /-->"));
        assertTrue(out, out.contains("<!-- # SUMMARY /-->"));
        assertTrue(out, out.contains("<!-- # CVLGRAPH /-->"));
    }

    @Test public void metadataFromStdinRequiresAnInputFile() {
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        int status = new ClaferCommand(new ByteArrayInputStream("A\n".getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), "missing-haskell-compiler")
                .run(List.of("-m", "html", "--meta-data", "-s"));
        assertEquals(1, status);
        assertTrue(bytes.toString(StandardCharsets.UTF_8).contains("--meta-data requires an input file"));
    }

    @Test public void nonDelimiterFragmentCommentsKeepBalancedMarkup() throws Exception {
        String rendered = html("A\n  //# FRAGMENT\n  x ?\n//# FRAGMENT   \n//# FRAGMENT\nB\n", true);
        String[] fragments = rendered.split(Pattern.quote(HtmlGenerator.Fragment), -1);
        assertEquals(2, fragments.length);
        for (String fragment : fragments) parseHtml(fragment);
    }

    @Test public void crlfErrorsPreserveFragmentBoundariesAndUnicodeOffsets() {
        ToIr.Result result = ToIr.toIr("A\r\n//# FRAGMENT\r\n\"😀\" [ missing ]\r\n//# FRAGMENT\r\n");
        assertFalse(result.diagnostics().isEmpty());
        String rendered = HtmlGenerator.render(result, true);
        assertEquals(3, rendered.split(Pattern.quote(HtmlGenerator.Fragment), -1).length);
        assertTrue(rendered, rendered.contains("😀"));
        assertTrue(rendered, rendered.contains("class=\"error\""));
    }

    @Test public void htmlCliWritesErrorArtifactWithoutHaskell() throws Exception {
        Path dir = Files.createTempDirectory("html-errors");
        try {
            Path model = dir.resolve("broken.cfr");
            Files.writeString(model, "A\n[ missing ]\n");
            ByteArrayOutputStream bytes = new ByteArrayOutputStream();
            int status = new ClaferCommand(emptyInput(), new PrintStream(bytes), "missing-haskell-compiler")
                    .run(List.of("-m", "html", model.toString()));
            assertEquals(1, status);
            assertTrue(Files.readString(dir.resolve("broken.html")).contains("class=\"error\""));
        } finally {
            try (var paths = Files.walk(dir)) {
                for (Path p : paths.sorted(java.util.Comparator.reverseOrder()).toList()) Files.delete(p);
            }
        }
    }

    private static ByteArrayInputStream emptyInput() { return new ByteArrayInputStream(new byte[0]); }

    @Test public void wikiExampleRetainsHaskellAnchorsAndLinks() throws Exception {
        Path root = ClaferParserConformanceTest.clafer().toPath();
        Path input = root.resolve("test/positive/ClaferWiki-Specific_Help.cfr");
        Path fixture = root.resolve("test/regression/ClaferWiki-Specific_Help.html.reg");
        org.junit.Assume.assumeTrue(Files.isRegularFile(input) && Files.isRegularFile(fixture));
        String actual = html(Files.readString(input), true);
        String expected = Files.readString(fixture);
        assertEquals(attributes(expected, "id"), attributes(actual, "id"));
        assertEquals(attributes(expected, "href"), attributes(actual, "href"));
    }

    private Set<String> attributes(String html, String attr) {
        Set<String> values = new TreeSet<>();
        var matcher = Pattern.compile("\\b" + attr + "=\"([^\"]*)\"").matcher(html);
        while (matcher.find()) values.add(matcher.group(1));
        return values;
    }

    @Test public void supportedCompilerCorpusHasBalancedMarkupAndNoDanglingLinks() throws Exception {
        Path models = ClaferParserConformanceTest.clafer().toPath().resolve("test/positive");
        org.junit.Assume.assumeTrue(Files.isDirectory(models));
        int checked = 0;
        try (var paths = Files.list(models)) {
            for (Path path : paths.filter(p -> p.toString().endsWith(".cfr")).sorted().toList()) {
                ToIr.Result result = ToIr.toIr(Files.readString(path));
                if (!result.messages().isEmpty()) continue;
                checked++;
                String rendered = HtmlGenerator.render(result, true);
                Set<String> ids = attributes(rendered, "id");
                for (String reference : attributes(rendered, "href")) {
                    assertTrue(path.getFileName() + ": " + reference, ids.contains(reference.substring(1)));
                }
                for (String graph : List.of(ModelGraph.simple(result, "model", true), ModelGraph.cvl(result, "model"))) {
                    for (String reference : attributes(graph, "URL")) {
                        assertTrue(path.getFileName() + " diagram: " + reference, ids.contains(reference.substring(1)));
                    }
                }
                try {
                    for (String fragment : rendered.split(Pattern.quote(HtmlGenerator.Fragment), -1)) parseHtml(fragment);
                } catch (Exception e) { throw new AssertionError(path.getFileName().toString(), e); }
            }
        }
        assertTrue("No accepted models in the compiler corpus", checked > 0);
    }

    /** An escape is a part of the model: shown as written, also without the comments (gsdlab/claferwiki#15). */
    @Test public void escapesAreShownAsWritten() throws Exception {
        String source = "A ?\n[alloy|\nfact {\n    some r_A // <one>\n}\n|]\nB\n    [choco|x & y|]\n";
        for (boolean comments : List.of(false, true)) {
            String rendered = html(source, comments);
            String alloy = "<pre class=\"escape\">[alloy|\nfact {\n    some r_A // &lt;one&gt;\n}\n|]</pre>\n";
            assertTrue(rendered, rendered.contains(alloy));
            assertTrue(rendered, rendered.contains("<pre class=\"escape\">[choco|x &amp; y|]</pre>\n"));
            // a line of an escape is not a comment, and the escape is between A and B
            assertFalse(rendered, rendered.contains("inlinecomment"));
            assertTrue(rendered, rendered.indexOf("id=\"A\"") < rendered.indexOf(alloy)
                    && rendered.indexOf(alloy) < rendered.indexOf("id=\"B\""));
            parseHtml(rendered);
        }
        assertTrue(HtmlGenerator.css().contains(".escape {"));
    }

    /** The escapes as clafer -m html shows them, in its regression of the positive model escapes.cfr. */
    @Test public void escapesAgreeWithTheCompiler() throws Exception {
        Path test = ClaferParserConformanceTest.clafer().toPath().resolve("test");
        Path regression = test.resolve("regression/escapes.html.reg");
        assumeTrue("clafer's regressions", Files.isRegularFile(regression));
        String expected = Files.readString(regression, StandardCharsets.UTF_8);
        Matcher escape = Pattern.compile("<pre class=\"escape\">.*?</pre>\n", Pattern.DOTALL).matcher(expected);
        List<String> escapes = escape.results().map(m -> m.group()).toList();
        assumeTrue("a compiler that shows the escapes", !escapes.isEmpty());
        String rendered = html(Files.readString(test.resolve("positive/escapes.cfr"), StandardCharsets.UTF_8), false);
        for (String e : escapes) assertTrue(e + "\nin\n" + rendered, rendered.contains(e));
        assertEquals(2, escapes.size());
    }

    private static void parseHtml(String html) throws Exception {
        var parser = javax.xml.parsers.DocumentBuilderFactory.newInstance().newDocumentBuilder();
        parser.parse(new ByteArrayInputStream(("<body>" + html.replace("<br>", "<br/>")
                .replace("&nbsp;", "&#160;") + "</body>").getBytes(StandardCharsets.UTF_8)));
    }
}
