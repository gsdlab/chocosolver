package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.List;
import static org.junit.Assert.*;
import org.junit.Test;

public class ModelGraphTest {
    private static final String Source = "abstract A\n  child -> B ?\nabstract B\na : A\nxor R\n  f1 ?\n  f2 ?\n  [ f1 => no f2 ]\n";

    private ToIr.Result model(String source) {
        ToIr.Result model = ToIr.toIr(source);
        assertTrue(model.messages().toString(), model.messages().isEmpty());
        return model;
    }

    @Test public void inheritanceUsesResolvedNamesAndNestedReferencesUseTheirContainer() {
        String dot = ModelGraph.simple(model(Source), "model", false);
        assertTrue(dot, dot.contains("\"a\" -> \"A\" [arrowhead=onormal"));
        assertTrue(dot, dot.contains("\"A\" -> \"B\" [arrowhead=vee"));
        assertTrue(dot, dot.contains("color=transparent fontcolor=transparent label=\"child\""));
        assertFalse(dot, dot.contains("\"child\" [label="));
        assertTrue(ModelGraph.simple(model(Source), "model", true).contains("color=lightgray"));
    }

    @Test public void cvlShowsChoicesGroupCardinalityAndConstraint() {
        String dot = ModelGraph.cvl(model(Source), "model");
        assertTrue(dot, dot.contains("\"group:R\" [label=\"1..1\" shape=triangle"));
        assertTrue(dot, dot.contains("\"f1\" -> \"group:R\" [style=dashed]"));
        assertTrue(dot, dot.contains("shape=parallelogram"));
        assertTrue(dot, dot.contains("\"a\" [label=\"a:A\" URL=\"#a\" style=rounded shape=oval]"));
    }

    @Test public void graphvizAcceptsBothNotationsAndQuotedNames() throws Exception {
        org.junit.Assume.assumeTrue(hasDot());
        ToIr.Result model = model("node\n  value -> string = \"a\\\"b\\\\c\"\ngraph\n");
        for (String dot : List.of(ModelGraph.simple(model, "a\"b\\c", true), ModelGraph.cvl(model, "a\"b\\c"))) {
            String svg = Graphviz.svg(dot);
            assertTrue(svg, svg.startsWith("<svg"));
            assertTrue(svg, svg.contains("xlink:href=\"#node\""));
        }
    }

    @Test public void diagramsOfInvalidModelsAreRefused() {
        assertThrows(IllegalArgumentException.class, () -> ModelGraph.simple(ToIr.toIr("[ missing ]\n"), "model", true));
    }

    @Test public void unionKeepsBothTargetsDespiteTheirCommonSupertype() {
        String dot = ModelGraph.simple(model("abstract A\nb : A\nc : A\nr -> b ++ c\n"), "model", true);
        assertTrue(dot, dot.contains("\"r\" -> \"b\""));
        assertTrue(dot, dot.contains("\"r\" -> \"c\""));
        assertFalse(dot, dot.contains("\"r\" -> \"A\""));
    }

    @Test public void nestedSpecializationUsesItsSourceContainer() {
        String dot = ModelGraph.simple(model("abstract A\n  abstract B\na : A\n  c : B\n"), "model", true);
        assertTrue(dot, dot.contains("\"a\" [label="));
        assertTrue(dot, dot.contains("\"a\" -> \"B\" [arrowhead=vee arrowtail=diamond"));
    }

    @Test public void combinedModesAndEmbeddedGraphDoNotUseHaskell() throws Exception {
        org.junit.Assume.assumeTrue(hasDot());
        String source = "//# SUMMARY\nA\n//# CVLGRAPH\n";
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        int status = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), "missing-haskell-compiler")
                .run(List.of("-m", "html", "-m", "graph", "-m", "cvlgraph", "--add-comments", "--add-graph", "-s"));
        String text = bytes.toString(StandardCharsets.UTF_8);
        assertEquals(text, 0, status);
        assertTrue(text, text.contains("<svg"));
        assertTrue(text, text.contains("class=\"statistics\""));
        assertTrue(text, text.contains("digraph"));
        assertFalse(text, text.contains("<!-- # SUMMARY /-->"));
        assertFalse(text, text.contains("<!-- # CVLGRAPH /-->"));
        assertEquals(2, text.split("<svg", -1).length - 1);
    }

    private static boolean hasDot() {
        try {
            return new ProcessBuilder("dot", "-V").redirectErrorStream(true)
                    .redirectOutput(ProcessBuilder.Redirect.DISCARD).start().waitFor() == 0;
        } catch (Exception e) { return false; }
    }
}
