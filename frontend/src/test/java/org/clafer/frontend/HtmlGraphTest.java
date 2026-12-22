package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class HtmlGraphTest {
    private record Run(int status, String out, String err) {}

    private Run run(String source, List<String> args, ClaferCommand.GraphRenderer renderer) {
        var out = new ByteArrayOutputStream();
        var err = new ByteArrayOutputStream();
        int status = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(out, true, StandardCharsets.UTF_8),
                new PrintStream(err, true, StandardCharsets.UTF_8), renderer).run(args);
        return new Run(status, out.toString(StandardCharsets.UTF_8), err.toString(StandardCharsets.UTF_8));
    }

    @Test public void graphsUseDirectivesOrPrecedeTheModelInsideTheDocument() {
        String svg = "<svg id=\"diagram\"></svg>";
        for (boolean document : List.of(false, true)) {
            for (String marker : List.of("", "//# GRAPH\n", "//# SUMMARY\n", "//# CVLGRAPH\n")) {
                var args = new ArrayList<>(List.of("-m", "html", "-so", "--add-graph", "--add-comments"));
                if (document) args.add("--self-contained");
                Run result = run(marker + "A\n", args, dot -> svg);
                assertEquals(result.out(), 0, result.status());
                assertEquals("", result.err());
                assertEquals(result.out(), 1, result.out().split(svg, -1).length - 1);
                assertTrue(result.out(), result.out().indexOf(svg) < result.out().indexOf("id=\"A\""));
                if (document) assertTrue(result.out(), result.out().indexOf("<body>") < result.out().indexOf(svg));
                else if (marker.isEmpty()) assertTrue(result.out(), result.out().startsWith(svg));
                if (marker.contains("SUMMARY")) assertTrue(result.out(), result.out().contains("class=\"statistics\""));
            }
        }
    }

    @Test public void missingDotAndFailedDotPreserveHtmlWithoutPartialSvg() {
        List<List<String>> commands = List.of(
                List.of(Path.of("missing-graphviz-directory", "dot").toAbsolutePath().toString()),
                List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                        "-cp", System.getProperty("java.class.path"), FailedDot.class.getName()));
        for (List<String> command : commands) {
            for (boolean combined : List.of(false, true)) {
                for (String marker : List.of("", "//# GRAPH\n", "//# SUMMARY\n", "//# CVLGRAPH\n")) {
                    var args = new ArrayList<>(List.of("-m", "html", "-so", "--add-graph", "--add-comments"));
                    if (combined) args.addAll(List.of("-m", "clafer"));
                    Run result = run(marker + "A\n", args, dot -> Graphviz.svg(dot, command));
                    assertEquals(result.out(), 0, result.status());
                    assertTrue(result.out(), result.out().contains("id=\"A\""));
                    assertFalse(result.out(), result.out().contains("<svg"));
                    assertFalse(result.out(), result.out().contains("Warning:"));
                    assertTrue(result.err(), result.err().contains("continuing without it"));
                }
            }
        }
    }

    @Test public void explicitBackendValidationStillFails() {
        Run result = run("A\n", List.of("-m", "html", "-m", "alloy", "-so", "--add-graph",
                "--validate", "--tooldir=missing-validator-directory"), dot -> {
                    throw new java.io.IOException("missing dot");
                });
        assertEquals(1, result.status());
        assertTrue(result.out(), result.out().contains("Alloy validator not found"));
        assertTrue(result.err(), result.err().contains("continuing without it"));
    }

    @Test public void withoutAddGraphTheRendererIsNotUsed() {
        Run result = run("A\n", List.of("-m", "html", "-so"), dot -> {
            throw new AssertionError("Unexpected Graphviz invocation");
        });
        assertEquals(result.out(), 0, result.status());
        assertEquals("", result.err());
    }

    /** A portable failing Graphviz stand-in that leaves a plausible partial output. */
    public static class FailedDot {
        public static void main(String[] args) throws Exception {
            Files.writeString(Path.of(args[3]), "<svg id=\"partial\"></svg>");
            System.err.println("deliberate Graphviz failure");
            System.exit(1);
        }
    }
}
