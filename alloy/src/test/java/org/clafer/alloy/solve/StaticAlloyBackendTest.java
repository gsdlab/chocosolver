package org.clafer.alloy.solve;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.HashSet;
import java.util.List;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;

public class StaticAlloyBackendTest {
    private final Repl.Io quiet = new Repl.Io(null, new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private AlloyBackend backend(String source) throws Exception {
        var ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        return new AlloyBackend(() -> ir, "static.cfr", new AlloyBackend.Options(4, true, false));
    }

    private void count(String source, int expected) throws Exception {
        AlloyBackend backend = backend(source);
        try {
            assertFalse("Static declarations must not produce traces", backend.isDynamic());
            backend.prepare();
            var instances = new HashSet<String>();
            int count = 0;
            for (var shown = backend.next(quiet); shown != null; shown = backend.next(quiet)) {
                assertTrue(shown.solution() instanceof Solution.Instance);
                String json = JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo);
                assertTrue("Invisible atoms produced a duplicate instance: " + json, instances.add(json));
                assertTrue("Too many instances of " + source, ++count <= expected);
            }
            assertEquals(source, expected, count);
        } finally { backend.quit(); }
    }

    @Test(timeout = 60000) public void finiteStaticModelsHaveOnlyTheirVisibleInstances() throws Exception {
        count("", 1);
        count("A ?\n", 2);
        count("A 3\n", 1);
        count("P\n  child ?\n", 2);
        count("P ?\n  child ?\n", 3);
        count("abstract Base\n  child 2\nA : Base\n", 1);
        count("enum Color = Red | Blue\nx -> Color\n", 2);
        count("A -> integer\n[ A = 0 || A = 1 ]\n", 2);
        count("A\n[ no A ]\n", 0);
    }

    @Test public void capturedSetsSurviveScopeRecompilation() throws Exception {
        AlloyBackend backend = backend("A *\n[ let chosen = A in #chosen = 2 ]\n");
        try {
            backend.prepare();
            backend.command(quiet, "s A 1", List.of("s", "A", "1"), new Repl.Context());
            assertNull(backend.next(quiet));
            backend.command(quiet, "s A 2", List.of("s", "A", "2"), new Repl.Context());
            var shown = backend.next(quiet);
            assertNotNull(shown);
            assertTrue(shown.solution() instanceof Solution.Instance);
            assertTrue(JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo).contains("\"uid\":\"A$2\""));
            assertNull(backend.next(quiet));
            assertFalse(backend.isDynamic());
        } finally { backend.quit(); }
    }
}
