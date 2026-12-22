package org.clafer.alloy.solve;

import java.io.*;
import org.clafer.frontend.*;
import org.clafer.ig.Repl;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloyEscapesSolverTest {
    private final Repl.Io io = new Repl.Io(new BufferedReader(new StringReader("")),
            new PrintStream(OutputStream.nullOutputStream()), new PrintStream(OutputStream.nullOutputStream()));
    @Test public void escapeFactsAffectSolutionsAndSurviveScopeChanges() throws Exception {
        // A native fact conflicts with the raw Alloy fact; ignoring the escape would be SAT.
        String source = "//# OPTIONS --tl=2\nA\n[ initially (let a = A in X some a) ]\n"
                + "[alloy|fact Block { no A }|]\n";
        ToIr.Result ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        AlloyBackend backend = new AlloyBackend(() -> ir, "escapes.cfr", AlloyBackend.Options.Default);
        try {
            backend.prepare();
            assertNull(backend.next(io));
            backend.command(io, "s A 2", java.util.List.of("s", "A", "2"), new Repl.Context());
            assertNull(backend.next(io));
        } finally { backend.quit(); }
    }
    @Test public void malformedRawAlloyIsRejectedByAlloy() throws Exception {
        ToIr.Result ir = ToIr.toIr("A\n[alloy|fact { ??? }|]\n");
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        try {
            AlloyBackend backend = new AlloyBackend(() -> ir, "bad-escape.cfr", AlloyBackend.Options.Default);
            backend.quit();
            fail("Invalid raw Alloy was ignored");
        } catch (edu.mit.csail.sdg.alloy4.Err expected) {
            assertFalse(expected.getMessage().isBlank());
        }
    }
}
