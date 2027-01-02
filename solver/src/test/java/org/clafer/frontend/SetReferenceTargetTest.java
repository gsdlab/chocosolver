package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.List;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.ig.Repl;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

public class SetReferenceTargetTest {
    private static final Repl.Io QUIET = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    @Test(timeout = 60000) public void staticSetTargetsAgreeAcrossBackends() throws Exception {
        for (String primitive : List.of("", " -> integer")) {
            // Equal primitive values must not erase the distinct object targets.
            String declarations = "abstract A" + primitive + "\nw : A\nv : A\n"
                    + (primitive.isEmpty() ? "" : "[ w = 1 && v = 1 ]\n");
            for (String target : List.of("A -- v", "w ** w", "(A -- v) ** (w ++ v)",
                    "(w ++ v) -- v", "(A -- v) ++ (w ** w)")) {
                agrees(declarations + "r -> " + target + " ?\n", 2);
                agrees(declarations + "r -> " + target + "\n[ r.dref = w ]\n", 1);
                agrees(declarations + "r -> " + target + "\n[ r.dref != w ]\n", 0);
            }
            agrees(declarations + "r -> A -- A ?\n", 1);
            agrees(declarations + "r -> A -- A\n", 0);
            agrees(declarations + "r -> (A -- v) ** v ?\n", 1);
            agrees(declarations + "r -> (A -- v) ** v\n", 0);
            agrees(declarations + "r -> ((A -- v) ** v) ++ w ?\n", 2);
        }
    }

    @Test(timeout = 30000) public void nestedPathsAndReferenceChainsKeepTheirObjectTargets() throws Exception {
        agrees("""
                abstract A -> integer
                box
                    w : A = 1
                    v : A = 1
                r -> (box.w ++ box.v) -- box.v ?
                """, 2);
        agrees("""
                abstract B
                b : B
                abstract A -> B
                w : A = b
                v : A = b
                r -> A -- v ?
                """, 2);
        agrees("""
                abstract A -> integer
                box
                    w : A = 1
                    v : A = 1
                link -> box
                r -> (link.w ++ link.v) -- link.v ?
                """, 2);
    }

    @Test(timeout = 30000) public void bitvectorValuedObjectsRemainObjectTargetsOnZ3() throws Exception {
        for (String target : List.of("A -- v", "w ** w")) {
            var input = compile("abstract A -> bv8\nw : A\nv : A\n"
                    + "[ w = 1 && v = 1 ]\nr -> " + target + " ?\n");
            assertZ3Count(input, 2);
        }
    }

    @Test(timeout = 60000) public void temporalTargetsRespectChangingMembership() throws Exception {
        for (String primitive : List.of("", " -> integer")) {
            for (String target : List.of("A -- v", "A ** w", "(w ++ v) -- v")) {
                String source = "abstract A" + primitive + "\nw : A ?\nv : A\n"
                        + (primitive.isEmpty() ? "" : "[ all x : A | x.dref = 1 ]\n")
                        + "r -> " + target + " ?\n[ initially (some r && some w) ]\n"
                        + "[ initially X no w ]\n";
                assertAlloySat(source, true);
                assertAlloySat(source + "[ initially X some r ]\n", false);
            }
        }
    }

    private static ToIr.Result compile(String source) {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        return input;
    }

    private static void agrees(String source, int expected) throws Exception {
        var input = compile(source);
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "targets.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        var choco = ClaferCompiler.compile(ast.model(), scope);
        int count = 0;
        while (choco.find()) assertTrue(source, ++count <= expected);
        assertEquals("Choco-solver\n" + source, expected, count);
        assertZ3Count(input, expected);
        var alloy = new AlloyBackend(() -> input, "targets.cfr", new AlloyBackend.Options(4, true, false));
        try {
            alloy.prepare();
            count = 0;
            while (alloy.next(QUIET) != null) assertTrue(source, ++count <= expected);
            assertEquals("Alloy\n" + source, expected, count);
        } finally {
            alloy.quit();
        }
    }

    private static void assertZ3Count(ToIr.Result input, int expected) throws Exception {
        try (var z3 = new Z3Backend(input)) {
            int count = 0;
            while (z3.nextInstance() != null) assertTrue(++count <= expected);
            assertEquals("Z3", expected, count);
        }
    }

    private static void assertAlloySat(String source, boolean expected) throws Exception {
        var input = compile(source);
        var alloy = new AlloyBackend(() -> input, "targets.cfr", new AlloyBackend.Options(4, true, false, 2));
        try {
            alloy.prepare();
            assertEquals(source, expected, alloy.next(QUIET) != null);
        } finally {
            alloy.quit();
        }
    }
}
