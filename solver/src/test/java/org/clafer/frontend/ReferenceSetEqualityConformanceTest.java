package org.clafer.frontend;

import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Z3 rewrites equalities between interchangeable set-reference heads and known
 * targets into ordered assignments for search. These end-to-end models cover the
 * contexts in which the rewrite must keep, or must not apply, the set equality;
 * Z3 and Choco-solver must enumerate the same number of instances.
 */
public class ReferenceSetEqualityConformanceTest {
    private static final String TARGETS = "abstract T\nA : T ?\nB : T ?\nC : T ?\n";

    @Test(timeout = 120000) public void equalitiesInEveryContextAgreeWithChoco() throws Exception {
        agrees(TARGETS + "r -> T 0..3\n[ r.dref = A ++ B ]\n", 8);
        agrees(TARGETS + "r -> T 0..3\n[ !(r.dref = A ++ B) ]\n", 19);
        agrees(TARGETS + "r -> T 0..3\n[ r.dref = A ++ B || r.dref = C ]\n", 15);
        agrees(TARGETS + "r -> T 0..3\n[ some C => r.dref = A ++ B ]\n", 13);
        agrees(TARGETS + "r -> T 0..3\n[ A ++ B = r.dref ]\n", 8);
        agrees(TARGETS + "r -> T 0..3\n[ r.dref != A ++ B ]\n[ #r = 2 ]\n", 4);
        // Two equalities define the same absent references only once.
        agrees(TARGETS + "r -> T 0..3\n[ r.dref = A ++ B ]\n[ r.dref = B ++ A ]\n", 8);
        // More possible targets than reference heads.
        agrees(TARGETS + "r -> T 0..1\n[ r.dref = A ++ B ]\n", 6);
        agrees(TARGETS + "P ?\n  r -> T 0..3\n  [ r.dref = A ++ C ]\n", 16);
        agrees(TARGETS + "P 2\n  r -> T 0..2\n  [ r.dref = A ++ B ]\n", 8);
        agrees(TARGETS + "P ?\n  r -> T 0..3\n[ P.r.dref = A ++ B ]\n", 10);
        agrees(TARGETS + "r -> T 0..3\ns -> T 0..3\n[ r.dref = A ++ B ]\n[ s.dref = r.dref ]\n", 8);
        agrees("abstract T\nA : T\nB : T\nC : T\nr -> T 0..3\n[ r.dref = A ++ B ]\n", 1);
    }

    @Test(timeout = 120000) public void optimizationKeepsEveryTiedOptimum() throws Exception {
        // Two optima with #r = 2: A and B present, C absent or present.
        String source = TARGETS + "r -> T 0..3\n[ r.dref = A ++ B ]\n<< maximize #r >>\n";
        assertEquals(source, 2, z3(ToIr.toIr(source)));
    }

    private static void agrees(String source, int expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "references.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        var choco = ClaferCompiler.compile(ast.model(), scope);
        int count = 0;
        while (choco.find()) assertTrue(source, ++count <= expected);
        assertEquals("Choco-solver\n" + source, expected, count);
        assertEquals("Z3\n" + source, expected, z3(input));
    }

    private static int z3(ToIr.Result input) throws Exception {
        try (var z3 = new Z3Backend(input)) {
            int count = 0;
            while (z3.nextInstance() != null) assertTrue(++count <= 100);
            return count;
        }
    }
}
