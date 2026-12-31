package org.clafer.frontend;

import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

public class QuantifiedUnionConformanceTest {
    private static final String ITEMS = """
            abstract Item
              value -> integer
              [ value >= 0 && value <= 2 ]
            a : Item ?
            b : Item ?
            c : Item
              [ value = 0 ]
            """;

    @Test(timeout = 30000) public void quantifiersPreserveBothUnionOperandsAndEmptyDomains() throws Exception {
        agrees(ITEMS + "[ all x : a ++ b | x.value = 1 ]\n", 4);
        agrees(ITEMS + "[ all x : b ++ a | x.value = 1 ]\n", 4);
        agrees(ITEMS + "[ some x : a ++ b | x.value = 1 ]\n", 7);
        agrees(ITEMS + "[ no a && no b ]\n[ all x : a ++ b | x.value = 1 ]\n", 1);
        agrees(ITEMS + "[ no a && no b ]\n[ some x : a ++ b | x.value = 1 ]\n", 0);
    }

    @Test(timeout = 30000) public void nestedPathsResolveInheritedMembersFromTheCommonType() throws Exception {
        String source = """
                abstract Item
                  value -> integer
                left
                  first : Item
                    [ value = 1 ]
                  second : Item
                    [ value = 2 ]
                right
                  third : Item
                    [ value = 3 ]
                """;
        agrees(source + "[ all x : (left.first ++ left.second) ++ right.third | x.value >= 1 ]\n", 1);
        agrees(source + "[ some x : left.first ++ left.second | x.value = 3 ]\n", 0);
        agrees(source + "[ all disj x; y : left.first ++ left.second | x.value != y.value ]\n", 1);
        agrees(source + "[ (left.first ++ left.second).value.dref = 1 ++ 2 ]\n", 1);
    }

    @Test(timeout = 30000) public void primitiveUnionDomainsRetainTheirTypes() throws Exception {
        agrees("[ all x : 1 ++ 2 | x > 0 ]\n", 1);
        agrees("[ some x : 1 ++ 2 | x = 3 ]\n", 0);
        assertFalse(ToIr.toIr("a ?\nb ?\n[ all x : (some a) ++ (some b) | x ]\n").diagnostics().isEmpty());
    }

    private static void agrees(String source, int expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var built = ToAst.toAst(input.model());
        assertEquals(source, List.of(), built.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "union.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), built.model());
        var choco = ClaferCompiler.compile(built.model(), scope);
        int count = 0;
        while (choco.find()) assertTrue(source, ++count <= expected);
        assertEquals(source, expected, count);
        try (var z3 = new Z3Backend(input)) {
            count = 0;
            while (z3.nextInstance() != null) assertTrue(source, ++count <= expected);
            assertEquals(source, expected, count);
        }
    }
}
