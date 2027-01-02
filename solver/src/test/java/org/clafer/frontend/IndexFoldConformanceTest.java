package org.clafer.frontend;

import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

public class IndexFoldConformanceTest {
    private static void count(String source, int expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(2).intLow(-20).intHigh(20).toScope(), ast.model());
        var choco = ClaferCompiler.compile(ast.model(), scope);
        int n = 0;
        while (choco.find() && n <= expected) n++;
        assertEquals("Choco-solver: " + source, expected, n);
        try (var z3 = new Z3Backend(input)) {
            n = 0;
            while (z3.nextInstance() != null && n <= expected) n++;
            assertEquals("Z3: " + source, expected, n);
        }
        var alloy = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
        var session = Z3TemporalConformanceTest.alloy(alloy.code(), 6, 2);
        n = 0;
        while (session.next().isPresent() && n <= expected) n++;
        assertEquals("Alloy: " + source, expected, n);
    }

    @Test public void exactBooleanSolutionCounts() throws Exception {
        count("c[3] ?\n[ some i in 0..2 | c[i] ]\n", 7);
        count("c[3] ?\n[ all i in 0..2 | c[i] ]\n", 1);
        count("c[1] ?\n[ all i in 0..0 | c[i] ]\n", 1);
        count("c[1] ?\n[ some i in 0..0 | c[i] ]\n", 1);
    }

    @Test public void emptyIdentitiesAndRepeatedSummands() throws Exception {
        count("A\n[ all i in 1..0 | missing ]\n[ !(some i in 1..0 | missing) ]\n"
                + "[ (sum i in 1..0 | missing) = 0 ]\n", 1);
        count("A\n[ (sum i in 0..2 | 2) = 6 ]\n", 1);
        count("A\n[ (sum i in 0..2 | 2) = 2 ]\n", 0);
        count("A\n[ (sum i in 1..3 | (sum j in 1..i | j)) = 10 ]\n", 1);
    }

    @Test public void unarySumFollowedByMembershipMatchesAllBackends() throws Exception {
        // Regression from PR #308 review: `[ sum xs in x ]` must parse as `(sum xs) in x`,
        // SyntaxPrinter round-trip must re-parse cleanly, and all three backends must agree.
        String unparenthesized = "x -> integer\nxs -> integer 2\n"
                + "[ x >= 0 && x <= 4 ]\n[ all v : xs | v >= 0 && v <= 2 ]\n[ sum xs in x ]\n";
        String parenthesized = "x -> integer\nxs -> integer 2\n"
                + "[ x >= 0 && x <= 4 ]\n[ all v : xs | v >= 0 && v <= 2 ]\n[ (sum xs) in x ]\n";
        var parsedParen = ClaferParser.parse(parenthesized);
        assertEquals(List.of(), parsedParen.diagnostics());
        String printed = SyntaxPrinter.print(parsedParen.model());
        var reparsed = ClaferParser.parse(printed, true);
        assertEquals(printed, List.of(), reparsed.diagnostics());
        assertEquals(printed, SyntaxPrinter.print(reparsed.model()));

        var input = ToIr.toIr(unparenthesized);
        assertEquals(List.of(), input.messages());
        var expected = ToIr.toIr(parenthesized);
        assertEquals(List.of(), expected.messages());
        assertEquals(ExplicitPrinter.print(expected.model(), false),
                ExplicitPrinter.print(input.model(), false));
        // Distinct integer set reference xs 2 over 0..2 has 3 pairs: {0,1}->1, {0,2}->2, {1,2}->3.
        count(unparenthesized, 3);
        count(parenthesized, 3);
    }
}
