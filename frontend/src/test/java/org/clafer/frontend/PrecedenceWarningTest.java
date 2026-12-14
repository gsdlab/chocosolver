package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class PrecedenceWarningTest {
    @Test public void unionsOnEitherSideOfArithmeticWarnAtTheUnionOperator() {
        for (String union : List.of(",", "++")) {
            for (String op : List.of("+", "-", "*", "/", "%")) {
                for (String source : List.of("[ 1 " + op + " 2 " + union + " 3 = 0 ]",
                        "[ 1 " + union + " 2 " + op + " 3 = 0 ]")) {
                    var parsed = ClaferParser.parse(source);
                    assertEquals(source, List.of(), parsed.diagnostics());
                    assertEquals(source, 1, parsed.warnings().size());
                    Diagnostic warning = parsed.warnings().getFirst();
                    assertEquals(source, source.indexOf(union) + 1, warning.span().column());
                    assertEquals(union.length(), warning.span().endColumn() - warning.span().column());
                    assertTrue(warning.message(), warning.message().contains("'" + union + "' binds tighter than '" + op + "'"));
                }
            }
        }
    }

    @Test public void explicitGroupingIsQuietButOuterParenthesesDoNotHideThePitfall() {
        for (String source : List.of("[ (1 + 2), (3 + 4) = 3, 7 ]",
                "[ 1 + (2, 3) = 6 ]", "[ (1 ++ 2) * 3 = 9 ]",
                "[ (1, 2) + (1, 2) = 6 ]", "[ 1 + 2 * 3 = 7 ]",
                "A\n// 1 + 2, 3\n[ some A ]")) {
            var parsed = ClaferParser.parse(source);
            assertEquals(source, List.of(), parsed.diagnostics());
            assertEquals(source, List.of(), parsed.warnings());
        }
        assertEquals(1, ClaferParser.parse("[ (1 + 2, 3) = 6 ]").warnings().size());
    }

    @Test public void warningsDoNotChangeTheIrScopesOrErrorContract() {
        String source = "A\n  v -> integer\n[ A.v = 1 + 1, 3 ]\n";
        var implicit = ToIr.toIr(source);
        var explicit = ToIr.toIr(source.replace("1 + 1, 3", "1 + (1, 3)"));
        assertEquals(List.of(), implicit.messages());
        assertEquals(List.of(), implicit.diagnostics());
        assertEquals(1, implicit.warnings().size());
        assertEquals(List.of(), explicit.warnings());
        assertEquals(ExplicitPrinter.print(explicit.model()), ExplicitPrinter.print(implicit.model()));
        assertEquals(explicit.scopes(), implicit.scopes());
        assertEquals(1, ToIr.toIr(source, ToIr.LetMode.CAPTURE).warnings().size());
    }

    @Test public void stringConcatenationsGetTheSameGroupingWarning() {
        var result = ToIr.toIr("A 2\n  s -> string\n[ A.s = \"a\"+\"x\", \"b\"+\"x\" ]\n");
        assertEquals(List.of(), result.messages());
        assertEquals(1, result.warnings().size());
        assertTrue(result.warnings().getFirst().message().contains("concatenations"));
    }

    @Test public void initializersGoalsAndAssertionsAreCovered() {
        for (String source : List.of("v -> integer = 1+1,3\n", "<< minimize 1+1,3 >>\n",
                "assert [ 1+1,3 = 5 ]\n")) {
            assertEquals(source, 1, ToIr.toIr(source).warnings().size());
        }
    }
}
