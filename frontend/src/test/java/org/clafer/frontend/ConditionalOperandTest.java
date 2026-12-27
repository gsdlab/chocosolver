package org.clafer.frontend;

import java.util.List;
import org.clafer.frontend.Syntax.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class ConditionalOperandTest {
    private static Exp expression(String expression) {
        var parsed = ClaferParser.parse("[ " + expression + " ]\n");
        assertEquals(List.of(), parsed.diagnostics());
        String printed = SyntaxPrinter.print(parsed.model());
        var reparsed = ClaferParser.parse(printed);
        assertEquals(List.of(), reparsed.diagnostics());
        assertEquals(printed, SyntaxPrinter.print(reparsed.model()));
        return ((Constraint) parsed.model().declarations().get(0)).exps().get(0);
    }

    @Test public void comparisonAndArithmeticOperands() {
        for (String op : List.of("=", "!=", "<", "<=", ">", ">=", "+", "*", "&&", "=>")) {
            Binary outer = (Binary) expression("x " + op + " if f then 1 else 2 + 3");
            IfThenElse conditional = (IfThenElse) outer.right();
            assertTrue(conditional.otherwise() instanceof Binary);
        }
    }

    @Test public void nestedConditionalsAssociateWithTheirOwnElse() {
        Binary outer = (Binary) expression("x = if f then if g then 1 else 2 else 3");
        IfThenElse conditional = (IfThenElse) outer.right();
        assertTrue(conditional.then() instanceof IfThenElse);
        assertTrue(conditional.otherwise() instanceof Literal);
        outer = (Binary) expression("x = if f then 1 else if g then 2 else 3");
        assertTrue(((IfThenElse) outer.right()).otherwise() instanceof IfThenElse);
    }

    @Test public void typedConstraintsAndDefaultEquations() {
        for (String[] values : List.of(new String[]{"integer", "1", "0"},
                new String[]{"real", "1.5", "0.5"},
                new String[]{"bv16", "bv16(65535)", "bv16(0)"})) {
            String rhs = "if f then " + values[1] + " else " + values[2];
            for (String tail : List.of("[ x = " + rhs + " ]", "")) {
                String source = "f ?\nx -> " + values[0]
                        + (tail.isEmpty() ? " = " + rhs : "\n" + tail) + "\n";
                assertEquals(source, List.of(), ToIr.toIr(source).messages());
            }
        }
        assertEquals(List.of(), ToIr.toIr("f ?\ng ?\nx ?\n[ x <=> if f then some g else no g ]\n").messages());
    }

    @Test public void malformedConditionalReportsMissingDelimiter() {
        var parsed = ClaferParser.parse("x -> integer\n[ x = if f then 1 ]\n");
        assertTrue(parsed.diagnostics().toString(), parsed.diagnostics().toString().contains("Expected 'else'"));
    }
}
