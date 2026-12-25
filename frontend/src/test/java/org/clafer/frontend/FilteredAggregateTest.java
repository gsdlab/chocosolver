package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class FilteredAggregateTest {
    @Test public void syntaxAndExplicitFormsRoundTrip() {
        String source = "A 2\n  n -> integer = 3\n[ sum a : A where a.n > 0 | a.n + 1 = 8 ]\n";
        var syntax = ClaferParser.parse(source);
        assertEquals(List.of(), syntax.diagnostics());
        String printedSyntax = SyntaxPrinter.print(syntax.model());
        assertEquals(printedSyntax, SyntaxPrinter.print(ClaferParser.parse(printedSyntax).model()));
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        for (var model : List.of(input.model(), ToCore.toCore(input.model(), "model.cfr"))) {
            String printed = ExplicitPrinter.print(model, false);
            var parsed = ExplicitParser.parse(printed);
            assertEquals(printed, List.of(), parsed.diagnostics());
            assertEquals(printed, ExplicitPrinter.print(parsed.model(), false));
        }
    }

    @Test public void whereRemainsAnIdentifierAndUnaryAggregatesStillParse() {
        for (String source : List.of("where -> integer 2\n[ sum where = 2 ]\n",
                "A 2\n[ sum where : A where some where | 1 = 2 ]\n",
                "A\n  where -> integer\n[ sum a : A where a.where = 1 | a.where = 1 ]\n")) {
            assertEquals(source, List.of(), ToIr.toIr(source).messages());
        }
    }

    @Test public void rejectsInvalidDomainsBodiesAndUnboundNames() {
        for (String source : List.of("[ sum a : 1 where 1 = 1 | 1 = 1 ]\n",
                "A\n[ sum a : A where 1 = 1 | 1.5 = 1 ]\n",
                "A\n[ sum a : A where unknown | 1 = 1 ]\n",
                "A\n[ sum a : A where some a | missing = 1 ]\n",
                "A\n[ sum a : A | 1 = 1 ]\n",
                "A\n[ 1 + sum a : A where some a | 1 = 2 ]\n",
                "A\n[ (sum a : A where some a | 1) = 1 && some a ]\n")) {
            assertFalse(source, ToIr.toIr(source).messages().isEmpty());
        }
    }

    @Test public void rejectsReservedBinderNames() {
        for (String name : List.of("Sing", "root", "this", "parent", "dref", "int", "integer", "string",
                "real", "double", "bool", "boolean", "noclafer")) {
            String source = "A\n[ sum " + name + " : A where 1 = 1 | 1 = 1 ]\n";
            assertFalse(source, ToIr.toIr(source).messages().isEmpty());
        }
    }
}
