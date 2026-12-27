package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class ReservedNameDiagnosticTest {
    @Test public void templateParametersNameTheReservedTemporalOperator() {
        for (String[] keyword : List.of(new String[]{"G", "Globally"}, new String[]{"F", "Eventually"},
                new String[]{"X", "Next"}, new String[]{"U", "Until"}, new String[]{"W", "Weak Until"})) {
            var result = ClaferParser.parse("abstract Grid<" + keyword[0] + ", H>\n");
            assertEquals(1, result.diagnostics().size());
            var diagnostic = result.diagnostics().getFirst();
            assertEquals(new SourceSpan(1, 15, 1, 16), diagnostic.span());
            assertTrue(diagnostic.message(), diagnostic.message().contains("reserved LTL temporal operator ("
                    + keyword[1] + ")"));
        }
        assertEquals(List.of(), ToIr.toIr("abstract Grid<Width, H>\n  c[Width][H] ?\ng : Grid<2, 2>\n").messages());
    }

    @Test public void refCollisionIsReportedAtTheDeclaration() {
        var result = ToIr.toIr("Problem\n  ref -> bv32\n  [ ref = 1 ]\n");
        assertEquals(List.of("2:3: 'ref' is reserved for reference dereferencing; choose another clafer name"),
                result.messages());
        assertFalse(Names.isClaferName("ref"));
    }

    @Test public void legacyDereferenceStillWorks() {
        assertEquals(List.of(), ToIr.toIr("x -> integer\n  [ ref = 1 ]\n[ x.ref = 1 ]\n").messages());
    }
}
