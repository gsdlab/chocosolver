package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class ParentNavigationTest {
    @Test public void quantifiersAcceptParentNavigationDomains() {
        for (String quantifier : List.of("some", "one", "all", "no", "lone")) {
            for (String domain : List.of("x.k.parent", "(x ++ y).k.parent",
                    "(if some x.k then x else y).k.parent", "x.k.leaf.parent.parent")) {
                String source = "abstract A\n  k ?\n    leaf\nx : A\ny : A\n[ "
                        + quantifier + " z : " + domain + " | z = x ]\n";
                var result = ToIr.toIr(source);
                assertEquals(source, List.of(), result.messages());
                assertTrue(source, result.scopes().isPresent());
            }
        }
    }

    @Test public void richAndCoreFormsPreserveChildParentPaths() {
        for (String expression : List.of("x.k.parent", "(x ++ y).k.parent",
                "(if some x.k then x else y).k.parent", "(let p = x in p.k).parent")) {
            String source = "abstract A\n  k ?\nx : A\ny : A\n[ no " + expression + " ]\n";
            var result = ToIr.toIr(source);
            assertEquals(source, List.of(), result.messages());
            for (var model : List.of(result.model(), ToCore.toCore(result.model()))) {
                String explicit = ExplicitPrinter.print(model, false);
                assertTrue(explicit, explicit.contains(".parent"));
                var roundTrip = ToIr.toIr(explicit);
                assertEquals(explicit, List.of(), roundTrip.messages());
                assertEquals(explicit, ExplicitPrinter.print(roundTrip.model(), false));
            }
        }
    }

    /**
     * The frozen compiler erased parent.claferC.parent in parent_navigation.cfr (#148).
     * Preserve that raw capture, but require the unreduced path in new output. All other
     * text is still compared exactly. The independent backend regressions cover absence.
     */
    static String correctedReference(String model, String text) {
        if (!model.equals("parent_navigation.cfr") || text == null) return text;
        return text.replace("      [some this.parent]\n", "      [some this.parent.claferC.parent]\n")
                .replace("(some self_.(@p_claferC :> alive_claferB))",
                        "(some ((self_.(@p_claferC :> alive_claferB)).@r_claferC).(@p_claferC :> alive_claferB))");
    }
}
