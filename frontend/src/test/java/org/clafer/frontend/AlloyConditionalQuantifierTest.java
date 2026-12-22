package org.clafer.frontend;

import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloyConditionalQuantifierTest {
    @Test public void quantifiersApplyToTheWholeConditionalSet() throws Exception {
        for (String quantifier : List.of("some", "no", "one", "lone")) {
            var result = ToIr.toIr("A *\nC ?\n[ " + quantifier + " (if some C then A else noclafer) ]\n");
            assertEquals(List.of(), result.messages());
            String code = AlloyGenerator.generate(result.model(), result.scopes().orElseThrow().clafers(),
                    10, false, false);
            assertTrue(code, code.contains(quantifier + " ((some alive_C) => alive_A else none)"));
        }
    }
}
