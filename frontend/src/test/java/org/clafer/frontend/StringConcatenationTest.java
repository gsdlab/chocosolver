package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class StringConcatenationTest {
    @Test public void stringReferenceAdditionsLowerToConcatenation() {
        for (String source : List.of(
                "a -> string\nb -> string\nc -> string\n[ c = a + b ]\n",
                "abstract Letter -> string\na : Letter\nb : Letter\nc -> string\n[ c = a + b ]\n",
                "box\n  a -> string\n  b -> string\n  c -> string\n  [ c = a + b ]\n",
                "box\n  a -> string\n  b -> string\n  c -> string\n[ all x : box | x.c = x.a + x.b ]\n",
                "a -> string\nb -> string\nc -> string\n[ c = a.dref + b.dref ]\n",
                "a -> string\nb -> string\nc -> string\n[ c = a + b + \"x\" ]\n",
                "a -> string\nb -> string\nc -> string\n[ let x = a.dref in c = x + b ]\n")) {
            var input = ToIr.toIr(source);
            assertEquals(source, List.of(), input.messages());
            String explicit = ExplicitPrinter.print(input.model());
            assertTrue(explicit, explicit.contains("concat("));
            assertFalse(explicit, explicit.contains(" + "));
        }
    }

    @Test public void numericAdditionAndMixedTypeErrorsRemainDistinct() {
        var numeric = ToIr.toIr("a -> integer\nb -> integer\nc -> integer\n[ c = a + b ]\n");
        assertEquals(List.of(), numeric.messages());
        String explicit = ExplicitPrinter.print(numeric.model());
        assertTrue(explicit, explicit.contains(" + "));
        assertFalse(explicit, explicit.contains("concat("));
        assertFalse(ToIr.toIr("a -> string\nb -> integer\nc -> string\n[ c = a + b ]\n")
                .messages().isEmpty());
    }
}
