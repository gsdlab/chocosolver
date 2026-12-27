package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class CountComprehensionTest {
    @Test public void countDesugarsToTheExistingIntegerSum() {
        String source = "A 3\n  active ?\n[ (count a : A where a.active) = 2 ]\n";
        var count = ToIr.toIr(source);
        var sum = ToIr.toIr(source.replace("count a : A where a.active", "sum a : A where a.active | 1"));
        assertEquals(List.of(), count.messages());
        assertEquals(List.of(), sum.messages());
        assertEquals(ExplicitPrinter.print(sum.model(), false), ExplicitPrinter.print(count.model(), false));
    }

    @Test public void countRemainsALegalIdentifierOutsideTheComprehension() {
        assertEquals(List.of(), ToIr.toIr("count -> integer = 2\n[ count = 2 ]\n").messages());
        assertEquals(List.of(), ToIr.toIr("A\n[ (count count : A where some count) = 1 ]\n").messages());
    }
}
