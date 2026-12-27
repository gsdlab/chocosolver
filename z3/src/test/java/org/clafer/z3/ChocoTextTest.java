package org.clafer.z3;

import java.math.*;
import java.util.*;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel.*;
import org.clafer.ig.Solution;
import org.clafer.ig.SolutionView;
import org.junit.Test;
import static org.junit.Assert.*;

/** Z3's instances as Choco prints them, for --moo and the web tools that parse Choco's text. */
public class ChocoTextTest {
    private static final Z3Options CHOCO_TEXT = new Z3Options(Map.of(), null, null, 0, 0, 10000, false, false,
            256, 0, Z3Options.TemporalObjectivePolicy.REJECT, 0, true);

    private Z3Backend backend(String source, Z3Options options) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        return new Z3Backend(ir, options);
    }

    private String first(String source) throws Exception {
        try (var b = backend(source, CHOCO_TEXT)) {
            Solution.Instance instance = b.nextInstance();
            assertNotNull(instance);
            return SolutionView.solutionText(instance);
        }
    }

    @Test public void namesAreUidsWithSupersAndNumbersFromZero() throws Exception {
        assertEquals("""
                aBike : Bike\s
                  Frame : Feature\s
                    cost -> real = 250.0\s
                    Feature__weight -> real = 9.8\s
                  Bell : Feature\s
                    cost$1 -> real = 4.75\s
                    Feature__weight$1 -> real = 0.05\s
                  Bike__weight -> real = 9.85\s
                """, first("""
                abstract Feature
                    cost -> real
                    weight -> real
                abstract Bike
                    Frame : Feature
                        [ cost = 250 ]
                        [ weight = 9.8 ]
                    Bell : Feature
                        [ cost = 4.75 ]
                        [ weight = 0.05 ]
                    weight -> real = Frame.weight + Bell.weight
                aBike : Bike
                """));
    }

    @Test public void eachValueHasItsTypeAndChocosNumberFormat() throws Exception {
        assertEquals("""
                i -> int = 4294967296\s
                d -> decimal = 0.15\s
                e -> decimal = 3.0\s
                r -> real = 0.125\s
                t -> real = 1/3\s
                f -> double = 0.0000001\s
                s -> string = hello\s
                A\s
                B\s
                  link -> A = A\s
                """, first("""
                i -> integer = 4294967296
                d -> decimal = 0.15
                e -> decimal = 3.00
                r -> real
                [ r * 8 = 1 ]
                t -> real
                [ t * 3 = 1 ]
                f -> double = 1.0e-7
                s -> string = "hello"
                A
                B
                    link -> A
                """));
    }

    @Test public void aliasesAreNumberedLikeTheirTargets() throws Exception {
        String text = first("A 2\nB\n  link -> A\n");
        assertTrue(text, text.matches("A \nA\\$1 \nB \n  link -> A = A(\\$1)? \n"));
    }

    @Test public void rationalsHaveTheirFiniteDecimalExpansionOrStayExact() {
        assertEquals("-2.5", ChocoText.value(new RationalValue(BigInteger.valueOf(-5), BigInteger.TWO)));
        assertEquals("11.0", ChocoText.value(new RationalValue(BigInteger.valueOf(11), BigInteger.ONE)));
        assertEquals("287.8675", ChocoText.value(new RationalValue(BigInteger.valueOf(115147), BigInteger.valueOf(400))));
        assertEquals("-2/3", ChocoText.value(new RationalValue(BigInteger.valueOf(-2), BigInteger.valueOf(3))));
        assertEquals("1/6", ChocoText.value(new RationalValue(BigInteger.ONE, BigInteger.valueOf(6))));
        assertEquals("(root-obj (+ (^ x 2) (- 2)) 2)", ChocoText.value(new AlgebraicValue("(root-obj (+ (^ x 2) (- 2)) 2)")));
        assertEquals("1" + "0".repeat(300) + ".0", ChocoText.value(new DoubleValue(1e300)));
        assertEquals("NaN", ChocoText.value(new DoubleValue(Double.NaN)));
    }

    @Test public void paretoInstancesHaveTheirChocoTextAndOtherwiseClaferIGs() throws Exception {
        String source = "x -> real\n[ x >= 0 && x <= 1 ]\n<< maximize x >>\n";
        try (var b = backend(source, CHOCO_TEXT)) {
            assertEquals("x -> real = 1.0 \n", SolutionView.solutionText(b.nextInstance()));
        }
        try (var b = backend(source, Z3Options.DEFAULT)) {
            Solution.Instance instance = b.nextInstance();
            assertNull(instance.text());
            assertEquals("x -> 1.0\n", SolutionView.solutionText(instance));
        }
    }
}
