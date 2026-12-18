package org.clafer.ig;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.List;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class ExtendedValueTest {
    private ClaferModel model(Value value) {
        return new ClaferModel(List.of(new Clafer(new Id("x$1", 0), "x", value, List.of())));
    }

    private String json(Value value) {
        return JsonGenerator.generateJSON(model(value), uid -> new JsonGenerator.Info("x", null, "real", 1, 1));
    }

    @Test public void oldValuesKeepTheirOutput() {
        assertEquals("x$1 -> 7\n", model(new IntValue(7)).toString());
        assertTrue(json(new IntValue(7)).contains("\"value\":7"));
        assertTrue(json(new StringValue("quoted \"text\"\n")).contains("\"value\":\"quoted \\\"text\\\"\\n\""));
    }

    @Test public void largeIntegersAndDecimalsRemainExact() {
        var integer = new BigIntValue(new BigInteger("100000000000000000000"));
        assertTrue(json(integer).contains("\"value\":100000000000000000000"));
        assertTrue(json(new DecimalValue(new BigDecimal("1200000000000.500"))).contains("\"value\":1200000000000.5"));
        assertEquals(new DecimalValue(new BigDecimal("1.0")), new DecimalValue(new BigDecimal("1.00")));
        assertTrue(model(new DecimalValue(BigDecimal.ZERO)).toString().contains("0.0"));
    }

    @Test public void realsAreExactAndIndependentOfNativeObjects() {
        var fraction = new RationalValue(BigInteger.valueOf(-2), BigInteger.valueOf(-6));
        assertEquals("1/3", fraction.exact());
        assertTrue(json(fraction).contains("\"type\":\"real\",\"exact\":\"1/3\""));
        var algebraic = new AlgebraicValue("(root-obj (+ (^ x 2) (- 2)) 2)");
        assertTrue(json(algebraic).contains(algebraic.exact()));
        assertThrows(IllegalArgumentException.class, () -> new RationalValue(BigInteger.ONE, BigInteger.ZERO));
    }

    // as the other backends show their decimals; JSON keeps the fraction
    @Test public void realsShowTheirFiniteDecimalExpansion() {
        var weight = new RationalValue(BigInteger.valueOf(49), BigInteger.valueOf(5));
        assertEquals("x$1 -> 9.8\n", model(weight).toString());
        assertTrue(json(weight).contains("\"exact\":\"49/5\""));
        assertEquals("250.0", new RationalValue(BigInteger.valueOf(250), BigInteger.ONE).text());
        assertEquals("-287.8675", new RationalValue(BigInteger.valueOf(-115147), BigInteger.valueOf(400)).text());
        assertEquals("1/6", new RationalValue(BigInteger.ONE, BigInteger.valueOf(6)).text());
        assertEquals("(root-obj (+ (^ x 2) (- 2)) 2)", new AlgebraicValue("(root-obj (+ (^ x 2) (- 2)) 2)").text());
    }

    @Test public void binary64JsonIsValidAndKeepsNegativeZero() {
        assertTrue(json(new DoubleValue(-0.0)).contains("\"value\":-0.0"));
        assertTrue(json(new DoubleValue(Double.NaN)).contains("\"value\":{\"type\":\"double\",\"value\":\"NaN\"}"));
        assertTrue(json(new DoubleValue(Double.NEGATIVE_INFINITY)).contains("\"value\":\"-Infinity\""));
    }

    @Test public void allViewsUseExtendedValues() {
        var before = new Solution.Instance(model(new RationalValue(BigInteger.ONE, BigInteger.valueOf(3))));
        var after = new Solution.Instance(model(new DoubleValue(Double.POSITIVE_INFINITY)));
        assertTrue(SolutionView.showSolution(1, before).contains("1/3"));
        assertTrue(SolutionView.solutionDot(after).contains("Infinity"));
        assertTrue(SolutionView.showSolutionDiff(s -> s, 2, before, after).contains("Infinity"));
    }
}
