package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class BitVecContextualCoercionTest {
    private static final String DECLARATIONS = "f ?\ng ?\nx -> bv8\nn -> integer\n";

    @Test public void enclosingOperatorsCoerceBothConditionalBranches() {
        for (String expression : List.of(
                "x = %s", "%s = x", "x != %s", "x < %s", "ult(x, %s)",
                "x + %s = 0", "%s * x = 0", "x & %s = 0", "%s ^ x = 0",
                "bvor(x, %s) = 0", "x in %s", "x in (1 ++ %s)",
                "x = (if g then %s else x)")) {
            assertSameIr(expression.formatted("(if f then bv8(255) else bv8(0))"),
                    expression.formatted("(if f then 0xFF else 0)"));
        }
        assertSameIr("x = (if f then (if g then bv8(255) else bv8(0)) else bv8(128))",
                "x = (if f then (if g then 0xFF else 0) else -128)");
        assertSameIr("x in (if f then (bv8(1) ++ bv8(2)) else (bv8(3) ++ bv8(4)))",
                "x in (if f then (1 ++ 2) else (3 ++ 4))");
        assertSameIr("x = (if f then bv8(15) else bv8(255))",
                "x = (if f then 3 * 5 else 256 - 1)");
    }

    @Test public void closedArithmeticUsesExactIntegerSemanticsBeforeCoercion() {
        for (String expression : List.of("8 + 7", "3 * 5", "31 / 2", "31 % 16", "17 - 2",
                "-(-15)", "18 + (-7 / 2)", "16 + (-7 % 2)", "18 - (7 / 2)",
                "(9223372036854775808 + 15) - 9223372036854775808")) {
            assertSameIr("x = bv8(15)", "x = (" + expression + ")");
            assertSameIr("bv8(15) * x = bv8(15)", "(" + expression + ") * x = (" + expression + ")");
        }
        assertSameIr("x = bv8(255)", "x = (256 - 1)");
        assertSameIr("x = bv8(128)", "x = -(64 * 2)");
        assertSameIr("x = bv8(253)", "x = (-7 / 2)");
        assertSameIr("x = bv8(255)", "x = (-7 % 2)");
        // Folding in bv8 would wrap the numerator before dividing, giving zero.
        assertSameIr("x = bv8(128)", "x = ((255 + 1) / 2)");
        assertSameIr("x in (bv8(15) ++ bv8(16))", "x in ((3 * 5) ++ (8 + 8))");
    }

    @Test public void issueExamplesAndWideConstantsResolve() {
        explicit("P\n  f ?\n  x -> bv16\n  [ x = (if f then 0xFFFF else 0) ]\n");
        explicit("P\n  m -> bv32\n  [ (0x01234567 * 3) * m = 0x01234567 ]\n");
        assertEquals(explicit("x -> bv1 = bv1(1)\n"), explicit("x -> bv1 = 2 - 1\n"));
        assertEquals(explicit("x -> bv128 = bv128(0x10000000000000000)\n"),
                explicit("x -> bv128 = 0x8000000000000000 * 2\n"));
        assertEquals(explicit("f ?\nx -> bv16 = if f then bv16(65535) else bv16(0)\n"),
                explicit("f ?\nx -> bv16 = if f then 0xFFFF else 0\n"));
    }

    @Test public void invalidBranchesAndConstantsKeepPositionedDiagnostics() {
        for (String expression : List.of("256", "255 + 1", "-128 - 1",
                "if f then 256 else 0", "if f then 0 else -129",
                "if f then 0 else (if g then 128 * 2 else 0)",
                "if f then (1 ++ 256) else 0")) {
            assertError("x = (" + expression + ")", "does not fit in bv8");
        }
        for (String expression : List.of("n + 1", "if f then n else 0", "if f then 0 else n",
                "1 / 0", "1 % (2 - 2)", "if f then 0 else 1 / 0")) {
            assertError("x = (" + expression + ")", "Cannot mix bitvector bv8 with integer");
        }
        assertError("x = (if f then bv16(1) else 0)", "width mismatch");
        assertError("x = (if f then 0 else bv16(1))", "width mismatch");
    }

    @Test public void shiftAndRotateAmountsKeepTheirUnsignedRange() {
        for (String expression : List.of("x << %s = 0", "x >> %s = 0", "x >>> %s = 0",
                "shl(x, %s) = 0", "lshr(x, %s) = 0", "ashr(x, %s) = 0",
                "rotl(x, %s) = 0", "rotr(x, %s) = 0")) {
            assertSameIr(expression.formatted("bv8(3)"), expression.formatted("(1 + 2)"));
            assertSameIr(expression.formatted("(if f then bv8(1) else bv8(255))"),
                    expression.formatted("(if f then 1 else 256 - 1)"));
            for (String amount : List.of("-1", "1 - 2", "if f then -1 else 0",
                    "if f then 0 else (if g then 0 else 1 - 2)", "0 ++ (1 - 2)")) {
                assertError(expression.formatted("(" + amount + ")"), "must be nonnegative");
            }
            for (String amount : List.of("255 + 1", "if f then 0 else 128 * 2")) {
                assertError(expression.formatted("(" + amount + ")"), "valid range 0..255");
            }
        }
        // The amount restriction must not apply to the left operand.
        assertSameIr("bv8(255) << x = 0", "(1 - 2) << x = 0");
        assertSameIr("rotl(bv8(255), x) = 0", "rotl(1 - 2, x) = 0");
    }

    private static void assertError(String expression, String message) {
        var result = ToIr.toIr(DECLARATIONS + "[ " + expression + " ]\n");
        assertFalse(expression, result.diagnostics().isEmpty());
        var diagnostic = result.diagnostics().getFirst();
        assertEquals(diagnostic.toString(), 5, diagnostic.span().line());
        assertTrue(diagnostic.toString(), diagnostic.message().contains(message));
        assertFalse(diagnostic.toString(), diagnostic.message().contains("[Bug]"));
    }

    private static void assertSameIr(String expected, String actual) {
        assertEquals(actual, explicit(DECLARATIONS + "[ " + expected + " ]\n"),
                explicit(DECLARATIONS + "[ " + actual + " ]\n"));
    }

    private static String explicit(String source) {
        var result = ToIr.toIr(source);
        assertEquals(source, List.of(), result.messages());
        String printed = ExplicitPrinter.print(result.model(), false);
        var reparsed = ExplicitParser.parse(printed);
        assertEquals(printed, List.of(), reparsed.diagnostics());
        assertEquals(printed, ExplicitPrinter.print(reparsed.model(), false));
        return printed;
    }
}
