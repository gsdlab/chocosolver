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

    @Test public void propagatesExpectedBitVecThroughUnaryAndBinaryOps() {
        // Exact issue #321 reproducer and reversed equality
        String issue321 = """
                Problem
                  s -> bv16
                  f ?
                  g ?
                  [ s = (if f then 0x1234 else 0x5678) ^ (if g then 0xFFFF else 0) ]
                """;
        String issue321Typed = """
                Problem
                  s -> bv16
                  f ?
                  g ?
                  [ s = (if f then bv16(0x1234) else bv16(0x5678)) ^ (if g then bv16(0xFFFF) else bv16(0)) ]
                """;
        assertEquals(explicit(issue321Typed), explicit(issue321));
        assertSameIr("x = (if f then bv8(0x12) else bv8(0x34)) ^ (if g then bv8(0xFF) else bv8(0))",
                "x = (if f then 0x12 else 0x34) ^ (if g then 0xFF else 0)");
        assertSameIr("((if f then bv8(0x12) else bv8(0x34)) ^ (if g then bv8(0xFF) else bv8(0))) = x",
                "((if f then 0x12 else 0x34) ^ (if g then 0xFF else 0)) = x");

        // All bitwise, wrapping arithmetic, shift/rotate, and bv* binary ops with untyped operands
        for (String op : List.of("^", "&", "|", "+", "-", "*", "<<", ">>", ">>>")) {
            assertSameIr(
                    "x = (if f then bv8(0x12) else bv8(0x34)) " + op + " (if g then bv8(3) else bv8(1))",
                    "x = (if f then 0x12 else 0x34) " + op + " (if g then 3 else 1)");
            assertSameIr(
                    "((if f then bv8(0x12) else bv8(0x34)) " + op + " (if g then bv8(3) else bv8(1))) = x",
                    "((if f then 0x12 else 0x34) " + op + " (if g then 3 else 1)) = x");
        }
        for (String fn : List.of("bvand", "bvor", "bvxor", "shl", "lshr", "ashr",
                "rotl", "rotr", "udiv", "urem", "sdiv", "srem")) {
            assertSameIr(
                    "x = " + fn + "(if f then bv8(0x12) else bv8(0x34), if g then bv8(3) else bv8(1))",
                    "x = " + fn + "(if f then 0x12 else 0x34, if g then 3 else 1)");
        }

        // Unary ~, bvnot, and unary - on non-constant conditionals
        assertSameIr("x = ~(if f then bv8(0x12) else bv8(0x34))",
                "x = ~(if f then 0x12 else 0x34)");
        assertSameIr("x = bvnot(if f then bv8(0x12) else bv8(0x34))",
                "x = bvnot(if f then 0x12 else 0x34)");
        assertSameIr("x = -(if f then bv8(0x12) else bv8(0x34))",
                "x = -(if f then 0x12 else 0x34)");
        assertSameIr("x = ~bv8(0x0F)", "x = ~0x0F");

        // Nested combinations, unions, conditionals, comparisons, bv<N>(...) casts, let, and initializers
        assertSameIr("x = ((if f then bv8(0x12) else bv8(0x34)) ^ (if g then bv8(0xFF) else bv8(0))) & ~bv8(1)",
                "x = ((if f then 0x12 else 0x34) ^ (if g then 0xFF else 0)) & ~1");
        assertSameIr("ult(x, (if f then bv8(1) else bv8(2)) ^ (if g then bv8(3) else bv8(4)))",
                "ult(x, (if f then 1 else 2) ^ (if g then 3 else 4))");
        assertSameIr("x in (((if f then bv8(1) else bv8(2)) ^ bv8(3)) ++ x)",
                "x in (((if f then 1 else 2) ^ 3) ++ x)");
        assertSameIr("x = (if f then x else ((if g then bv8(1) else bv8(2)) ^ bv8(3)))",
                "x = (if f then x else ((if g then 1 else 2) ^ 3))");
        assertSameIr("x = ((if f then bv8(1) else bv8(2)) ^ (if g then bv8(3) else bv8(4)))",
                "x = bv8((if f then 1 else 2) ^ (if g then 3 else 4))");
        assertSameIr("x = bvand(bv8(0x0F), bv8(0x3C))",
                "x = bv8(0x0F & 0x3C)");
        assertSameIr("x = bvand((if f then bv8(0x0F) else bv8(0xF0)), (if g then bv8(0x3C) else bv8(0x00)))",
                "x = bv8((if f then 0x0F else 0xF0) & (if g then 0x3C else 0x00))");
        assertSameIr("x = (if f then bvand(bv8(0x0F), bv8(0x3C)) else bv8(0))",
                "x = bv8(if f then 0x0F & 0x3C else 0)");
        assertSameIr("x = (let y = 1 in bvand(bv8(0x0F), bv8(0x3C)))",
                "x = bv8(let y = 1 in 0x0F & 0x3C)");
        assertSameIr("x = (let y = 1 in (if f then bv8(2) else bv8(3)) ^ (if g then bv8(4) else bv8(5)))",
                "x = (let y = 1 in (if f then 2 else 3) ^ (if g then 4 else 5))");
        // Explicit cast of toUInt(bv16 & bv16) must stay an integer-to-bv8 conversion, not width-mismatch.
        assertEquals(
                explicit("a -> bv16\nb -> bv16\nx -> bv8\n[ x = bv8(toUInt(bvand(a, b))) ]\n"),
                explicit("a -> bv16\nb -> bv16\nx -> bv8\n[ x = bv8(toUInt(a & b)) ]\n"));
        assertEquals(
                explicit("f ?\ng ?\ns -> bv16 = (if f then bv16(0x1234) else bv16(0x5678)) ^ (if g then bv16(0xFFFF) else bv16(0))\n"),
                explicit("f ?\ng ?\ns -> bv16 = (if f then 0x1234 else 0x5678) ^ (if g then 0xFFFF else 0)\n"));
    }

    @Test public void referencesToBitVecAbstractClafersPreserveObjectIdentityAndNavigation() {
        String refEq = """
                abstract Item -> bv8
                    tag ?
                i1 : Item = 5
                i2 : Item = 5
                r1 -> Item
                r2 -> Item
                f ?
                [ r1 = r2 ]
                [ i1 = r1 ]
                [ r1 = i1 ]
                [ some (r1 ++ r2).tag ]
                [ some (if f then r1 else r2).tag ]
                """;
        String ir = explicit(refEq);
        assertTrue(ir, ir.contains("[r1.dref = r2.dref]"));
        assertTrue(ir, ir.contains("[i1 = r1.dref]"));
        assertTrue(ir, ir.contains("[r1.dref = i1]"));
        assertFalse("Must not dereference object reference equality to bv8 values:\n" + ir,
                ir.contains("r1.dref.dref = r2.dref.dref"));
    }

    @Test public void untypedBitwiseOpsWithoutBitVecContextAndInvalidOperandsFailCleanly() {
        // Without an enclosing bv<N> context, bitwise ops on untyped integer conditionals/literals stay rejected
        var noCtx = ToIr.toIr("f ?\ng ?\n[ ((if f then 1 else 2) ^ (if g then 3 else 4)) = 0 ]\n");
        assertFalse(noCtx.diagnostics().isEmpty());
        assertTrue(noCtx.diagnostics().toString(), noCtx.diagnostics().getFirst().message().contains("cannot be performed on"));

        // Invalid literals, shift amounts, integer mixing, and width mismatches inside propagated ops
        assertError("x = (if f then 256 else 0) ^ (if g then 1 else 0)", "does not fit in bv8");
        assertError("x = (if f then 255 + 1 else 0) ^ (if g then 1 else 0)", "does not fit in bv8");
        assertError("x = (if f then 256 else 0) + (if g then 1 else 0)", "does not fit in bv8");
        assertError("x = (if f then 255 + 1 else 0) + 1", "does not fit in bv8");
        assertError("x = (if f then 256 else 0) & (if g then 1 else 0)", "does not fit in bv8");
        assertError("x = -(if f then 256 else 0)", "does not fit in bv8");
        assertError("x = (let m = 1 in (if f then 256 else 0))", "does not fit in bv8");
        assertError("x = bv8(256 & 0xFF)", "does not fit in bv8");
        assertError("x = bv8(n & 0xFF)", "Cannot mix bitvector bv8 with integer");
        assertError("x = (if f then 1 else 2) << (if g then -1 else 1)", "Shift amount -1 in '<<' must be nonnegative");
        assertError("x = (if f then 1 else 2) << (if g then 256 else 1)", "Shift amount 256 does not fit in bv8");
        assertError("x = rotl(if f then 1 else 2, if g then -1 else 1)", "Rotate amount -1 in 'rotl' must be nonnegative");
        assertError("x = rotr(if f then 1 else 2, 0 ++ 256)", "Rotate amount 256 does not fit in bv8");
        assertError("x = (if f then n else 1) ^ (if g then 2 else 3)", "Cannot mix bitvector bv8 with integer");
        assertError("x = (if f then bv16(1) else 0) ^ (if g then 2 else 3)", "width mismatch");
        assertError("x = (if 1 then 2 else 3) ^ (if g then 4 else 5)", "must be 'TBoolean'");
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
