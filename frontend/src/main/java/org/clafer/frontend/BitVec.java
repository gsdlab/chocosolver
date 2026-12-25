package org.clafer.frontend;

import java.math.BigInteger;
import java.util.OptionalInt;
import java.util.Set;

/**
 * Shared definitions and helpers for fixed-width bitvector primitive types
 * ({@code bv1}, {@code bv8}, {@code bv16}, {@code bv32}, {@code bv64}, ...,
 * {@code bvN}), bitvector literals, and built-in bitvector operations.
 */
public final class BitVec {

    /**
     * Maximum supported bitvector width.
     */
    public static final int MAX_WIDTH = 65536;

    /**
     * Canonical explicit-IR call names for bitvector operations (besides
     * {@code bv<N>(...)} constructor/conversion calls).
     */
    public static final Set<String> IrCalls = Set.of(
            "bvnot", "bvand", "bvor", "bvxor",
            "bvshl", "bvlshr", "bvashr",
            "rotl", "rotr",
            "bvudiv", "bvurem", "bvsdiv", "bvsrem",
            "bvult", "bvule", "bvugt", "bvuge",
            "bvslt", "bvsle", "bvsgt", "bvsge",
            "extract", "bvconcat", "zext", "sext",
            "toUInt", "toSInt");

    /**
     * Canonical explicit-IR call names for Boolean-returning bitvector
     * comparisons.
     */
    public static final Set<String> ComparisonCalls = Set.of(
            "bvult", "bvule", "bvugt", "bvuge",
            "bvslt", "bvsle", "bvsgt", "bvsge");

    /**
     * @return whether {@code name} is a canonical Boolean-returning bitvector
     * comparison call in explicit IR
     */
    public static boolean isComparisonCall(String name) {
        return ComparisonCalls.contains(name);
    }

    /**
     * Built-in function names recognized in full Clafer syntax when immediately
     * followed by {@code (}. Includes both concise user aliases (e.g.
     * {@code udiv}, {@code slt}, {@code lshr}) and canonical explicit-IR names
     * (e.g. {@code bvudiv}, {@code bvslt}, {@code bvlshr}), plus {@code bv<N>}.
     */
    private static final Set<String> SyntaxCalls = Set.of(
            "bvnot", "bvand", "bvor", "bvxor",
            "shl", "lshr", "ashr", "bvshl", "bvlshr", "bvashr",
            "rotl", "rotr",
            "udiv", "urem", "sdiv", "srem", "bvudiv", "bvurem", "bvsdiv", "bvsrem",
            "ult", "ule", "ugt", "uge", "bvult", "bvule", "bvugt", "bvuge",
            "slt", "sle", "sgt", "sge", "bvslt", "bvsle", "bvsgt", "bvsge",
            "extract", "bvconcat", "zext", "sext",
            "toUInt", "toSInt");

    private BitVec() {
    }

    /**
     * Parses a bitvector primitive type name of the form {@code bv<N>} where
     * {@code N} is a decimal positive integer with no leading zeros and
     * {@code 1 <= N <= MAX_WIDTH}.
     */
    public static OptionalInt parseWidth(String name) {
        if (name == null || name.length() < 3 || name.charAt(0) != 'b' || name.charAt(1) != 'v') {
            return OptionalInt.empty();
        }
        if (name.charAt(2) == '0') {
            return OptionalInt.empty();
        }
        int width = 0;
        for (int i = 2; i < name.length(); i++) {
            char c = name.charAt(i);
            if (c < '0' || c > '9') {
                return OptionalInt.empty();
            }
            width = width * 10 + (c - '0');
            if (width > MAX_WIDTH) {
                return OptionalInt.empty();
            }
        }
        return width >= 1 ? OptionalInt.of(width) : OptionalInt.empty();
    }

    /**
     * @return whether {@code name} is a valid bitvector primitive type name
     * ({@code bv1}, {@code bv8}, {@code bv16}, {@code bv32}, {@code bv64}, ...)
     */
    public static boolean isTypeName(String name) {
        return parseWidth(name).isPresent();
    }

    /**
     * @return the canonical type name {@code bv<width>}
     */
    public static String typeName(int width) {
        if (width < 1 || width > MAX_WIDTH) {
            throw new IllegalArgumentException("Invalid bitvector width: " + width);
        }
        return "bv" + width;
    }

    /**
     * @return whether {@code name} is a built-in bitvector function name in
     * full Clafer syntax (recognized only when followed by {@code (})
     */
    public static boolean isSyntaxCall(String name) {
        return SyntaxCalls.contains(name) || isTypeName(name);
    }

    /**
     * @return whether {@code name} is a bitvector call name in explicit IR
     */
    public static boolean isIrCall(String name) {
        return IrCalls.contains(name) || isTypeName(name);
    }

    /**
     * Maps a full-syntax bitvector function alias to its canonical explicit-IR
     * call name.
     */
    public static String canonicalCall(String name) {
        return switch (name) {
            case "shl" -> "bvshl";
            case "lshr" -> "bvlshr";
            case "ashr" -> "bvashr";
            case "udiv" -> "bvudiv";
            case "urem" -> "bvurem";
            case "sdiv" -> "bvsdiv";
            case "srem" -> "bvsrem";
            case "ult" -> "bvult";
            case "ule" -> "bvule";
            case "ugt" -> "bvugt";
            case "uge" -> "bvuge";
            case "slt" -> "bvslt";
            case "sle" -> "bvsle";
            case "sgt" -> "bvsgt";
            case "sge" -> "bvsge";
            default -> name;
        };
    }

    /**
     * Parses a decimal, hexadecimal ({@code 0x}/{@code 0X}), or binary
     * ({@code 0b}/{@code 0B}) integer literal with optional leading {@code -}
     * and optional {@code _} digit separators.
     */
    public static BigInteger parseIntegerLiteral(String text) {
        String s = text.replace("_", "");
        boolean negative = false;
        if (s.startsWith("-")) {
            negative = true;
            s = s.substring(1);
        }
        BigInteger magnitude;
        if (s.startsWith("0x") || s.startsWith("0X")) {
            magnitude = new BigInteger(s.substring(2), 16);
        } else if (s.startsWith("0b") || s.startsWith("0B")) {
            magnitude = new BigInteger(s.substring(2), 2);
        } else {
            magnitude = new BigInteger(s, 10);
        }
        return negative ? magnitude.negate() : magnitude;
    }

    /**
     * Checks whether {@code value} fits in an {@code N}-bit bitvector either as
     * an unsigned value {@code [0, 2^N - 1]} or as a signed two's-complement
     * negative value {@code [-2^(N-1), -1]}.
     */
    public static boolean fits(BigInteger value, int width) {
        BigInteger maxUnsigned = BigInteger.ONE.shiftLeft(width).subtract(BigInteger.ONE);
        BigInteger minSigned = BigInteger.ONE.shiftLeft(width - 1).negate();
        return value.compareTo(minSigned) >= 0 && value.compareTo(maxUnsigned) <= 0;
    }

    /**
     * Normalizes an integer value into the unsigned bitvector range
     * {@code [0, 2^width - 1]} using two's-complement modulo {@code 2^width}.
     */
    public static BigInteger normalizeUnsigned(BigInteger value, int width) {
        BigInteger modulus = BigInteger.ONE.shiftLeft(width);
        return value.mod(modulus);
    }

    /**
     * Formats an unsigned bitvector value as zero-padded lowercase hexadecimal
     * with a {@code 0x} prefix, e.g., {@code 0x0a} for {@code bv8} and
     * {@code 0x00000000499602d2} for {@code bv64}.
     */
    public static String formatHex(BigInteger value, int width) {
        BigInteger normalized = normalizeUnsigned(value, width);
        int hexDigits = (width + 3) / 4;
        String raw = normalized.toString(16);
        if (raw.length() >= hexDigits) {
            return "0x" + raw;
        }
        return "0x" + "0".repeat(hexDigits - raw.length()) + raw;
    }
}
