package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import org.clafer.frontend.BitVec;
import org.clafer.frontend.Ir.BinaryOp;
import org.clafer.frontend.SourceSpan;
import static org.clafer.z3.SlotAllocator.Kind.*;
import org.clafer.z3.SlotAllocator.Kind;

/** Mathematical integers, fixed-point decimals, exact reals, binary64 and fixed-width bitvectors. */
@SuppressWarnings({"rawtypes", "unchecked"})
final class NumericEncoding {
    record Scalar(Kind kind, int bitWidth, Expr<?> value, BoolExpr defined) {
        Scalar(Kind kind, Expr<?> value, BoolExpr defined) {
            this(kind, value instanceof BitVecExpr bv ? bv.getSortSize() : 0, value, defined);
        }
    }
    final Context ctx;
    final int digits;
    final BigInteger scale;

    NumericEncoding(Context ctx, long digits) {
        this.ctx = ctx;
        this.digits = Math.toIntExact(digits);
        if (digits < 0) throw new IllegalArgumentException("Negative decimal scale");
        scale = BigInteger.TEN.pow(this.digits);
    }

    Scalar scalar(Kind kind, Expr<?> value) { return new Scalar(kind, value, ctx.mkTrue()); }
    Scalar scalar(Kind kind, int bitWidth, Expr<?> value) { return new Scalar(kind, bitWidth, value, ctx.mkTrue()); }

    Kind common(Kind a, Kind b) {
        if (a == b) return a;
        if (a == OBJECT || b == OBJECT || a == STRING || b == STRING || a == BOOLEAN || b == BOOLEAN
                || a == BITVEC || b == BITVEC)
            throw new IllegalArgumentException("Incompatible operand types: " + a + " and " + b);
        // a decimal and a double have only real in common, as the type checker has it
        if (a == REAL || b == REAL || (a == DECIMAL || b == DECIMAL) && (a == DOUBLE || b == DOUBLE)) return REAL;
        if (a == DOUBLE || b == DOUBLE) return DOUBLE;
        return DECIMAL;
    }

    Scalar convert(Scalar a, Kind target) {
        return convert(a, target, a.bitWidth());
    }

    Scalar convert(Scalar a, Kind target, int targetWidth) {
        if (a.kind() == target && (target != BITVEC || targetWidth == 0 || a.bitWidth() == targetWidth)) return a;
        if (target == BITVEC || a.kind() == BITVEC)
            throw new IllegalArgumentException("Cannot implicitly convert between " + a.kind()
                    + (a.kind() == BITVEC ? "(" + a.bitWidth() + ")" : "") + " and " + target
                    + (target == BITVEC ? "(" + targetWidth + ")" : ""));
        Expr<?> v = a.value();
        BoolExpr defined = a.defined();
        if (target == DECIMAL && a.kind() == INTEGER) v = ctx.mkMul((IntExpr) v, ctx.mkInt(scale.toString()));
        else if (target == REAL) {
            v = switch (a.kind()) {
                case INTEGER -> ctx.mkInt2Real((IntExpr) v);
                case DECIMAL -> ctx.mkDiv(ctx.mkInt2Real((IntExpr) v), ctx.mkReal(scale.toString()));
                case DOUBLE -> {
                    defined = ctx.mkAnd(defined, ctx.mkNot(ctx.mkFPIsNaN((FPExpr) v)),
                            ctx.mkNot(ctx.mkFPIsInfinite((FPExpr) v)));
                    yield ctx.mkFPToReal((FPExpr) v);
                }
                default -> throw new IllegalArgumentException("Cannot convert " + a.kind() + " to real");
            };
        } else if (target == DOUBLE && a.kind() == INTEGER) {
            v = ctx.mkFPToFP(ctx.mkFPRNE(), ctx.mkInt2Real((IntExpr) v), ctx.mkFPSort64());
        } else throw new IllegalArgumentException("Cannot convert " + a.kind() + " to " + target);
        return new Scalar(target, 0, v, defined);
    }

    Expr<?> zero(Kind kind) { return zero(kind, 0); }

    Expr<?> zero(Kind kind, int bitWidth) {
        return switch (kind) {
            case DOUBLE -> ctx.mkFPZero(ctx.mkFPSort64(), false);
            case REAL -> ctx.mkReal(0);
            case STRING -> ctx.mkString("");
            case BITVEC -> ctx.mkBV(0, bitWidth);
            default -> ctx.mkInt(0);
        };
    }

    Expr<?> negate(Expr<?> value) {
        if (value instanceof BitVecExpr bv) return ctx.mkBVNeg(bv);
        return value instanceof FPExpr fp ? ctx.mkFPNeg(fp) : ctx.mkUnaryMinus((ArithExpr) value);
    }

    BoolExpr equal(Expr<?> a, Expr<?> b) {
        return a instanceof FPExpr fp ? ctx.mkFPEq(fp, (FPExpr) b) : ctx.mkEq(a, b);
    }

    BoolExpr compare(BinaryOp op, Expr<?> a, Expr<?> b) {
        if (a instanceof BitVecExpr x) {
            BitVecExpr y = (BitVecExpr) b;
            return switch (op) {
                case LT -> ctx.mkBVULT(x, y);
                case LE -> ctx.mkBVULE(x, y);
                case GT -> ctx.mkBVUGT(x, y);
                case GE -> ctx.mkBVUGE(x, y);
                default -> throw new IllegalArgumentException("Not an ordering: " + op);
            };
        }
        if (a instanceof FPExpr x) {
            FPExpr y = (FPExpr) b;
            return switch (op) {
                case LT -> ctx.mkFPLt(x, y);
                case LE -> ctx.mkFPLEq(x, y);
                case GT -> ctx.mkFPGt(x, y);
                case GE -> ctx.mkFPGEq(x, y);
                default -> throw new IllegalArgumentException("Not an ordering: " + op);
            };
        }
        ArithExpr x = (ArithExpr) a, y = (ArithExpr) b;
        return switch (op) {
            case LT -> ctx.mkLt(x, y);
            case LE -> ctx.mkLe(x, y);
            case GT -> ctx.mkGt(x, y);
            case GE -> ctx.mkGe(x, y);
            default -> throw new IllegalArgumentException("Not an ordering: " + op);
        };
    }

    Scalar binary(BinaryOp op, Scalar left, Scalar right) {
        Kind kind = common(left.kind(), right.kind());
        if (kind == BITVEC) {
            int width = requireSameBitWidth(left, right);
            BitVecExpr x = (BitVecExpr) left.value(), y = (BitVecExpr) right.value();
            BoolExpr domain = and2(left.defined(), right.defined());
            if (op == BinaryOp.DIV || op == BinaryOp.MOD)
                domain = and2(domain, nonzeroDivisor(y, width));
            BitVecExpr value = switch (op) {
                case ADD -> ctx.mkBVAdd(x, y);
                case SUB -> ctx.mkBVSub(x, y);
                case MUL -> ctx.mkBVMul(x, y);
                case DIV -> ctx.mkBVUDiv(x, y);
                case MOD -> ctx.mkBVURem(x, y);
                default -> throw new IllegalArgumentException("Not bitvector arithmetic: " + op);
            };
            return new Scalar(BITVEC, width, value, domain);
        }
        Scalar a = convert(left, kind), b = convert(right, kind);
        BoolExpr domain = ctx.mkAnd(a.defined(), b.defined());
        if (kind == DOUBLE) {
            FPExpr x = (FPExpr) a.value(), y = (FPExpr) b.value();
            Expr<?> value = switch (op) {
                case ADD -> ctx.mkFPAdd(ctx.mkFPRNE(), x, y);
                case SUB -> ctx.mkFPSub(ctx.mkFPRNE(), x, y);
                case MUL -> ctx.mkFPMul(ctx.mkFPRNE(), x, y);
                case DIV -> ctx.mkFPDiv(ctx.mkFPRNE(), x, y);
                case MOD -> ctx.mkFPRem(x, y);
                default -> throw new IllegalArgumentException("Not binary64 arithmetic: " + op);
            };
            return new Scalar(kind, value, domain);
        }
        ArithExpr x = (ArithExpr) a.value(), y = (ArithExpr) b.value();
        if (op == BinaryOp.DIV || op == BinaryOp.DECIMAL_DIV || op == BinaryOp.MOD)
            domain = ctx.mkAnd(domain, ctx.mkNot(ctx.mkEq(y, zero(kind))));
        Expr<?> value = switch (op) {
            case ADD -> ctx.mkAdd(x, y);
            case SUB -> ctx.mkSub(x, y);
            case MUL, DECIMAL_MUL -> kind == DECIMAL
                    ? rounded((IntExpr) ctx.mkMul(x, y), ctx.mkInt(scale.toString())) : ctx.mkMul(x, y);
            case DIV, DECIMAL_DIV -> switch (kind) {
                case INTEGER -> truncated((IntExpr) x, (IntExpr) y);
                case DECIMAL -> rounded((IntExpr) ctx.mkMul(x, ctx.mkInt(scale.toString())), (IntExpr) y);
                case REAL -> ctx.mkDiv(x, y);
                default -> throw new IllegalArgumentException("Not numeric: " + kind);
            };
            case MOD -> {
                if (kind == REAL) throw new IllegalArgumentException("Remainder is not defined on real values");
                yield ctx.mkSub(x, ctx.mkMul(y, truncated((IntExpr) x, (IntExpr) y)));
            }
            default -> throw new IllegalArgumentException("Not arithmetic: " + op);
        };
        return new Scalar(kind, value, domain);
    }

    Scalar bvFromInt(int width, Scalar a) {
        if (a.kind() == BITVEC) {
            if (a.bitWidth() != width) throw new IllegalArgumentException("Bitvector width mismatch: " + a.bitWidth() + " vs " + width);
            return a;
        }
        if (a.kind() != INTEGER) throw new IllegalArgumentException("Cannot convert " + a.kind() + " to " + BitVec.typeName(width));
        BitVecExpr value = a.value() instanceof IntNum n
                ? ctx.mkBV(BitVec.normalizeUnsigned(n.getBigInteger(), width).toString(), width)
                : ctx.mkInt2BV(width, (IntExpr) a.value());
        return new Scalar(BITVEC, width, value, a.defined());
    }

    Scalar bvUnary(String fn, Scalar a) {
        if (a.kind() != BITVEC) throw new IllegalArgumentException(fn + " requires a bitvector");
        BitVecExpr x = (BitVecExpr) a.value();
        return switch (fn) {
            case "bvnot" -> new Scalar(BITVEC, a.bitWidth(), ctx.mkBVNot(x), a.defined());
            case "toUInt" -> new Scalar(INTEGER, 0, ctx.mkBV2Int(x, false), a.defined());
            case "toSInt" -> new Scalar(INTEGER, 0, ctx.mkBV2Int(x, true), a.defined());
            default -> throw new IllegalArgumentException("Unknown unary bitvector op: " + fn);
        };
    }

    Scalar bvBinary(String fn, Scalar left, Scalar right) {
        int width = requireSameBitWidth(left, right);
        BitVecExpr x = (BitVecExpr) left.value(), y = (BitVecExpr) right.value();
        BoolExpr domain = and2(left.defined(), right.defined());
        if (fn.equals("bvudiv") || fn.equals("bvurem") || fn.equals("bvsdiv") || fn.equals("bvsrem")) {
            domain = and2(domain, nonzeroDivisor(y, width));
        }
        BitVecExpr value = switch (fn) {
            case "bvand" -> ctx.mkBVAND(x, y);
            case "bvor" -> ctx.mkBVOR(x, y);
            case "bvxor" -> ctx.mkBVXOR(x, y);
            case "bvshl" -> ctx.mkBVSHL(x, y);
            case "bvlshr" -> ctx.mkBVLSHR(x, y);
            case "bvashr" -> ctx.mkBVASHR(x, y);
            case "rotl" -> y instanceof BitVecNum n
                    ? ctx.mkBVRotateLeft(n.getBigInteger().mod(BigInteger.valueOf(width)).intValueExact(), x)
                    : ctx.mkBVRotateLeft(x, y);
            case "rotr" -> y instanceof BitVecNum n
                    ? ctx.mkBVRotateRight(n.getBigInteger().mod(BigInteger.valueOf(width)).intValueExact(), x)
                    : ctx.mkBVRotateRight(x, y);
            case "bvudiv" -> ctx.mkBVUDiv(x, y);
            case "bvurem" -> ctx.mkBVURem(x, y);
            case "bvsdiv" -> ctx.mkBVSDiv(x, y);
            case "bvsrem" -> ctx.mkBVSRem(x, y);
            default -> throw new IllegalArgumentException("Unknown binary bitvector op: " + fn);
        };
        return new Scalar(BITVEC, width, value, domain);
    }

    BoolExpr bvCompare(String fn, Scalar left, Scalar right) {
        requireSameBitWidth(left, right);
        BitVecExpr x = (BitVecExpr) left.value(), y = (BitVecExpr) right.value();
        return switch (fn) {
            case "bvult" -> ctx.mkBVULT(x, y);
            case "bvule" -> ctx.mkBVULE(x, y);
            case "bvugt" -> ctx.mkBVUGT(x, y);
            case "bvuge" -> ctx.mkBVUGE(x, y);
            case "bvslt" -> ctx.mkBVSLT(x, y);
            case "bvsle" -> ctx.mkBVSLE(x, y);
            case "bvsgt" -> ctx.mkBVSGT(x, y);
            case "bvsge" -> ctx.mkBVSGE(x, y);
            default -> throw new IllegalArgumentException("Unknown bitvector comparison: " + fn);
        };
    }

    Scalar bvExtract(Scalar src, int hi, int lo) {
        if (src.kind() != BITVEC) throw new IllegalArgumentException("extract requires a bitvector");
        if (lo < 0 || hi < lo || hi >= src.bitWidth())
            throw new IllegalArgumentException("extract range [" + hi + ".." + lo + "] out of bounds for bv" + src.bitWidth());
        return new Scalar(BITVEC, hi - lo + 1, ctx.mkExtract(hi, lo, (BitVecExpr) src.value()), src.defined());
    }

    Scalar bvExtend(Scalar src, long targetWidth, boolean signed, SourceSpan span) {
        if (src.kind() != BITVEC) throw new IllegalArgumentException((signed ? "sext" : "zext") + " requires a bitvector");
        if (targetWidth > BitVec.MAX_WIDTH)
            throw new UnsupportedModel(span, "bitvector width " + targetWidth + " exceeding maximum " + BitVec.MAX_WIDTH);
        if (targetWidth < src.bitWidth())
            throw new IllegalArgumentException("Extension target width " + targetWidth + " < " + src.bitWidth());
        int w = (int) targetWidth;
        int delta = w - src.bitWidth();
        if (delta == 0) return src;
        BitVecExpr x = (BitVecExpr) src.value();
        return new Scalar(BITVEC, w, signed ? ctx.mkSignExt(delta, x) : ctx.mkZeroExt(delta, x), src.defined());
    }

    Scalar bvConcat(Scalar left, Scalar right, SourceSpan span) {
        if (left.kind() != BITVEC || right.kind() != BITVEC)
            throw new IllegalArgumentException("bvconcat requires bitvector operands");
        long totalWidth = (long) left.bitWidth() + right.bitWidth();
        if (totalWidth > BitVec.MAX_WIDTH)
            throw new UnsupportedModel(span, "bvconcat result width " + totalWidth + " exceeding maximum " + BitVec.MAX_WIDTH);
        return new Scalar(BITVEC, (int) totalWidth,
                ctx.mkConcat((BitVecExpr) left.value(), (BitVecExpr) right.value()),
                and2(left.defined(), right.defined()));
    }

    private BoolExpr nonzeroDivisor(BitVecExpr divisor, int width) {
        if (divisor instanceof BitVecNum n) {
            return n.getBigInteger().signum() != 0 ? ctx.mkTrue() : ctx.mkFalse();
        }
        return ctx.mkNot(ctx.mkEq(divisor, ctx.mkBV(0, width)));
    }

    private int requireSameBitWidth(Scalar left, Scalar right) {
        if (left.kind() != BITVEC || right.kind() != BITVEC)
            throw new IllegalArgumentException("Expected bitvector operands, got " + left.kind() + " and " + right.kind());
        if (left.bitWidth() != right.bitWidth())
            throw new IllegalArgumentException("Bitvector width mismatch: bv" + left.bitWidth() + " vs bv" + right.bitWidth());
        return left.bitWidth();
    }

    private BoolExpr and2(BoolExpr a, BoolExpr b) {
        if (a.isFalse() || b.isFalse()) return ctx.mkFalse();
        if (a.isTrue()) return b;
        if (b.isTrue()) return a;
        return ctx.mkAnd(a, b);
    }

    private IntExpr abs(IntExpr x) {
        if (x instanceof IntNum n) {
            BigInteger v = n.getBigInteger();
            return v.signum() < 0 ? ctx.mkInt(v.negate().toString()) : n;
        }
        return (IntExpr) ctx.mkITE(ctx.mkLt(x, ctx.mkInt(0)), ctx.mkUnaryMinus(x), x);
    }

    private IntExpr signed(IntExpr magnitude, IntExpr numerator, IntExpr denominator) {
        return (IntExpr) ctx.mkITE(ctx.mkXor(ctx.mkLt(numerator, ctx.mkInt(0)),
                ctx.mkLt(denominator, ctx.mkInt(0))), ctx.mkUnaryMinus(magnitude), magnitude);
    }

    private IntExpr truncated(IntExpr numerator, IntExpr denominator) {
        return signed((IntExpr) ctx.mkDiv(abs(numerator), abs(denominator)), numerator, denominator);
    }

    private IntExpr rounded(IntExpr numerator, IntExpr denominator) {
        IntExpr n = (IntExpr) ctx.mkAdd(ctx.mkMul(ctx.mkInt(2), abs(numerator)), abs(denominator));
        IntExpr d = (IntExpr) ctx.mkMul(ctx.mkInt(2), abs(denominator));
        return signed((IntExpr) ctx.mkDiv(n, d), numerator, denominator);
    }
}
