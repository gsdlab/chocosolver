package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import org.clafer.frontend.Ir.BinaryOp;
import static org.clafer.z3.SlotAllocator.Kind.*;
import org.clafer.z3.SlotAllocator.Kind;

/** Mathematical integers, fixed-point decimals, exact reals and binary64. */
@SuppressWarnings({"rawtypes", "unchecked"})
final class NumericEncoding {
    record Scalar(Kind kind, Expr<?> value, BoolExpr defined) {}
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

    Kind common(Kind a, Kind b) {
        if (a == b) return a;
        if (a == OBJECT || b == OBJECT || a == STRING || b == STRING || a == BOOLEAN || b == BOOLEAN)
            throw new IllegalArgumentException("Incompatible operand types: " + a + " and " + b);
        // a decimal and a double have only real in common, as the type checker has it
        if (a == REAL || b == REAL || (a == DECIMAL || b == DECIMAL) && (a == DOUBLE || b == DOUBLE)) return REAL;
        if (a == DOUBLE || b == DOUBLE) return DOUBLE;
        return DECIMAL;
    }

    Scalar convert(Scalar a, Kind target) {
        if (a.kind() == target) return a;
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
        return new Scalar(target, v, defined);
    }

    Expr<?> zero(Kind kind) {
        return switch (kind) {
            case DOUBLE -> ctx.mkFPZero(ctx.mkFPSort64(), false);
            case REAL -> ctx.mkReal(0);
            case STRING -> ctx.mkString("");
            default -> ctx.mkInt(0);
        };
    }

    Expr<?> negate(Expr<?> value) {
        return value instanceof FPExpr fp ? ctx.mkFPNeg(fp) : ctx.mkUnaryMinus((ArithExpr) value);
    }

    BoolExpr equal(Expr<?> a, Expr<?> b) {
        return a instanceof FPExpr fp ? ctx.mkFPEq(fp, (FPExpr) b) : ctx.mkEq(a, b);
    }

    BoolExpr compare(BinaryOp op, Expr<?> a, Expr<?> b) {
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
