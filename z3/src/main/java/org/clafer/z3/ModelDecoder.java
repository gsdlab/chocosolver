package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigDecimal;
import java.util.*;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.z3.SlotAllocator.Slot;

/** Copies every result out of the native context, including exact algebraic values. */
final class ModelDecoder {
    private final Context ctx;
    private final SlotAllocator slots;
    private final NumericEncoding numbers;

    ModelDecoder(Context ctx, SlotAllocator slots, NumericEncoding numbers) {
        this.ctx = ctx; this.slots = slots; this.numbers = numbers;
    }

    ClaferModel decode(Model model) { return new ClaferModel(children(model, slots.root)); }

    private List<Clafer> children(Model model, Slot parent) {
        List<Clafer> out = new ArrayList<>();
        for (Slot s : slots.childrenOf(parent)) if (model.eval(s.alive(), true).isTrue())
            out.add(new Clafer(id(s), s.declaration().name().text(), value(model, s), children(model, s)));
        return out;
    }

    private Id id(Slot s) { return new Id(s.declaration().name().text(), s.id()); }

    private Value value(Model model, Slot s) {
        if (s.reference() == null) return null;
        Expr<?> value = model.eval(s.reference(), true);
        return value(model, s.kind(), s.bitWidth(), value);
    }

    Value value(Model model, SlotAllocator.Kind kind, Expr<?> expression) {
        return value(model, kind, expression instanceof BitVecExpr bv ? bv.getSortSize() : 0, expression);
    }

    Value value(Model model, SlotAllocator.Kind kind, int bitWidth, Expr<?> expression) {
        Expr<?> value = model.eval(expression, true);
        return switch (kind) {
            case INTEGER -> new BigIntValue(((IntNum) value).getBigInteger());
            case DECIMAL -> new DecimalValue(new BigDecimal(((IntNum) value).getBigInteger(), numbers.digits));
            case REAL -> {
                if (value instanceof RatNum rational)
                    yield new RationalValue(rational.getBigIntNumerator(), rational.getBigIntDenominator());
                if (value instanceof AlgebraicNum) yield new AlgebraicValue(value.toString());
                throw new IllegalStateException("Expected an exact real numeral: " + value);
            }
            case DOUBLE -> {
                FPNum fp = (FPNum) value;
                if (fp.isNaN()) yield new DoubleValue(Double.NaN);
                BitVecNum bits = (BitVecNum) model.eval(ctx.mkFPToIEEEBV(fp), true);
                yield new DoubleValue(Double.longBitsToDouble(bits.getBigInteger().longValue()));
            }
            case STRING -> new StringValue(string(value));
            case BITVEC -> {
                BitVecNum bv = (BitVecNum) value;
                int width = bitWidth > 0 ? bitWidth : bv.getSortSize();
                yield new BitVecValue(width, bv.getBigInteger());
            }
            case OBJECT -> {
                int target = ((IntNum) value).getInt();
                yield new AliasValue(id(slots.slots.get(target - 1)));
            }
            case BOOLEAN -> throw new IllegalStateException();
        };
    }

    private String string(Expr<?> value) {
        // getString() uses Z3 escape sequences for some characters. Decode actual character codes instead.
        long ast = Z3Object.arrayToNative(new Z3Object[]{value})[0];
        int length = Native.getStringLength(ctx.nCtx(), ast);
        int[] codes = new int[length];
        Native.getStringContents(ctx.nCtx(), ast, length, codes);
        StringBuilder out = new StringBuilder();
        for (int code : codes) out.appendCodePoint(code);
        return out.toString();
    }

    BoolExpr assignment(Model model) {
        List<BoolExpr> assignments = new ArrayList<>();
        for (Slot s : slots.slots) {
            boolean alive = model.eval(s.alive(), true).isTrue();
            assignments.add(alive ? s.alive() : ctx.mkNot(s.alive()));
            // An absent reference is not observable; its arbitrary completion must never create duplicates.
            if (alive && s.reference() != null) assignments.add(ctx.mkEq(s.reference(), model.eval(s.reference(), true)));
        }
        return ctx.mkAnd(assignments.toArray(BoolExpr[]::new));
    }
}
