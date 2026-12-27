package org.clafer.ig;

import java.util.ArrayList;
import java.util.List;
import java.math.BigInteger;
import java.math.BigDecimal;
import java.util.Objects;

/**
 * An instance of a model, as claferIG's {@code ClaferModel.hs} has it: its
 * top-level clafers, each with its children. A state of a trace is one too.
 *
 * @param topLevel the top-level clafers
 */
public record ClaferModel(List<Clafer> topLevel) {

    public ClaferModel {
        topLevel = List.copyOf(topLevel);
    }

    /**
     * The tuple of name and ordinal is globally unique.
     */
    public record Id(String name, int ordinal) implements Comparable<Id> {

        @Override
        public int compareTo(Id o) {
            int c = name.compareTo(o.name);
            return c != 0 ? c : Integer.compare(ordinal, o.ordinal);
        }
    }

    /**
     * The value of a clafer: a clafer it refers to, an integer or a string.
     */
    public sealed interface Value {
    }

    public record AliasValue(Id alias) implements Value {
    }

    public record IntValue(int value) implements Value {
    }

    public record BigIntValue(BigInteger value) implements Value {
        public BigIntValue { Objects.requireNonNull(value); }
    }

    public record DecimalValue(BigDecimal value) implements Value {
        public DecimalValue { value = Objects.requireNonNull(value).stripTrailingZeros(); }

        public String text() {
            String text = value.toPlainString();
            return text.contains(".") ? text : text + ".0";
        }
    }

    /** Exact reals are retained without a dependency on a particular solver. */
    public sealed interface RealValue extends Value {
        String exact();

        /**
         * The value as the instances show it: as a decimal, as the other backends show their
         * decimals (e.g., {@code 9.8}, {@code 250.0}), when it has a finite decimal expansion,
         * otherwise exact. JSON keeps it exact.
         */
        default String text() {
            return exact();
        }
    }

    public record RationalValue(BigInteger numerator, BigInteger denominator) implements RealValue {
        public RationalValue {
            Objects.requireNonNull(numerator);
            Objects.requireNonNull(denominator);
            if (denominator.signum() == 0) throw new IllegalArgumentException("Zero denominator");
            BigInteger gcd = numerator.gcd(denominator);
            if (denominator.signum() < 0) gcd = gcd.negate();
            numerator = numerator.divide(gcd);
            denominator = denominator.divide(gcd);
        }

        @Override public String exact() {
            return denominator.equals(BigInteger.ONE) ? numerator.toString() : numerator + "/" + denominator;
        }

        /** A decimal when the denominator has no prime factors other than 2 and 5, otherwise n/d. */
        @Override public String text() {
            BigInteger rest = denominator;
            for (BigInteger p : List.of(BigInteger.TWO, BigInteger.valueOf(5)))
                while (rest.mod(p).signum() == 0) rest = rest.divide(p);
            if (!rest.equals(BigInteger.ONE)) return exact();
            // exact: the quotient terminates
            return new DecimalValue(new BigDecimal(numerator).divide(new BigDecimal(denominator))).text();
        }
    }

    /** An exact SMT-LIB root-object expression, never a decimal approximation. */
    public record AlgebraicValue(String exact) implements RealValue {
        public AlgebraicValue { Objects.requireNonNull(exact); }
    }

    public record DoubleValue(double value) implements Value {
    }

    public record StringValue(String value) implements Value {
    }

    /**
     * A fixed-width bitvector value, normalized to unsigned {@code [0, 2^width - 1]}.
     */
    public record BitVecValue(int width, BigInteger value) implements Value {
        public BitVecValue {
            if (width < 1 || width > org.clafer.frontend.BitVec.MAX_WIDTH) {
                throw new IllegalArgumentException("Invalid bitvector width: " + width);
            }
            value = org.clafer.frontend.BitVec.normalizeUnsigned(Objects.requireNonNull(value), width);
        }

        public String hex() {
            return org.clafer.frontend.BitVec.formatHex(value, width);
        }
    }

    /**
     * An instance of a clafer: its name, the UID of its clafer, its value
     * (or null) and its children.
     */
    public record Clafer(Id id, String uid, Value value, List<Clafer> children,
            String localName, String annotation, Id identity) {

        public Clafer(Id id, String uid, Value value, List<Clafer> children) {
            this(id, uid, value, children, null, "", id);
        }

        public Clafer {
            children = List.copyOf(children);
        }

        public String name() {
            return id.name();
        }
    }

    /**
     * All the clafers, each before its children.
     */
    public List<Clafer> traverse() {
        List<Clafer> out = new ArrayList<>();
        topLevel.forEach(c -> traverse(c, out));
        return out;
    }

    private static void traverse(Clafer c, List<Clafer> out) {
        out.add(c);
        c.children().forEach(x -> traverse(x, out));
    }

    /**
     * The text of the instance: each clafer on a line, indented by its depth.
     */
    @Override
    public String toString() {
        StringBuilder sb = new StringBuilder();
        topLevel.forEach(c -> show(c, "", sb));
        return sb.toString();
    }

    /**
     * The text of a clafer and its children, as {@code show} gives it.
     */
    public static String show(Clafer c) {
        StringBuilder sb = new StringBuilder();
        show(c, "", sb);
        return sb.toString();
    }

    private static void show(Clafer c, String indent, StringBuilder sb) {
        sb.append(indent).append(c.localName() == null ? c.name() : c.localName()).append(c.annotation());
        if (c.value() != null) {
            sb.append(showValue(c.value()));
        }
        sb.append('\n');
        c.children().forEach(x -> show(x, indent + "  ", sb));
    }

    static String showValue(Value v) {
        return switch (v) {
            case AliasValue a -> " -> " + a.alias().name();
            case IntValue i -> " -> " + i.value();
            case BigIntValue i -> " -> " + i.value();
            case DecimalValue d -> " -> " + d.text();
            case RealValue r -> " -> " + r.text();
            case DoubleValue d -> " -> " + d.value();
            case StringValue s -> " -> " + s.value();
            case BitVecValue bv -> " -> " + bv.hex();
        };
    }
}
