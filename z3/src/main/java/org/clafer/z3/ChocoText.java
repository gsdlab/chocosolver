package org.clafer.z3;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.ig.JsonGenerator;

/**
 * The text of a Z3 instance as Choco prints it ({@code Utils.printClafer}), for {@code --moo}, whose
 * readers (ClaferMooVisualizer) parse Choco's text: each instance is named by the UID of its clafer and,
 * after the first one, by {@code $n}, its number among the instances of that clafer from 0; it has
 * {@code : Super} when its clafer has a super clafer, and {@code -> type = value} when it has a value,
 * e.g. {@code Bike__weight -> real = 11.0}. The type is {@code int}, {@code decimal}, {@code real},
 * {@code double}, {@code string} or the UID of the clafer it refers to.
 *
 * <p>Numbers are never in scientific notation. A decimal, and a real with a finite decimal expansion,
 * has at least one fractional digit (e.g. {@code 250.0}, {@code 19.99}). Any other real is exact: a
 * fraction {@code n/d} (e.g. {@code 1/3}) or an SMT-LIB {@code (root-obj ...)} for an irrational one.
 */
final class ChocoText {
    private ChocoText() {}

    static String print(ClaferModel raw, Map<String, JsonGenerator.Info> infos) {
        Map<Id, Integer> numbers = new HashMap<>();
        Map<String, Integer> counts = new HashMap<>();
        raw.traverse().forEach(c -> number(c.id(), numbers, counts));
        StringBuilder out = new StringBuilder();
        for (Clafer c : raw.topLevel()) print(c, "", infos, numbers, counts, out);
        return out.toString();
    }

    // the instances of a clafer by its UID, numbered from 0 in their order in the instance
    private static int number(Id id, Map<Id, Integer> numbers, Map<String, Integer> counts) {
        return numbers.computeIfAbsent(id, i -> counts.merge(i.name(), 1, Integer::sum) - 1);
    }

    private static void print(Clafer c, String indent, Map<String, JsonGenerator.Info> infos,
            Map<Id, Integer> numbers, Map<String, Integer> counts, StringBuilder out) {
        out.append(indent).append(c.uid()).append(suffix(number(c.id(), numbers, counts)));
        JsonGenerator.Info info = infos.get(c.uid());
        if (info != null && info.superUid() != null && !isClafer(info.superUid()))
            out.append(" : ").append(info.superUid());
        if (c.value() != null) {
            out.append(" -> ").append(type(c, infos)).append(" = ");
            if (c.value() instanceof AliasValue a)
                out.append(a.alias().name()).append(suffix(number(a.alias(), numbers, counts)));
            else out.append(value(c.value()));
        }
        out.append(" \n");
        for (Clafer child : c.children()) print(child, indent + "  ", infos, numbers, counts, out);
    }

    private static boolean isClafer(String uid) {
        return uid.equals("clafer") || uid.equals("#clafer#");
    }

    private static String suffix(int number) {
        return number == 0 ? "" : "$" + number;
    }

    private static String type(Clafer c, Map<String, JsonGenerator.Info> infos) {
        return switch (c.value()) {
            case IntValue i -> "int";
            case BigIntValue i -> "int";
            case DecimalValue d -> "decimal";
            case RealValue r -> "real";
            case DoubleValue d -> "double";
            case StringValue s -> "string";
            case AliasValue a -> {
                // the clafer's own reference or the one it inherits, as Choco's getInheritedRef
                for (String uid = c.uid(); uid != null; ) {
                    JsonGenerator.Info info = infos.get(uid);
                    if (info == null) break;
                    if (info.reference() != null) yield info.reference();
                    uid = info.superUid();
                }
                yield a.alias().name();
            }
        };
    }

    /** The value as {@link ChocoText} prints it. */
    static String value(Value value) {
        return switch (value) {
            case IntValue i -> Integer.toString(i.value());
            case BigIntValue i -> i.value().toString();
            case DecimalValue d -> d.text();
            case RationalValue r -> rational(r.numerator(), r.denominator());
            case AlgebraicValue a -> a.exact();
            case DoubleValue d -> Double.isFinite(d.value())
                    ? new DecimalValue(new BigDecimal(Double.toString(d.value()))).text() : Double.toString(d.value());
            case StringValue s -> s.value();
            case AliasValue a -> a.alias().name();
        };
    }

    // a finite decimal expansion when the denominator has no prime factors other than 2 and 5
    private static String rational(BigInteger numerator, BigInteger denominator) {
        BigInteger rest = denominator;
        for (BigInteger p : List.of(BigInteger.TWO, BigInteger.valueOf(5)))
            while (rest.mod(p).signum() == 0) rest = rest.divide(p);
        if (!rest.equals(BigInteger.ONE)) return numerator + "/" + denominator;
        // exact: the quotient terminates
        return new DecimalValue(new BigDecimal(numerator).divide(new BigDecimal(denominator))).text();
    }
}
