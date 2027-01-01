package org.clafer.ig;

import java.math.BigDecimal;
import java.util.HashSet;
import java.util.Set;
import java.util.function.Function;
import org.clafer.frontend.BitVec;
import org.clafer.ig.ClaferModel.*;

/** Choco-solver/MOO's typed text, using the same instance names as JSON and other views. */
public final class InstanceText {
    private InstanceText() {}

    public static String formal(ClaferModel model, Function<String, JsonGenerator.Info> infos) {
        StringBuilder out = new StringBuilder();
        model.topLevel().forEach(c -> print(c, "", infos, out));
        return out.toString();
    }

    private static void print(Clafer c, String indent, Function<String, JsonGenerator.Info> infos, StringBuilder out) {
        out.append(indent).append(c.localName() == null ? c.name() : c.localName());
        JsonGenerator.Info info = infos.apply(c.uid());
        if (info != null && info.superUid() != null && !info.superUid().equals("clafer")
                && !info.superUid().equals("#clafer#")) out.append(" : ").append(info.superUid());
        if (c.value() != null) out.append(" -> ").append(type(c, infos)).append(" = ").append(value(c.value()));
        out.append(" \n");
        c.children().forEach(child -> print(child, indent + "  ", infos, out));
    }

    private static String type(Clafer c, Function<String, JsonGenerator.Info> infos) {
        return switch (c.value()) {
            case IntValue v -> "int";
            case BigIntValue v -> "int";
            case DecimalValue v -> "decimal";
            case RealValue v -> "real";
            case DoubleValue v -> "double";
            case StringValue v -> "string";
            case BitVecValue v -> BitVec.typeName(v.width());
            case AliasValue v -> {
                Set<String> seen = new HashSet<>();
                String uid = c.uid(), reference = null;
                while (uid != null && seen.add(uid)) {
                    JsonGenerator.Info info = infos.apply(uid);
                    if (info == null) break;
                    if (info.reference() != null) { reference = info.reference(); break; }
                    uid = info.superUid();
                }
                yield reference == null ? "clafer" : reference;
            }
        };
    }

    private static String value(Value value) {
        return switch (value) {
            case IntValue v -> Integer.toString(v.value());
            case BigIntValue v -> v.value().toString();
            case DecimalValue v -> v.text();
            case RealValue v -> v.text();
            case DoubleValue v -> Double.isFinite(v.value())
                    ? new DecimalValue(new BigDecimal(Double.toString(v.value()))).text() : Double.toString(v.value());
            case StringValue v -> v.value();
            case BitVecValue v -> v.hex();
            case AliasValue v -> v.alias().name();
        };
    }
}
