package org.clafer.z3;

import java.util.List;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class TypedFilteredAggregateTest {
    private static void sat(String source, boolean expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        for (var model : List.of(input.model(), ToCore.toCore(input.model(), "model.cfr"))) {
            String printed = ExplicitPrinter.print(model, false);
            var parsed = ExplicitParser.parse(printed);
            assertEquals(printed, List.of(), parsed.diagnostics());
            assertEquals(printed, ExplicitPrinter.print(parsed.model(), false));
        }
        try (var backend = new Z3Backend(input)) {
            assertEquals(source, expected, backend.nextInstance() != null);
        }
    }

    @Test public void realAndDecimalSumsAndProductsAreExact() throws Exception {
        for (String type : List.of("real", "decimal")) {
            String model = "abstract Item\n  active ?\n  weight -> " + type + "\n"
                    + "a : Item\n  [ weight = 1.5 && active ]\nb : Item\n  [ weight = 2.5 && active ]\n";
            sat(model + "[ (sum x : Item where x.active | x.weight) = 4.0 ]\n", true);
            sat(model + "[ (sum x : Item where x.active | x.weight) = 2.5 ]\n", false);
            sat(model + "[ (product x : Item where x.active | x.weight) = 3.75 ]\n", true);
            sat(model + "[ (sum x : Item where no x.active | x.weight) = 0.0 ]\n", true);
        }
    }

    @Test public void bitvectorSumsWrapAtTheDeclaredWidth() throws Exception {
        String model = "abstract Item\n  value -> bv8\na : Item\n  [ value = 250 ]\n"
                + "b : Item\n  [ value = 11 ]\n";
        sat(model + "[ (sum x : Item where some x | x.value) = bv8(5) ]\n", true);
        sat(model + "[ (sum x : Item where some x | x.value) = bv8(6) ]\n", false);
        sat(model + "[ (product x : Item where some x | x.value) = bv8(190) ]\n", true);
    }

    @Test public void emptyDomainsAndSelectionsKeepTheirSort() throws Exception {
        for (String type : List.of("real", "bv8")) {
            String zero = type.equals("real") ? "0.0" : "bv8(0)";
            String one = type.equals("real") ? "1.0" : "bv8(1)";
            for (String count : List.of("0", "2")) {
                String model = "A " + count + "\n  n -> " + type + "\n";
                sat(model + "[ (sum a : A where 1 = 0 | a.n) = " + zero + " ]\n", true);
                sat(model + "[ (product a : A where 1 = 0 | a.n) = " + one + " ]\n", true);
            }
            String model = "abstract Item\n  n -> " + type + "\na[1] : Item\n";
            sat(model + "[ (sum x : a[1..0] where some x | x.n) = " + zero + " ]\n", true);
        }
    }

    @Test public void partialBodiesAreGuardedButFiltersRemainStrict() throws Exception {
        String model = "A 2\n  n -> real = 0\n";
        sat(model + "[ (sum a : A where 1 = 0 | 1.0 / a.n) = 0.0 ]\n", true);
        sat(model + "[ (sum a : A where 1 = 1 | 1.0 / a.n) = 0.0 ]\n", false);
        sat(model + "[ (sum a : A where 1.0 / a.n = 0.0 | 1.5) = 0.0 ]\n", false);
        sat(model + "[ (sum a : A where 1 = 1 | (sum b : A where 1 = 0 | b.n)) = 0.0 ]\n", true);
    }

    @Test public void emptySlicesPreserveDeclaredNumericTypes() throws Exception {
        for (String type : List.of("real", "decimal", "bv8")) {
            for (String declarations : List.of(
                    "abstract Item\n  n -> " + type + "\na[1] : Item\n",
                    "abstract Item\n  common ?\na[1] : Item\n  n -> " + type + "\n")) {
                for (String op : List.of("sum", "product")) {
                    String identity = op.equals("sum") ? "0" : "1";
                    String aggregate = op + " x : a[1..0] where some x | x.n";
                    sat(declarations + "[ (" + aggregate + ") = "
                            + (type.equals("bv8") ? "bv8(" + identity + ")" : identity + ".0") + " ]\n", true);
                    String incompatible = type.equals("bv8") ? identity + ".0" : "bv8(" + identity + ")";
                    assertFalse(ToIr.toIr(declarations + "[ (" + aggregate + ") = " + incompatible + " ]\n")
                            .messages().isEmpty());
                }
            }
        }
    }

    @Test public void emptySlicesCheckTypesWithoutEvaluatingPartialExpressions() throws Exception {
        String model = "abstract Item\n  n -> real\na[1] : Item\n";
        sat(model + "[ (product x : a[1..0] where 1.0 / 0 = 0 | x.n / 0) = 1.0 ]\n", true);
        assertFalse(ToIr.toIr(model + "[ (sum x : a[1..0] where some x | x.missing) = 0 ]\n")
                .messages().isEmpty());
        assertFalse(ToIr.toIr(model + "[ (sum x : a[1..0] where x.missing | x.n) = 0 ]\n")
                .messages().isEmpty());
    }
}
