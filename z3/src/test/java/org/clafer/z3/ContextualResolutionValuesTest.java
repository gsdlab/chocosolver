package org.clafer.z3;

import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel.BitVecValue;
import org.clafer.ig.ClaferModel.Value;
import org.junit.Test;
import static org.junit.Assert.*;

public class ContextualResolutionValuesTest {

    @Test(timeout = 30000)
    public void nestedRetriesPreserveCompleteBitvectorValues() throws Exception {
        for (int depth : new int[]{9, 10, 31, 32}) {
            Set<Integer> expected = new HashSet<>();
            for (int x = 0; x < 256; x++) {
                int value = 1;
                for (int i = 0; i < depth; i++) value = (x == value ? 1 : 2) ^ 1;
                if (x == value) expected.add(x);
            }
            for (boolean captured : new boolean[]{false, true}) {
                String expression = "1";
                for (int i = 0; i < depth; i++) {
                    String name = captured ? "v" + i : "x";
                    expression = "((if " + name + " = " + expression + " then 1 else 2) ^ 1)";
                    if (captured) expression = "(let " + name + " = x in " + expression + ")";
                }
                try (var backend = backend("x -> bv8\n[ x = " + expression + " ]\n")) {
                    Set<Integer> actual = new HashSet<>();
                    for (var solution = backend.nextInstance(); solution != null; solution = backend.nextInstance()) {
                        assertEquals(1, solution.model().topLevel().size());
                        var value = solution.model().topLevel().getFirst().value();
                        assertTrue(value instanceof BitVecValue);
                        assertEquals(8, ((BitVecValue) value).width());
                        assertTrue(actual.add(((BitVecValue) value).value().intValueExact()));
                        assertTrue(actual.size() <= 256);
                    }
                    assertEquals("depth=" + depth + ", captured=" + captured, expected, actual);
                }
            }
        }
    }

    @Test
    public void sameLocalNameKeepsItsWidthAndCapturedEnvironment() throws Exception {
        checkValues("""
                f ?
                x -> bv8
                y -> bv16
                [ (let k = x in k = (if f then 1 else 2) ^ 3)
                  && (let k = y in k = (if f then 257 else 258) ^ 3) ]
                """, Set.of(List.of(0, 1, 257), List.of(1, 2, 258)));
        checkValues("""
                f ?
                x -> bv8
                y -> bv16
                [ let k = bv8(1) in let old = k in let k = bv8(2) in
                    x = (if f && old = 1 && k = 2 then 1 else 2) ^ 4 ]
                [ let k = bv16(256) in let old = k in let k = bv16(512) in
                    y = (if f && old = 256 && k = 512 then 257 else 258) ^ 3 ]
                """, Set.of(List.of(0, 6, 257), List.of(1, 5, 258)));
    }

    private static void checkValues(String source, Set<List<Integer>> expected) throws Exception {
        try (var backend = backend(source)) {
            Set<List<Integer>> actual = new HashSet<>();
            for (var solution = backend.nextInstance(); solution != null; solution = backend.nextInstance()) {
                var values = new HashMap<String, Value>();
                solution.model().topLevel().forEach(c -> values.put(c.uid(), c.value()));
                assertEquals(values.containsKey("f") ? Set.of("f", "x", "y") : Set.of("x", "y"), values.keySet());
                var x = (BitVecValue) values.get("x");
                var y = (BitVecValue) values.get("y");
                assertEquals(8, x.width());
                assertEquals(16, y.width());
                assertTrue(actual.add(List.of(values.containsKey("f") ? 1 : 0,
                        x.value().intValueExact(), y.value().intValueExact())));
                assertTrue(actual.size() <= expected.size());
            }
            assertEquals(source, expected, actual);
        }
    }

    private static Z3Backend backend(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        return new Z3Backend(input);
    }
}
