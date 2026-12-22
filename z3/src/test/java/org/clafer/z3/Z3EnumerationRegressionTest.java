package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3EnumerationRegressionTest {
    private int count(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        try (var backend = new Z3Backend(input)) {
            int count = 0;
            while (backend.nextInstance() != null) assertTrue("duplicate enumeration", ++count <= 100);
            return count;
        }
    }

    @Test public void optionalChildrenHaveThreeDistinctDistributions() throws Exception {
        assertEquals(3, count("A 2\n  B ?\n"));
        assertEquals(6, count("A 2\n  B 0..2\n"));
    }
    @Test public void primitiveAttributesAreOrderedWithTheirOwner() throws Exception {
        assertEquals(1, count("A 3\n  v -> integer\n[ A.v = 1, 2, 3 ]\n"));
        assertEquals(1, count("A 2\n  y -> integer\n  x -> integer = y + 1\n[ A.y = 1, 5 ]\n"));
        assertEquals(3, count("A 2\n  v -> integer\n  [ v >= 0 && v <= 1 ]\n"));
        assertEquals(3, count("A 2\n  s -> string\n  [ s = \"a\" || s = \"b\" ]\n"));
    }
    @Test(timeout = 15000) public void literalStringPermutationsAreExhaustedWithoutFactorialSearch() throws Exception {
        String values = "\"a\", \"b\", \"c\", \"d\", \"e\", \"f\", \"g\", \"h\"";
        String model = "A 8\n  s -> string\n[ A.s = " + values + " ]\n";
        assertEquals(1, count(model));
        assertEquals(1, count(model + "x -> integer = 0\n<< minimize x >>\n"));
    }
    @Test public void stringKeysPreserveNonliteralValuesAndEscapes() throws Exception {
        assertEquals(3, count("A 2\n  s -> string\n  [ s = \"a\" + \"x\" || s = \"b\" + \"x\" ]\n"));
        assertEquals(3, count("A 2\n  s -> string\n  [ s = \"\\n\" || s = \"é\" ]\n"));
        assertEquals(3, count("A 2\n  s -> string\n  [ s = \"a\" || s = \"a\" + \"x\" ]\n"));
    }
    @Test public void referenceGraphsPreserveEveryNonisomorphicSolution() throws Exception {
        assertEquals(3, count("N ->> N 2\n"));
        assertEquals(7, count("N ->> N 3\n"));
        assertEquals(3, count("A 2\n  r -> A\n"));
        assertEquals(1, count("A 2\nR ->> A 20\n[ one R.dref ]\n"));
    }
    @Test public void inheritanceAndParetoTiesUseTheSameIdentityRule() throws Exception {
        assertEquals(3, count("abstract T\n  B ?\nA : T 2\n"));
        assertEquals(2, count("A 3\n  v -> integer\n[ A.v = 1, 2, 3 ]\nB ?\nx -> integer = 0\n<< minimize x >>\n"));
        try (var backend = new Z3Backend(ToIr.toIr("A 2\n  B ?\nx -> integer = 0\n<< minimize x >>\n"))) {
            var batch = backend.nextParetoBatch();
            int ties = 0;
            while (batch.nextInstance() != null) assertTrue(++ties <= 3);
            assertEquals(3, ties);
            assertNull(backend.nextParetoBatch());
        }
    }
    private ClaferModel graph(int... targets) {
        List<Clafer> nodes = new ArrayList<>();
        for (int i = 0; i < targets.length; i++) nodes.add(new Clafer(new Id("N", i), "N",
                new AliasValue(new Id("N", targets[i])), List.of()));
        return new ClaferModel(nodes);
    }
    @Test public void exactComparisonDistinguishesGraphsWithTheSameRefinedColors() {
        var distinct = new InstanceIsomorphism(false);
        assertTrue(distinct.add(graph(1, 2, 3, 0)));
        assertFalse(distinct.add(graph(2, 0, 3, 1)));
        assertTrue(distinct.add(graph(1, 0, 3, 2)));
    }
}
