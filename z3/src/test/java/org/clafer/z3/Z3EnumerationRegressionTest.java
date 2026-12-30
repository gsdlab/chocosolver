package org.clafer.z3;

import org.clafer.ig.InstanceIsomorphism;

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
    @Test(timeout = 15000) public void highFanInIncomingReferencesKeepPrimitiveSymmetryBreaking() throws Exception {
        String indexed = "B 8\n  pos -> integer\n[ B.pos = 0, 1, 2, 3, 4, 5, 6, 7 ]\nR ->> B 20\n[ one R.dref ]\n[ all r : R | r.pos = 0 ]\n";
        assertEquals(1, count(indexed));
        // Soundness with >16 incoming references, optional flags and unconstrained values.
        // Each B has one of 4 types (pos in {0, 1}, tag present or not), and all 20 R
        // point to the same B, so an instance is a multiset of 3 types plus the type of
        // the target. Multisets with 1, 2 and 3 distinct types number 4, 12 and 4, hence
        // 4 * 1 + 12 * 2 + 4 * 3 = 40 non-isomorphic instances.
        String mixed = "B 3\n  pos -> integer\n  [ pos >= 0 && pos <= 1 ]\n  tag ?\nR ->> B 20\n[ one R.dref ]\n";
        assertEquals(40, count(mixed));
    }
    @Test public void optionalSiblingsWithPrimitiveKeysPreserveEveryIsomorphismClass() throws Exception {
        // A 0..3 with idx in {0, 1} and optional flag:
        // |A|=0: 1; |A|=1: 2*2=4; |A|=2: multisets of 2 from 4 (pos,tag) pairs = C(5,2)=10;
        // |A|=3: multisets of 3 from 4 pairs = C(6,3)=20. Total = 35.
        assertEquals(35, count("A 0..3\n  idx -> integer\n  [ idx >= 0 && idx <= 1 ]\n  flag ?\n"));
        // Distinct keys on optional siblings with interchangeable targets preserve exact counts.
        assertEquals(1, count("A 4\n  idx -> integer\n  flag ?\n[ A.idx = 0, 1, 2, 3 ]\n[ all a : A | a.flag <=> a.idx % 2 = 0 ]\n"));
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
