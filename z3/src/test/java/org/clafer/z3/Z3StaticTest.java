package org.clafer.z3;

import java.nio.file.*;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3StaticTest {
    private Z3Backend rich(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input);
    }
    private Z3Backend explicit(String source, Map<String, Long> scopes) throws Exception {
        var parsed = ExplicitParser.parse(source);
        assertEquals(List.of(), parsed.diagnostics());
        return new Z3Backend(new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(scopes, -128, 127, 16, 0)), ModelFiles.of("", source), Names.None));
    }
    private void sat(String source) throws Exception { try (var b = rich(source)) { assertNotNull(b.nextInstance()); } }
    private void unsat(String source) throws Exception { try (var b = rich(source)) { assertNull(b.nextInstance()); } }

    @Test public void initializerGuardsPreserveStrictUserExpressions() throws Exception {
        sat("x -> integer ? = 1 / 0\n[ no x ]\n");
        unsat("x -> integer = 1 / 0\n");
        sat("P 2\n  x -> integer ? = 1 / 0\n[ no P.x ]\n");
        sat("x -> integer = 2 + 3\ny -> integer = x * x\n[ y = 25 ]\n");
        unsat("x -> integer = if 1 = 1 then 1 else 1 / 0\n");
        unsat("x -> integer ? = 1 / 0\n[ (no x) => 1 / 0 = 0 ]\n");
    }
    @Test public void setsAndEmptyExtrema() throws Exception {
        sat("abstract T\nA : T ?\nB : T ?\n[ some (A ++ B) && (A ** T) = A && (T -- A) = B ]\n");
        sat("x -> integer ?\n[ no x && no (min x) && (max x) + 1 = 1 ]\n");
        sat("x ->> integer 2\n[ x = 2, 3 ]\n[ min x = 2 && max x = 3 ]\n");
        unsat("x ->> integer 2\n[ x = 2, 3 ]\n[ min x = 3 ]\n");
    }
    @Test public void aggregatesRetainHeadAndOperandOccurrences() throws Exception {
        sat("x ->> integer 2 = 3\n[ sum x = 6 && product x = 9 ]\n");
        sat("x ->> integer 2 = 3\n[ sum (x ++ x) = 12 && product (x ++ x) = 81 ]\n");
        sat("x -> integer ?\n[ no x && sum x = 0 && product x = 1 ]\n");
    }
    @Test public void refinedReferencesShareTheInheritedTarget() throws Exception {
        sat("abstract T\nA : T\nB : T\nabstract R -> T\nr : R -> A\n[ r = A && R.dref = A ]\n");
        unsat("abstract T\nA : T\nB : T\nabstract R -> T\nr : R -> A\n[ R.dref = B ]\n");
    }
    @Test public void inheritedKeysAndNestedAbstractBounds() throws Exception {
        sat("T\nabstract R -> T\na : R\nb : R\n");
        unsat("T\nabstract R -> T\na : R 2\n");
        sat("P\n  abstract R 2\n  a : R\n  b : R\n");
        unsat("P\n  abstract R 1\n  a : R\n  b : R\n");
    }
    @Test public void quantifiersCheckEveryActiveBodyAndLexicalBinding() throws Exception {
        sat("A 2\n[ all a : A | a = a && (some b : A | b != a) ]\n");
        unsat("x ->> integer 2\n[ x = 0, 1 ]\n[ some v : x | 1 / v = 1 ]\n");
        sat("A 2\n[ all disj a; b : A | a != b ]\n[ lone a : A | a != a ]\n");
    }
    @Test public void relationsCompositionClosureRestrictionAndCasts() throws Exception {
        String source = """
                abstract 0..* N 0..* {}
                0..* a : N 1..1 {}
                0..* b : N 1..1 {}
                0..* c : N 1..1 {}
                0..* edge -> N 2..2 {}
                [edge.dref = (b ++ c)]
                [(#(a <: (parent(edge).edge))) = 0]
                [(#downcast(N, a)) = 1]
                [upcast(a, N) in N]
                [(#(dref(edge) :> b)) = 1]
                [(edge.dref) = edge.(dref(edge))]
                [(#(~(dref(edge)))) = 2]
                """;
        try (var b = explicit(source, Map.of("N", 3L, "a", 1L, "b", 1L, "c", 1L, "edge", 2L))) {
            assertNotNull(b.nextInstance());
        }
    }
    @Test public void closureIncludesPathsAndReflexiveIsolatedVertices() throws Exception {
        String source = """
                0..* N ->> N 3..3 {}
                [dref(N) = ({[0,1,2],[1,2,2]} :: N * N)]
                [({[0],[2]} :: N * N) in (^(dref(N)))]
                [!(({[0],[0]} :: N * N) in (^(dref(N))))]
                [({[0],[0]} :: N * N) in (*(dref(N)))]
                [connected(N, ((dref(N)) ++ (~(dref(N)))), undirected)]
                [!connected(N, dref(N), directed)]
                """;
        try (var b = explicit(source, Map.of("N", 3L))) { assertNotNull(b.nextInstance()); }
    }
    @Test public void emptyParentNavigationRetainsItsReferenceType() throws Exception {
        String source = """
                0..* P -> integer 0..1 { 0..* c 0..1 {} }
                [(c.parent.dref + 1) = 1]
                """;
        try (var b = explicit(source, Map.of("P", 0L, "c", 0L))) {
            assertTrue(b.nextInstance().model().topLevel().isEmpty());
        }
    }

    @Test public void numericDowncastsFilterRatherThanRound() throws Exception {
        String source = """
                0..* r -> real 1..1 {}
                [(r.dref * 2) = 3]
                [no downcast(r.dref, integer)]
                [(downcast(upcast(2, real), integer)) = 2]
                """;
        try (var b = explicit(source, Map.of("r", 1L))) { assertNotNull(b.nextInstance()); }
    }
    @Test public void concreteSuperExtentDoesNotForceAnExtraDirectInstance() throws Exception {
        String source = """
                0..* A 0..1 {}
                0..* B : A 1..1 {}
                [A = B]
                """;
        try (var b = explicit(source, Map.of("A", 1L, "B", 1L))) {
            var instance = b.nextInstance();
            assertNotNull(instance);
            assertEquals(1, instance.model().topLevel().size());
            assertNull(b.nextInstance());
        }
    }
    @Test public void recursiveContainmentUsesTheFiniteIdentityScopes() throws Exception {
        String source = """
                abstract 0..* N 0..* { 0..* child : N 0..1 {} }
                0..* n : N 1..1 {}
                [(#child) = 2]
                """;
        try (var b = explicit(source, Map.of("N", 3L, "n", 1L, "child", 2L))) {
            var instance = b.nextInstance();
            assertNotNull(instance);
            assertEquals(3, instance.model().traverse().size());
        }
    }

    @Test public void boundedEnumerationHasNoAbsentOrBagDuplicates() throws Exception {
        try (var b = rich("x ->> integer 2\n[ x = 1 ]\n")) {
            assertEquals(2, b.nextInstance().model().topLevel().size());
            assertNull(b.nextInstance());
        }
    }
    @Test public void namedCorpusRegressions() throws Exception {
        Path positive = Path.of(System.getProperty("clafer.dir", "../../clafer"), "test/positive");
        org.junit.Assume.assumeTrue(Files.isDirectory(positive));
        for (String name : List.of("refine_reference_to_later_clafer", "set_reference_keys", "sum_of_union_of_bags",
                "sum_over_inherited_references", "product", "reals", "string_equality", "abstract_multiplicity")) {
            try (var b = rich(Files.readString(positive.resolve(name + ".cfr")))) { assertNotNull(name, b.nextInstance()); }
        }
    }
}
