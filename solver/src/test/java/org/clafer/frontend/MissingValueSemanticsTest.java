package org.clafer.frontend;

import java.util.List;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/** Relational absence and arithmetic conversion are different operations (#65, #148). */
public class MissingValueSemanticsTest {
    private static void sat(String source, boolean expected, boolean alloy) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(2).intLow(-16).intHigh(16).toScope(), ast.model());
        assertEquals("Choco-solver: " + source, expected, ClaferCompiler.compile(ast.model(), scope).find());
        try (var z3 = new Z3Backend(input)) {
            assertEquals("Z3: " + source, expected, z3.nextInstance() != null);
        }
        if (alloy) {
            var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
            assertEquals("Alloy: " + source, expected,
                    Z3TemporalConformanceTest.alloy(translation.code(), 6, 2).next().isPresent());
        }
    }

    @Test public void absentChildHasNoParent() throws Exception {
        String absent = "x\n  k ?\n[ no x.k ]\n";
        sat(absent + "[ x.k.parent = x ]\n", false, true);
        sat(absent + "[ some x.k.parent ]\n", false, true);
        sat(absent + "[ no x.k.parent ]\n", true, true);
        sat(absent + "[ #x.k.parent = 0 ]\n", true, true);
    }

    @Test public void quantifiedParentDomainsRespectChildPresence() throws Exception {
        for (boolean present : List.of(false, true)) {
            String source = "x\n  k ?\n[ " + (present ? "some" : "no") + " x.k ]\n";
            for (String quantifier : List.of("some", "one")) {
                sat(source + "[ " + quantifier + " z : x.k.parent | z = x ]\n", present, true);
            }
            sat(source + "[ all z : x.k.parent | z = x ]\n", true, true);
        }
        sat("x 2\n  k *\n[ all p : x | some p.k ]\n"
                + "[ some disj a; b : x.k.parent | a != b ]\n", true, true);
        sat("x\n  k 2\n[ some disj a; b : x.k.parent | a != b ]\n", false, true);
        // Keep the existing scope inference for paths of declared clafers.
        sat("x *\n  k ?\n[ some disj a; b : x.k | a != b ]\n", true, true);
    }

    @Test public void navigationFiltersParentsWithoutChildren() throws Exception {
        String source = "abstract A\n  k ?\nx : A\ny : A\n[ x.k ]\n[ no y.k ]\n";
        sat(source + "[ (x ++ y).k.parent = x ]\n", true, true);
        sat(source + "[ (x ++ y).k.parent = (x ++ y) ]\n", false, true);
        sat(source + "[ all p : (x ++ y) | no p.k => no p.k.parent ]\n", true, true);
        sat(source + "[ (if some x.k then y else x).k.parent = y ]\n", false, true);
        sat(source + "[ let p = (x ++ y) in p.k.parent = x ]\n", true, true);
    }

    @Test public void parentNavigationObservesChildrenInEachState() throws Exception {
        String prelude = "final x\n  k ?\n[ initially (no x.k && X some x.k) ]\n";
        for (boolean expected : List.of(false, true)) {
            String source = prelude + "[ initially (" + (expected ? "no" : "some")
                    + " x.k.parent && X (x.k.parent = x)) ]\n";
            var input = ToIr.toIr(source);
            assertEquals(source, List.of(), input.messages());
            var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
            assertEquals(source, expected,
                    Z3TemporalConformanceTest.alloy(translation.code(), 4, 2).next().isPresent());
            try (var z3 = new Z3Backend(input, new Z3Options(Map.of(), null, null, 10000, 0, 10000,
                    true, false, 256, 2))) {
                assertEquals(source, expected, z3.nextTrace() != null);
            }
        }
    }

    @Test public void groupsAndLongerPathsKeepTheirPresenceFilter() throws Exception {
        sat("xor x\n  k\n  other\n[ x.other ]\n[ no x.k.parent ]\n", true, true);
        sat("x\n  k ?\n    leaf\n[ no x.k ]\n[ no x.k.leaf.parent.parent ]\n", true, true);
        sat("x ?\n  k\n[ no x ]\n[ no x.k.parent ]\n", true, true);
        sat("x\n  k 2\n[ #x.k.parent = 1 ]\n", true, true);
    }

    /** D3: finite integer-set conversion sums distinct targets, including the empty set. */
    @Test public void scalarArithmeticConvertsAbsenceToZero() throws Exception {
        for (boolean a : List.of(false, true)) for (boolean b : List.of(false, true)) {
            String source = "a -> integer ? = 2\nb -> integer ? = 3\n"
                    + "[ " + (a ? "some" : "no") + " a ]\n[ " + (b ? "some" : "no") + " b ]\n";
            int sum = (a ? 2 : 0) + (b ? 3 : 0);
            int product = a && b ? 6 : 0;
            sat(source + "[ a + b = " + sum + " ]\n[ a * b = " + product + " ]\n", true, true);
            sat(source + "[ a * b = " + (product + 1) + " ]\n", false, true);
        }
        sat("a -> integer ?\n[ no a ]\n[ a = 0 ]\n", false, true);
    }

    /** Explicit folds count reference occurrences; their empty identities are 0 and 1. */
    @Test public void explicitAggregatesOmitAbsentReferences() throws Exception {
        for (boolean a : List.of(false, true)) for (boolean b : List.of(false, true)) {
            String source = "a -> integer ? = 2\nb -> integer ? = 3\n"
                    + "[ " + (a ? "some" : "no") + " a ]\n[ " + (b ? "some" : "no") + " b ]\n";
            int product = (a ? 2 : 1) * (b ? 3 : 1);
            // Alloy does not implement the product aggregate.
            sat(source + "[ product (a ++ b) = " + product + " ]\n", true, false);
            sat(source + "[ product (a ++ b) = " + (product + 1) + " ]\n", false, false);
        }
        sat("a ->> integer 0..2\n[ no a ]\n[ sum a = 0 ]\n[ product a = 1 ]\n", true, false);
        sat("a -> integer ? = 0\n[ some a ]\n[ product a = 0 ]\n", true, false);
        sat("a ->> integer 2\n[ a = 3 ]\n[ sum a = 6 ]\n[ product a = 9 ]\n[ a + 0 = 3 ]\n", true, false);
    }
}
