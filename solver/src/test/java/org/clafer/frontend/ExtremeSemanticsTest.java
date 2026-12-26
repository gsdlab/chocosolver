package org.clafer.frontend;

import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Min/max select an empty set or a singleton, before any arithmetic conversion (#240).
 * Reference: clafer-semantics Aggregate.select_empty/select_singleton and
 * clafer-compiler-lean BehavioralArithmetic.minimum/maximum.
 */
public class ExtremeSemanticsTest {
    private static void sat(String source, boolean expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(3).intLow(-8).intHigh(8).toScope(), ast.model());
        assertEquals("Choco: " + source, expected, ClaferCompiler.compile(ast.model(), scope).find());
        try (var z3 = new Z3Backend(input)) {
            assertEquals("Z3: " + source, expected, z3.nextInstance() != null);
        }
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 3);
        assertEquals("Alloy: " + source, expected,
                Z3TemporalConformanceTest.alloy(translation.code(), 5, 2).next().isPresent());
    }

    @Test public void emptyExtremaRemainEmptyInComparisons() throws Exception {
        for (String op : List.of("min", "max")) {
            String source = "x -> integer ?\n[ no x ]\n";
            String extreme = "(" + op + " x.dref)";
            sat(source + "[ " + extreme + " = 0 ]\n", false);
            sat(source + "[ " + extreme + " != 0 ]\n", true);
            sat(source + "[ " + extreme + " = x.dref ]\n", true);
            sat(source + "[ no " + extreme + " ]\n", true);
            sat(source + "[ some " + extreme + " ]\n", false);
            sat(source + "[ #" + extreme + " = 0 ]\n", true);
            sat(source + "[ #" + extreme + " = 1 ]\n", false);
        }
    }

    @Test public void membershipUsesSubsetSemanticsForEmptyExtrema() throws Exception {
        for (String op : List.of("min", "max")) {
            String source = "x -> integer ?\n[ no x ]\n";
            String extreme = "(" + op + " x.dref)";
            sat(source + "[ " + extreme + " in 0 ]\n", true);
            sat(source + "[ " + extreme + " not in 0 ]\n", false);
            sat(source + "[ " + extreme + " in ((-2), 3) ]\n", true);
            sat(source + "[ 0 in " + extreme + " ]\n", false);
            sat(source + "[ 0 not in " + extreme + " ]\n", true);
        }
    }

    @Test public void selectionTracksOptionalPresenceIncludingZero() throws Exception {
        for (String op : List.of("min", "max")) {
            for (int value : new int[]{-3, 0, 4}) {
                String source = "x -> integer ? = " + value + "\n";
                String extreme = "(" + op + " x.dref)";
                sat(source + "[ no " + extreme + " ]\n", true);
                sat(source + "[ " + extreme + " = " + value + " ]\n", true);
                sat(source + "[ (some x) <=> (#" + extreme + " = 1) ]\n", true);
                sat(source + "[ !((some x) <=> (#" + extreme + " = 1)) ]\n", false);
                sat(source + "[ some x ]\n[ no " + extreme + " ]\n", false);
            }
        }
    }

    @Test public void nonemptySetsAndBagsSelectOneExtreme() throws Exception {
        for (String op : List.of("min", "max")) {
            int expected = op.equals("min") ? -3 : 4;
            String source = "x -> integer 3\n[ x.dref = ((-3), 0, 4) ]\n";
            String extreme = "(" + op + " x.dref)";
            sat(source + "[ " + extreme + " = " + expected + " ]\n[ #" + extreme + " = 1 ]\n", true);
            sat(source + "[ " + extreme + " = 0 ]\n", false);
            sat("x ->> integer 2\n[ x.dref = 0 ]\n[ " + extreme + " = 0 ]\n[ #"
                    + extreme + " = 1 ]\n", true);
        }
    }

    @Test public void computedAndNestedExtremaPreserveEmptiness() throws Exception {
        for (String op : List.of("min", "max")) {
            sat("[ no (" + op + " (0 -- 0)) ]\n", true);
            sat("[ " + op + " (0 -- 0) = 0 ]\n", false);
            String source = "x -> integer ?\n[ no x ]\n";
            sat(source + "[ no (" + op + " (min (max x.dref))) ]\n", true);
            sat(source + "[ ((" + op + " x.dref) ++ 2) = 2 ]\n", true);
            sat(source + "[ let chosen = " + op + " x.dref in no chosen ]\n", true);
            sat(source + "[ (if some x then 2 else " + op + " x.dref) = 0 ]\n", false);
            sat(source + "[ no (if some x then 2 else " + op + " x.dref) ]\n", true);
        }
    }

    @Test public void arithmeticConvertsTheEmptySelectionToZero() throws Exception {
        for (String op : List.of("min", "max")) {
            String source = "x -> integer ?\n[ no x ]\n";
            String extreme = "(" + op + " x.dref)";
            sat(source + "[ " + extreme + " + 1 = 1 ]\n", true);
            sat(source + "[ -" + extreme + " = 0 ]\n", true);
            sat(source + "[ " + extreme + " * 3 = 0 ]\n", true);
            sat(source + "[ " + extreme + " + 1 = 2 ]\n", false);
        }
    }
}
