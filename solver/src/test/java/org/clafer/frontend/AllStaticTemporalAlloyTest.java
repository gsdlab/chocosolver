package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regressions for Alloy trace enumeration on temporal models whose relations
 * are all static/final (#285).
 */
public class AllStaticTemporalAlloyTest {

    private static final Repl.Io QUIET = new Repl.Io(
            null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private static int countAlloyTraces(String source, int traceLength, int bitwidth, int limit) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(source, List.of(), input.messages());
        AlloyBackend backend = new AlloyBackend(
                () -> input,
                "all-static-temporal.cfr",
                new AlloyBackend.Options(bitwidth, true, false, traceLength));
        try {
            assertTrue("Temporal model with all-static relations must run in dynamic trace mode",
                    backend.isDynamic());
            backend.prepare();
            Set<String> seen = new HashSet<>();
            int count = 0;
            for (var shown = backend.next(QUIET); shown != null; shown = backend.next(QUIET)) {
                assertTrue("Expected a Trace solution", shown.solution() instanceof Solution.Trace);
                String json = JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo);
                assertTrue("Duplicate trace returned: " + json, seen.add(json));
                count++;
                assertTrue("Exceeded limit " + limit + " for:\n" + source, count <= limit);
            }
            return count;
        } finally {
            backend.quit();
        }
    }

    private static int countZ3Traces(String source, int traceLength, int minInt, int maxInt, int limit) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(source, List.of(), input.messages());
        Z3Options opts = new Z3Options(
                Map.of(),
                BigInteger.valueOf(minInt),
                BigInteger.valueOf(maxInt),
                0,
                0,
                10000,
                false,
                false,
                256,
                traceLength);
        try (var z3 = new Z3Backend(input, opts)) {
            int count = 0;
            while (z3.nextTrace() != null) {
                count++;
                assertTrue("Exceeded limit " + limit + " for:\n" + source, count <= limit);
            }
            return count;
        }
    }

    @Test(timeout = 60000)
    public void issue285AllFinalIntAndOptionalEnumerateAllTracesMatchingZ3() throws Exception {
        String source = """
                final A -> integer
                final B ?
                [ A >= 0 && A <= 1 ]
                """;
        int z3Count = countZ3Traces(source, 2, 0, 1, 20);
        int alloyCount = countAlloyTraces(source, 2, 4, 20);
        assertEquals(4, z3Count);
        assertEquals(z3Count, alloyCount);
    }

    @Test(timeout = 60000)
    public void issue285UnconstrainedFinalIntEnumeratesFullBitwidthRange() throws Exception {
        // With bitwidth 2 (values -2..1 = 4 ints) x B in {absent, present} (2) = 8 traces.
        String source = """
                final A -> integer
                final B ?
                """;
        int z3Count = countZ3Traces(source, 2, -2, 1, 20);
        int alloyCount = countAlloyTraces(source, 2, 2, 20);
        assertEquals(8, z3Count);
        assertEquals(z3Count, alloyCount);
    }

    @Test(timeout = 60000)
    public void allFinalSubtypesAndReferencesMatchZ3TraceCount() throws Exception {
        String source = """
                abstract final Box
                B : Box ?
                final Owner
                  final tag -> integer
                  [ tag >= 0 && tag <= 2 ]
                final Choice ?
                """;
        // B in {0,1} (2) x tag in {0,1,2} (3) x Choice in {0,1} (2) = 12 traces.
        int z3Count = countZ3Traces(source, 2, 0, 2, 30);
        int alloyCount = countAlloyTraces(source, 2, 4, 30);
        assertEquals(12, z3Count);
        assertEquals(z3Count, alloyCount);
    }

    @Test(timeout = 60000)
    public void allFinalTemporalModelSupportsLtlConstraintsAndNextConfiguration() throws Exception {
        String source = """
                final A ?
                final B ?
                [ eventually (some A || some B) ]
                """;
        // (A, B) != (0, 0) -> 3 traces.
        assertEquals(3, countZ3Traces(source, 2, 0, 1, 10));
        assertEquals(3, countAlloyTraces(source, 2, 4, 10));

        // Verify nextConfiguration enumerates all 3 configurations and fork(1) sees no branch.
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), input.messages());
        AlloyBackend backend = new AlloyBackend(
                () -> input,
                "all-static-config.cfr",
                new AlloyBackend.Options(4, true, false, 2));
        try {
            backend.prepare();
            assertNotNull(backend.next(QUIET));
            assertNull("All-static trace cannot fork after state 0", backend.fork(QUIET, 1));
            assertNotNull(backend.nextConfiguration(QUIET));
            assertNotNull(backend.nextConfiguration(QUIET));
            assertNull(backend.nextConfiguration(QUIET));
        } finally {
            backend.quit();
        }
    }

    @Test(timeout = 60000)
    public void exhaustedAllStaticModelsDoNotCrashPardinusAtHigherTraceLengths() throws Exception {
        // Regressions from PR #289 review: re-solving after the last trace of an all-static model
        // at tl=2/3 previously threw a NullPointerException inside TemporalPardinusSolver.unsat.
        List<String> singleTraceModels = List.of(
                "final A ?\n[ always some A ]\n",
                "final A ?\nfinal B ?\n[ always (some A && some B) ]\n",
                "final A ?\n[ eventually some A ]\n");
        for (String source : singleTraceModels) {
            for (int tl : new int[]{1, 2, 3}) {
                assertEquals("Z3 at tl=" + tl + ":\n" + source, 1, countZ3Traces(source, tl, 0, 1, 5));
                assertEquals("Alloy at tl=" + tl + ":\n" + source, 1, countAlloyTraces(source, tl, 4, 5));
            }
        }
        List<String> unsatModels = List.of(
                "final A ?\n[ always some A ]\n[ always no A ]\n",
                "abstract final Grand\nabstract Mid : Grand\nC : Mid ?\n[ initially (some C) ]\n[ X (no C) ]\n");
        for (String unsatModel : unsatModels) {
            for (int tl : new int[]{1, 2, 3}) {
                assertEquals("Alloy UNSAT at tl=" + tl + ":\n" + unsatModel, 0, countAlloyTraces(unsatModel, tl, 4, 5));
            }
        }
    }

    @Test(timeout = 60000)
    public void pureStaticModelsStillUseStaticInstanceMode() throws Exception {
        var input = ToIr.toIr("A -> integer\nB ?\n[ A >= 0 && A <= 1 ]\n", ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), input.messages());
        AlloyBackend backend = new AlloyBackend(
                () -> input,
                "pure-static.cfr",
                new AlloyBackend.Options(4, true, false));
        try {
            assertFalse("Pure static model must not become dynamic", backend.isDynamic());
            backend.prepare();
            int count = 0;
            for (var shown = backend.next(QUIET); shown != null; shown = backend.next(QUIET)) {
                assertTrue(shown.solution() instanceof Solution.Instance);
                count++;
            }
            assertEquals(4, count);
        } finally {
            backend.quit();
        }
    }
}
