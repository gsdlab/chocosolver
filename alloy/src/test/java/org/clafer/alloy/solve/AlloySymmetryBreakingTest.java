package org.clafer.alloy.solve;

import edu.mit.csail.sdg.alloy4.Err;
import java.io.ByteArrayOutputStream;
import java.io.OutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import kodkod.engine.satlab.SATFactory;
import kodkod.engine.satlab.SATSolver;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.Symbols.ClaferSymbol;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.ig.Sugarer;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Soundness, completeness, and performance tests for Alloy's Kodkod-level
 * symmetry breaking: disjoint abstract sub-sig partitioning, static/final
 * parent-partitioned atom binding, temporal first-appearance sibling-slot
 * ordering, and canonical/factored trace blocking.
 */
public class AlloySymmetryBreakingTest {

    private static final Repl.Io QUIET = new Repl.Io(
            null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private static AlloyBackend backend(String source, Integer tl, boolean symmetryBreaking) throws Exception {
        ToIr.Result ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        AlloySession session = new AlloySession();
        session.setSymmetryBreakingEnabled(symmetryBreaking);
        return new AlloyBackend(() -> ir, "symmetry.cfr", new AlloyBackend.Options(4, false, false, tl), session);
    }

    private static int enumerateAll(String source, Integer tl, boolean symmetryBreaking,
            Map<String, Integer> scopeOverrides, int limit) throws Exception {
        AlloyBackend b = backend(source, tl, symmetryBreaking);
        try {
            b.prepare();
            for (var entry : scopeOverrides.entrySet()) {
                b.command(QUIET, "s " + entry.getKey() + " " + entry.getValue(),
                        List.of("s", entry.getKey(), entry.getValue().toString()), new Repl.Context());
            }
            int count = 0;
            for (var shown = b.next(QUIET); shown != null; shown = b.next(QUIET)) {
                assertFalse("Synthetic symmetry relation leaked into Alloy XML",
                        shown.xml().contains("clafer_sym_"));
                count++;
                assertTrue("Exceeded solution limit (" + limit + ")", count <= limit);
            }
            return count;
        } finally {
            b.quit();
        }
    }

    private static int enumerateUniqueStaticJson(String source, boolean symmetryBreaking,
            Map<String, Integer> scopeOverrides, int limit) throws Exception {
        AlloyBackend b = backend(source, null, symmetryBreaking);
        try {
            b.prepare();
            for (var entry : scopeOverrides.entrySet()) {
                b.command(QUIET, "s " + entry.getKey() + " " + entry.getValue(),
                        List.of("s", entry.getKey(), entry.getValue().toString()), new Repl.Context());
            }
            Set<String> seen = new HashSet<>();
            int count = 0;
            for (var shown = b.next(QUIET); shown != null; shown = b.next(QUIET)) {
                assertFalse("Synthetic symmetry relation leaked into Alloy XML",
                        shown.xml().contains("clafer_sym_"));
                seen.add(JsonGenerator.solutionJSON(shown.solution(), b::jsonInfo));
                count++;
                assertTrue("Exceeded solution limit (" + limit + ")", count <= limit);
            }
            return seen.size();
        } finally {
            b.quit();
        }
    }

    private static int enumerateConfigurations(String source, Integer tl, boolean symmetryBreaking) throws Exception {
        AlloyBackend b = backend(source, tl, symmetryBreaking);
        try {
            b.prepare();
            int count = 0;
            if (b.next(QUIET) != null) {
                count++;
                while (b.nextConfiguration(QUIET) != null) {
                    count++;
                    assertTrue("Too many configurations", count <= 200);
                }
            }
            return count;
        } finally {
            b.quit();
        }
    }

    private static void assertMatchesUnbroken(String label, String source, Integer tl,
            Map<String, Integer> scopes, Integer expected) throws Exception {
        int unbroken = enumerateAll(source, tl, false, scopes, 500);
        int broken = enumerateAll(source, tl, true, scopes, 500);
        assertEquals(label + " must match un-broken count", unbroken, broken);
        if (expected != null) {
            assertEquals(label, expected.intValue(), broken);
        }
    }

    // ----------------------------------------------------------------------
    // Temporal performance & uniqueness (counterpart of PR #181)
    // ----------------------------------------------------------------------

    @Test(timeout = 30000)
    public void sharedAbstractFinalTemporalLanesAvoidSymmetryCliff() throws Exception {
        // 16-bit 2-lane shared abstract final model: without symmetry breaking and factored
        // trace blocking, proving uniqueness expands 4^16 combinations.
        StringBuilder sb = new StringBuilder();
        sb.append("xor tick\n  initial t0 --> t1\n  t1 --> t2\n  t2 --> t2\n");
        sb.append("abstract final Lane\n");
        for (int k = 0; k < 16; k++) sb.append("  b").append(k).append(" ?\n");
        for (int k = 0; k < 16; k++) sb.append("  [ tick.t0 => ((X b").append(k).append(") <=> !b").append(k).append(") ]\n");
        for (int k = 0; k < 16; k++) sb.append("  [ tick.t1 => ((X b").append(k).append(") <=> b").append(k).append(") ]\n");
        for (int k = 0; k < 16; k++) sb.append("  [ tick.t2 => ((X b").append(k).append(") <=> b").append(k).append(") ]\n");
        sb.append("final L0 : Lane\n");
        for (int k = 0; k < 16; k++) sb.append("  [ tick.t0 => ").append(k % 2 == 0 ? "b" : "!b").append(k).append(" ]\n");
        sb.append("final L1 : Lane\n");
        for (int k = 0; k < 16; k++) sb.append("  [ tick.t0 => ").append(k % 2 == 1 ? "b" : "!b").append(k).append(" ]\n");
        assertEquals(1, enumerateAll(sb.toString(), 3, true, Map.of(), 5));
    }

    @Test(timeout = 30000)
    public void sixLaneSharedAbstractFinalTemporalUniqueness() throws Exception {
        // Six sibling lanes sharing one optional bit b ? (6! permutations without ordering).
        StringBuilder sb = new StringBuilder();
        sb.append("xor tick\n  initial t0 --> t1\n  t1 --> t1\n");
        sb.append("abstract final Lane\n  b ?\n");
        for (int i = 0; i < 6; i++) {
            sb.append("final L").append(i).append(" : Lane\n");
            sb.append("  [ tick.t0 => ").append(i % 2 == 0 ? "some b" : "no b").append(" ]\n");
            sb.append("  [ tick.t1 => ").append(i % 2 == 1 ? "some b" : "no b").append(" ]\n");
        }
        assertEquals(1, enumerateAll(sb.toString(), 2, true, Map.of(), 5));
    }

    @Test(timeout = 60000)
    public void crc16AbstractFinalLaneProvesUniquenessQuickly() throws Exception {
        // Refactored CRC-16 temporal 9-state LFSR cracker (shared abstract final Crc16Lane),
        // recovering unique reflected polynomial 0xa001 across two 16-bit lanes.
        String model = crc16AbstractLaneModel();
        AlloyBackend b = backend(model, 9, true);
        try {
            b.prepare();
            var first = b.next(QUIET);
            assertNotNull("CRC-16 abstract lane must find the unique polynomial witness", first);
            String json = JsonGenerator.solutionJSON(first.solution(), b::jsonInfo);
            // 0xa001 = bits 0, 13, 15 set (p0, p13, p15 present; p1 absent).
            assertTrue(json, json.contains("\"ident\":\"p0\""));
            assertTrue(json, json.contains("\"ident\":\"p13\""));
            assertTrue(json, json.contains("\"ident\":\"p15\""));
            assertFalse(json, json.contains("\"ident\":\"p1\""));
            assertNull("CRC-16 abstract lane must prove uniqueness without timeout", b.next(QUIET));
        } finally {
            b.quit();
        }
    }

    // ----------------------------------------------------------------------
    // Static performance & deduplication (shared abstract OneHot5 pattern)
    // ----------------------------------------------------------------------

    @Test(timeout = 30000)
    public void sharedAbstractOneHot5StaticZebraSolvesUniquelyWithoutDuplicates() throws Exception {
        String zebra = zebraOneHot5Model();
        assertEquals(1, enumerateAll(zebra, null, true, Map.of(), 5));
    }

    // ----------------------------------------------------------------------
    // Soundness: exact trace and instance counts vs un-broken enumeration
    // ----------------------------------------------------------------------

    @Test(timeout = 60000)
    public void temporalFirstAppearancePreservesExactTraceCountsAndIdentityReplacement() throws Exception {
        // Identity replacement under shared abstract final: L0 appears at t0, disappears at t1,
        // reappears at t2 while L1 never uses b -> 2 traces (reuse b$0 vs spawn b$1).
        String sharedReplacement = """
                xor tick
                  initial t0 --> t1
                  t1 --> t2
                  t2 --> t2
                abstract final Lane
                  b ?
                final L0 : Lane
                  [ tick.t0 => some b ]
                  [ tick.t1 => no b ]
                  [ tick.t2 => some b ]
                final L1 : Lane
                  [ no b ]
                """;
        assertMatchesUnbroken("shared-abstract-identity-replacement", sharedReplacement, 3, Map.of(), 2);
        // Forking at state 2 must reach the second identity choice.
        AlloyBackend forkShared = backend(sharedReplacement, 3, true);
        try {
            forkShared.prepare();
            assertNotNull(forkShared.next(QUIET));
            assertNotNull(forkShared.fork(QUIET, 2));
            assertNull(forkShared.fork(QUIET, 2));
        } finally {
            forkShared.quit();
        }

        // Single-parent scope-2 identity replacement + fork(2).
        String singleReplacement = """
                xor tick
                  initial t0 --> t1
                  t1 --> t2
                  t2 --> t2
                A ?
                [ tick.t0 => some A ]
                [ tick.t1 => no A ]
                [ tick.t2 => some A ]
                """;
        assertMatchesUnbroken("single-parent-identity-replacement", singleReplacement, 3, Map.of("A", 2), 2);
        AlloyBackend forkSingle = backend(singleReplacement, 3, true);
        try {
            forkSingle.prepare();
            forkSingle.command(QUIET, "s A 2", List.of("s", "A", "2"), new Repl.Context());
            assertNotNull(forkSingle.next(QUIET));
            assertNotNull(forkSingle.fork(QUIET, 2));
            assertNull(forkSingle.fork(QUIET, 2));
        } finally {
            forkSingle.quit();
        }

        // L1 appears strictly before L0 (tests tie-breaker deactivation on strict first-appearance).
        assertMatchesUnbroken("L1-before-L0", """
                xor tick
                  initial t0 --> t1
                  t1 --> t2
                  t2 --> t2
                abstract final Lane
                  b ?
                final L0 : Lane
                  [ tick.t0 => no b ]
                final L1 : Lane
                  [ tick.t0 => some b ]
                """, 3, Map.of(), null);

        // Period-2 lasso loop (t0 <-> t1).
        assertMatchesUnbroken("period-2-loop", """
                xor tick
                  initial t0 --> t1
                  t1 --> t0
                abstract final Lane
                  b ?
                final L0 : Lane
                final L1 : Lane
                """, 2, Map.of(), null);

        // Two-level nested shared abstract final (Lane -> b ? -> d ?).
        assertMatchesUnbroken("2-level-nested-shared-abstract", """
                xor tick
                  initial t0 --> t1
                  t1 --> t1
                abstract final Lane
                  b ?
                    d ?
                final L0 : Lane
                final L1 : Lane
                """, 2, Map.of(), null);

        // Mixed final + mutable children under abstract final, including nextConfiguration().
        String mixed = """
                xor tick
                  initial t0 --> t1
                  t1 --> t1
                abstract final Lane
                  final tag ?
                  b ?
                final L0 : Lane
                final L1 : Lane
                """;
        assertMatchesUnbroken("mixed-final-and-mutable", mixed, 2, Map.of(), null);
        assertEquals(
                enumerateConfigurations(mixed, 2, false),
                enumerateConfigurations(mixed, 2, true));

        // Optional non-final owners.
        assertMatchesUnbroken("optional-nonfinal-owners", """
                xor tick
                  initial t0 --> t1
                  t1 --> t1
                abstract Lane
                  b ?
                L0 : Lane ?
                L1 : Lane ?
                """, 2, Map.of(), null);
    }

    @Test(timeout = 60000)
    public void staticParentPartitioningPreservesExactCountsAcrossScopeAndCardinalityEdgeCases() throws Exception {
        // User-narrowed child scope (n = 1 < 3 * 1) must not over-constrain ownership.
        assertMatchesUnbroken("static-narrowed-child-scope", """
                abstract Box
                  p ?
                A : Box
                B : Box
                C : Box
                """, null, Map.of("p", 1), 4);

        // User-tightened abstract super-sig scope creating shared atom pools across r1, r2.
        String sharedSuperPool = """
                abstract Req
                abstract Box
                  r1 : Req ?
                  r2 : Req ?
                A : Box
                B : Box
                """;
        // Un-broken Alloy may emit duplicate permutations; compare distinct JSON instances.
        assertEquals(
                enumerateUniqueStaticJson(sharedSuperPool, false, Map.of("Req", 3), 200),
                enumerateUniqueStaticJson(sharedSuperPool, true, Map.of("Req", 3), 200));
        assertEquals(
                enumerateUniqueStaticJson(sharedSuperPool, false, Map.of("Req", 1), 200),
                enumerateUniqueStaticJson(sharedSuperPool, true, Map.of("Req", 1), 200));

        // Upper cardinality > 1 under shared abstract (preserves within-owner sibling symmetry).
        assertMatchesUnbroken("static-card-2-shared-abstract", """
                abstract Box
                  item 0..2
                A : Box
                B : Box
                """, null, Map.of(), 9);

        // Mixed singleton and symmetric owners (preserves symmetry of B 2).
        assertMatchesUnbroken("static-mixed-singleton-and-sym-parent", """
                abstract Base
                  x ?
                A : Base
                B : Base 2
                """, null, Map.of(), 6);

        // References targeting shared abstract descendants + nextConfiguration().
        String refs = """
                abstract Box
                  item ?
                A : Box
                B : Box
                pick -> item ?
                """;
        assertMatchesUnbroken("static-refs-into-shared-abstract", refs, null, Map.of(), 8);
        assertEquals(
                enumerateConfigurations(refs, null, false),
                enumerateConfigurations(refs, null, true));

        // Optional owners with mandatory child.
        assertMatchesUnbroken("static-optional-owners-mandatory-child", """
                abstract Box
                  c
                A : Box ?
                B : Box ?
                """, null, Map.of(), 4);
    }

    @Test(timeout = 60000)
    public void assertionsUnsatCoresNearMissAndXmlImportRemainIntact() throws Exception {
        // Temporal assertion refuted only when L0 spawns a fresh identity at t2.
        String assertionModel = """
                xor tick
                  initial t0 --> t1
                  t1 --> t2
                  t2 --> t2
                abstract final Lane
                  b ?
                final L0 : Lane
                  [ tick.t0 => some b ]
                  [ tick.t1 => no b ]
                  [ tick.t2 => some b ]
                final L1 : Lane
                  [ no b ]
                assert [ tick.t0 => (all x : L0.b | F (tick.t2 && x in L0.b)) ]
                assert [ tick.t0 => some L0.b ]
                """;
        AlloyBackend b = backend(assertionModel, 3, true);
        try {
            b.prepare();
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            Repl.Io io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
            int status = b.checkStatus(io, null, shown -> {});
            String report = out.toString(StandardCharsets.UTF_8);
            assertEquals(report, 2, status);
            assertTrue(report, report.contains("Counterexample of:"));
            assertTrue(report, report.contains("No counterexample:"));
            assertTrue(report, report.contains("2 assertion(s) checked"));

            // XML produced by symmetry-broken solve must round-trip cleanly through AlloyXml.importSolution.
            var shown = b.next(QUIET);
            assertNotNull(shown);
            ToIr.Result ir = ToIr.toIr(assertionModel);
            AlloyGenerator.Translation tr = AlloyGenerator.translate(ir.model(), ir.scopes().orElseThrow().clafers(), 3);
            Map<String, Sugarer.ClaferInfo> namingInfos = new HashMap<>();
            Map<String, String> uids = new HashMap<>();
            tr.alloyNames().forEach((u, a) -> uids.put(a, u));
            for (ClaferSymbol c : ir.names().clafers()) {
                String a = tr.alloyNames().getOrDefault(c.uid(), c.uid());
                namingInfos.put(a, new Sugarer.ClaferInfo(c.name(),
                        c.superClafer().map(s -> tr.alloyNames().getOrDefault(s.uid(), s.uid())).orElse(null),
                        c.reference().flatMap(r -> r.primitive()).orElse(null)));
            }
            Sugarer.Naming naming = new Sugarer.Naming(namingInfos, a -> uids.getOrDefault(a, a), false, false, tr.strings());
            Solution imported = AlloyXml.importSolution(shown.xml(), true, naming);
            assertTrue(imported instanceof Solution.Trace);
        } finally {
            b.quit();
        }

        // Unsatisfiable shared-abstract model must preserve unsat core and near-miss recovery.
        String unsat = """
                abstract Box
                  c ?
                A : Box
                  [ some c ]
                  [ no c ]
                B : Box
                """;
        AlloyBackend ub = backend(unsat, null, true);
        try {
            ub.prepare();
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            Repl.Io io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
            assertNull(ub.next(io));
            String text = out.toString(StandardCharsets.UTF_8);
            assertFalse(text, text.contains("No more"));
            assertTrue(text, text.contains("near-miss example") || text.contains("unsatisfiable"));
        } finally {
            ub.quit();
        }
    }

    @Test(timeout = 30000)
    public void largeDisjointSubSigScopesPruneRedundantBoundsComputerSize() throws Exception {
        // Without pruning tautological BoundsComputer.size(leaf, sc, false) formulas after
        // partitioning disjoint concrete sub-sigs, sc=10 triggers O(10^10) expansion in Kodkod.
        String large = """
                abstract Box
                  x ?
                A : Box 0..10
                B : Box 0..10
                [ #A = 10 && #B = 10 ]
                """;
        AlloyBackend b = backend(large, null, true);
        try {
            b.prepare();
            assertNotNull("Large disjoint sub-sig model should solve immediately", b.next(QUIET));
        } finally {
            b.quit();
        }

        // Exact count check for sc = 3 (4 choices for #A x 4 choices for #B = 16).
        String medium = """
                abstract Box
                A : Box 0..3
                B : Box 0..3
                """;
        assertEquals(16, enumerateAll(medium, null, true, Map.of(), 50));
    }

    @Test(timeout = 30000)
    public void failingSolverIsWrappedAsErrWithSymmetryEnabled() throws Exception {
        SATFactory failingSolver = new SATFactory() {
            @Override public String id() { return "failing-symmetry-test-solver"; }
            @Override public String type() { return "java"; }
            @Override public boolean prover() { return false; }
            @Override public boolean incremental() { return false; }
            @Override public boolean isPresent() { return true; }
            @Override protected SATSolver createSolver() {
                throw new IllegalStateException("simulated solver failure");
            }
        };
        ToIr.Result ir = ToIr.toIr("abstract Box\n  x ?\nA : Box\nB : Box\n");
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        AlloySession session = new AlloySession(failingSolver);
        AlloyBackend b = new AlloyBackend(() -> ir, "failing.cfr", AlloyBackend.Options.Default, session);
        try {
            Err err = assertThrows(Err.class, b::prepare);
            assertTrue(err.toString(), err.toString().contains("simulated solver failure"));
        } finally {
            b.quit();
        }
    }

    @Test(timeout = 30000)
    public void stringAtomsAndRefNamedClafersEnumerateCleanly() throws Exception {
        // Raw Alloy dynamic model with String atoms must not crash with NumberFormatException.
        AlloySession session = new AlloySession();
        session.load("""
                one sig root { var r_s : set String }
                fact { always (r_s in root -> ("a" + "b")) and always (lone root.r_s) }
                run {} for 1 but 1..1 steps
                """);
        session.resolve();
        int rawTraces = 0;
        while (session.next().isPresent()) {
            rawTraces++;
            assertTrue("Unexpected trace count", rawTraces <= 5);
        }
        assertEquals(3, rawTraces);

        // Top-level clafer named *_ref has containment field r_my_ref on root, which must not
        // be misclassified as a reference field restricted by alive (root is not in alive).
        String refNamed = """
                xor tick
                  initial t0 --> t1
                  t1 --> t1
                my_ref ?
                """;
        assertMatchesUnbroken("top-level-my_ref", refNamed, 2, Map.of(), 4);

        // Clafers named r_a -> int and a_ref under a shared abstract must not collide in
        // containment-field detection.
        String rPrefixed = """
                xor tick
                  initial t0 --> t1
                  t1 --> t1
                abstract final Box
                  r_a -> int ?
                  [ some r_a => r_a = 1 ]
                  a_ref ?
                  [ tick.t0 => (no r_a && no a_ref) ]
                final P : Box
                final Q : Box
                """;
        assertMatchesUnbroken("r-prefixed-and-ref-suffixed-shared", rPrefixed, 2, Map.of(), 16);
    }

    private static String crc16AbstractLaneModel() {
        return """
                final Poly
                    final p0 ?
                    final p1 ?
                    final p2 ?
                    final p3 ?
                    final p4 ?
                    final p5 ?
                    final p6 ?
                    final p7 ?
                    final p8 ?
                    final p9 ?
                    final p10 ?
                    final p11 ?
                    final p12 ?
                    final p13 ?
                    final p14 ?
                    final p15 ?
                final reflectIn ?
                final initOnes ?
                final xorOut ?
                final reflectOut ?
                xor tick
                    initial t0 --> t1
                    t1 --> t2
                    t2 --> t3
                    t3 --> t4
                    t4 --> t5
                    t5 --> t6
                    t6 --> t7
                    t7 --> t8
                    t8 --> t8
                abstract final Crc16Lane
                    b0 ?
                    b1 ?
                    b2 ?
                    b3 ?
                    b4 ?
                    b5 ?
                    b6 ?
                    b7 ?
                    b8 ?
                    b9 ?
                    b10 ?
                    b11 ?
                    b12 ?
                    b13 ?
                    b14 ?
                    b15 ?
                    [ !tick.t8 => ((X b0) <=> (b1 <=> !(b0 && Poly.p0))) ]
                    [ !tick.t8 => ((X b1) <=> (b2 <=> !(b0 && Poly.p1))) ]
                    [ !tick.t8 => ((X b2) <=> (b3 <=> !(b0 && Poly.p2))) ]
                    [ !tick.t8 => ((X b3) <=> (b4 <=> !(b0 && Poly.p3))) ]
                    [ !tick.t8 => ((X b4) <=> (b5 <=> !(b0 && Poly.p4))) ]
                    [ !tick.t8 => ((X b5) <=> (b6 <=> !(b0 && Poly.p5))) ]
                    [ !tick.t8 => ((X b6) <=> (b7 <=> !(b0 && Poly.p6))) ]
                    [ !tick.t8 => ((X b7) <=> (b8 <=> !(b0 && Poly.p7))) ]
                    [ !tick.t8 => ((X b8) <=> (b9 <=> !(b0 && Poly.p8))) ]
                    [ !tick.t8 => ((X b9) <=> (b10 <=> !(b0 && Poly.p9))) ]
                    [ !tick.t8 => ((X b10) <=> (b11 <=> !(b0 && Poly.p10))) ]
                    [ !tick.t8 => ((X b11) <=> (b12 <=> !(b0 && Poly.p11))) ]
                    [ !tick.t8 => ((X b12) <=> (b13 <=> !(b0 && Poly.p12))) ]
                    [ !tick.t8 => ((X b13) <=> (b14 <=> !(b0 && Poly.p13))) ]
                    [ !tick.t8 => ((X b14) <=> (b15 <=> !(b0 && Poly.p14))) ]
                    [ !tick.t8 => ((X b15) <=> (b0 && Poly.p15)) ]
                    [ tick.t8 => ((X b0) <=> b0) ]
                    [ tick.t8 => ((X b1) <=> b1) ]
                    [ tick.t8 => ((X b2) <=> b2) ]
                    [ tick.t8 => ((X b3) <=> b3) ]
                    [ tick.t8 => ((X b4) <=> b4) ]
                    [ tick.t8 => ((X b5) <=> b5) ]
                    [ tick.t8 => ((X b6) <=> b6) ]
                    [ tick.t8 => ((X b7) <=> b7) ]
                    [ tick.t8 => ((X b8) <=> b8) ]
                    [ tick.t8 => ((X b9) <=> b9) ]
                    [ tick.t8 => ((X b10) <=> b10) ]
                    [ tick.t8 => ((X b11) <=> b11) ]
                    [ tick.t8 => ((X b12) <=> b12) ]
                    [ tick.t8 => ((X b13) <=> b13) ]
                    [ tick.t8 => ((X b14) <=> b14) ]
                    [ tick.t8 => ((X b15) <=> b15) ]
                final S0 : Crc16Lane
                    [ tick.t0 => (b0 <=> (initOnes <=> !reflectIn)) ]
                    [ tick.t0 => (b1 <=> initOnes) ]
                    [ tick.t0 => (b2 <=> initOnes) ]
                    [ tick.t0 => (b3 <=> initOnes) ]
                    [ tick.t0 => (b4 <=> initOnes) ]
                    [ tick.t0 => (b5 <=> initOnes) ]
                    [ tick.t0 => (b6 <=> initOnes) ]
                    [ tick.t0 => (b7 <=> (initOnes <=> reflectIn)) ]
                    [ tick.t0 => (b8 <=> initOnes) ]
                    [ tick.t0 => (b9 <=> initOnes) ]
                    [ tick.t0 => (b10 <=> initOnes) ]
                    [ tick.t0 => (b11 <=> initOnes) ]
                    [ tick.t0 => (b12 <=> initOnes) ]
                    [ tick.t0 => (b13 <=> initOnes) ]
                    [ tick.t0 => (b14 <=> initOnes) ]
                    [ tick.t0 => (b15 <=> initOnes) ]
                    [ tick.t8 => (b0 <=> !xorOut) ]
                    [ tick.t8 => (b1 <=> (reflectOut <=> xorOut)) ]
                    [ tick.t8 => (b2 <=> xorOut) ]
                    [ tick.t8 => (b3 <=> xorOut) ]
                    [ tick.t8 => (b4 <=> xorOut) ]
                    [ tick.t8 => (b5 <=> xorOut) ]
                    [ tick.t8 => (b6 <=> (reflectOut <=> !xorOut)) ]
                    [ tick.t8 => (b7 <=> (reflectOut <=> !xorOut)) ]
                    [ tick.t8 => (b8 <=> (reflectOut <=> xorOut)) ]
                    [ tick.t8 => (b9 <=> (reflectOut <=> xorOut)) ]
                    [ tick.t8 => (b10 <=> xorOut) ]
                    [ tick.t8 => (b11 <=> xorOut) ]
                    [ tick.t8 => (b12 <=> xorOut) ]
                    [ tick.t8 => (b13 <=> xorOut) ]
                    [ tick.t8 => (b14 <=> (reflectOut <=> !xorOut)) ]
                    [ tick.t8 => (b15 <=> !xorOut) ]
                final S1 : Crc16Lane
                    [ tick.t0 => (b0 <=> initOnes) ]
                    [ tick.t0 => (b1 <=> (initOnes <=> !reflectIn)) ]
                    [ tick.t0 => (b2 <=> initOnes) ]
                    [ tick.t0 => (b3 <=> initOnes) ]
                    [ tick.t0 => (b4 <=> initOnes) ]
                    [ tick.t0 => (b5 <=> initOnes) ]
                    [ tick.t0 => (b6 <=> (initOnes <=> reflectIn)) ]
                    [ tick.t0 => (b7 <=> initOnes) ]
                    [ tick.t0 => (b8 <=> initOnes) ]
                    [ tick.t0 => (b9 <=> initOnes) ]
                    [ tick.t0 => (b10 <=> initOnes) ]
                    [ tick.t0 => (b11 <=> initOnes) ]
                    [ tick.t0 => (b12 <=> initOnes) ]
                    [ tick.t0 => (b13 <=> initOnes) ]
                    [ tick.t0 => (b14 <=> initOnes) ]
                    [ tick.t0 => (b15 <=> initOnes) ]
                    [ tick.t8 => (b0 <=> !xorOut) ]
                    [ tick.t8 => (b1 <=> (reflectOut <=> xorOut)) ]
                    [ tick.t8 => (b2 <=> xorOut) ]
                    [ tick.t8 => (b3 <=> xorOut) ]
                    [ tick.t8 => (b4 <=> xorOut) ]
                    [ tick.t8 => (b5 <=> xorOut) ]
                    [ tick.t8 => (b6 <=> xorOut) ]
                    [ tick.t8 => (b7 <=> !xorOut) ]
                    [ tick.t8 => (b8 <=> !xorOut) ]
                    [ tick.t8 => (b9 <=> xorOut) ]
                    [ tick.t8 => (b10 <=> xorOut) ]
                    [ tick.t8 => (b11 <=> xorOut) ]
                    [ tick.t8 => (b12 <=> xorOut) ]
                    [ tick.t8 => (b13 <=> xorOut) ]
                    [ tick.t8 => (b14 <=> (reflectOut <=> !xorOut)) ]
                    [ tick.t8 => (b15 <=> !xorOut) ]
                """;
    }

    private static String zebraOneHot5Model() {
        return """
                abstract OneHot5
                    xor pos
                        p1
                        p2
                        p3
                        p4
                        p5
                ZebraSAT
                    Yellow : OneHot5
                    Blue : OneHot5
                    Red : OneHot5
                    Ivory : OneHot5
                    Green : OneHot5
                    [ Yellow.pos.p1 || Blue.pos.p1 || Red.pos.p1 || Ivory.pos.p1 || Green.pos.p1 ]
                    [ Yellow.pos.p2 || Blue.pos.p2 || Red.pos.p2 || Ivory.pos.p2 || Green.pos.p2 ]
                    [ Yellow.pos.p3 || Blue.pos.p3 || Red.pos.p3 || Ivory.pos.p3 || Green.pos.p3 ]
                    [ Yellow.pos.p4 || Blue.pos.p4 || Red.pos.p4 || Ivory.pos.p4 || Green.pos.p4 ]
                    [ Yellow.pos.p5 || Blue.pos.p5 || Red.pos.p5 || Ivory.pos.p5 || Green.pos.p5 ]
                    Norwegian : OneHot5
                    Ukrainian : OneHot5
                    Englishman : OneHot5
                    Spaniard : OneHot5
                    Japanese : OneHot5
                    [ Norwegian.pos.p1 || Ukrainian.pos.p1 || Englishman.pos.p1 || Spaniard.pos.p1 || Japanese.pos.p1 ]
                    [ Norwegian.pos.p2 || Ukrainian.pos.p2 || Englishman.pos.p2 || Spaniard.pos.p2 || Japanese.pos.p2 ]
                    [ Norwegian.pos.p3 || Ukrainian.pos.p3 || Englishman.pos.p3 || Spaniard.pos.p3 || Japanese.pos.p3 ]
                    [ Norwegian.pos.p4 || Ukrainian.pos.p4 || Englishman.pos.p4 || Spaniard.pos.p4 || Japanese.pos.p4 ]
                    [ Norwegian.pos.p5 || Ukrainian.pos.p5 || Englishman.pos.p5 || Spaniard.pos.p5 || Japanese.pos.p5 ]
                    Water : OneHot5
                    Tea : OneHot5
                    Milk : OneHot5
                    OrangeJuice : OneHot5
                    Coffee : OneHot5
                    [ Water.pos.p1 || Tea.pos.p1 || Milk.pos.p1 || OrangeJuice.pos.p1 || Coffee.pos.p1 ]
                    [ Water.pos.p2 || Tea.pos.p2 || Milk.pos.p2 || OrangeJuice.pos.p2 || Coffee.pos.p2 ]
                    [ Water.pos.p3 || Tea.pos.p3 || Milk.pos.p3 || OrangeJuice.pos.p3 || Coffee.pos.p3 ]
                    [ Water.pos.p4 || Tea.pos.p4 || Milk.pos.p4 || OrangeJuice.pos.p4 || Coffee.pos.p4 ]
                    [ Water.pos.p5 || Tea.pos.p5 || Milk.pos.p5 || OrangeJuice.pos.p5 || Coffee.pos.p5 ]
                    Kools : OneHot5
                    Chesterfield : OneHot5
                    OldGold : OneHot5
                    LuckyStrike : OneHot5
                    Parliament : OneHot5
                    [ Kools.pos.p1 || Chesterfield.pos.p1 || OldGold.pos.p1 || LuckyStrike.pos.p1 || Parliament.pos.p1 ]
                    [ Kools.pos.p2 || Chesterfield.pos.p2 || OldGold.pos.p2 || LuckyStrike.pos.p2 || Parliament.pos.p2 ]
                    [ Kools.pos.p3 || Chesterfield.pos.p3 || OldGold.pos.p3 || LuckyStrike.pos.p3 || Parliament.pos.p3 ]
                    [ Kools.pos.p4 || Chesterfield.pos.p4 || OldGold.pos.p4 || LuckyStrike.pos.p4 || Parliament.pos.p4 ]
                    [ Kools.pos.p5 || Chesterfield.pos.p5 || OldGold.pos.p5 || LuckyStrike.pos.p5 || Parliament.pos.p5 ]
                    Fox : OneHot5
                    Horse : OneHot5
                    Snails : OneHot5
                    Dog : OneHot5
                    ZebraPet : OneHot5
                    [ Fox.pos.p1 || Horse.pos.p1 || Snails.pos.p1 || Dog.pos.p1 || ZebraPet.pos.p1 ]
                    [ Fox.pos.p2 || Horse.pos.p2 || Snails.pos.p2 || Dog.pos.p2 || ZebraPet.pos.p2 ]
                    [ Fox.pos.p3 || Horse.pos.p3 || Snails.pos.p3 || Dog.pos.p3 || ZebraPet.pos.p3 ]
                    [ Fox.pos.p4 || Horse.pos.p4 || Snails.pos.p4 || Dog.pos.p4 || ZebraPet.pos.p4 ]
                    [ Fox.pos.p5 || Horse.pos.p5 || Snails.pos.p5 || Dog.pos.p5 || ZebraPet.pos.p5 ]
                    [ (Englishman.pos.p1 <=> Red.pos.p1) && (Englishman.pos.p2 <=> Red.pos.p2) && (Englishman.pos.p3 <=> Red.pos.p3) && (Englishman.pos.p4 <=> Red.pos.p4) && (Englishman.pos.p5 <=> Red.pos.p5) ]
                    [ (Spaniard.pos.p1 <=> Dog.pos.p1) && (Spaniard.pos.p2 <=> Dog.pos.p2) && (Spaniard.pos.p3 <=> Dog.pos.p3) && (Spaniard.pos.p4 <=> Dog.pos.p4) && (Spaniard.pos.p5 <=> Dog.pos.p5) ]
                    [ (Coffee.pos.p1 <=> Green.pos.p1) && (Coffee.pos.p2 <=> Green.pos.p2) && (Coffee.pos.p3 <=> Green.pos.p3) && (Coffee.pos.p4 <=> Green.pos.p4) && (Coffee.pos.p5 <=> Green.pos.p5) ]
                    [ (Ukrainian.pos.p1 <=> Tea.pos.p1) && (Ukrainian.pos.p2 <=> Tea.pos.p2) && (Ukrainian.pos.p3 <=> Tea.pos.p3) && (Ukrainian.pos.p4 <=> Tea.pos.p4) && (Ukrainian.pos.p5 <=> Tea.pos.p5) ]
                    [ (OldGold.pos.p1 <=> Snails.pos.p1) && (OldGold.pos.p2 <=> Snails.pos.p2) && (OldGold.pos.p3 <=> Snails.pos.p3) && (OldGold.pos.p4 <=> Snails.pos.p4) && (OldGold.pos.p5 <=> Snails.pos.p5) ]
                    [ (Kools.pos.p1 <=> Yellow.pos.p1) && (Kools.pos.p2 <=> Yellow.pos.p2) && (Kools.pos.p3 <=> Yellow.pos.p3) && (Kools.pos.p4 <=> Yellow.pos.p4) && (Kools.pos.p5 <=> Yellow.pos.p5) ]
                    [ (LuckyStrike.pos.p1 <=> OrangeJuice.pos.p1) && (LuckyStrike.pos.p2 <=> OrangeJuice.pos.p2) && (LuckyStrike.pos.p3 <=> OrangeJuice.pos.p3) && (LuckyStrike.pos.p4 <=> OrangeJuice.pos.p4) && (LuckyStrike.pos.p5 <=> OrangeJuice.pos.p5) ]
                    [ (Japanese.pos.p1 <=> Parliament.pos.p1) && (Japanese.pos.p2 <=> Parliament.pos.p2) && (Japanese.pos.p3 <=> Parliament.pos.p3) && (Japanese.pos.p4 <=> Parliament.pos.p4) && (Japanese.pos.p5 <=> Parliament.pos.p5) ]
                    [ Milk.pos.p3 ]
                    [ Norwegian.pos.p1 ]
                    [ (Ivory.pos.p1 && Green.pos.p2) || (Ivory.pos.p2 && Green.pos.p3) || (Ivory.pos.p3 && Green.pos.p4) || (Ivory.pos.p4 && Green.pos.p5) ]
                    [ (Chesterfield.pos.p1 && Fox.pos.p2) || (Chesterfield.pos.p2 && (Fox.pos.p1 || Fox.pos.p3)) || (Chesterfield.pos.p3 && (Fox.pos.p2 || Fox.pos.p4)) || (Chesterfield.pos.p4 && (Fox.pos.p3 || Fox.pos.p5)) || (Chesterfield.pos.p5 && Fox.pos.p4) ]
                    [ (Kools.pos.p1 && Horse.pos.p2) || (Kools.pos.p2 && (Horse.pos.p1 || Horse.pos.p3)) || (Kools.pos.p3 && (Horse.pos.p2 || Horse.pos.p4)) || (Kools.pos.p4 && (Horse.pos.p3 || Horse.pos.p5)) || (Kools.pos.p5 && Horse.pos.p4) ]
                    [ (Norwegian.pos.p1 && Blue.pos.p2) || (Norwegian.pos.p2 && (Blue.pos.p1 || Blue.pos.p3)) || (Norwegian.pos.p3 && (Blue.pos.p2 || Blue.pos.p4)) || (Norwegian.pos.p4 && (Blue.pos.p3 || Blue.pos.p5)) || (Norwegian.pos.p5 && Blue.pos.p4) ]
                """;
    }
}
