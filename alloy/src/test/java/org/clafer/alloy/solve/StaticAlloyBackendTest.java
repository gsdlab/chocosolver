package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.OutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashSet;
import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;

public class StaticAlloyBackendTest {
    private final Repl.Io quiet = new Repl.Io(null, new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private AlloyBackend backend(String source) throws Exception {
        var ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        return new AlloyBackend(() -> ir, "static.cfr", new AlloyBackend.Options(4, true, false));
    }

    private void count(String source, int expected) throws Exception {
        AlloyBackend backend = backend(source);
        try {
            assertFalse("Static declarations must not produce traces", backend.isDynamic());
            backend.prepare();
            var instances = new HashSet<String>();
            int count = 0;
            for (var shown = backend.next(quiet); shown != null; shown = backend.next(quiet)) {
                assertTrue(shown.solution() instanceof Solution.Instance);
                String json = JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo);
                assertTrue("Invisible atoms produced a duplicate instance: " + json, instances.add(json));
                assertTrue("Too many instances of " + source, ++count <= expected);
            }
            assertEquals(source, expected, count);
        } finally { backend.quit(); }
    }

    @Test(timeout = 60000) public void finiteStaticModelsHaveOnlyTheirVisibleInstances() throws Exception {
        count("", 1);
        count("A ?\n", 2);
        count("A 3\n", 1);
        count("P\n  child ?\n", 2);
        count("P ?\n  child ?\n", 3);
        count("abstract Base\n  child 2\nA : Base\n", 1);
        count("enum Color = Red | Blue\nx -> Color\n", 2);
        count("A -> integer\n[ A = 0 || A = 1 ]\n", 2);
        count("A 2\n[ some a : A | some a ]\n", 1);
        count("A\n[ no A ]\n", 0);
    }

    @Test public void capturedSetsSurviveScopeRecompilation() throws Exception {
        AlloyBackend backend = backend("A *\n[ let chosen = A in #chosen = 2 ]\n");
        try {
            backend.prepare();
            backend.command(quiet, "s A 1", List.of("s", "A", "1"), new Repl.Context());
            assertNull(backend.next(quiet));
            backend.command(quiet, "s A 2", List.of("s", "A", "2"), new Repl.Context());
            var shown = backend.next(quiet);
            assertNotNull(shown);
            assertTrue(shown.solution() instanceof Solution.Instance);
            assertTrue(JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo).contains("\"uid\":\"A$2\""));
            assertNull(backend.next(quiet));
            assertFalse(backend.isDynamic());
        } finally { backend.quit(); }
    }

    @Test(timeout = 60000) public void negativeReferenceTargetsAreLiteralFieldBounds() throws Exception {
        for (String target : List.of("(-1) ++ 1", "(-1) ++ (2 * 3)")) {
            count("x -> " + target + "\n", 2);
            for (int value : List.of(-1, target.contains("*") ? 6 : 1)) {
                count("x -> " + target + "\n[ x = " + value + " ]\n", 1);
            }
            count("x -> " + target + "\n[ x = 0 ]\n", 0);
        }
    }

    @Test(timeout = 60000) public void staticEncodingPreservesSymmetryBreaking() throws Exception {
        // Parent-partitioned atom binding eliminates duplicate shared-abstract permutations,
        // matching Choco-solver and Z3's exact non-isomorphic instance counts (1, 1, 2).
        for (var model : java.util.Map.of("telematics.cfr", 1, "Telematics_PLA.cfr", 1,
                "ClaferToolsDemo_Variant_Derivation.cfr", 2).entrySet()) {
            String source = Files.readString(Path.of(System.getProperty("clafer.dir"),
                    "test", "positive", model.getKey()));
            AlloyBackend backend = backend(source);
            try {
                backend.prepare();
                int count = 0;
                while (backend.next(quiet) != null) {
                    assertTrue(model.getKey() + " repeats additional symmetric instances", ++count <= model.getValue());
                }
                assertEquals(model.getKey(), model.getValue().intValue(), count);
            } finally { backend.quit(); }
        }
    }

    @Test(timeout = 60000) public void flattenedNestedSiblingReferencesKeepTheirInstances() throws Exception {
        count("""
                //# OPTIONS --flatten-inheritance
                abstract Svc
                abstract Server
                  m : Svc ?
                    [this in services]
                  services -> Svc *
                Task
                  a : Server
                  b : Server
                  [#a.services = 1]
                """, 5);
    }

    @Test public void failedReloadPreservesActiveModelAndCapturedConstraints() throws Exception {
        String[] source = {"A *\n[ let chosen = A in #chosen = 1 ]\n"};
        AlloyBackend backend = new AlloyBackend(() -> ToIr.toIr(source[0]), "reload.cfr",
                new AlloyBackend.Options(4, true, false));
        try {
            backend.prepare();
            source[0] = "A *\n<< maximize #A >>\n";
            var err = new java.io.ByteArrayOutputStream();
            var io = new Repl.Io(null, new PrintStream(OutputStream.nullOutputStream()), new PrintStream(err));
            backend.command(io, "r", List.of("r"), new Repl.Context());
            assertTrue(err.toString(), err.toString().contains("Alloy does not optimize objectives"));
            backend.command(quiet, "s A 2", List.of("s", "A", "2"), new Repl.Context());
            var first = backend.next(quiet);
            assertNotNull(first);
            assertTrue(JsonGenerator.solutionJSON(first.solution(), backend::jsonInfo).contains("\"uid\":\"A$1\""));
            assertNull("Rejected reload must not replace the active captured constraint", backend.next(quiet));
        } finally { backend.quit(); }
    }

    @Test(timeout = 60000) public void staticEncodingHandlesHierarchyParentUnextendedAbstractAndEscapes() throws Exception {
        String model = """
                abstract Empty
                abstract Base
                  flag ?
                abstract Sub : Base
                A : Sub
                  child ?
                    [ some parent.flag ]
                B : Base
                link -> Base
                """;
        var ir = ToIr.toIr(model);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        String als = AlloyGenerator.translate(ir.model(), ir.scopes().orElseThrow().clafers(), 10).code();
        assertTrue(als, als.contains("p_A"));
        assertTrue(als, als.contains("fun alive_Base"));
        assertTrue(als, als.contains("Empty = alive_Empty"));
        // A.flag=0 => child=0 (1); A.flag=1 => child in {0,1} (2); B.flag in {0,1} (2); link in {A,B} (2) => 3*2*2 = 12
        count(model, 12);

        // Raw Alloy escapes can still refer to alive_* functions.
        String escaped = "A ?\n[alloy|fact { some alive_A }|]\n";
        var escIr = ToIr.toIr(escaped);
        assertTrue(escIr.messages().toString(), escIr.messages().isEmpty());
        assertTrue(AlloyGenerator.translate(escIr.model(), escIr.scopes().orElseThrow().clafers(), 10,
                AlloyGenerator.escapes(escaped)).code().contains("fun alive_A"));
        count(escaped, 1);
    }

    @Test(timeout = 60000) public void twoLevelIntermediateAbstractScopesSolveQuicklyAndRespectTightUserScopes() throws Exception {
        StringBuilder sb = new StringBuilder();
        sb.append("abstract Req\n");
        for (int g = 0; g < 7; g++) sb.append("abstract Group").append(g).append(" : Req\n");
        for (int i = 0; i < 35; i++) sb.append("r_").append(i).append(" : Group").append(i % 7).append("\n");
        sb.append("assert [ some r_0 ]\n");
        sb.append("assert [ no r_0 ]\n");
        AlloyBackend backend = backend(sb.toString());
        try {
            backend.prepare();
            assertNotNull(backend.next(quiet));
            var out = new ByteArrayOutputStream();
            var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
            backend.check(io, null, shown -> {});
            String report = out.toString(StandardCharsets.UTF_8);
            assertTrue(report, report.contains("No counterexample:"));
            assertTrue(report, report.contains("Counterexample of:"));
            assertTrue(report, report.contains("2 assertion(s) checked within the scopes: 1"));
        } finally { backend.quit(); }

        // A user-tightened intermediate abstract scope smaller than the sum of its concrete children must be enforced.
        String tight = "abstract Req\nabstract ProofReq : Req\nr1 : ProofReq ?\nr2 : ProofReq ?\nr3 : ProofReq ?\n";
        AlloyBackend tightBackend = backend(tight);
        try {
            tightBackend.prepare();
            tightBackend.command(quiet, "s ProofReq 2", List.of("s", "ProofReq", "2"), new Repl.Context());
            int found2 = 0;
            while (tightBackend.next(quiet) != null) found2++;
            // Subsets of {r1, r2, r3} of size <= 2: all 8 minus {r1, r2, r3} => 7 instances.
            assertEquals(7, found2);
            tightBackend.command(quiet, "s ProofReq 1", List.of("s", "ProofReq", "1"), new Repl.Context());
            int found1 = 0;
            while (tightBackend.next(quiet) != null) found1++;
            // Subsets of {r1, r2, r3} of size <= 1: {}, {r1}, {r2}, {r3} => 4 instances.
            assertEquals(4, found1);
        } finally { tightBackend.quit(); }
    }

    @Test(timeout = 60000) public void manyAtomStaticNextAndNextConfigurationStayLinear() throws Exception {
        StringBuilder sb = new StringBuilder();
        sb.append("optFlag ?\n");
        for (int i = 0; i < 120; i++) {
            sb.append("item_").append(i).append("\n  a\n  b\n");
        }
        AlloySession session = new AlloySession();
        var ir = ToIr.toIr(sb.toString());
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        AlloyBackend backend = new AlloyBackend(() -> ir, "many.cfr",
                new AlloyBackend.Options(4, true, false), session);
        try {
            backend.prepare();
            assertNotNull(backend.next(quiet));
            // Trigger sameStates via nextConfiguration() over 360+ live atoms.
            assertTrue(session.nextConfiguration().isPresent());
            assertTrue(session.nextConfiguration().isEmpty());
        } finally { backend.quit(); }
    }
}
