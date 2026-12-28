package org.clafer.frontend;

import java.io.ByteArrayOutputStream;
import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.List;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.ig.Repl;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #323: a quantified, let-bound, or comprehension local with
 * the same name as a child clafer must not capture the child relation on the
 * right-hand side of a join or inside relational operators (closure/inverse/rclosure)
 * in Z3, Alloy, or Choco.
 */
public class LocalJoinShadowingTest {

    private static int countChoco(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope, ClaferOption.Default);
        int count = 0;
        while (solver.find()) {
            count++;
        }
        return count;
    }

    private static int countZ3(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var options = new Z3Options(
                Map.of(),
                BigInteger.valueOf(-16),
                BigInteger.valueOf(15),
                0,
                0,
                10000,
                false,
                false,
                256,
                1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, options)) {
            int count = 0;
            while (z3.next(quiet) != null) {
                count++;
            }
            return count;
        }
    }

    private static int countAlloy(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
        var session = Z3TemporalConformanceTest.alloy(translation.code(), 4, 2);
        int count = 0;
        while (session.next().isPresent()) {
            count++;
        }
        return count;
    }

    @Test
    public void localShadowingChildMatchesRenamedAcrossAllBackends() throws Exception {
        String[][] pairs = {
            // Issue #323 exact reproducer
            {
                """
                a
                    b 2
                        c ?
                [ all c : a.b | some c.c || no c.c ]
                """,
                """
                a
                    b 2
                        c ?
                [ all q : a.b | some q.c || no q.c ]
                """
            },
            // Non-tautological constraint verifying c.c navigates to child c
            {
                """
                a
                    b 2
                        c ?
                [ all c : a.b | some c.c ]
                """,
                """
                a
                    b 2
                        c ?
                [ all q : a.b | some q.c ]
                """
            },
            // Local shadows intermediate or leaf child in outer path a.b.c
            {
                """
                a
                    b 2
                        c ?
                [ all b : a.b | some a.b.c ]
                """,
                """
                a
                    b 2
                        c ?
                [ all q : a.b | some a.b.c ]
                """
            },
            {
                """
                a
                    b 2
                        c ?
                [ all c : a.b | some a.b.c ]
                """,
                """
                a
                    b 2
                        c ?
                [ all q : a.b | some a.b.c ]
                """
            },
            // Let binding with same name as child
            {
                """
                a
                    b 2
                        c ?
                [ let c = a.b in some c.c ]
                """,
                """
                a
                    b 2
                        c ?
                [ let q = a.b in some q.c ]
                """
            },
            // Filtered comprehension local with same name as child
            {
                """
                a
                    b 2
                        c ?
                [ (sum c : a.b where some c.c | 1) = 1 ]
                """,
                """
                a
                    b 2
                        c ?
                [ (sum q : a.b where some q.c | 1) = 1 ]
                """
            },
            // Child reference dereference (explicit and implicit) under shadowed local
            {
                """
                a
                    b 2
                        c -> integer ?
                        [ some c => (c.dref >= 0 && c.dref <= 1) ]
                [ all c : a.b | some c.c => c.c.dref = 1 ]
                """,
                """
                a
                    b 2
                        c -> integer ?
                        [ some c => (c.dref >= 0 && c.dref <= 1) ]
                [ all q : a.b | some q.c => q.c.dref = 1 ]
                """
            },
            {
                """
                a
                    b 2
                        c -> integer ?
                        [ some c => (c.dref >= 0 && c.dref <= 1) ]
                [ all c : a.b | some c.c => c.c = 1 ]
                """,
                """
                a
                    b 2
                        c -> integer ?
                        [ some c => (c.dref >= 0 && c.dref <= 1) ]
                [ all q : a.b | some q.c => q.c = 1 ]
                """
            },
            // Relational closure with local named after child relation
            {
                """
                abstract Node
                    edge -> Node ?
                N : Node 2
                [ all edge : N | some edge.closure(Node.edge) ]
                """,
                """
                abstract Node
                    edge -> Node ?
                N : Node 2
                [ all q : N | some q.closure(Node.edge) ]
                """
            }
        };

        for (String[] pair : pairs) {
            String shadowed = pair[0];
            String renamed = pair[1];
            assertEquals("Choco mismatch:\n" + shadowed, countChoco(renamed), countChoco(shadowed));
            assertEquals("Z3 mismatch:\n" + shadowed, countZ3(renamed), countZ3(shadowed));
            assertEquals("Alloy mismatch:\n" + shadowed, countAlloy(renamed), countAlloy(shadowed));
        }
    }

    @Test
    public void alloySpecialAndReservedLocalNamesDoNotCaptureOrFail() throws Exception {
        String aliveShadow = """
                a ?
                b
                [ all alive_a : b | no a ]
                """;
        assertEquals(1, countChoco(aliveShadow));
        assertEquals(1, countZ3(aliveShadow));
        assertEquals(1, countAlloy(aliveShadow));

        String keywordShadow = """
                a
                    b 2
                        c ?
                [ all sig : a.b | some sig.c ]
                """;
        assertEquals(1, countChoco(keywordShadow));
        assertEquals(1, countZ3(keywordShadow));
        assertEquals(1, countAlloy(keywordShadow));
    }

    @Test
    public void temporalShadowedJoinWorksInZ3AndAlloy() throws Exception {
        String temporal = """
                a
                    b 2
                        c ?
                [ G (all c : a.b | some c.c) ]
                assert [ G (all c : a.b | some c.c || no c.c) ]
                """;
        var input = ToIr.toIr(temporal);
        assertEquals(List.of(), input.messages());

        // Z3 temporal solve + assertion check
        var z3Opts = new Z3Options(Map.of(), BigInteger.valueOf(-16), BigInteger.valueOf(15),
                10000, 0, 10000, true, false, 256, 2);
        var z3Out = new ByteArrayOutputStream();
        var z3Io = new Repl.Io(null, new PrintStream(z3Out), new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, z3Opts)) {
            assertNotNull("Z3 temporal model should have a trace", z3.nextTrace());
            z3.check(z3Io, null, shown -> {});
        }
        String z3Report = z3Out.toString();
        assertTrue("Expected Z3 assertion to hold or be proved, got:\n" + z3Report,
                z3Report.contains("holds") || z3Report.contains("proved"));

        // Alloy temporal translation + solve + assertion check
        var translated = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
        assertTrue(translated.code(), translated.code().contains("c.@r_c"));
        assertTrue("Alloy temporal model should have a trace",
                Z3TemporalConformanceTest.alloy(translated.code(), 4, 2).next().isPresent());
        var alloyOut = new ByteArrayOutputStream();
        var alloyIo = new Repl.Io(null, new PrintStream(alloyOut), new PrintStream(OutputStream.nullOutputStream()));
        AlloyBackend alloy = new AlloyBackend(() -> input, "model.cfr",
                new AlloyBackend.Options(2, false, false));
        alloy.check(alloyIo, null, shown -> {});
        String alloyReport = alloyOut.toString();
        assertTrue("Expected Alloy assertion to pass, got:\n" + alloyReport,
                alloyReport.contains("No counterexample"));
    }
}
