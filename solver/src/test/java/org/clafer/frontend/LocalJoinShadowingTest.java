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
 * in Z3, Alloy, or Choco-solver.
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
            // Relational closure with local named after child relation (qualified and unqualified)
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
            },
            {
                """
                abstract Node
                    edge -> Node ?
                N : Node 2
                [ all edge : N | some edge.closure(edge) ]
                """,
                """
                abstract Node
                    edge -> Node ?
                N : Node 2
                [ all q : N | some q.closure(edge) ]
                """
            },
            // Relational inverse on non-top-level child shadowed by local
            {
                """
                a
                    b 2
                        c ?
                [ all c : a.b | some (c.c).inverse(b.c) ]
                """,
                """
                a
                    b 2
                        c ?
                [ all q : a.b | some (q.c).inverse(b.c) ]
                """
            },
            // All five quantifiers (all, some, one, lone, no) on inherited child including empty configurations
            {
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ all c : a.b | some c.c || no c.c ]
                """,
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ all q : a.b | some q.c || no q.c ]
                """
            },
            {
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ some c : a.b | some c.c ]
                """,
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ some q : a.b | some q.c ]
                """
            },
            {
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ one c : a.b | some c.c ]
                """,
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ one q : a.b | some q.c ]
                """
            },
            {
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ lone c : a.b | some c.c ]
                """,
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ lone q : a.b | some q.c ]
                """
            },
            {
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ no c : a.b | some c.c ]
                """,
                """
                abstract Base
                    c ?
                a
                    b : Base 2
                [ no q : a.b | some q.c ]
                """
            },
            // Disjoint quantifier pairs with locals matching distinct child names (Z3 symmetry check)
            {
                """
                a
                    b 2
                        c ?
                        d ?
                [ all disj c; d : a.b | some c.c <=> some d.d ]
                """,
                """
                a
                    b 2
                        c ?
                        d ?
                [ all disj p; q : a.b | some p.c <=> some q.d ]
                """
            },
            {
                """
                a
                    b 2
                        c ?
                        d ?
                [ all disj c; d : a.b | some c.d <=> some d.c ]
                """,
                """
                a
                    b 2
                        c ?
                        d ?
                [ all disj p; q : a.b | some p.d <=> some q.c ]
                """
            },
            {
                """
                a
                    b 2
                        c ?
                        d ?
                [ some disj c; d : a.b | some c.c && some d.d ]
                """,
                """
                a
                    b 2
                        c ?
                        d ?
                [ some disj p; q : a.b | some p.c && some q.d ]
                """
            },
            {
                """
                a
                    b 2
                        c ?
                        d ?
                [ no disj c; d : a.b | some c.c && some d.d ]
                """,
                """
                a
                    b 2
                        c ?
                        d ?
                [ no disj p; q : a.b | some p.c && some q.d ]
                """
            },
            // Local named after enclosing clafer must not break `this` or implicit child lookup
            {
                """
                a
                    b
                        c -> integer ?
                        [ some c => (c.dref >= 0 && c.dref <= 1) ]
                        [ all b : a | some c ]
                        [ all b : a | some this.c => this.c = 1 ]
                """,
                """
                a
                    b
                        c -> integer ?
                        [ some c => (c.dref >= 0 && c.dref <= 1) ]
                        [ all q : a | some c ]
                        [ all q : a | some this.c => this.c = 1 ]
                """
            }
        };

        for (String[] pair : pairs) {
            String shadowed = pair[0];
            String renamed = pair[1];
            assertEquals("Choco-solver mismatch:\n" + shadowed, countChoco(renamed), countChoco(shadowed));
            assertEquals("Z3 mismatch:\n" + shadowed, countZ3(renamed), countZ3(shadowed));
            assertEquals("Alloy mismatch:\n" + shadowed, countAlloy(renamed), countAlloy(shadowed));
        }

        // Plain-set <: / :> outside relational context must still swap locals in Z3 symmetry check
        // (Choco-solver rejects unary <: / :>, so verify Z3 and Alloy).
        String[][] plainSetPairs = {
            {
                """
                abstract Node
                    v -> integer
                    [ v >= 0 && v <= 1 ]
                a : Node
                b : Node
                [ all disj a; b : Node | (a.v.dref = 1 && some (a <: a)) || (b.v.dref = 1 && some (b <: a)) ]
                """,
                """
                abstract Node
                    v -> integer
                    [ v >= 0 && v <= 1 ]
                a : Node
                b : Node
                [ all disj p; q : Node | (p.v.dref = 1 && some (p <: p)) || (q.v.dref = 1 && some (q <: p)) ]
                """
            },
            {
                """
                abstract Node
                    v -> integer
                    [ v >= 0 && v <= 1 ]
                a : Node
                b : Node
                [ all disj a; b : Node | (a.v.dref = 1 && some (a :> a)) || (b.v.dref = 1 && some (a :> b)) ]
                """,
                """
                abstract Node
                    v -> integer
                    [ v >= 0 && v <= 1 ]
                a : Node
                b : Node
                [ all disj p; q : Node | (p.v.dref = 1 && some (p :> p)) || (q.v.dref = 1 && some (p :> q)) ]
                """
            }
        };
        for (String[] pair : plainSetPairs) {
            assertEquals("Z3 plain-set mismatch:\n" + pair[0], countZ3(pair[1]), countZ3(pair[0]));
            assertEquals("Alloy plain-set mismatch:\n" + pair[0], countAlloy(pair[1]), countAlloy(pair[0]));
        }

        // Equality-guarded integer quantifier whose local shares a child's name (Z3 IntegerQuantifiers).
        String intQuantShadowed = """
                a
                    b -> integer
                    [ b >= 0 && b <= 1 ]
                [ all b : integer | b = a.b.dref => b >= 0 ]
                """;
        String intQuantRenamed = """
                a
                    b -> integer
                    [ b >= 0 && b <= 1 ]
                [ all q : integer | q = a.b.dref => q >= 0 ]
                """;
        assertEquals(countZ3(intQuantRenamed), countZ3(intQuantShadowed));
    }

    private static int countTemporalZ3(String source, int steps) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var z3Opts = new Z3Options(Map.of(), BigInteger.valueOf(-16), BigInteger.valueOf(15),
                10000, 0, 10000, true, false, 256, steps);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, z3Opts)) {
            int count = 0;
            while (z3.next(quiet) != null) {
                count++;
            }
            return count;
        }
    }

    private static int countTemporalAlloy(String source, int steps) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var translated = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), steps);
        var session = Z3TemporalConformanceTest.alloy(translated.code(), 4, steps);
        int count = 0;
        while (session.next().isPresent()) {
            count++;
        }
        return count;
    }

    private static String checkZ3Assertions(String source, boolean temporal, int steps) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var z3Opts = new Z3Options(Map.of(), BigInteger.valueOf(-16), BigInteger.valueOf(15),
                10000, 0, 10000, temporal, false, 256, steps);
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, z3Opts)) {
            z3.check(io, null, shown -> {});
        }
        return out.toString();
    }

    private static String checkAlloyAssertions(String source, int steps) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(OutputStream.nullOutputStream()));
        AlloyBackend alloy = new AlloyBackend(() -> input, "model.cfr",
                new AlloyBackend.Options(steps, false, false));
        alloy.check(io, null, shown -> {});
        return out.toString();
    }

    @Test
    public void temporalLetBoundAndNestedThisLocalShadowingWorkInZ3AndAlloy() throws Exception {
        // AlloyLet.bound must not shrink child relation bounds when shadowed by a let local.
        String letShrinkShadowed = """
                a
                    b
                        c 0..3
                [ initially (let c = a.b in let d = c.c in X (#d = 3)) ]
                """;
        String letShrinkRenamed = """
                a
                    b
                        c 0..3
                [ initially (let q = a.b in let d = q.c in X (#d = 3)) ]
                """;
        assertEquals(countTemporalZ3(letShrinkRenamed, 2), countTemporalZ3(letShrinkShadowed, 2));
        assertEquals(countTemporalAlloy(letShrinkRenamed, 2), countTemporalAlloy(letShrinkShadowed, 2));
        assertEquals(countTemporalZ3(letShrinkShadowed, 2), countTemporalAlloy(letShrinkShadowed, 2));

        // AlloyLet.bound must not shrink child relation bound to 0 (which previously skipped freezing).
        String letEmptyShadowed = """
                a
                    c 0..2
                [ initially (let c = noclafer in let d = a.c in (no d && X (some d))) ]
                """;
        assertEquals(0, countTemporalZ3(letEmptyShadowed, 2));
        assertEquals(0, countTemporalAlloy(letEmptyShadowed, 2));

        // Inner quantifier shadowing `this_` inside a nested assertion must still find counterexamples.
        String nestedAssertionFalse = """
                a
                    b 2
                        c ?
                        assert [ G (some c => (all this_ : a.b | some this_.c)) ]
                """;
        String z3Counter = checkZ3Assertions(nestedAssertionFalse, true, 2);
        assertTrue("Expected Z3 counterexample, got:\n" + z3Counter,
                z3Counter.toLowerCase().contains("counterexample") || z3Counter.toLowerCase().contains("violated"));
        String alloyCounter = checkAlloyAssertions(nestedAssertionFalse, 2);
        assertTrue("Expected Alloy counterexample, got:\n" + alloyCounter,
                !alloyCounter.contains("No counterexample"));

        // Relational-position child named `this_` inside a nested assertion must not be rewritten to Ir.This.
        String nestedRelThisLocal = """
                abstract Node
                    this_ -> Node ?
                N : Node 2
                    [ some this_ ]
                    assert [ G (some this.closure(Node.this_)) ]
                """;
        String z3Rel = checkZ3Assertions(nestedRelThisLocal, true, 2);
        assertTrue("Expected Z3 assertion to hold/be proved, got:\n" + z3Rel,
                z3Rel.contains("holds") || z3Rel.contains("proved"));
        String alloyRel = checkAlloyAssertions(nestedRelThisLocal, 2);
        assertTrue("Expected Alloy assertion to pass, got:\n" + alloyRel,
                alloyRel.contains("No counterexample"));

        // Plain-set <: / :> with `this` inside a nested assertion must still restore `this_` to `this`.
        for (String plainSetNested : new String[]{
            """
            abstract Node
            N1 : Node
                assert [ G (some (N1 <: this)) ]
            N2 : Node ?
            """,
            """
            abstract Node
            N1 : Node
                assert [ G (some (this :> N1)) ]
            N2 : Node ?
            """
        }) {
            String z3Plain = checkZ3Assertions(plainSetNested, true, 2);
            assertTrue("Expected Z3 plain-set assertion to hold/be proved, got:\n" + z3Plain,
                    z3Plain.contains("holds") || z3Plain.contains("proved"));
            String alloyPlain = checkAlloyAssertions(plainSetNested, 2);
            assertTrue("Expected Alloy plain-set assertion to pass, got:\n" + alloyPlain,
                    alloyPlain.contains("No counterexample"));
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
