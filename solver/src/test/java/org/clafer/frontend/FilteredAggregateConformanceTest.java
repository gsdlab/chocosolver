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

/** Witnesses for Aggregate.Fold.evalFiltered in clafer-semantics. */
public class FilteredAggregateConformanceTest {
    private static void sat(String source, boolean expected) throws Exception {
        sat(source, expected, true);
    }

    private static void sat(String source, boolean expected, boolean checkAlloy) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(2).intLow(-20).intHigh(20).toScope(), ast.model());
        assertEquals("Choco-solver: " + source, expected, ClaferCompiler.compile(ast.model(), scope).find());
        try (var z3 = new Z3Backend(input)) {
            assertEquals("Z3: " + source, expected, z3.nextInstance() != null);
        }
        if (checkAlloy) {
            var alloy = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
            assertEquals("Alloy: " + source + "\n" + alloy.code(), expected,
                    Z3TemporalConformanceTest.alloy(alloy.code(), 6, 2).next().isPresent());
        }
    }

    @Test public void resourceAllocationAndRepeatedValues() throws Exception {
        String model = """
                abstract Server
                  ram -> integer = 4
                  [ sum v : VM where v.host = this | v.ram <= ram ]
                s0 : Server
                s1 : Server
                VM 3
                  host -> Server
                  ram -> integer = 2
                """;
        sat(model, true);
        sat(model + "[ VM.host = s0 ]\n", false);
        sat(model + "[ sum v : VM where v.host in Server | v.ram = 6 ]\n", true);
        sat(model + "[ sum v : VM where v.host in Server | v.ram = 2 ]\n", false);
    }

    /** Filtered aggregates inside static expansion (#225): indexed sequences, slices, loops, templates. */
    @Test public void indexedSequencesLoopsAndTemplates() throws Exception {
        String servers = """
                abstract Server
                  ram -> integer = 4
                s[2] : Server
                VM 3
                  host -> Server
                  ram -> integer = 2
                """;
        String perServer = "for i in 0..1\n  [ sum v : VM where v.host = s[i] | v.ram <= s[i].ram ]\n";
        sat(servers + perServer, true);
        sat(servers + perServer + "[ VM.host = s[0] ]\n", false);
        // The aggregate's local shadows a loop variable of the same name.
        String shadowed = "for v in 0..1\n  [ sum v : VM where v.host = s[0] | v.ram <= 4 ]\n";
        sat(servers + shadowed, true);
        sat(servers + shadowed + "[ VM.host = s[0] ]\n", false);
        String jobs = """
                abstract Job
                  cost -> integer = 3
                j[3] : Job
                """;
        sat(jobs + "[ sum x : j[0..1] where x.cost > 0 | x.cost = 6 ]\n", true);
        sat(jobs + "[ sum x : j[0..1] where x.cost > 0 | x.cost = 9 ]\n", false);
        sat(jobs + "[ product x : j[*] where x.cost > 0 | x.cost = 27 ]\n", true);
        String pool = """
                abstract Member
                  w -> integer = 2
                abstract Pool<N>
                  m[N] : Member
                  [ sum x : m[0..N-1] where x.w > 0 | x.w = 2 * N ]
                p : Pool<3>
                """;
        sat(pool, true);
        sat(pool + "[ p.m[0].w = 3 ]\n", false);
    }

    @Test public void neutralIdentitiesAndSkippedPartialBodies() throws Exception {
        for (String op : List.of("sum", "product")) {
            int identity = op.equals("sum") ? 0 : 1;
            sat("A 2\n[ " + op + " a : A where 1 = 0 | 1 / 0 = " + identity + " ]\n", true);
            sat("A 0\n[ " + op + " a : A where 1 / 0 = 0 | 1 / 0 = " + identity + " ]\n", true);
            sat("A ?\n[ no A ]\n[ " + op + " a : A where 1 / 0 = 0 | 1 / 0 = " + identity + " ]\n", true);
            sat("A 2\n[ " + op + " a : A where 1 = 1 | 1 / 0 = " + identity + " ]\n", false);
            sat("A 2\n[ " + op + " a : A where 1 / 0 = 0 | 2 = " + identity + " ]\n", false);
            sat("A 2\n[ !(" + op + " a : A where 1 / 0 = 0 | 2 = 3) ]\n", false);
            sat("A 2\n[ 1 = 1 || (" + op + " a : A where 1 / 0 = 0 | 2 = 3) ]\n", false);
            sat("A 2\n  n -> integer ?\n[ no A.n ]\n[ " + op + " a : A where 1 = 0 | 1 / a.n = " + identity + " ]\n", true);
        }
    }

    @Test public void skippedMultiplicationAndRemainderDoNotConstrainTheModel() throws Exception {
        sat("A 2\n[ sum a : A where 1 = 0 | 20 * 20 = 0 ]\n", true);
        sat("A 2\n[ sum a : A where 1 = 0 | (product b : A where 1 = 1 | 20) = 0 ]\n", true);
        sat("A 2\n[ sum a : A where 1 = 0 | 5 % 0 = 0 ]\n", true);
        sat("A 2\n[ sum a : A where 1 = 1 | 5 % 0 = 0 ]\n", false);
    }

    @Test public void skippedSymbolicBodiesDoNotImposeArithmeticBounds() throws Exception {
        String model = "//# OPTIONS --minint=-20 --maxint=20\nFlag ?\nA 2\n  n -> integer\n  [ n >= 5 ]\n";
        for (String op : List.of("sum", "product")) {
            int identity = op.equals("sum") ? 0 : 1;
            sat(model + "[ " + op + " a : A where some Flag | 1 / (a.n * a.n) = " + identity + " ]\n", true);
            sat(model + "[ " + op + " a : A where some Flag | 1 % (a.n * a.n) = " + identity + " ]\n", true);
            // Alloy does not support the legacy unary product; test the two
            // backends that do, including its use inside a divisor's definedness.
            sat(model + "[ no Flag ]\n[ " + op + " a : A where some Flag | product A.n = " + identity + " ]\n", true, false);
            sat(model + "[ no Flag ]\n[ " + op + " a : A where some Flag | 1 / (product A.n) = " + identity + " ]\n", true, false);
        }
    }

    @Test public void productIdentitySurvivesAnIntegerRangeExcludingOne() throws Exception {
        sat("//# OPTIONS --minint=2 --maxint=5\nA 2\n  n -> integer\n  pick ?\n"
                + "[ product a : A where some a.pick | a.n = 1 ]\n", true);
    }

    @Test public void absentQuantifierMembersDoNotEvaluateAggregates() throws Exception {
        String model = "//# OPTIONS --minint=-20 --maxint=20\nP ?\nA 2\n  n -> integer\n  [ n >= 5 ]\n";
        for (String op : List.of("sum", "product")) {
            sat(model + "[ all p : P | " + op + " a : A where some a | 1 / (a.n * a.n) = 0 ]\n", true);
            sat(model + "[ all p : P | " + op + " a : A where 1 / (a.n * a.n) = 0 | 1 = 0 ]\n", true);
        }
    }

    @Test public void selectedValuesAndDomainIdentity() throws Exception {
        String model = "A 2\n  n -> integer = 3\n";
        sat(model + "[ product a : A where 1 = 1 | a.n = 9 ]\n", true);
        sat(model + "[ product a : A where 1 = 1 | a.n = 3 ]\n", false);
        sat(model + "[ sum a : (A ++ A) where 1 = 1 | a.n = 6 ]\n", true);
        sat(model + "[ sum a : A where 1 = 1 | -a.n = -6 ]\n", true);
        sat(model + "[ sum a : A where 1 = 1 | a.n + 1 = 8 ]\n", true);
        sat(model + "[ sum a : (A -- A) where 1 = 1 | a.n = 0 ]\n", true);
    }

    @Test public void nestedBindingsAndOuterThis() throws Exception {
        sat("A 2\n  n -> integer = 2\n[ let a = 7 in (sum a : A where a.n = 2 | a.n) + a = 11 ]\n", true);
        sat("A 2\n[ sum a : A where 1 = 1 | (sum a : A where 1 = 1 | 1) = 4 ]\n", true);
        sat("P 2\n  A 2\n  [ sum a : A where a.parent = this | 1 = 2 ]\n", true);
        sat("A 2\n[ all a : A | sum b : A where b = a | 1 = 1 ]\n", true);
        sat("A 2\n[ let chosen = A in sum a : chosen where 1 = 1 | 1 = 2 ]\n", true);
    }

    @Test public void aggregateResultsRemainScalarsWhenAggregatedAgain() throws Exception {
        for (String inner : List.of("sum", "product")) {
            int expected = inner.equals("sum") ? 6 : 9;
            for (String outer : List.of("sum", "product")) {
                String fold = inner + " a : A where some a | 3";
                sat("A 2\n[ let n = (" + fold + ") in " + outer + " n = " + expected + " ]\n", true);
                sat("A 2\n[ " + outer + " (" + fold + ") = " + expected + " ]\n", true);
            }
        }
    }

    @Test public void temporalBodiesUseTheCurrentStateAndLetsCaptureTheResult() throws Exception {
        String model = "A 2\n  n -> integer\n[ initially (A.n = 1 && X (A.n = 2)) ]\n"
                + "[ initially (let old = (sum a : A where 1 = 1 | a.n) in X (old = 2 && (sum a : A where 1 = 1 | a.n) = 4)) ]\n";
        var input = ToIr.toIr(model);
        assertEquals(model, List.of(), input.messages());
        try (var z3 = new Z3Backend(input, new Z3Options(Map.of(), null, null, 10000, 0, 10000,
                true, false, 256, 2))) {
            assertNotNull(z3.nextTrace());
        }
        var alloy = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
        assertTrue(alloy.code(), Z3TemporalConformanceTest.alloy(alloy.code(), 6, 2).next().isPresent());
    }
}
