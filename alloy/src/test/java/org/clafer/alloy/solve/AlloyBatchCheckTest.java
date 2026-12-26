package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import kodkod.engine.satlab.SATFactory;
import kodkod.engine.satlab.SATSolver;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Backend;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloyBatchCheckTest {
    private static void agreesWithIndividualChecks(AlloySession session, List<String> names,
            boolean expected) throws Exception {
        boolean allHold = true;
        for (String name : names) {
            allHold &= session.check(name).isEmpty();
        }
        assertEquals(expected, allHold);
        assertEquals(expected, session.checkAllHold(names));
    }

    @Test(timeout = 60000) public void usesActiveScopesBitwidthAndModelFacts() throws Exception {
        var session = new AlloySession();
        session.load("""
                sig A {}
                fact { some A }
                run {} for 1 but 4 Int
                assert Present { some A }
                assert Small { lone A }
                assert Wrap { add[7, 1] = -8 }
                check Present for 3
                check Small for 3
                check Wrap for 3 but 5 Int
                """);
        agreesWithIndividualChecks(session, List.of("Present", "Small", "Wrap"), true);
        session.setGlobalScope(2);
        agreesWithIndividualChecks(session, List.of("Present", "Small"), false);
        session.setScope("this/A", 1);
        agreesWithIndividualChecks(session, List.of("Present", "Small"), true);
        session.setBitwidth(5);
        agreesWithIndividualChecks(session, List.of("Present", "Wrap"), false);
        session.setScope("this/A", 0);
        // An inconsistent model has no counterexample, even for a false assertion.
        agreesWithIndividualChecks(session, List.of("Small", "Wrap"), true);
    }

    @Test(timeout = 60000) public void retainsTemporalWrappersAndActiveTraceBounds() throws Exception {
        var session = new AlloySession();
        session.load("""
                var sig A {}
                one sig root { var r: set A }
                fact { always A = root.r }
                fact { one A }
                run {} for 2 but 1..1 steps
                assert InitiallyPresent { some A }
                assert AlwaysPresent { always some A }
                assert RepeatedlyPresent { always eventually some A }
                check InitiallyPresent for 2 but 1..3 steps
                check AlwaysPresent for 2 but 1..3 steps
                check RepeatedlyPresent for 2 but 1..3 steps
                """);
        List<String> names = List.of("InitiallyPresent", "AlwaysPresent", "RepeatedlyPresent");
        agreesWithIndividualChecks(session, names, true);
        session.setMaxTraceLength(2);
        agreesWithIndividualChecks(session, names, false);
        assertTrue(session.check("InitiallyPresent").isEmpty());
        assertTrue(session.check("AlwaysPresent").isPresent());
        session.setMaxTraceLength(1);
        agreesWithIndividualChecks(session, names, true);
    }

    @Test(timeout = 60000) public void validatesNamesAndSupportsAssertionsWithoutCheckCommands() throws Exception {
        var session = new AlloySession();
        session.load("sig A {}\nrun {} for 2\nassert Empty { no A }\nassert Small { #A <= 2 }\n");
        assertTrue(session.checkAllHold(List.of()));
        assertTrue(session.checkAllHold(List.of("Small", "Small")));
        assertFalse(session.checkAllHold(List.of("Empty", "Small")));
        assertFalse(session.checkAllHold(List.of("Empty")));
        IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
                () -> session.checkAllHold(List.of("Small", "Missing")));
        assertTrue(error.getMessage(), error.getMessage().contains("Missing"));
    }

    @Test(timeout = 60000) public void negatesTheEntirePropertyIncludingItsDefinednessGuard() throws Exception {
        var session = new AlloySession();
        session.load("""
                one sig Owner { value: lone Int }
                fact { no Owner.value }
                run {} for 1
                assert Guarded { all o: Owner | one o.value and sum[o.value] = 0 }
                assert Totalized { all o: Owner | sum[o.value] = 0 }
                check Guarded
                check Totalized
                """);
        agreesWithIndividualChecks(session, List.of("Totalized"), true);
        agreesWithIndividualChecks(session, List.of("Guarded", "Totalized"), false);
    }

    @Test(timeout = 60000) public void leavesEnumerationAndModelSatisfiabilityIntact() throws Exception {
        var session = new AlloySession();
        session.load("""
                sig A {}
                run {} for 2
                assert Empty { no A }
                assert Small { #A <= 2 }
                """);
        session.resolve();
        var instances = new HashSet<String>();
        instances.add(session.next().orElseThrow());
        assertFalse(session.checkAllHold(List.of("Empty", "Small")));
        assertTrue(session.checkAllHold(List.of("Small")));
        assertFalse(session.isUnsatisfiable());
        for (var next = session.next(); next.isPresent(); next = session.next()) {
            assertTrue(instances.add(next.get()));
            assertTrue(instances.size() <= 3);
        }
        assertEquals(3, instances.size());
        assertFalse(session.checkAllHold(List.of("Empty", "Small")));
        assertTrue(session.next().isEmpty());
    }

    private record Report(int status, String text, List<Backend.Shown> witnesses) {}

    private static Report check(AlloyBackend backend, Integer line) throws Exception {
        var output = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(output), new PrintStream(output));
        var witnesses = new ArrayList<Backend.Shown>();
        int status = backend.checkStatus(io, line, witnesses::add);
        return new Report(status, output.toString(StandardCharsets.UTF_8), witnesses);
    }

    private static AlloyBackend backend(String source) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        return new AlloyBackend(() -> ir, "batch.cfr", AlloyBackend.Options.Default);
    }

    @Test(timeout = 60000) public void reportsEveryFailureInSourceOrderAndHonorsLineSelection() throws Exception {
        AlloyBackend backend = backend("A\nassert [ some A ]\nassert [ no A ]\nassert [ #A = 2 ]\n");
        try {
            Report all = check(backend, null);
            assertEquals(all.text(), 2, all.status());
            assertEquals(2, all.witnesses().size());
            assertTrue(all.text(), all.text().contains("3 assertion(s) checked within the scopes: 2"));
            assertTrue(all.text(), all.text().indexOf("No counterexample:")
                    < all.text().indexOf("Counterexample of:"));
            for (var witness : all.witnesses()) {
                assertTrue(witness.solution() instanceof Solution.Instance);
                assertNotNull(witness.xml());
            }
            Report one = check(backend, 2);
            assertEquals(one.text(), 0, one.status());
            assertTrue(one.witnesses().isEmpty());
            assertTrue(one.text(), one.text().contains("1 assertion(s) checked within the scopes: 0"));
            Report none = check(backend, 1);
            assertEquals(0, none.status());
            assertTrue(none.text(), none.text().contains("The model has no assertion on line 1."));
        } finally { backend.quit(); }
    }

    @Test(timeout = 60000) public void preservesDistinctOwnersAndParentCancellation() throws Exception {
        AlloyBackend backend = backend("""
                //# OPTIONS --trace-length=2
                P ?
                  C ?
                    assert [ F (1 = 0) ]
                Q ?
                  assert [ no Q ]
                [ initially (some P.C && some Q && X (no P && no Q)) ]
                [ G (no P => X no P) ]
                [ G (no Q => X no Q) ]
                """);
        try {
            Report report = check(backend, null);
            // C's eventuality is cancelled by P's death; Q's property fails initially.
            assertEquals(report.text(), 2, report.status());
            assertTrue(report.text(), report.text().contains("2 assertion(s) checked"));
            assertEquals(report.text(), 1, report.witnesses().size());
            assertTrue(report.text(), report.text().startsWith("No counterexample:"));
            for (var witness : report.witnesses()) {
                assertTrue(witness.solution() instanceof Solution.Trace);
            }
        } finally { backend.quit(); }
    }

    @Test(timeout = 60000) public void allHoldingAssertionsUseOneSolverInvocation() throws Exception {
        // As in AlloySessionRegressionTest, replace the registry temporarily so
        // checks use a portable counting SAT4J factory instead of native MiniSat.
        SATFactory delegate = SATFactory.get("sat4j");
        delegate.instance().free();
        int[] invocations = {0};
        boolean[] failNext = {false};
        SATFactory counting = new SATFactory() {
            @Override public String id() { return "sat4j"; }
            @Override public String type() { return "java"; }
            @Override public boolean incremental() { return true; }
            @Override public boolean isPresent() { return true; }
            @Override protected SATSolver createSolver() {
                SATSolver solver = delegate.instance();
                return new SATSolver() {
                    @Override public int numberOfVariables() { return solver.numberOfVariables(); }
                    @Override public int numberOfClauses() { return solver.numberOfClauses(); }
                    @Override public void addVariables(int count) { solver.addVariables(count); }
                    @Override public boolean addClause(int[] clause) { return solver.addClause(clause); }
                    @Override public boolean solve() {
                        invocations[0]++;
                        if (failNext[0]) {
                            failNext[0] = false;
                            solver.free();
                            throw new IllegalStateException("simulated batch solver failure");
                        }
                        return solver.solve();
                    }
                    @Override public boolean valueOf(int variable) { return solver.valueOf(variable); }
                    @Override public void free() { solver.free(); }
                };
            }
        };
        var registry = SATFactory.class.getDeclaredField("solvers");
        registry.setAccessible(true);
        var original = SATFactory.getSolvers();
        try {
            registry.set(null, List.of(counting));
            AlloyBackend backend = backend("x -> integer\n[ x >= 0 && x <= 2 ]\n"
                    + "assert [ x < 3 ]\nassert [ x != -1 ]\nassert [ x <= 2 ]\n");
            try {
                Report report = check(backend, null);
                assertEquals(report.text(), 0, report.status());
                assertTrue(report.text(), report.text().contains("3 assertion(s) checked within the scopes: 0"));
                assertEquals("All holding assertions require just one bounded solve", 1, invocations[0]);
                assertTrue(report.witnesses().isEmpty());
                invocations[0] = 0;
                check(backend, 3);
                assertEquals("A single assertion skips batching", 1, invocations[0]);
                invocations[0] = 0;
                check(backend, 1);
                assertEquals("An empty selection needs no solve", 0, invocations[0]);
                failNext[0] = true;
                Report fallback = check(backend, null);
                assertEquals(fallback.text(), 0, fallback.status());
                assertEquals("A failed batch falls back to individual checks", 4, invocations[0]);
                assertTrue(fallback.witnesses().isEmpty());
            } finally { backend.quit(); }
        } finally { registry.set(null, original); }
    }
}
