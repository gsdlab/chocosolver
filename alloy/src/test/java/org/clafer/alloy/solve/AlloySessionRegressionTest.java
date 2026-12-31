package org.clafer.alloy.solve;

import edu.mit.csail.sdg.alloy4.Err;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.regex.Pattern;
import kodkod.engine.satlab.SATFactory;
import kodkod.engine.satlab.SATSolver;
import org.alloytools.solvers.natv.minisatprover.FixedMiniSatProver;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.junit.Assume.*;

public class AlloySessionRegressionTest {
    @Test(timeout = 60000) public void feasibilityIgnoresCommandPredicatesButRetainsFacts() throws Exception {
        for (String command : List.of("run { no univ }", "assert True { some univ }\ncheck True")) {
            var session = new AlloySession(SATFactory.get("sat4j"));
            String source = "var one sig A {}\n" + command + " for 1 but 1..1 steps\n";
            session.load(source);
            session.resolve();
            assertTrue(session.next().isEmpty());
            assertTrue(session.hasInstance());
            session.load(source + "fact Impossible { no A }\n");
            assertFalse(session.hasInstance());
        }
    }

    @Test(timeout = 60000) public void feasibilityUsesCurrentBoundsWithoutConsumingEnumeration() throws Exception {
        var session = new AlloySession(SATFactory.get("sat4j"));
        session.load("var sig A {}\nfact { some A and after no A }\nrun {} for 1 but 1..1 steps\n");
        assertFalse(session.hasInstance());
        session.setMaxTraceLength(2);
        assertTrue(session.hasInstance());
        session.setMaxTraceLength(1);
        assertFalse(session.hasInstance());

        session.load("var one sig A {}\nrun {} for 1 but 1..1 steps\n");
        session.resolve();
        assertTrue(session.hasInstance());
        assertTrue(session.next().isPresent());
        assertTrue(session.next().isEmpty());
        assertTrue(session.hasInstance());
        assertTrue(session.next().isEmpty());

        session.load("sig A {}\nfact { #A = 2 }\nrun {} for 1\n");
        assertFalse(session.hasInstance());
        session.setScope("this/A", 2);
        assertTrue(session.hasInstance());
        session.setScope("this/A", 1);
        assertFalse(session.hasInstance());
    }
    @Test(timeout = 60000) public void missingMiniSatStillAllowsSolvingCheckingForkingAndConfigurations() throws Exception {
        var solvers = new ArrayList<SATFactory>();
        solvers.add(SATFactory.get("sat4j"));
        var prover = new FixedMiniSatProver.Factory();
        if (prover.isPresent()) solvers.add(prover);
        // Emulate Alloy's registry on platforms without MiniSat, including Windows arm64.
        // Restore it even on failure so other tests keep their normal solver selection.
        var registry = SATFactory.class.getDeclaredField("solvers");
        registry.setAccessible(true);
        var original = SATFactory.getSolvers();
        try {
            registry.set(null, original.stream().filter(s -> !s.id().equals("minisat")).toList());
            assertTrue(SATFactory.find("minisat").isEmpty());
            for (SATFactory solver : solvers) {
                for (boolean temporal : List.of(false, true)) {
                    var session = new AlloySession(solver);
                    session.load((temporal ? "var " : "") + "sig A {}\n"
                            + "one sig root { " + (temporal ? "var " : "") + "r_A: set A }\n"
                            + "fact { " + (temporal ? "always " : "") + "A = root.r_A }\nrun {} for 2"
                            + (temporal ? " but 1..2 steps" : "")
                            + "\nassert Empty { " + (temporal ? "always " : "") + "no A }\ncheck Empty\n");
                    session.resolve();
                    assertTrue(session.next().isPresent());
                    assertTrue(session.check("Empty").isPresent());
                    if (temporal) assertTrue(session.fork(0).isPresent());
                    else assertTrue(session.fork(0).isEmpty());
                    assertEquals(!temporal, session.nextConfiguration().isPresent());
                }
            }
        } finally {
            registry.set(null, original);
        }
    }

    @Test(timeout = 60000) public void configurationsExcludeEveryShownInstanceAcrossSaveAndRestore() throws Exception {
        var session = new AlloySession(SATFactory.get("sat4j"));
        session.load("sig A {}\nrun {} for 3\n");
        session.resolve();
        var counts = new HashSet<Long>();
        assertTrue(counts.add(atomCount(session.next().orElseThrow())));
        assertTrue(counts.add(atomCount(session.next().orElseThrow())));
        session.saveState();
        long speculative = atomCount(session.nextConfiguration().orElseThrow());
        session.restoreState();
        long restored = atomCount(session.nextConfiguration().orElseThrow());
        assertEquals(speculative, restored);
        assertTrue(counts.add(restored));
        assertTrue(counts.add(atomCount(session.nextConfiguration().orElseThrow())));
        assertTrue(session.nextConfiguration().isEmpty());
        assertEquals(java.util.Set.of(0L, 1L, 2L, 3L), counts);
    }

    private static long atomCount(String xml) {
        return Pattern.compile("<atom label=\"A\\$[0-9]+\"").matcher(xml).results().count();
    }

    @Test(timeout = 60000) public void lazyProverFailuresAreReportedAndCanBeRetried() throws Exception {
        assumeTrue(SATFactory.find("minisat").filter(SATFactory::isPresent).isPresent());
        int[] attempts = {0};
        SATFactory failingProver = new SATFactory() {
            @Override public String id() { return "failing-test-prover"; }
            @Override public String type() { return "java"; }
            @Override public boolean prover() { return true; }
            @Override public boolean incremental() { return true; }
            @Override public boolean isPresent() { return true; }
            @Override protected SATSolver createSolver() {
                attempts[0]++;
                throw new IllegalStateException("test prover failure");
            }
        };
        var session = new AlloySession(failingProver);
        session.load("sig A { r: one A }\nfact { no iden & r and r = ~r }\nrun {} for exactly 3 A\n");
        session.resolve();
        assertTrue(session.isUnsatisfiable());
        assertEquals(0, attempts[0]);
        for (int retry = 0; retry < 2; retry++) {
            Err error = assertThrows(Err.class, session::unsatCore);
            assertTrue(error.toString(), error.toString().contains("test prover failure"));
            assertTrue(session.isUnsatisfiable());
        }
        assertEquals(2, attempts[0]);
    }
}
