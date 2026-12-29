package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import kodkod.engine.satlab.SATFactory;
import org.alloytools.solvers.natv.minisatprover.FixedMiniSatProver;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.ModelOptions;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;

@RunWith(Parameterized.class)
public class AlloyUnsatDiagnosticsTest {
    @Parameterized.Parameters(name = "{0}")
    public static Collection<Object[]> solvers() {
        var solvers = new ArrayList<Object[]>();
        // Always exercise the Windows/no-native-prover path, including on Linux and macOS.
        solvers.add(new Object[]{"SAT4J", SATFactory.get("sat4j")});
        SATFactory prover = new FixedMiniSatProver.Factory();
        if (prover.isPresent()) solvers.add(new Object[]{"MiniSat prover", prover});
        return solvers;
    }

    private final SATFactory solver;
    public AlloyUnsatDiagnosticsTest(String name, SATFactory solver) { this.solver = solver; }

    private final class Fixture {
        final ByteArrayOutputStream output = new ByteArrayOutputStream();
        final Repl.Io io = new Repl.Io(null, new PrintStream(output), new PrintStream(output));
        final AlloySession session = new AlloySession(solver);
        final AlloyBackend backend;

        Fixture(ModelFiles files) throws Exception {
            var ir = ToIr.toIr(files);
            assertEquals(ir.messages().toString(), List.of(), ir.messages());
            backend = new AlloyBackend(() -> ir, "model.cfr", AlloyBackend.Options.Default, session);
            backend.prepare();
        }
        Fixture(String source) throws Exception { this(ModelFiles.of("model.cfr", source)); }
        String text() { return output.toString(StandardCharsets.UTF_8); }
        String command(String command) throws Exception {
            output.reset();
            assertTrue(backend.command(io, command, List.of(command.split(" ")), new Repl.Context()));
            return text();
        }
    }

    @Test(timeout = 60000) public void unsatWithoutProofNeverClaimsThereIsASolution() throws Exception {
        for (boolean temporal : List.of(false, true)) {
            String prefix = temporal ? "initially " : "";
            var fixture = new Fixture("A ?\n[" + prefix + "some A]\n[" + prefix + "no A]\n");
            assertTrue(fixture.session.isUnsatisfiable());
            for (int repeat = 0; repeat < 2; repeat++) {
                fixture.output.reset();
                assertNull(fixture.backend.next(fixture.io));
                String explanation = fixture.text();
                assertFalse(explanation, explanation.contains("No more"));
                assertFalse(explanation, explanation.contains("has a solution"));
                if (solver.prover()) {
                    assertTrue(explanation, explanation.contains("near-miss example"));
                    assertTrue(explanation, explanation.contains("model.cfr:2:"));
                    assertTrue(explanation, explanation.contains("model.cfr:3:"));
                } else {
                    assertTrue(explanation, explanation.contains("model is unsatisfiable"));
                    assertTrue(explanation, explanation.contains("does not support unsat cores"));
                }
                String core = fixture.command("u");
                assertFalse(core, core.contains("has a solution"));
                assertTrue(fixture.session.isUnsatisfiable());
                if (solver.prover()) {
                    assertTrue(core, core.contains(prefix + "some A"));
                    assertTrue(core, core.contains(prefix + "no A"));
                }
            }
            fixture.backend.quit();
        }
    }

    @Test(timeout = 60000) public void exhaustionIsNotAnUnsatisfiableModel() throws Exception {
        for (String source : List.of("A\n", "A\n[ initially some A ]\n")) {
            var fixture = new Fixture(source);
            fixture.backend.command(fixture.io, "tl 1", List.of("tl", "1"), new Repl.Context());
            assertNotNull(fixture.backend.next(fixture.io));
            fixture.output.reset();
            assertNull(fixture.backend.next(fixture.io));
            assertTrue(fixture.text(), fixture.text().contains("No more"));
            assertFalse(fixture.session.isUnsatisfiable());
            String core = fixture.command("u");
            assertTrue(core, core.contains("has a solution"));
            assertFalse(core, core.contains("does not support"));
            fixture.backend.quit();
        }
    }

    @Test(timeout = 60000) public void nearMissRestoresTraceEnumerationAndImportedConstraints() throws Exception {
        String library = "A ?\n[ initially no A ]\n";
        var files = new ModelFiles(List.of(new ModelFiles.ModelFile("library.cfr", library),
                new ModelFiles.ModelFile("model.cfr", "[ initially some A ]\n")), ModelOptions.of(""), List.of());
        var fixture = new Fixture(files);
        for (String strategy : List.of("fastest", "medium", "best")) {
            fixture.command("setUnsatCoreMinimization " + strategy);
            fixture.output.reset();
            assertNull(fixture.backend.next(fixture.io));
            if (solver.prover()) {
                assertTrue(fixture.text(), fixture.text().contains("near-miss example"));
                String core = fixture.command("u");
                assertTrue(core, core.contains("library.cfr:2:"));
                assertTrue(core, core.contains("model.cfr:1:"));
            }
            // A near-miss must never become the current valid trace or configuration.
            assertTrue(fixture.session.isUnsatisfiable());
            assertTrue(fixture.session.fork(0).isEmpty());
            assertTrue(fixture.session.nextConfiguration().isEmpty());
            assertTrue(fixture.session.next().isEmpty());
            assertTrue(fixture.session.isUnsatisfiable());
        }
        fixture.backend.quit();
    }

    @Test(timeout = 60000) public void restoringASessionDiscardsSpeculativeTraceAndConfigurationState() throws Exception {
        var fixture = new Fixture("A ?\n[ initially no A ]\n[ X some A ]\n");
        fixture.session.saveState();
        var first = fixture.session.next();
        assertTrue(first.isPresent());
        fixture.session.restoreState();
        // No trace was displayed before the snapshot, so fork/config must have no starting point.
        assertTrue(fixture.session.fork(0).isEmpty());
        assertTrue(fixture.session.nextConfiguration().isEmpty());
        assertEquals(first, fixture.session.next());
        fixture.backend.quit();
    }

    @Test(timeout = 60000) public void unmappedAlloyFactsRemainUnsatisfiableWithoutAnExplanation() throws Exception {
        var fixture = new Fixture("A ?\n[alloy|fact { some A and no A }|]\n");
        assertTrue(fixture.session.isUnsatisfiable());
        assertNull(fixture.backend.next(fixture.io));
        String core = fixture.command("u");
        assertTrue(core, core.contains("model is unsatisfiable"));
        assertFalse(core, core.contains("has a solution"));
        fixture.backend.quit();
    }

    @Test(timeout = 60000) public void letBodyConjunctionProducesUnsatCoreAndPreservesSurvivingConjuncts() throws Exception {
        // Exact #348 reproducer: conjunction inside a global let body must explain UNSAT without crashing.
        var basic = new Fixture("""
                a
                  b ?
                [ let i = #a.b in (i = 1 && i = 0) ]
                """);
        try {
            assertTrue(basic.session.isUnsatisfiable());
            assertNull(basic.backend.next(basic.io));
            String out = basic.text();
            assertFalse(out, out.contains("Cannot remove constraint"));
            if (solver.prover()) {
                assertTrue(out, out.contains("near-miss example"));
                assertTrue(out, out.contains("model.cfr:3:"));
            } else {
                assertTrue(out, out.contains("model is unsatisfiable"));
            }
        } finally {
            basic.backend.quit();
        }

        // Nested let with a surviving conjunct: removing one contradicting conjunct must keep `j = 1`,
        // so the near-miss example must still contain `c` (not drop the whole enclosing let).
        var nested = new Fixture("""
                a
                  b ?
                  c ?
                [ let i = #a.b in let j = #a.c in (i = 1 && i = 0 && j = 1) ]
                """);
        try {
            assertTrue(nested.session.isUnsatisfiable());
            assertNull(nested.backend.next(nested.io));
            String out = nested.text();
            if (solver.prover()) {
                assertTrue("Expected near-miss example:\n" + out, out.contains("near-miss example"));
                assertTrue("Expected surviving conjunct `j = 1` to keep `c` in near-miss:\n" + out,
                        out.contains("  c"));
            }
        } finally {
            nested.backend.quit();
        }

        // Local let conjunction on a multi-instance owner exercises local-constraint unsat core & near-miss.
        var local = new Fixture("""
                a 2
                  b ?
                  c ?
                  [ let i = #this.b in (i = 1 && i = 0 && some this.c) ]
                """);
        try {
            assertTrue(local.session.isUnsatisfiable());
            assertNull(local.backend.next(local.io));
            String out = local.text();
            assertFalse(out, out.contains("Cannot remove constraint"));
            if (solver.prover()) {
                assertTrue("Expected near-miss example for local let:\n" + out, out.contains("near-miss example"));
                String core = local.command("u");
                assertTrue("Expected local let constraint in unsat core:\n" + core, core.contains("model.cfr:4:"));
            }
        } finally {
            local.backend.quit();
        }

        // Satisfiable let control: must still produce the valid instance (not falsely UNSAT).
        var satLet = new Fixture("""
                a
                  b ?
                  c ?
                [ let i = #a.b in (i = 1 && some a.c) ]
                """);
        try {
            assertFalse(satLet.session.isUnsatisfiable());
            var shown = satLet.backend.next(satLet.io);
            assertNotNull(shown);
            String rendered = org.clafer.ig.SolutionView.solutionText(shown.solution());
            assertTrue(rendered, rendered.contains("  b"));
            assertTrue(rendered, rendered.contains("  c"));
        } finally {
            satLet.backend.quit();
        }

        // tryRemoveConstraint returns false on a non-existent span while removeConstraint still throws.
        var spanCheck = new Fixture("a\n  b ?\n[ some a.b ]\n[ no a.b ]\n");
        try {
            assertFalse(spanCheck.session.tryRemoveConstraint(999, 1, 999, 2));
            assertThrows(IllegalStateException.class, () -> spanCheck.session.removeConstraint(999, 1, 999, 2));
        } finally {
            spanCheck.backend.quit();
        }
    }
}
