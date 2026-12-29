package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #341: assertions expanded from a static loop or template
 * share a source position and must receive distinct Alloy assertion names while
 * keeping source locations and individual pass/counterexample outcomes.
 */
public class AlloyLoopAssertionsTest {

    private record CheckRun(int status, String output, List<String> witnesses) {
    }

    private static CheckRun runCheck(String source, Integer line) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
        var witnesses = new ArrayList<String>();
        var backend = new AlloyBackend(() -> ir, "loop.cfr", AlloyBackend.Options.Default);
        try {
            backend.prepare();
            int status = backend.checkStatus(io, line,
                    shown -> witnesses.add(shown.solution().models().getFirst().toString()));
            return new CheckRun(status, out.toString(StandardCharsets.UTF_8), witnesses);
        } finally {
            backend.quit();
        }
    }

    @Test(timeout = 60000)
    public void singleLoopExpandedAssertionsAllHoldAndMixedOutcomes() throws Exception {
        // Exact #341 reproducer: both expanded assertions hold when x = 0.
        String allHold = """
                x -> integer
                [ x = 0 ]
                for i in 1..2
                  assert [ x != i ]
                """;
        CheckRun pass = runCheck(allHold, null);
        assertEquals(pass.output(), 0, pass.status());
        assertTrue(pass.output(), pass.output().contains("2 assertion(s) checked"));
        assertTrue(pass.output(), pass.output().contains("0 with a counterexample."));
        assertEquals(List.of(), pass.witnesses());

        // Mixed outcome: x = 1 violates i = 1 (counterexample) while i = 2 holds.
        String mixed = """
                x -> integer
                [ x = 1 ]
                for i in 1..2
                  assert [ x != i ]
                """;
        CheckRun oneFail = runCheck(mixed, null);
        assertEquals(oneFail.output(), 2, oneFail.status());
        assertTrue(oneFail.output(), oneFail.output().contains("2 assertion(s) checked"));
        assertTrue(oneFail.output(), oneFail.output().contains("1 with a counterexample."));
        int ceIdx = oneFail.output().indexOf("Counterexample of:");
        int noCeIdx = oneFail.output().indexOf("No counterexample:");
        assertTrue(oneFail.output(), ceIdx >= 0 && noCeIdx > ceIdx);
        assertEquals(1, oneFail.witnesses().size());
        assertTrue(oneFail.witnesses().getFirst(), oneFail.witnesses().getFirst().contains("x -> 1"));

        // Filtering by source line checks both expanded assertions originating on line 4.
        CheckRun byLine = runCheck(mixed, 4);
        assertEquals(byLine.output(), 2, byLine.status());
        assertTrue(byLine.output(), byLine.output().contains("2 assertion(s) checked"));
        assertTrue(byLine.output(), byLine.output().contains("1 with a counterexample."));

        // Compiler output (-m alloy / generate()) also emits distinct assert & check names.
        var ir = ToIr.toIr(allHold);
        String generated = AlloyGenerator.generate(ir.model(), ir.scopes().orElseThrow().clafers(),
                10, false, false);
        assertTrue(generated, generated.contains("assert assertAt_4_12 "));
        assertTrue(generated, generated.contains("assert assertAt_4_12_2 "));
        assertTrue(generated, generated.contains("check assertAt_4_12 "));
        assertTrue(generated, generated.contains("check assertAt_4_12_2 "));
    }

    @Test(timeout = 60000)
    public void nestedLoopsAndLetExpandedAssertionsRetainEveryAssertion() throws Exception {
        // 4 expanded assertions: (1,1)=2, (1,2)=3, (2,1)=3, (2,2)=4.
        // With x = 3, exactly 2 fail and 2 hold.
        String nested = """
                x -> integer
                [ x = 3 ]
                for i in 1..2
                  for j in 1..2
                    assert [ x != i + j ]
                """;
        CheckRun res = runCheck(nested, null);
        assertEquals(res.output(), 2, res.status());
        assertTrue(res.output(), res.output().contains("4 assertion(s) checked"));
        assertTrue(res.output(), res.output().contains("2 with a counterexample."));

        var ir = ToIr.toIr(nested);
        var translated = AlloyGenerator.translate(ir.model(), ir.scopes().orElseThrow().clafers(), 10);
        assertEquals(4, translated.assertions().size());
        assertEquals(4, new HashSet<>(translated.assertions().stream()
                .map(AlloyGenerator.Assertion::name).toList()).size());

        // Loop-expanded assertions containing let bindings (exercises AlloyLet.lower -> assertionNames).
        String letLoop = """
                x -> integer
                [ x = 2 ]
                for i in 1..2
                  assert [ let target = i in x != target ]
                """;
        CheckRun letRes = runCheck(letLoop, null);
        assertEquals(letRes.output(), 2, letRes.status());
        assertTrue(letRes.output(), letRes.output().contains("2 assertion(s) checked"));
        assertTrue(letRes.output(), letRes.output().contains("1 with a counterexample."));
    }

    @Test(timeout = 60000)
    public void repeatedTemplateExpansionAndGeneratedNameCollisionsWork() throws Exception {
        // Repeated indexed-clafer assertion expansion.
        String repeated = """
                a[2] -> integer
                [ a[0] = 0 && a[1] = 1 ]
                for k in 0..1
                  assert [ a[k] = 0 ]
                """;
        CheckRun repRes = runCheck(repeated, null);
        assertEquals(repRes.output(), 2, repRes.status());
        assertTrue(repRes.output(), repRes.output().contains("2 assertion(s) checked"));
        assertTrue(repRes.output(), repRes.output().contains("1 with a counterexample."));

        // Parameterized abstract template instantiated twice with one passing and one failing assertion.
        String template = """
                abstract Box<N>
                  v -> integer
                  assert [ v != N ]
                b1 : Box<1>
                  [ v = 1 ]
                b2 : Box<2>
                  [ v = 1 ]
                """;
        CheckRun tplRes = runCheck(template, null);
        assertEquals(tplRes.output(), 2, tplRes.status());
        assertTrue(tplRes.output(), tplRes.output().contains("2 assertion(s) checked"));
        assertTrue(tplRes.output(), tplRes.output().contains("1 with a counterexample."));

        // User clafers whose names collide directly with both base and suffixed assertion names
        // at the exact assertion line/column (line 9, column 12), plus derived/prefix variants.
        String collision = """
                assertAt_9_12 ?
                assertAt_9_12_2 ?
                assertAt_9_12_c1 ?
                assertAt_9 ?
                r_assertAt_9 ?
                x -> integer
                [ x = 0 ]
                for i in 1..2
                  assert [ x != i ]
                """;
        var colIr = ToIr.toIr(collision);
        assertEquals(colIr.messages().toString(), List.of(), colIr.messages());
        var colTranslated = AlloyGenerator.translate(colIr.model(), colIr.scopes().orElseThrow().clafers(), 10);
        assertEquals(List.of("assertAt_9_12", "assertAt_9_12_2"),
                colTranslated.assertions().stream().map(AlloyGenerator.Assertion::name).toList());
        assertNotEquals("assertAt_9_12", colTranslated.alloyNames().get("assertAt_9_12"));
        assertNotEquals("assertAt_9_12_2", colTranslated.alloyNames().get("assertAt_9_12_2"));
        CheckRun colRes = runCheck(collision, null);
        assertEquals(colRes.output(), 0, colRes.status());
        assertTrue(colRes.output(), colRes.output().contains("2 assertion(s) checked"));
        assertTrue(colRes.output(), colRes.output().contains("0 with a counterexample."));

        // Local variables named like generated assertions (quantifier, let, comprehension)
        // must rename cleanly in AlloyInput.safeLocal without looping or colliding.
        String localCollision = """
                A
                  v -> integer
                  [ v = 1 ]
                [ all assertAt_3_5 : A | some assertAt_3_5 ]
                [ let assertAt_3_5 = A in some assertAt_3_5 ]
                [ (sum assertAt_3_5 : A where some assertAt_3_5 | assertAt_3_5.v.dref) = 1 ]
                for i in 1..2
                  assert [ A.v != i + 1 ]
                """;
        CheckRun localRes = runCheck(localCollision, null);
        assertEquals(localRes.output(), 0, localRes.status());
        assertTrue(localRes.output(), localRes.output().contains("2 assertion(s) checked"));
        assertTrue(localRes.output(), localRes.output().contains("0 with a counterexample."));
    }
}
