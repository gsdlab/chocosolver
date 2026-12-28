package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.OutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.HashSet;
import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.junit.Assume.assumeTrue;

/** Tests for {@code AlloyNavigationOptimizer} on the Alloy solving path (gsdlab/clafer#75). */
public class AlloyNavigationOptimizerTest {

    private final Repl.Io quiet = new Repl.Io(null, new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private static ToIr.Result compile(String source) {
        var ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        return ir;
    }

    private static String translateCode(String source) throws Exception {
        var ir = compile(source);
        return AlloyGenerator.translate(ir.model(), ir.scopes().orElseThrow().clafers(),
                ir.model().options().traceLength().orElse(10), AlloyGenerator.escapes(source)).code();
    }

    private static String generateCode(String source) throws Exception {
        var ir = compile(source);
        return AlloyGenerator.generate(ir.model(), ir.scopes().orElseThrow().clafers(),
                ir.model().options().traceLength().orElse(10), false, false, AlloyGenerator.escapes(source));
    }

    private int countInstances(String source) throws Exception {
        var ir = compile(source);
        AlloyBackend backend = new AlloyBackend(() -> ir, "opt.cfr", new AlloyBackend.Options(4, true, false));
        try {
            backend.prepare();
            var seen = new HashSet<String>();
            int count = 0;
            for (var shown = backend.next(quiet); shown != null; shown = backend.next(quiet)) {
                assertTrue(shown.solution() instanceof Solution.Instance);
                String json = JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo);
                assertTrue("Duplicate instance: " + json, seen.add(json));
                count++;
            }
            return count;
        } finally {
            backend.quit();
        }
    }

    private int countTraces(String source, Integer globalScope) throws Exception {
        var ir = compile(source);
        AlloyBackend backend = new AlloyBackend(() -> ir, "opt-temp.cfr", new AlloyBackend.Options(4, true, false));
        try {
            if (globalScope != null) {
                backend.setInitialGlobalScope(globalScope);
            }
            backend.prepare();
            int count = 0;
            while (backend.next(quiet) != null) {
                count++;
            }
            return count;
        } finally {
            backend.quit();
        }
    }

    @Test(timeout = 60000)
    public void issue75DeepGlobalChainCollapsesInTranslateOnly() throws Exception {
        String model = """
                a
                  b ?
                    c
                    d ?
                      e ?
                [ a.b.d.e ]
                """;
        String translated = translateCode(model);
        String generated = generateCode(model);
        // Solving path collapses a.b.d.e directly to alive_e.
        assertTrue("Expected collapsed constraint fact { some alive_e }:\n" + translated,
                translated.contains("fact { some alive_e }"));
        assertFalse("Did not expect chained .@r_b.@r_d.@r_e in translate():\n" + translated,
                translated.contains(".@r_b).@r_d).@r_e"));
        // Compiler output (-m alloy / .als.reg) preserves written navigation paths verbatim.
        assertTrue("Expected generate() to preserve written navigation path:\n" + generated,
                generated.contains(".@r_b).@r_d).@r_e"));
        assertEquals(1, countInstances(model));
    }

    @Test(timeout = 60000)
    public void multiHopThisChainCollapsesWhileOneHopThisStaysDirect() throws Exception {
        String model = """
                a ?
                  b ?
                    d ?
                      e ?
                  [ some this.b.d.e ]
                  [ some this.b ]
                """;
        String translated = translateCode(model);
        assertTrue("Expected 3-hop this.b.d.e to collapse to alive_e:\n" + translated,
                translated.contains("some alive_e"));
        assertTrue("Expected 1-hop this.b to stay direct self_.@r_b:\n" + translated,
                translated.contains("some self_.@r_b"));
        // a=0 (1) or a=1,b=1,d=1,e=1 (1) => 2 instances.
        assertEquals(2, countInstances(model));
    }

    @Test(timeout = 60000)
    public void staticTwoHopSingletonThisStaysDirectWhileMultiInstanceIntermediateCollapses() throws Exception {
        // Regression test for #353: in static models, 2-hop this.m.choice through a singleton xor
        // child stays direct ((self_.@r_m).@r_choice) rather than rewriting to alive_choice.
        String singletonMid = """
                Root
                  xor m
                    c1
                    c2
                  flag ?
                  [ m.c1 => flag ]
                """;
        String translatedSingleton = translateCode(singletonMid);
        assertTrue("Expected static 2-hop singleton this.m.c1 to keep (self_.@r_m).@r_c1:\n" + translatedSingleton,
                translatedSingleton.contains("(self_.@r_m).@r_c1"));
        assertFalse("Did not expect static 2-hop singleton this.m.c1 to rewrite to alive_c1:\n" + translatedSingleton,
                translatedSingleton.contains("some alive_c1"));
        // m=c1 => flag=1 (1); m=c2 => flag in {0,1} (2) => 3 instances.
        assertEquals(3, countInstances(singletonMid));
        // Witness validity: forcing c1 with no flag must be UNSAT.
        assertEquals(0, countInstances(singletonMid + "\n[ Root.m.c1 && no Root.flag ]\n"));

        // Global 2-hop chains outside Root still collapse to alive_c1.
        String globalTwoHop = """
                Root
                  xor m
                    c1
                    c2
                  flag ?
                [ Root.m.c1 => Root.flag ]
                """;
        String translatedGlobal = translateCode(globalTwoHop);
        assertTrue("Expected global Root.m.c1 to collapse to alive_c1:\n" + translatedGlobal,
                translatedGlobal.contains("some alive_c1"));
        assertEquals(3, countInstances(globalTwoHop));

        // When the intermediate child can have > 1 instance, 2-hop this.item.flag still collapses.
        String multiMid = """
                Root
                  item 2
                    flag ?
                  [ some this.item.flag ]
                """;
        String translatedMulti = translateCode(multiMid);
        assertTrue("Expected 2-hop this.item.flag with multi-instance item to collapse to alive_flag:\n" + translatedMulti,
                translatedMulti.contains("some alive_flag"));
        // Up to symmetry of the two items: 1 flag or 2 flags => 2 non-isomorphic instances.
        assertEquals(2, countInstances(multiMid));

        // Inherited outer child joins cannot collapse (.m is declared under State, not s0), so
        // this.s0 must stay direct self_.@r_s0 rather than detaching to alive_s0.
        String inheritedOuter = """
                abstract State
                  xor m
                    c1
                    c2
                Root
                  s0 : State
                  flag ?
                  [ s0.m.c1 => flag ]
                """;
        String translatedInherited = translateCode(inheritedOuter);
        assertTrue("Expected inherited outer chain to keep self_.@r_s0:\n" + translatedInherited,
                translatedInherited.contains("self_.@r_s0"));
        assertFalse("Did not expect this.s0 to detach to alive_s0 when outer .m cannot collapse:\n" + translatedInherited,
                translatedInherited.contains("alive_s0.@r_"));
        assertEquals(3, countInstances(inheritedOuter));
        assertEquals(0, countInstances(inheritedOuter + "\n[ Root.s0.m.c1 && no Root.flag ]\n"));

        // Shadowed outer child joins cannot collapse (local name matches child), so the inner
        // this.b must stay direct self_.@r_b rather than rewriting to alive_b.
        String shadowedOuter = """
                Root
                  b ?
                    c ?
                      d ?
                  [ some c : b.c | some this.b.c.d ]
                """;
        String translatedShadowed = translateCode(shadowedOuter);
        assertTrue("Expected shadowed outer join to keep self_.@r_b:\n" + translatedShadowed,
                translatedShadowed.contains("self_.@r_b"));
        assertFalse("Did not expect this.b to rewrite to alive_b when outer .c is shadowed:\n" + translatedShadowed,
                translatedShadowed.contains("alive_b.@r_"));
        // Requires b, c, d all present => 1 instance.
        assertEquals(1, countInstances(shadowedOuter));
    }

    @Test(timeout = 60000)
    public void chainedParentNavigationCollapsesToSingletonAncestor() throws Exception {
        String model = """
                rootNode
                  branch
                    leaf ?
                      [ some this.parent.parent.sibling.flag ]
                  sibling ?
                    flag ?
                """;
        String translated = translateCode(model);
        assertTrue("Expected chained this.parent.parent.sibling.flag to collapse to alive_flag:\n" + translated,
                translated.contains("some alive_flag"));
        assertFalse("Did not expect @p_leaf join in constraint:\n" + translated,
                translated.contains("self_.(@p_leaf"));
        // sibling=0 => leaf=0 (1); sibling=1,flag=0 => leaf=0 (1); sibling=1,flag=1 => leaf in {0,1} (2) => 4.
        assertEquals(4, countInstances(model));
    }

    @Test(timeout = 60000)
    public void parentChainDoesNotCollapseIntoShadowingLocal() throws Exception {
        // The local 'a' (a b) shadows the clafer 'a', so this.parent.parent must not become NameExp("a").
        String model = """
                a
                  b 2
                    c
                      [ some a : b | this.parent.parent = a.parent ]
                """;
        assertEquals(1, countInstances(model));
        String temporal = """
                //# OPTIONS --tl=2
                a
                  b 2
                    c ?
                      [ X (some a : b | this.parent.parent = a.parent) ]
                """;
        assertTrue("Shadowing local must not make the temporal model unsatisfiable", countTraces(temporal, null) > 0);
    }

    @Test(timeout = 60000)
    public void inheritedChildOnSubtypeDoesNotCollapse() throws Exception {
        String model = """
                abstract Base
                  flag ?
                x : Base
                y : Base
                [ some x.flag ]
                [ no y.flag ]
                """;
        String translated = translateCode(model);
        assertTrue("Expected subtype join alive_x.@r_flag to be preserved:\n" + translated,
                translated.contains("alive_x.@r_flag"));
        assertTrue("Expected subtype join alive_y.@r_flag to be preserved:\n" + translated,
                translated.contains("alive_y.@r_flag"));
        assertEquals(1, countInstances(model));
    }

    @Test(timeout = 60000)
    public void optionalReferenceAndEmptyPrefixDoNotCollapse() throws Exception {
        String refModel = """
                a ?
                  b ?
                r -> a ?
                [ some r.dref.b ]
                """;
        String refAls = translateCode(refModel);
        assertTrue("Expected r.dref.b to keep .@r_b:\n" + refAls, refAls.contains(".@r_b"));
        // r must exist, point to a, and b must exist => 1 instance.
        assertEquals(1, countInstances(refModel));

        String diffModel = """
                a
                  b
                [ some (a -- a).b ]
                """;
        assertEquals(0, countInstances(diffModel));
    }

    @Test(timeout = 60000)
    public void relationalOperatorsDoNotCollapseBinaryRelations() throws Exception {
        String model = """
                abstract Node
                  succ -> Node ?
                A : Node
                B : Node
                [ B in A.closure(succ) ]
                [ A in B.inverse(succ) ]
                [ A in A.rclosure(succ) ]
                [ #closure(Node.succ) >= 1 ]
                """;
        String translated = translateCode(model);
        assertTrue("Expected closure/inverse relations to remain relational:\n" + translated,
                translated.contains("^(") && translated.contains("~("));
        // A -> B (1), B -> {none, A, B} (3) => 3 instances.
        assertEquals(3, countInstances(model));
    }

    @Test(timeout = 60000)
    public void multiInstanceParentDoesNotCollapseThisOrParent() throws Exception {
        String model = """
                box 2
                  item ?
                    val ?
                  [ some this.item.val ]
                """;
        String translated = translateCode(model);
        assertFalse("Multi-instance box must not collapse this.item.val to alive_val:\n" + translated,
                translated.contains("some alive_val"));
        // Each of the 2 boxes must have item and val => 1 instance.
        assertEquals(1, countInstances(model));
    }

    @Test(timeout = 60000)
    public void temporalNonFinalSingletonDoesNotCollapseThisAcrossTime() throws Exception {
        // Under raised scope 2, a non-final 0..1 clafer 'a' can swap identities across states:
        // state 0: a0 alive (no b, no e), state 1: a0 dies and a1 is born with b1.e1.
        // For a0, F (some this.b.e) MUST be FALSE because a0 never gets a b.e of its own!
        // Collapsing this.b.e -> alive_e inside F(...) would unsoundly allow that trace.
        String model = """
                //# OPTIONS --tl=2
                a ?
                  b ?
                    e ?
                  [ initially (no this.b) ]
                  [ F (some this.b.e) ]
                [ initially (some a) ]
                [ F (no a) || G (some a) ]
                """;
        String translated = translateCode(model);
        assertTrue("Non-final temporal this.b.e inside F must keep self_.@r_b:\n" + translated,
                translated.contains("self_.@r_b"));

        // Verify semantic equivalence against unoptimized generate() via direct model check:
        // A trace where a0 exists at state 0 without b, and at state 1 a0 dies while a1 is born with b.e
        // must be UNSAT when we force a0 never to have b.
        String trap = """
                //# OPTIONS --tl=2
                a ?
                  b ?
                    e ?
                  [ initially (no this.b) ]
                  [ G (no this.b) ]
                  [ F (some this.b.e) ]
                [ initially (some a) ]
                """;
        // For any live a at state 0, G(no this.b) and F(some this.b.e) are mutually contradictory
        // even when scope(a) = 2 allows a second atom a1 to exist with b.e in state 1.
        assertEquals(0, countTraces(trap, 2));
    }

    @Test(timeout = 60000)
    public void temporalFinalSingletonSafelyCollapsesThisAcrossTime() throws Exception {
        String model = """
                //# OPTIONS --tl=2
                final a ?
                  b ?
                    e ?
                  [ F (some this.b.e) ]
                [ initially (some a) ]
                """;
        String translated = translateCode(model);
        assertTrue("Final temporal singleton should collapse this.b.e to alive_e:\n" + translated,
                translated.contains("some alive_e"));
        assertTrue(countTraces(model, 2) > 0);
    }

    @Test(timeout = 60000)
    public void temporalParentNavigationUnderRaisedScopeIsSound() throws Exception {
        // When 'a' is non-final 0..1 with scope 2, if a0 dies at state 1 and a1 is born with flag,
        // b0's parentExists guard cancels X(some this.parent.flag) at state 1 either way.
        // If a0 stays alive, a0 is the sole live 'a', so this.parent.flag == alive_flag.
        String model = """
                //# OPTIONS --tl=2
                a ?
                  flag ?
                  b ?
                    [ X (some this.parent.flag) ]
                [ initially (some a.b && no a.flag) ]
                [ X (some a && no a.flag) ]
                """;
        // If a0 stays alive at state 1, X(some this.parent.flag) contradicts X(no a.flag).
        // Under scope 2, a0 CAN die at state 1 while a1 is born (no flag), making X(...) vacuously true!
        // Under scope 1, a0 staying alive at state 1 is the only way X(some a) holds, so it's UNSAT.
        assertEquals(0, countTraces(model, 1));
        assertTrue("Scope 2 allows parent death + rebirth to vacate X(...)", countTraces(model, 2) > 0);
    }

    @Test(timeout = 60000)
    public void filteredAggregateLocalBindingIsNotConfusedWithClaferName() throws Exception {
        String model = """
                item 2
                  val -> integer
                  [ val = 1 || val = 2 ]
                total -> integer
                [ total = (sum item : item where item.val = 2 | item.val) ]
                [ total = 4 ]
                """;
        assertEquals(1, countInstances(model));
    }

    @Test(timeout = 60000)
    public void unsatCoreMappingSurvivesNavigationOptimization() throws Exception {
        // The unsat-core prover is not bundled on every platform (notably Windows, which falls back to sat4j).
        assumeTrue("Alloy unsat-core prover unavailable", new AlloySession().supportsUnsatCores());
        String model = """
                a
                  b ?
                    d ?
                      e ?
                [ some a.b.d.e ]
                [ no a.b.d.e ]
                """;
        var ir = compile(model);
        AlloyBackend backend = new AlloyBackend(() -> ir, "unsat.cfr", new AlloyBackend.Options(4, true, false));
        try {
            backend.prepare();
            var out = new ByteArrayOutputStream();
            var err = new ByteArrayOutputStream();
            var io = new Repl.Io(null, new PrintStream(out), new PrintStream(err));
            assertNull(backend.next(io));
            String report = err.toString(StandardCharsets.UTF_8);
            assertTrue("Expected unsat core to map back to source constraint:\n" + report,
                    report.contains("some a.b.d.e") || report.contains("no a.b.d.e"));
        } finally {
            backend.quit();
        }
    }

    @Test(timeout = 60000)
    public void nestedAssertionsPreserveSemanticsAndVerify() throws Exception {
        String model = """
                a
                  b
                    d
                      e ?
                [ some a.b.d.e ]
                assert [ some a.b.d.e ]
                assert [ no a.b.d.e ]
                """;
        var ir = compile(model);
        AlloyBackend backend = new AlloyBackend(() -> ir, "assert.cfr", new AlloyBackend.Options(4, true, false));
        try {
            backend.prepare();
            var out = new ByteArrayOutputStream();
            var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
            int status = backend.checkStatus(io, null, shown -> {});
            assertEquals(2, status);
            String report = out.toString(StandardCharsets.UTF_8);
            assertTrue(report, report.contains("No counterexample:"));
            assertTrue(report, report.contains("Counterexample of:"));
            assertTrue(report, report.contains("2 assertion(s) checked within the scopes: 1 with a counterexample."));
        } finally {
            backend.quit();
        }
    }
}
