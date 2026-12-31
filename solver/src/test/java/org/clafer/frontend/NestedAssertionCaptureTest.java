package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.instance.InstanceClafer;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/** A nested assertion's generated context must not capture user quantifiers. */
public class NestedAssertionCaptureTest {

    @Test
    public void trueParentAssertionsHaveNoFalseCounterexamples() throws Exception {
        for (String property : List.of(
                "all this_ : this.this_ | this_.parent = this",
                "all q : this.this_ | q.parent = this",
                "all this_ : a.b | all this__ : this.this_ | this__.parent = this")) {
            checkStatic(model("this_", property), true);
            checkTemporal(model("this_", "G (" + property + ")"), true);
        }
    }

    @Test
    public void falseAssertionsReturnCounterexamplesThatFalsifyTheSource() throws Exception {
        for (String property : List.of(
                "all this_ : a.b | some this_.c => some this.c",
                "all q : a.b | some q.c => some this.c",
                "all this_ : a.b | all this__ : a.b | some this__.c => some this.c")) {
            checkStatic(model("c", property), false);
            checkTemporal(model("c", "G (" + property + ")"), false);
        }
    }

    @Test
    public void absentAssertionOwnersRemainVacuous() throws Exception {
        String property = "all this_ : a.b | some this_.c => some this.c";
        String source = model("c", property).replace("a\n", "a ?\n") + "[ no a ]\n";
        checkStatic(source, true);
        checkTemporal(source.replace(property, "G (" + property + ")"), true);
    }

    @Test
    public void unboundedChecksPreserveTheAssertionContext() throws Exception {
        for (String binder : List.of("this_", "q")) {
            for (boolean holds : new boolean[]{false, true}) {
                String property = holds
                        ? "all " + binder + " : this.this_ | " + binder + ".parent = this"
                        : "all " + binder + " : a.b | some " + binder + ".c => some this.c";
                var input = input(model(holds ? "this_" : "c", "G (" + property + ")"));
                var options = new Z3Options(Map.of(), BigInteger.valueOf(-16), BigInteger.valueOf(15),
                        10000, 0, 10000, true, false, 256, 3);
                try (var backend = new Z3Backend(input, options)) {
                    var results = backend.checkAssertionsByKInduction(3, 3);
                    assertEquals(1, results.size());
                    assertEquals(holds ? Z3Backend.InductionStatus.PROVED
                            : Z3Backend.InductionStatus.COUNTEREXAMPLE, results.get(0).status());
                    if (!holds) checkCounterexample(results.get(0).witness());
                }
            }
        }
    }

    private static String model(String child, String property) {
        return "a\n  b 2\n    " + child + " ?\n    assert [ " + property + " ]\n";
    }

    private static ToIr.Result input(String source) {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        assertEquals(1, input.model().assertions().size());
        return input;
    }

    private static Repl.Io quiet() {
        var out = new PrintStream(OutputStream.nullOutputStream());
        return new Repl.Io(null, out, out);
    }

    private static void checkStatic(String source, boolean holds) throws Exception {
        var input = input(source);
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        assertTrue("The assertion must be checked on a satisfiable model",
                ClaferCompiler.compile(ast.model(), scope).find());
        var checker = ClaferCompiler.compile(ast.model(), scope, ast.assertions());
        assertEquals(source, !holds, checker.find());
        if (!holds) {
            var roots = checker.instance().getTopClafers();
            assertEquals(1, roots.length);
            assertEquals("a", roots[0].getType().getName());
            var owners = roots[0].getChildren();
            assertEquals(2, owners.length);
            int children = 0;
            for (InstanceClafer owner : owners) {
                assertEquals("b", owner.getType().getName());
                assertTrue(owner.getChildren().length <= 1);
                for (InstanceClafer child : owner.getChildren()) {
                    assertEquals("c", child.getType().getName());
                    children++;
                }
            }
            assertEquals("One b must have c and the other must lack it", 1, children);
            assertFalse(checker.find());
        }
        checkZ3(input, holds, false);
        checkAlloy(input, holds);
    }

    private static void checkTemporal(String source, boolean holds) throws Exception {
        var input = input(source);
        checkZ3(input, holds, true);
        checkAlloy(input, holds);
    }

    private static void checkZ3(ToIr.Result input, boolean holds, boolean temporal) throws Exception {
        var options = new Z3Options(Map.of(), BigInteger.valueOf(-16), BigInteger.valueOf(15),
                10000, 0, 10000, temporal, false, 256, 2);
        try (var backend = new Z3Backend(input, options)) {
            assertNotNull("The model must have an instance or trace", backend.nextSolution());
            var results = backend.checkAssertions();
            assertEquals(1, results.size());
            assertEquals(holds ? Z3Backend.AssertionStatus.HOLDS : Z3Backend.AssertionStatus.COUNTEREXAMPLE,
                    results.get(0).status());
            if (!holds) checkCounterexample(results.get(0).witness());
        }
    }

    private static void checkAlloy(ToIr.Result input, boolean holds) throws Exception {
        var backend = new AlloyBackend(() -> input, "model.cfr", new AlloyBackend.Options(2, false, false));
        backend.start(quiet());
        assertNotNull("The model must have an instance or trace", backend.next(quiet()));
        var witnesses = new ArrayList<Solution>();
        int status = backend.checkStatus(quiet(), null, shown -> witnesses.add(shown.solution()));
        assertEquals(holds ? 0 : 2, status);
        assertEquals(holds ? 0 : 1, witnesses.size());
        witnesses.forEach(NestedAssertionCaptureTest::checkCounterexample);
    }

    private static void checkCounterexample(Solution witness) {
        assertNotNull(witness);
        boolean falsifies = false;
        for (ClaferModel state : witness.models()) {
            assertEquals(1, state.topLevel().size());
            var root = state.topLevel().get(0);
            assertEquals("a", root.uid());
            assertEquals(2, root.children().size());
            int children = 0;
            for (var owner : root.children()) {
                assertEquals("b", owner.uid());
                assertTrue(owner.children().size() <= 1);
                for (var child : owner.children()) {
                    assertEquals("c", child.uid());
                    children++;
                }
            }
            falsifies |= children == 1;
        }
        assertTrue("A counterexample needs a state where one b has c and the other lacks it", falsifies);
    }
}
