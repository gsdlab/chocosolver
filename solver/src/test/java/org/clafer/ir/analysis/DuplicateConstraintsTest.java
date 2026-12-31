package org.clafer.ir.analysis;

import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.frontend.ToIr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.Irs;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 * Regressions for {@link DuplicateConstraints#removeDuplicates(IrModule)}.
 */
public class DuplicateConstraintsTest {

    @Test
    public void testNotEqualConverseThenLessThanEqualPreservesDirection() {
        IrModule module = new IrModule();
        IrIntVar a = Irs.boundInt("a", 0, 5);
        IrIntVar b = Irs.boundInt("b", 0, 5);
        module.addConstraint(Irs.notEqual(b, a));
        module.addConstraint(Irs.lessThanEqual(a, b));

        IrModule reduced = DuplicateConstraints.removeDuplicates(module);

        assertEquals(Set.of(Irs.lessThan(a, b)), new HashSet<>(reduced.getConstraints()));
    }

    @Test
    public void testNotEqualSameOrderThenLessThanEqual() {
        IrModule module = new IrModule();
        IrIntVar a = Irs.boundInt("a", 0, 5);
        IrIntVar b = Irs.boundInt("b", 0, 5);
        module.addConstraint(Irs.notEqual(a, b));
        module.addConstraint(Irs.lessThanEqual(a, b));

        IrModule reduced = DuplicateConstraints.removeDuplicates(module);

        assertEquals(Set.of(Irs.lessThan(a, b)), new HashSet<>(reduced.getConstraints()));
    }

    @Test
    public void testLessThanEqualThenNotEqualBothOrders() {
        IrIntVar a = Irs.boundInt("a", 0, 5);
        IrIntVar b = Irs.boundInt("b", 0, 5);

        IrModule m1 = new IrModule();
        m1.addConstraint(Irs.lessThanEqual(a, b));
        m1.addConstraint(Irs.notEqual(a, b));
        assertEquals(Set.of(Irs.lessThan(a, b)), new HashSet<>(DuplicateConstraints.removeDuplicates(m1).getConstraints()));

        IrModule m2 = new IrModule();
        m2.addConstraint(Irs.lessThanEqual(a, b));
        m2.addConstraint(Irs.notEqual(b, a));
        assertEquals(Set.of(Irs.lessThan(a, b)), new HashSet<>(DuplicateConstraints.removeDuplicates(m2).getConstraints()));
    }

    @Test
    public void testMutualLessThanEqualBecomesEqual() {
        IrModule module = new IrModule();
        IrIntVar a = Irs.boundInt("a", 0, 5);
        IrIntVar b = Irs.boundInt("b", 0, 5);
        module.addConstraint(Irs.lessThanEqual(a, b));
        module.addConstraint(Irs.lessThanEqual(b, a));

        IrModule reduced = DuplicateConstraints.removeDuplicates(module);

        assertEquals(1, reduced.getConstraints().size());
        assertTrue(reduced.getConstraints().contains(Irs.equal(a, b))
                || reduced.getConstraints().contains(Irs.equal(b, a)));
    }

    @Test(timeout = 60000)
    public void testEndToEndDisjointAllWithLessThanEqualMatchesBasicAndExpected() throws Exception {
        String source = "abstract Box\n"
                + "  v -> integer\n"
                + "    [ this >= 0 && this <= 2 ]\n"
                + "b0 : Box\n"
                + "b1 : Box\n"
                + "[ all disj x; y : Box | x.v != y.v ]\n"
                + "[ b0.v <= b1.v ]\n";
        Set<String> expected = Set.of("b0=0,b1=1", "b0=0,b1=2", "b0=1,b1=2");

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var input = ToIr.toIr(source);
            assertEquals(List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "dup-lte.cfr-scope")
                    .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                    .intLow(-5).intHigh(5);
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            Set<String> got = new HashSet<>();
            while (solver.find()) {
                assertTrue("Unexpected extra solutions", solver.instanceCount() < 20);
                got.add(Arrays.stream(solver.instance().getTopClafers())
                        .map(c -> c.getType().getName() + "=" + c.getChildren()[0].getRef())
                        .sorted().collect(Collectors.joining(",")));
            }
            assertEquals("Option " + option, expected, got);
        }
    }
}
