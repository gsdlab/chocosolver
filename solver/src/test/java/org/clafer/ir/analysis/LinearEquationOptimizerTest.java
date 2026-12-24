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
 *
 * @author jimmy
 */
public class LinearEquationOptimizerTest {

    @Test
    public void testNotOptimizable() {
        IrModule module = new IrModule();
        IrIntVar i = Irs.boundInt("i", -3, 4);
        IrIntVar j = Irs.boundInt("j", -3, 4);
        module.addConstraint(Irs.lessThan(i, Irs.add(j, 1)));

        module = LinearEquationOptimizer.optimize(module);

        assertEquals(1, module.getConstraints().size());
    }

    /**
     * Whether an optimization was lossy belongs to that optimization. It was
     * static and never reset, so a lossy optimization made every later one
     * keep its original constraints too.
     */
    @Test
    public void testLossyDoesNotCarryOver() {
        IrModule lossy = new IrModule();
        IrIntVar x = Irs.boundInt("x", 0, 100000);
        IrIntVar y = Irs.boundInt("y", 0, 100000);
        lossy.addConstraint(Irs.lessThanEqual(Irs.add(x, y), 60000));
        LinearEquationOptimizer.optimize(lossy);

        testNotOptimizable();
        testEqualitySubsumesInequality();
    }

    @Test
    public void testEqualitySubsumesInequality() {
        IrModule module = new IrModule();
        IrIntVar i = Irs.boundInt("i", -3, 4);
        IrIntVar j = Irs.boundInt("j", -3, 4);
        module.addConstraint(Irs.equal(i, Irs.add(j, 1)));
        module.addConstraint(Irs.lessThanEqual(i, Irs.add(j, 2)));

        module = LinearEquationOptimizer.optimize(module);

        assertEquals(1, module.getConstraints().size());
    }

    @Test
    public void testCombineInequalties() {
        IrModule module = new IrModule();
        IrIntVar i0 = Irs.boundInt("i0", 0, 4);
        IrIntVar i1 = Irs.boundInt("i1", 0, 4);
        IrIntVar i2 = Irs.boundInt("i2", 0, 4);
        IrIntVar i3 = Irs.boundInt("i3", 0, 4);
        module.addConstraint(Irs.greaterThan(Irs.add(i0, i1, i2, i3), 0));
        module.addConstraint(Irs.greaterThanEqual(i0, i1));
        module.addConstraint(Irs.greaterThanEqual(i1, i2));
        module.addConstraint(Irs.greaterThanEqual(i2, i3));

        module = LinearEquationOptimizer.optimize(module);

        assertTrue(module.getConstraints().contains(Irs.lessThanEqual(Irs.One, i0)));
    }

    @Test(timeout = 10000)
    public void testEndToEndIssue184FourierMotzkinTerminatesAndFindsAllInstances() throws Exception {
        String source = "a -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "b -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "c -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "d -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "[ c + b >= c ]\n"
                + "[ c + b >= d ]\n"
                + "[ d > c + 0 ]\n"
                + "[ d > a ]\n";

        Set<String> expected = new HashSet<>();
        for (int a = 0; a <= 2; a++) {
            for (int b = 0; b <= 2; b++) {
                for (int c = 0; c <= 2; c++) {
                    for (int d = 0; d <= 2; d++) {
                        if (c + b >= c && c + b >= d && d > c && d > a) {
                            expected.add("a=" + a + ",b=" + b + ",c=" + c + ",d=" + d);
                        }
                    }
                }
            }
        }
        assertEquals(8, expected.size());

        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "issue184.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            Set<String> got = new HashSet<>();
            while (solver.find()) {
                assertTrue("Unexpected extra solutions", solver.instanceCount() < 20);
                got.add(Arrays.stream(solver.instance().getTopClafers())
                        .map(cl -> cl.getType().getName() + "=" + cl.getRef())
                        .sorted().collect(Collectors.joining(",")));
            }
            assertEquals("Option " + option, expected, got);
        }
    }

    @Test(timeout = 10000)
    public void testEndToEndCyclicLinearInequalitiesTerminateAndMatchBruteForce() throws Exception {
        String source = "a -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "b -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "c -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "d -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "[ c + b >= d ]\n"
                + "[ a + b >= d ]\n"
                + "[ d > c ]\n"
                + "[ d > a ]\n";

        Set<String> expected = new HashSet<>();
        for (int a = 0; a <= 2; a++) {
            for (int b = 0; b <= 2; b++) {
                for (int c = 0; c <= 2; c++) {
                    for (int d = 0; d <= 2; d++) {
                        if (c + b >= d && a + b >= d && d > c && d > a) {
                            expected.add("a=" + a + ",b=" + b + ",c=" + c + ",d=" + d);
                        }
                    }
                }
            }
        }

        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "issue184-cyclic.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            Set<String> got = new HashSet<>();
            while (solver.find()) {
                assertTrue("Unexpected extra solutions", solver.instanceCount() < 50);
                got.add(Arrays.stream(solver.instance().getTopClafers())
                        .map(cl -> cl.getType().getName() + "=" + cl.getRef())
                        .sorted().collect(Collectors.joining(",")));
            }
            assertEquals("Option " + option, expected, got);
        }
    }
}
