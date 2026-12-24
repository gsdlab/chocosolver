package org.clafer.ir.analysis;

import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import org.chocosolver.solver.Model;
import org.clafer.ast.ToAst;
import org.clafer.common.UnsatisfiableException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.frontend.ToIr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.Irs;
import org.clafer.ir.compiler.IrCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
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

    private static void assertOptimizedUnsatisfiable(IrModule module) {
        IrModule optimized;
        try {
            optimized = LinearEquationOptimizer.optimize(module);
        } catch (UnsatisfiableException expected) {
            return;
        }
        assertFalse("Expected unsatisfiable module not to lose all constraints",
                optimized.getConstraints().isEmpty());
        Model model = new Model();
        try {
            IrCompiler.compile(optimized, model, false);
        } catch (UnsatisfiableException expected) {
            return;
        }
        assertFalse("Expected optimized module to have no solutions: " + optimized,
                model.getSolver().solve());
    }

    @Test
    public void testContradictoryInequalitiesPreserved() {
        IrModule module = new IrModule();
        IrIntVar a = Irs.boundInt("a", 0, 2);
        IrIntVar b = Irs.boundInt("b", 0, 2);
        module.addConstraint(Irs.lessThan(a, b));
        module.addConstraint(Irs.lessThanEqual(b, a));

        assertOptimizedUnsatisfiable(module);
    }

    @Test
    public void testContradictoryEqualityAndOppositeInequalityPreserved() {
        IrModule module = new IrModule();
        IrIntVar a = Irs.boundInt("a", 0, 2);
        IrIntVar b = Irs.boundInt("b", 0, 2);
        IrIntVar c = Irs.boundInt("c", 0, 2);
        module.addConstraint(Irs.equal(Irs.add(a, b), Irs.add(c, 1)));
        module.addConstraint(Irs.greaterThanEqual(Irs.add(a, b), Irs.add(c, 2)));

        assertOptimizedUnsatisfiable(module);
    }

    @Test
    public void testContradictoryTwoVarEqualityAndOppositeInequalityPreserved() {
        IrModule module = new IrModule();
        IrIntVar a = Irs.boundInt("a", 0, 5);
        IrIntVar b = Irs.boundInt("b", 0, 5);
        module.addConstraint(Irs.equal(a, Irs.add(b, 1)));
        module.addConstraint(Irs.greaterThanEqual(a, Irs.add(b, 2)));

        assertOptimizedUnsatisfiable(module);
    }

    @Test
    public void testEqualitySubsumesOppositeDirectionInequality() {
        IrModule module = new IrModule();
        IrIntVar i = Irs.boundInt("i", -3, 4);
        IrIntVar j = Irs.boundInt("j", -3, 4);
        module.addConstraint(Irs.equal(Irs.add(j, 1), i));
        module.addConstraint(Irs.lessThanEqual(i, Irs.add(j, 2)));
        module.addConstraint(Irs.greaterThanEqual(i, j));

        module = LinearEquationOptimizer.optimize(module);

        assertEquals(1, module.getConstraints().size());
    }

    @Test(timeout = 60000)
    public void testEndToEndContradictoryLinearConstraintsHaveNoInstances() throws Exception {
        String issue182 = "abstract B\n"
                + "  v -> integer\n"
                + "    [ this >= 0 && this <= 2 ]\n"
                + "a : B\n"
                + "b : B\n"
                + "[ a.v != b.v ]\n"
                + "[ a.v >= b.v ]\n"
                + "[ b.v >= a.v ]\n";
        String strictCycle = "abstract B\n"
                + "  v -> integer\n"
                + "    [ this >= 0 && this <= 2 ]\n"
                + "a : B\n"
                + "b : B\n"
                + "[ a.v < b.v ]\n"
                + "[ b.v < a.v ]\n";
        String eqContra = "a -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "b -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "c -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "[ a + b = c + 1 ]\n"
                + "[ a + b >= c + 2 ]\n";
        String eqContra2 = "a -> integer\n"
                + "  [ this >= 0 && this <= 5 ]\n"
                + "b -> integer\n"
                + "  [ this >= 0 && this <= 5 ]\n"
                + "[ a = b + 1 ]\n"
                + "[ a >= b + 2 ]\n";

        for (String source : List.of(issue182, strictCycle, eqContra, eqContra2)) {
            for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
                var input = ToIr.toIr(source);
                assertEquals(List.of(), input.messages());
                var ast = ToAst.toAst(input.model());
                assertEquals(List.of(), ast.diagnostics());
                var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "linear-contra.cfr-scope")
                        .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                        .intLow(-5).intHigh(5);
                var solver = ClaferCompiler.compile(ast.model(), scope, option);
                assertFalse("Expected no instances for option " + option + " on:\n" + source, solver.find());
            }
        }
    }

    @Test(timeout = 60000)
    public void testEndToEndEqualityWithImpliedInequalityPreservesAllInstances() throws Exception {
        String source = "a -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "b -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "c -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "[ a + b = c + 1 ]\n"
                + "[ a + b >= c ]\n";
        Set<String> expected = Set.of(
                "a=0,b=1,c=0", "a=1,b=0,c=0",
                "a=0,b=2,c=1", "a=1,b=1,c=1", "a=2,b=0,c=1",
                "a=1,b=2,c=2", "a=2,b=1,c=2");

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var input = ToIr.toIr(source);
            assertEquals(List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "linear-sat.cfr-scope")
                    .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                    .intLow(-5).intHigh(5);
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
}
