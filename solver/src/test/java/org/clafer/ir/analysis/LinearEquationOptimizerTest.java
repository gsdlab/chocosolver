package org.clafer.ir.analysis;

import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.common.UnsatisfiableException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.frontend.ToIr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.Irs;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertThrows;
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

    @Test
    public void testContradictoryLinearEquationsThrowUnsatisfiable() {
        IrModule module = new IrModule();
        IrIntVar b = Irs.boundInt("b", 0, 2);
        IrIntVar d = Irs.boundInt("d", 0, 2);
        module.addConstraint(Irs.equal(Irs.add(b, d), d));
        module.addConstraint(Irs.equal(Irs.add(b, b), Irs.add(b, 2)));

        assertThrows(UnsatisfiableException.class, () -> LinearEquationOptimizer.optimize(module));
    }

    @Test
    public void testSelfContradictoryZeroVariableEquationThrowsUnsatisfiable() {
        IrModule module = new IrModule();
        IrIntVar b = Irs.boundInt("b", 0, 2);
        IrIntVar d = Irs.boundInt("d", 0, 2);
        module.addConstraint(Irs.equal(Irs.add(b, d), Irs.add(Irs.add(d, b), 1)));

        assertThrows(UnsatisfiableException.class, () -> LinearEquationOptimizer.optimize(module));
    }

    @Test
    public void testTautologyZeroVariableEquationIsDropped() {
        IrModule module = new IrModule();
        IrIntVar b = Irs.boundInt("b", 0, 2);
        IrIntVar d = Irs.boundInt("d", 0, 2);
        module.addVariables(b, d);
        module.addConstraint(Irs.equal(Irs.add(b, d), Irs.add(d, b)));

        IrModule optimized = LinearEquationOptimizer.optimize(module);
        assertEquals(2, optimized.getConstraints().size());
    }

    @Test
    public void testContradictoryThreeVariableEqualitiesThrowUnsatisfiable() {
        IrModule module = new IrModule();
        IrIntVar x = Irs.boundInt("x", 0, 4);
        IrIntVar y = Irs.boundInt("y", 0, 4);
        IrIntVar z = Irs.boundInt("z", 0, 4);
        IrIntVar w = Irs.boundInt("w", 0, 4);
        module.addConstraint(Irs.equal(Irs.add(x, y, z), 1));
        module.addConstraint(Irs.equal(Irs.add(x, y, w), 1));
        module.addConstraint(Irs.equal(Irs.add(x, z, w), 1));
        module.addConstraint(Irs.equal(Irs.add(y, z, w), 1));
        module.addConstraint(Irs.equal(Irs.add(x, y, z, w), 3));

        assertThrows(UnsatisfiableException.class, () -> LinearEquationOptimizer.optimize(module));
    }

    @Test(timeout = 60000)
    public void testEndToEndIssue183ContradictoryLinearEquationsHaveNoInstances() throws Exception {
        String source = "b -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "d -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "[ b + d = d ]\n"
                + "[ b + b = b + 2 ]\n";

        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "issue183.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            assertFalse("Expected no instances for " + option, solver.find());
        }

        var unsat = ClaferCompiler.compileUnsat(ast.model(), scope);
        assertEquals("Expected both contradictory constraints in unsat core", 2, unsat.unsatCore().size());
    }

    @Test(timeout = 60000)
    public void testEndToEndSelfContradictoryLinearEquationHasNoInstances() throws Exception {
        String source = "b -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "d -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "[ b + d = d + b + 1 ]\n";

        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "issue183-self.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            assertFalse("Expected no instances for " + option, solver.find());
        }
    }

    @Test(timeout = 60000)
    public void testEndToEndConsistentRedundantLinearEquationsSolve() throws Exception {
        String source = "b -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "d -> integer\n"
                + "  [ this >= 0 && this <= 2 ]\n"
                + "[ b + d = d ]\n"
                + "[ b + b = b ]\n";

        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "issue183-consistent.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            assertEquals("Expected 3 solutions (b=0, d in 0..2) for " + option, 3, solver.allInstances().length);
        }
    }
}
