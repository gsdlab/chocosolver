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
import org.clafer.domain.Domains;
import org.clafer.frontend.ToIr;
import org.clafer.ir.IrBoolExpr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.Irs;
import org.clafer.ir.compiler.IrCompiler;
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

    @Test(timeout = 60000)
    public void testIssue242LargerIntegerScopePreservesSatisfiability() throws Exception {
        String source = "a -> integer\n"
                + "b -> integer\n"
                + "c -> integer\n"
                + "d -> integer\n"
                + "e -> integer\n"
                + "[ a <= b + b ]\n"
                + "[ b <= c + c ]\n"
                + "[ c <= d + d ]\n"
                + "[ d <= e + e ]\n"
                + "[ a >= 100 ]\n";
        for (int sign : new int[]{1, -1}) {
            String signedSource = sign > 0 ? source
                    : source.replace("<=", ">=").replace("a >= 100", "a <= -100");
            var input = ToIr.toIr(signedSource);
            assertEquals(List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(List.of(), ast.diagnostics());

            for (int bound : new int[]{134217727, 134217728, 134217729, 140000000}) {
                for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
                    var scope = Scope.defaultScope(1).intLow(sign < 0 ? -bound : 0)
                            .intHigh(sign > 0 ? bound : 0);
                    var solver = ClaferCompiler.compile(ast.model(), scope, option);
                    assertTrue("Expected an instance at bound=" + (sign * bound) + " with " + option,
                            solver.find());
                    var values = Arrays.stream(solver.instance().getTopClafers())
                            .collect(Collectors.toMap(cl -> cl.getType().getName(), cl -> (Integer) cl.getRef()));
                    assertTrue(sign * values.get("a") >= 100);
                    for (String[] pair : new String[][]{{"a", "b"}, {"b", "c"}, {"c", "d"}, {"d", "e"}}) {
                        assertTrue(sign * values.get(pair[0]) <= sign * 2L * values.get(pair[1]));
                    }
                }
            }
        }
    }

    @Test(timeout = 60000)
    public void testDerivedScalesPreserveValidAndInvalidWitnesses() {
        for (boolean equality : new boolean[]{false, true}) {
            for (int sign : new int[]{-1, 1}) {
                for (int offset : new int[]{0, 1}) {
                    IrIntVar[] vars = new IrIntVar[5];
                    IrModule module = new IrModule();
                    for (int i = 0; i < vars.length; i++) {
                        vars[i] = Irs.boundInt("v" + i, -140000000, 140000000);
                    }
                    for (int i = 0; i < vars.length - 1; i++) {
                        // Keep signed coefficients in the optimizer's supported linear fragment.
                        var scaled = Irs.mul(sign * 2, vars[i + 1],
                                Domains.boundDomain(-280000000, 280000000));
                        var right = Irs.add(scaled, offset);
                        module.addConstraint(equality ? Irs.equal(vars[i], right)
                                : sign < 0 && i % 2 == 1 ? Irs.greaterThanEqual(vars[i], right)
                                : Irs.lessThanEqual(vars[i], right));
                    }
                    IrModule optimized = LinearEquationOptimizer.optimize(module);

                    // Fix values only after optimization, so narrow domains cannot hide overflow.
                    int[] witness = new int[vars.length];
                    witness[4] = 7;
                    for (int i = 3; i >= 0; i--) {
                        witness[i] = sign * 2 * witness[i + 1] + offset;
                    }
                    assertOptimizedWitness(optimized, vars, witness, true);
                    witness[0]++;
                    assertOptimizedWitness(optimized, vars, witness, false);
                }
            }
        }
    }

    private static void assertOptimizedWitness(IrModule optimized, IrIntVar[] vars,
            int[] witness, boolean expected) {
        IrModule fixed = new IrModule().addConstraints(optimized.getConstraints());
        for (int i = 0; i < vars.length; i++) {
            fixed.addConstraint(Irs.equal(vars[i], witness[i]));
        }
        Model model = new Model();
        try {
            IrCompiler.compile(fixed, model, true);
        } catch (UnsatisfiableException e) {
            assertFalse("A valid witness was lost", expected);
            return;
        }
        assertEquals("Witness " + Arrays.toString(witness), expected, model.getSolver().solve());
    }

    @Test
    public void testNegatedScaleCannotReachExclusiveUpperEndpoint() {
        IrIntVar x = Irs.boundInt("x", 0, 10);
        IrIntVar y = Irs.boundInt("y", -Integer.MAX_VALUE, 0);
        IrBoolExpr original = Irs.equal(Irs.add(x, y), 0);
        IrModule optimized = LinearEquationOptimizer.optimize(new IrModule().addConstraint(original));

        // Rewriting x + y = 0 to x = -y would give -y the forbidden MAX_VALUE bound.
        assertTrue(optimized.getConstraints().contains(original));
        assertOptimizedWitness(optimized, new IrIntVar[]{x, y}, new int[]{1, -1}, true);
        assertOptimizedWitness(optimized, new IrIntVar[]{x, y}, new int[]{1, 0}, false);
    }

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
        module.addConstraint(Irs.equal(Irs.add(x, y, z), 1));
        module.addConstraint(Irs.equal(Irs.add(x, y, z), 3));

        assertThrows(UnsatisfiableException.class, () -> LinearEquationOptimizer.optimize(module));
    }

    @Test
    public void testContradictoryDenseEqualitiesHaveNoSolutions() {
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

        // Fourier-Motzkin elimination keeps only some of the inequalities, so the optimizer
        // may leave this contradiction to the solver. Without coalescing, the solver gets it.
        Model model = new Model();
        try {
            IrCompiler.compile(module, model, false);
        } catch (UnsatisfiableException e) {
            return;
        }
        assertFalse(model.getSolver().solve());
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
