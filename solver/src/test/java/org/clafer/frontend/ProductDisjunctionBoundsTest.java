package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.BoolVar;
import org.chocosolver.solver.variables.IntVar;
import org.clafer.ast.ToAst;
import org.clafer.choco.constraint.Constraints;
import org.clafer.choco.constraint.propagator.PropMulCompareLong;
import org.clafer.choco.constraint.propagator.PropSquareCompareLong;
import org.clafer.common.IntegerRangeException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOptimizer;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.domain.Domains;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.Irs;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #316: Choco-solver product terms inside disjunctions, negations,
 * implications, and inequalities must not unconditionally restrict operands to
 * the integer scope or silently drop out-of-range products.
 */
public class ProductDisjunctionBoundsTest {

    private static ClaferSolver compileChoco(String source, int minint, int maxint, ClaferOption option) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                .intLow(minint).intHigh(maxint);
        return ClaferCompiler.compile(ast.model(), scope, option);
    }

    private static ClaferOptimizer compileChocoOptimizer(String source, int minint, int maxint, ClaferOption option) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                .intLow(minint).intHigh(maxint);
        return ClaferCompiler.compile(ast.model(), scope, ast.objectives(), option);
    }

    private static boolean hasZ3Instance(String source, int minint, int maxint) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var options = new Z3Options(
                Map.of(),
                BigInteger.valueOf(minint),
                BigInteger.valueOf(maxint),
                0,
                0,
                10000,
                false,
                false,
                256,
                1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, options)) {
            return z3.next(quiet) != null;
        }
    }

    private static int getInt(InstanceModel instance, String name) {
        for (InstanceClafer top : instance.getTopClafers()) {
            if (top.getType().getName().equals(name)) {
                return (Integer) top.getRef();
            }
        }
        throw new AssertionError("Missing " + name + " in " + instance);
    }

    private static boolean hasTop(InstanceModel instance, String name) {
        for (InstanceClafer top : instance.getTopClafers()) {
            if (top.getType().getName().equals(name)) {
                return true;
            }
        }
        return false;
    }

    @Test(timeout = 60000)
    public void issue316ReproducerFindsValidInstance() throws Exception {
        String source = """
                x -> integer
                y -> integer
                [ x >= 60000 ]
                [ y = x * x || y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(source, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") >= 60_000);
            assertEquals(5, getInt(inst, "y"));
        }
        assertTrue(hasZ3Instance(source, -100_000_000, 100_000_000));

        // Small non-constant domain whose squares all exceed int32 must not enter
        // an enum loop that silently drops out-of-range products.
        String twoValues = """
                x -> integer
                y -> integer
                [ x >= 60000 && x <= 60001 ]
                [ y = x * x || y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(twoValues, -100_000_000, 100_000_000, option);
            Set<Integer> xs = new HashSet<>();
            while (solver.find()) {
                InstanceModel inst = solver.instance();
                xs.add(getInt(inst, "x"));
                assertEquals(5, getInt(inst, "y"));
            }
            assertEquals("Expected both x values for " + option, Set.of(60_000, 60_001), xs);
        }

        // Constant x = 46341: PartialIntAnalyzer / FBBT folds x to a constant whose
        // square overflows int32, raising IntegerRangeException so --backend auto falls back to Z3.
        String exactOverflow = """
                x -> integer
                y -> integer
                [ x = 46341 ]
                [ y = x * x || y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertThrows("Expected IntegerRangeException for constant overflow (" + option + ")",
                    IntegerRangeException.class,
                    () -> compileChoco(exactOverflow, -100_000_000, 100_000_000, option));
        }
        assertTrue(hasZ3Instance(exactOverflow, -100_000_000, 100_000_000));
    }

    @Test(timeout = 60000)
    public void productsInDisjunctionsImplicationsAndOptionalClafersDoNotRestrictOperands() throws Exception {
        // Without a top-level bound on x (FBBT cannot narrow x away before compilation).
        String noTopBound = """
                x -> integer
                y -> integer
                [ (x >= 60000 && y = 5) || y = x * x ]
                [ y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(noTopBound, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") >= 60_000);
            assertEquals(5, getInt(inst, "y"));
        }

        // Common subexpression x * x inside a disjunction.
        String cse = """
                x -> integer
                y -> integer
                z -> integer
                [ (x >= 60000 && y = 5 && z = 5) || (y = x * x && z = x * x) ]
                [ y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(cse, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for CSE with " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") >= 60_000);
            assertEquals(5, getInt(inst, "y"));
            assertEquals(5, getInt(inst, "z"));
        }

        // Comparison against offset and scaled exact expressions.
        String offsetRhs = """
                x -> integer
                y -> integer
                [ (x <= -60000 && y = 5) || y + 1 = x * x ]
                [ y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(offsetRhs, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for offset RHS with " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") <= -60_000);
            assertEquals(5, getInt(inst, "y"));
        }

        String scaledRhs = """
                x -> integer
                y -> integer
                [ (x <= -60000 && y = 5) || 2 * y = x * x ]
                [ y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(scaledRhs, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for scaled RHS with " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") <= -60_000);
            assertEquals(5, getInt(inst, "y"));
        }

        // Implication without top-level [ no Flag ].
        String implication = """
                Flag ?
                x -> integer
                y -> integer
                [ Flag => (y = x * x) ]
                [ x >= 60000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(implication, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for implication with " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertFalse(hasTop(inst, "Flag"));
            assertTrue(getInt(inst, "x") >= 60_000);
        }

        // If-then-else whose consequent has an out-of-scope square.
        String ite = """
                Flag ?
                x -> integer
                y -> integer
                [ if Flag then y = x * x else y = 5 ]
                [ x >= 60000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(ite, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for ite with " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertFalse(hasTop(inst, "Flag"));
            assertTrue(getInt(inst, "x") >= 60_000);
            assertEquals(5, getInt(inst, "y"));
        }

        // Optional clafer whose constraint squares a wide variable.
        String optionalOwner = """
                x -> integer
                y -> integer
                C ?
                  [ y = x * x ]
                [ x >= 60000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(optionalOwner, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for optional owner with " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertFalse(hasTop(inst, "C"));
            assertTrue(getInt(inst, "x") >= 60_000);
        }
    }

    @Test(timeout = 60000)
    public void generalProductsAndInequalitiesWorkAcrossSmallAndLargeScopes() throws Exception {
        // Two distinct variables at +/-1e8.
        String wideBinaryDisj = """
                x -> integer
                y -> integer
                z -> integer
                [ x >= 60000 && y >= 60000 ]
                [ z = x * y || z = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(wideBinaryDisj, -100_000_000, 100_000_000, option);
            assertTrue(solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") >= 60_000);
            assertTrue(getInt(inst, "y") >= 60_000);
            assertEquals(5, getInt(inst, "z"));
        }

        // Small scope +/-100 where product fits in int32 (400..10000) but exceeds intRange.
        String smallScopeDisj = """
                x -> integer
                y -> integer
                z -> integer
                [ x >= 20 && y >= 20 ]
                [ z = x * y || z = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(smallScopeDisj, -100, 100, option);
            assertTrue(solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") >= 20);
            assertTrue(getInt(inst, "y") >= 20);
            assertEquals(5, getInt(inst, "z"));
        }

        String smallScopeCompound = """
                x -> integer
                y -> integer
                z -> integer
                [ (x >= 20 && y >= 20 && z = 5) || z = x * y + 1 ]
                [ x >= 20 && y >= 20 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(smallScopeCompound, -100, 100, option);
            assertTrue(solver.find());
            assertEquals(5, getInt(solver.instance(), "z"));
        }

        // Pre-existing false UNSAT from PR #291 review: product > int32 in top-level >= 0.
        String positiveProduct = """
                x -> integer
                y -> integer
                [ x >= 50000 ]
                [ y >= 50000 ]
                [ x * y >= 0 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(positiveProduct, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for x*y >= 0 with " + option, solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") >= 50_000);
            assertTrue(getInt(inst, "y") >= 50_000);
        }

        // Inequalities and disequalities on wide squares and products.
        for (String constraint : List.of(
                "[ y <= x * x ]",
                "[ y < x * x ]",
                "[ y != x * x ]",
                "[ x * x <= y || y = 5 ]",
                "[ x * x < y || y = 5 ]",
                "[ y >= x * x || y = 5 ]",
                "[ y > x * x || y = 5 ]")) {
            String model = "x -> integer\ny -> integer\n[ x >= 60000 ]\n" + constraint + "\n";
            for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
                var solver = compileChoco(model, -100_000_000, 100_000_000, option);
                assertTrue("Expected SAT for " + constraint + " (" + option + ")", solver.find());
                InstanceModel inst = solver.instance();
                long x = getInt(inst, "x");
                long y = getInt(inst, "y");
                assertTrue(x >= 60_000);
                if (constraint.contains("|| y = 5")) {
                    assertEquals(5L, y);
                }
            }
        }

        // Truly UNSAT wide inequality.
        String unsatLeq = """
                x -> integer
                y -> integer
                [ x >= 60000 ]
                [ x * x <= y ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertFalse(compileChoco(unsatLeq, -100_000_000, 100_000_000, option).find());
        }

        // Top-level disequality on two distinct wide variables.
        String wideNeq = """
                x -> integer
                y -> integer
                z -> integer
                [ x >= 60000 && y >= 60000 ]
                [ z != x * y ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(wideNeq, -100_000_000, 100_000_000, option);
            assertTrue(solver.find());
        }

        // N-ary wide product in a disjunction and zero-product with huge intermediate.
        String naryDisj = """
                x -> integer
                y -> integer
                [ x >= 2000 ]
                [ y = x * x * x || y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(naryDisj, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for n-ary wide cube disjunction (" + option + ")", solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "x") >= 2_000);
            assertEquals(5, getInt(inst, "y"));
        }

        String naryZeroProduct = """
                a -> integer
                b -> integer
                c -> integer
                [ a >= 50000 && b >= 50000 && c >= 0 && c <= 1 ]
                [ a * b * c = 0 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(naryZeroProduct, -100_000, 100_000, option);
            assertTrue("a*b*0 = 0 must hold even when a*b > int32 (" + option + ")", solver.find());
            InstanceModel inst = solver.instance();
            assertTrue(getInt(inst, "a") >= 50_000);
            assertTrue(getInt(inst, "b") >= 50_000);
            assertEquals(0, getInt(inst, "c"));
        }
    }

    @Test(timeout = 60000)
    public void productUpperBoundIsNotSilentlyDroppedAtSmallOrLargeScope() throws Exception {
        // Previously, IrMul clamped its domain to [-10, 10], causing Irs.compare(x*x, <=, 10)
        // to simplify to True and accept x = 10 (100 <= 10).
        String smallSquareBound = """
                x -> integer
                [ x * x <= 10 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(smallSquareBound, -10, 10, option);
            Set<Integer> xs = new HashSet<>();
            while (solver.find()) {
                int x = getInt(solver.instance(), "x");
                assertTrue("x*x <= 10 violated for x=" + x, x * x <= 10);
                xs.add(x);
            }
            assertEquals(Set.of(-3, -2, -1, 0, 1, 2, 3), xs);
        }

        // Same at +/-1e8: x*x <= 1e8 must reject x >= 60000.
        String wideSquareBound = """
                x -> integer
                [ x >= 60000 ]
                [ x * x <= 100000000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertFalse(compileChoco(wideSquareBound, -100_000_000, 100_000_000, option).find());
        }
    }

    @Test(timeout = 60000)
    public void int32WraparoundAt65536IsNeverFalselyAccepted() throws Exception {
        // 65536 * 65536 = 4294967296 wraps to 0 in 32-bit int; Choco-solver's built-in
        // PropTimesNaiveWithLong.isEntailed() has a 32-bit imul bug and would accept z = 0.
        String nonConstBinary = """
                x -> integer
                y -> integer
                z -> integer
                [ x >= 65535 && x <= 65537 ]
                [ y >= 65535 && y <= 65537 ]
                [ z = x * y || z = 5 ]
                [ z = 0 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertFalse("65536*65536 must not wrap to 0 (" + option + ")",
                    compileChoco(nonConstBinary, -100_000_000, 100_000_000, option).find());
        }

        String nonConstSquare = """
                x -> integer
                z -> integer
                [ x >= 65535 && x <= 65537 ]
                [ z = x * x || z = 5 ]
                [ z = 0 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertFalse("65536^2 must not wrap to 0 (" + option + ")",
                    compileChoco(nonConstSquare, -100_000_000, 100_000_000, option).find());
        }

        // Top-level binary equality near 65536.
        String topLevelWrap = """
                x -> integer
                y -> integer
                z -> integer
                [ x >= 65535 && x <= 65537 ]
                [ y >= 65535 && y <= 65537 ]
                [ z = x * y ]
                [ z = 0 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertFalse(compileChoco(topLevelWrap, -100_000_000, 100_000_000, option).find());
        }
    }

    @Test(timeout = 60000)
    public void unmaterializableWideProductsThrowRangeErrorInsteadOfFalseUnsat() throws Exception {
        // Compound expression x * x + 1 at +/-1e8 cannot be represented in Choco-solver's 32-bit
        // IntVar; must throw IntegerRangeException (allowing --backend auto to fall back to Z3).
        String addOnWideProduct = """
                x -> integer
                y -> integer
                [ x >= 60000 ]
                [ y = x * x + 1 || y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertThrows(IntegerRangeException.class,
                    () -> compileChoco(addOnWideProduct, -100_000_000, 100_000_000, option));
        }
        assertTrue(hasZ3Instance(addOnWideProduct, -100_000_000, 100_000_000));

        // Product compared to product when both exceed int32.
        String prodEqProd = """
                x -> integer
                y -> integer
                [ x >= 60000 ]
                [ x * x = y * y || y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertThrows(IntegerRangeException.class,
                    () -> compileChoco(prodEqProd, -100_000_000, 100_000_000, option));
        }
        assertTrue(hasZ3Instance(prodEqProd, -100_000_000, 100_000_000));

        // Overflowing constant scaling in a disjunction.
        String overflowingScale = """
                x -> integer
                y -> integer
                [ x >= 60000000 ]
                [ y = 50 * x || y = 5 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertThrows(IntegerRangeException.class,
                    () -> compileChoco(overflowingScale, -100_000_000, 100_000_000, option));
        }
        assertTrue(hasZ3Instance(overflowingScale, -100_000_000, 100_000_000));

        // Objective over wide product throws IntegerRangeException; small scope optimizes exact product.
        String wideObjective = """
                x -> integer
                << maximize (x * x) >>
                """;
        assertThrows(IntegerRangeException.class,
                () -> compileChocoOptimizer(wideObjective, -100_000_000, 100_000_000, ClaferOption.Default));

        var smallOpt = compileChocoOptimizer(wideObjective, -10, 10, ClaferOption.Default);
        assertTrue(smallOpt.find());
        assertArrayEquals(new int[]{100}, smallOpt.optimalValues());
    }

    @Test(timeout = 60000)
    public void exhaustiveOracleForLongMulAndSquarePropagators() {
        // Test PropTimesLong and all PropMulCompareLong ops (top-level and reified) against
        // a brute-force mathematical oracle over mixed-sign domains.
        int aLo = -3, aHi = 3, bLo = -3, bHi = 3, rLo = -5, rHi = 5;

        // 1. PropTimesLong (EQ) and its opposite (NQ): top-level and reified.
        verifyMulOracle(aLo, aHi, bLo, bHi, rLo, rHi, "EQ", false);
        verifyMulOracle(aLo, aHi, bLo, bHi, rLo, rHi, "EQ", true);
        for (PropMulCompareLong.Op op : PropMulCompareLong.Op.values()) {
            verifyMulOracle(aLo, aHi, bLo, bHi, rLo, rHi, op.name(), false);
            verifyMulOracle(aLo, aHi, bLo, bHi, rLo, rHi, op.name(), true);
        }

        // 2. PropSquareLong (EQ) and all PropSquareCompareLong ops: top-level and reified.
        verifySquareOracle(-4, 4, -5, 10, "EQ", false);
        verifySquareOracle(-4, 4, -5, 10, "EQ", true);
        for (PropSquareCompareLong.Op op : PropSquareCompareLong.Op.values()) {
            verifySquareOracle(-4, 4, -5, 10, op.name(), false);
            verifySquareOracle(-4, 4, -5, 10, op.name(), true);
        }

        // 3. Aliased variables: x * x <= x, x * x = x, x * x >= x, x * x > x.
        for (String op : List.of("EQ", "LE", "LT", "GE", "GT", "NQ")) {
            Model model = new Model();
            IntVar x = model.intVar("x", -5, 5);
            Constraint c = switch (op) {
                case "EQ" -> Constraints.squareLong(x, x);
                default -> Constraints.squareCompareLong(x, PropSquareCompareLong.Op.valueOf(op), x);
            };
            c.post();
            Set<Integer> actual = new HashSet<>();
            while (model.getSolver().solve()) {
                actual.add(x.getValue());
            }
            Set<Integer> expected = new HashSet<>();
            for (int v = -5; v <= 5; v++) {
                if (evalRel((long) v * v, op, v)) {
                    expected.add(v);
                }
            }
            assertEquals("Aliased square " + op, expected, actual);
        }

        // 4. PropProductLong (EQ) and all PropProductCompareLong ops (top-level and reified).
        verifyProductOracle(-2, 2, -2, 2, -2, 2, -4, 4, "EQ", false);
        verifyProductOracle(-2, 2, -2, 2, -2, 2, -4, 4, "EQ", true);
        for (PropMulCompareLong.Op op : PropMulCompareLong.Op.values()) {
            verifyProductOracle(-2, 2, -2, 2, -2, 2, -4, 4, op.name(), false);
            verifyProductOracle(-2, 2, -2, 2, -2, 2, -4, 4, op.name(), true);
        }

        // 5. Aliased powers and scaled powers in PropProductLong / PropProductCompareLong.
        for (String op : List.of("EQ", "LE", "LT", "GE", "GT", "NQ")) {
            for (boolean reified : new boolean[]{false, true}) {
                verifyPowerOracle(-3, 3, -10, 10, 3, 1, op, reified);
                verifyPowerOracle(-2, 2, -5, 18, 4, 1, op, reified);
                verifyPowerOracle(-3, 3, -10, 10, 2, 2, op, reified);
                verifyPowerOracle(-3, 3, -10, 10, 2, -2, op, reified);
            }
            // Aliased rhs: x * x * x <op> x.
            Model model = new Model();
            IntVar x = model.intVar("x", -3, 3);
            IntVar[] factors = new IntVar[]{x, x, x};
            Constraint c = "EQ".equals(op)
                    ? Constraints.productLong(factors, x)
                    : Constraints.productCompareLong(factors, PropMulCompareLong.Op.valueOf(op), x);
            c.post();
            Set<Integer> actual = new HashSet<>();
            while (model.getSolver().solve()) {
                actual.add(x.getValue());
            }
            Set<Integer> expected = new HashSet<>();
            for (int v = -3; v <= 3; v++) {
                if (evalRel((long) v * v * v, op, v)) {
                    expected.add(v);
                }
            }
            assertEquals("Aliased cube " + op, expected, actual);
        }
    }

    @Test(timeout = 60000)
    public void wideAliasedPowersMixedChainsSpanBoundsAndFbbtRegressions() throws Exception {
        // 1. Wide aliased powers must prune via grouped k-th roots instead of OOMing.
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var cubeEqY = compileChoco("""
                    x -> integer
                    y -> integer
                    [ y = x * x * x ]
                    """, -100_000_000, 100_000_000, option);
            assertTrue(cubeEqY.find());
            long cx = getInt(cubeEqY.instance(), "x");
            long cy = getInt(cubeEqY.instance(), "y");
            assertEquals(cx * cx * cx, cy);

            var cubeEqX = compileChoco("""
                    x -> integer
                    [ x * x * x = x ]
                    """, -100_000_000, 100_000_000, option);
            Set<Integer> cubeRoots = new HashSet<>();
            while (cubeEqX.find()) {
                cubeRoots.add(getInt(cubeEqX.instance(), "x"));
            }
            assertEquals(Set.of(-1, 0, 1), cubeRoots);

            assertFalse(compileChoco("""
                    x -> integer
                    [ x * x * x * x < 0 ]
                    """, -100_000_000, 100_000_000, option).find());

            var cubeGe10 = compileChoco("""
                    x -> integer
                    [ x * x * x >= 10 ]
                    """, -100_000_000, 100_000_000, option);
            assertTrue(cubeGe10.find());
            assertTrue(getInt(cubeGe10.instance(), "x") >= 3);

            var fourthLe10 = compileChoco("""
                    x -> integer
                    [ x * x * x * x <= 10 ]
                    """, -100_000_000, 100_000_000, option);
            Set<Integer> fourthRoots = new HashSet<>();
            while (fourthLe10.find()) {
                fourthRoots.add(getInt(fourthLe10.instance(), "x"));
            }
            assertEquals(Set.of(-1, 0, 1), fourthRoots);
        }

        // 2. Irs.mul small-domain square enumeration must not insert cross-sign products.
        IrIntExpr xTwo = Irs.enumInt("xTwo", -2, 2);
        IrIntExpr sqTwo = Irs.mul(xTwo, xTwo, Domains.boundDomain(-10, 10));
        assertTrue(sqTwo.isConstant());
        assertEquals(4, sqTwo.getLowBound());
        assertEquals(4L, sqTwo.getLowBoundLong());

        IrIntExpr xThree = Irs.enumInt("xThree", -3, -2, 2);
        IrIntExpr sqThree = Irs.mul(xThree, xThree, Domains.boundDomain(-10, 10));
        assertTrue(sqThree.hasExactIntDomain());
        assertEquals(Domains.enumDomain(4, 9), sqThree.getDomain());
        assertEquals(4L, sqThree.getLowBoundLong());
        assertEquals(9L, sqThree.getHighBoundLong());

        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco("""
                    x -> integer
                    [ x = -46340 || x = 46340 ]
                    [ x * x + 1 >= 0 ]
                    """, -50_000, 50_000, option);
            assertTrue(solver.find());
        }

        // 3. Span-exceeding exact products (+/-40000 -> [-1.6e9, 1.6e9]), x*x < x*x, and ite with optional ref.
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var lt40k = compileChoco("""
                    x -> integer
                    y -> integer
                    z -> integer
                    [ x * y < z ]
                    """, -40_000, 40_000, option);
            assertTrue(lt40k.find());
            InstanceModel inst = lt40k.instance();
            assertTrue((long) getInt(inst, "x") * getInt(inst, "y") < getInt(inst, "z"));

            var ite40k = compileChoco("""
                    Flag ?
                    x -> integer
                    y -> integer
                    z -> integer
                    [ if Flag then z = x * y else z = 5 ]
                    """, -40_000, 40_000, option);
            assertTrue(ite40k.find());

            assertFalse(compileChoco("""
                    x -> integer
                    [ x * x < x * x ]
                    """, -100_000_000, 100_000_000, option).find());

            var iteOpt = compileChoco("""
                    Flag ?
                    x -> integer
                    y -> integer ?
                    [ if Flag then y = x * x else no y ]
                    [ x >= 60000 ]
                    """, -100_000_000, 100_000_000, option);
            assertTrue(iteOpt.find());
            InstanceModel optInst = iteOpt.instance();
            assertFalse(hasTop(optInst, "Flag"));
            assertFalse(hasTop(optInst, "y"));
            assertTrue(getInt(optInst, "x") >= 60_000);
        }

        // 4. Mixed constant & variable wide product chains (2 * x * x, x * x * 2).
        for (String model : List.of(
                "x -> integer\ny -> integer\n[ (x >= 60000 && y = 5) || y = 2 * x * x ]\n[ y >= 4 && y <= 6 ]\n",
                "x -> integer\ny -> integer\n[ (x >= 60000 && y = 5) || 2 * x * x <= y ]\n[ y >= 4 && y <= 6 ]\n",
                "x -> integer\ny -> integer\n[ (x >= 60000 && y = 5) || x * x * 2 <= y ]\n[ y >= 4 && y <= 6 ]\n",
                "x -> integer\ny -> integer\n[ y != 2 * x * x ]\n")) {
            for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
                var solver = compileChoco(model, -100_000_000, 100_000_000, option);
                assertTrue("Expected SAT for mixed chain (" + option + "): " + model, solver.find());
            }
        }

        // 5. FBBT constructive disjunction must not abort compilation on speculative constant overflow.
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco("""
                    Flag ?
                    x -> integer
                    y -> integer
                    [ Flag => x = 60000 ]
                    [ y = x * x || y = 5 ]
                    """, -100_000_000, 100_000_000, option);
            assertTrue("Expected SAT for speculative constant overflow (" + option + ")", solver.find());
            InstanceModel inst = solver.instance();
            long x = getInt(inst, "x");
            long y = getInt(inst, "y");
            assertTrue(y == x * x || y == 5L);
            if (hasTop(inst, "Flag")) {
                assertEquals(60_000L, x);
            }
        }
    }

    @Test(timeout = 10000)
    public void wideProductDisjunctionsNarrowViaFbbtWithoutExhaustiveSearch() throws Exception {
        int lim = 100_000_000;

        // [ z * z < 4 || z = 7 ] -> {-1, 0, 1, 7}
        Set<Integer> c1 = new HashSet<>();
        var s1 = compileChoco("z -> integer\n[ z * z < 4 || z = 7 ]\n", -lim, lim, ClaferOption.Default);
        while (s1.find()) {
            c1.add(getInt(s1.instance(), "z"));
        }
        assertEquals(Set.of(-1, 0, 1, 7), c1);

        // [ z < 4 && z > -4 || z * z * z = -8 ] -> {-3..3}
        Set<Integer> c2 = new HashSet<>();
        var s2 = compileChoco("z -> integer\n[ z < 4 && z > -4 || z * z * z = -8 ]\n", -lim, lim, ClaferOption.Default);
        while (s2.find()) {
            c2.add(getInt(s2.instance(), "z"));
        }
        assertEquals(Set.of(-3, -2, -1, 0, 1, 2, 3), c2);

        // [ z * z < 4 || z * z * z = -8 ] -> {-2, -1, 0, 1}
        Set<Integer> c3 = new HashSet<>();
        var s3 = compileChoco("z -> integer\n[ z * z < 4 || z * z * z = -8 ]\n", -lim, lim, ClaferOption.Default);
        while (s3.find()) {
            c3.add(getInt(s3.instance(), "z"));
        }
        assertEquals(Set.of(-2, -1, 0, 1), c3);

        // p0104: wide squares + disjunction + negated multi-factor product inequality -> 380 exact solutions.
        String p0104 = """
                x -> integer
                y -> integer
                z -> integer
                [ x * x <= 84 ]
                [ y * y <= 32 ]
                [ z * z < 4 || z * z * z = -8 ]
                [ !(5 * x * y * -3 >= y) ]
                """;
        var s4 = compileChoco(p0104, -lim, lim, ClaferOption.Default);
        int p0104Count = 0;
        while (s4.find()) {
            InstanceModel inst = s4.instance();
            long x = getInt(inst, "x");
            long y = getInt(inst, "y");
            long z = getInt(inst, "z");
            assertTrue(x * x <= 84L);
            assertTrue(y * y <= 32L);
            assertTrue(z * z < 4L || z * z * z == -8L);
            assertTrue(-15L * x * y < y);
            p0104Count++;
        }
        assertEquals(380, p0104Count);

        // Boundary constants (+/-maxint), 3-way disjunctions, if-then-else, xor, and optional clafers.
        Set<Integer> cMax = new HashSet<>();
        var sMax = compileChoco("z -> integer\n[ z * z < 4 || z = 100000000 ]\n", -lim, lim, ClaferOption.Default);
        while (sMax.find()) {
            cMax.add(getInt(sMax.instance(), "z"));
        }
        assertEquals(Set.of(-1, 0, 1, 100_000_000), cMax);

        Set<Integer> cMin = new HashSet<>();
        var sMin = compileChoco("z -> integer\n[ z * z < 4 || z = -100000000 ]\n", -lim, lim, ClaferOption.Default);
        while (sMin.find()) {
            cMin.add(getInt(sMin.instance(), "z"));
        }
        assertEquals(Set.of(-100_000_000, -1, 0, 1), cMin);

        Set<Integer> cIte = new HashSet<>();
        var sIte = compileChoco("z -> integer\n[ if z * z < 4 then z >= 0 else z = 7 ]\n", -lim, lim, ClaferOption.Default);
        while (sIte.find()) {
            cIte.add(getInt(sIte.instance(), "z"));
        }
        assertEquals(Set.of(0, 1, 7), cIte);

        Set<Integer> cXor = new HashSet<>();
        var sXor = compileChoco("z -> integer\n[ (z * z < 4) xor (z = 7) ]\n", -lim, lim, ClaferOption.Default);
        while (sXor.find()) {
            cXor.add(getInt(sXor.instance(), "z"));
        }
        assertEquals(Set.of(-1, 0, 1, 7), cXor);

        // Small-scope soundness cross-check: FBBT (Default) must produce identical solution sets to Basic.
        String[] smallModels = {
            "z -> integer\n[ z * z < 4 || z = 5 ]\n",
            "z -> integer\n[ z * z >= 4 && z * z <= 9 || z = 1 ]\n",
            "z -> integer\n[ z * z * z = -8 || z * z < 4 ]\n",
            "z -> integer\n[ if z * z < 4 then z >= 0 else z = 5 ]\n",
            "z -> integer\n[ (z * z < 4) xor (z = 5) ]\n",
            "x -> integer\ny -> integer\n[ x * y = 6 || (x * x <= 4 && y = 1) ]\n",
            "x -> integer\ny -> integer\n[ -x * y >= 4 || x * x <= 1 ]\n",
            "a ?\n  z -> integer\n  [ z * z < 4 || z = 5 ]\n"
        };
        for (String model : smallModels) {
            Set<String> defSet = new HashSet<>();
            var sd = compileChoco(model, -6, 6, ClaferOption.Default);
            while (sd.find()) {
                defSet.add(sd.instance().toString());
            }
            Set<String> basSet = new HashSet<>();
            var sb = compileChoco(model, -6, 6, ClaferOption.Basic);
            while (sb.find()) {
                basSet.add(sb.instance().toString());
            }
            assertEquals("Default vs Basic mismatch for:\n" + model, basSet, defSet);
        }
    }

    @Test(timeout = 10000)
    public void scaledSumWithBoundedTernaryAndSingletonRemainsFast() throws Exception {
        // Regression for g0181: scaled comprehension sum equated to set sum over wide scope.
        String g0181 = """
                Item 0..3
                  w -> integer
                x -> integer
                y -> integer
                [ Item.w = 1000 * (sum i : Item where i.w > -100000 | i.w * -2) ]
                [ (sum i : Item where i.w >= 30000 | i.w) + -30000 - -3 * ((max Item.w) - y) = 30000 ]
                """;
        var solver = compileChoco(g0181, -100_000, 100_000, ClaferOption.Default);
        int found = 0;
        while (found < 3 && solver.find()) {
            InstanceModel inst = solver.instance();
            long itemSum = 0;
            long condNeg2Sum = 0;
            long condGe30kSum = 0;
            long maxW = Long.MIN_VALUE;
            int itemCount = 0;
            for (InstanceClafer top : inst.getTopClafers()) {
                if ("Item".equals(top.getType().getName())) {
                    itemCount++;
                    long w = ((Number) top.getChildren()[0].getRef()).longValue();
                    itemSum += w;
                    if (w > -100_000L) {
                        condNeg2Sum += w * -2L;
                    }
                    if (w >= 30_000L) {
                        condGe30kSum += w;
                    }
                    maxW = Math.max(maxW, w);
                }
            }
            long y = getInt(inst, "y");
            assertEquals("Constraint 1 failed on instance " + found, 1000L * condNeg2Sum, itemSum);
            if (itemCount > 0) {
                assertEquals("Constraint 2 failed on instance " + found,
                        30_000L, condGe30kSum - 30_000L + 3L * (maxW - y));
            }
            found++;
        }
        assertEquals(3, found);
    }

    @Test(timeout = 15000)
    public void powerWindowModelCompilesAndSolvesWithoutFbbtDisjunctionBlowup() throws Exception {
        java.nio.file.Path p = java.nio.file.Path.of("../reference/clafer/test/positive/EAST-ADL-PowerWindow.cfr");
        if (!java.nio.file.Files.isRegularFile(p)) {
            p = java.nio.file.Path.of("reference/clafer/test/positive/EAST-ADL-PowerWindow.cfr");
        }
        assertTrue("Expected tracked EAST-ADL-PowerWindow.cfr fixture", java.nio.file.Files.isRegularFile(p));
        String source = java.nio.file.Files.readString(p);
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "EAST-ADL-PowerWindow.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        var solver = ClaferCompiler.compile(ast.model(), scope, ClaferOption.Default);
        int count = 0;
        while (count < 5 && solver.find()) {
            count++;
        }
        assertEquals(5, count);
    }

    @Test(timeout = 15000)
    public void wideProductDisjunctionWithManyDerivedObserversKeepsAccumulatedNarrowing() throws Exception {
        // Reproducer for speculative rewrite-budget cutoff: 40 derived Task observers (>256
        // affected constraints) must still preserve load in {-1, 0, 1, 7} instead of falling
        // back to scope-wide enumeration.
        String manyTasks = """
                load -> integer
                [ load * load < 4 || load = 7 ]
                Task 40
                  cap -> integer
                  [ cap = load + 1 ]
                  extra -> integer
                  [ extra = cap + load ]
                """;
        Set<Integer> loads = new HashSet<>();
        var sTasks = compileChoco(manyTasks, -100_000_000, 100_000_000, ClaferOption.Default);
        while (sTasks.find()) {
            InstanceModel inst = sTasks.instance();
            int load = getInt(inst, "load");
            assertTrue("Duplicate load instance: " + load, loads.add(load));
            int taskCount = 0;
            for (InstanceClafer top : inst.getTopClafers()) {
                if ("Task".equals(top.getType().getName())) {
                    taskCount++;
                    int cap = ((Number) top.getChildren()[0].getRef()).intValue();
                    int extra = ((Number) top.getChildren()[1].getRef()).intValue();
                    assertEquals(load + 1, cap);
                    assertEquals(cap + load, extra);
                }
            }
            assertEquals(40, taskCount);
        }
        assertEquals(Set.of(-1, 0, 1, 7), loads);

        // Reproducer for speculative iteration-budget cutoff: a 35-link derived chain (>32
        // speculative iterations) must still preserve z in {-1, 0, 1, 7}.
        StringBuilder chain = new StringBuilder();
        chain.append("a0 -> integer\n[ a0 * a0 < 4 || a0 = 7 ]\n");
        for (int i = 1; i <= 35; i++) {
            chain.append("a").append(i).append(" -> integer\n");
            chain.append("[ a").append(i).append(" = a").append(i - 1).append(" + 1 ]\n");
        }
        Set<Integer> roots = new HashSet<>();
        var sChain = compileChoco(chain.toString(), -100_000_000, 100_000_000, ClaferOption.Default);
        while (sChain.find()) {
            InstanceModel inst = sChain.instance();
            int a0 = getInt(inst, "a0");
            assertTrue("Duplicate chain root: " + a0, roots.add(a0));
            assertEquals(a0 + 35, getInt(inst, "a35"));
        }
        assertEquals(Set.of(-1, 0, 1, 7), roots);
    }

    private static void verifyPowerOracle(int xLo, int xHi, int rLo, int rHi,
            int exp, int scale, String op, boolean reified) {
        Model model = new Model();
        IntVar x = model.intVar("x", xLo, xHi);
        IntVar r = model.intVar("r", rLo, rHi);
        IntVar[] factors = new IntVar[scale == 1 ? exp : exp + 1];
        int idx = 0;
        if (scale != 1) {
            factors[idx++] = model.intVar(scale);
        }
        for (int i = 0; i < exp; i++) {
            factors[idx++] = x;
        }
        Constraint constr = "EQ".equals(op)
                ? Constraints.productLong(factors, r)
                : Constraints.productCompareLong(factors, PropMulCompareLong.Op.valueOf(op), r);
        BoolVar flag = reified ? constr.reify() : null;
        if (!reified) {
            constr.post();
        }
        Set<String> actual = new HashSet<>();
        while (model.getSolver().solve()) {
            String key = x.getValue() + "," + r.getValue()
                    + (reified ? "," + flag.getValue() : "");
            assertTrue("Duplicate solution " + key, actual.add(key));
        }
        Set<String> expected = new HashSet<>();
        for (int xv = xLo; xv <= xHi; xv++) {
            long lhs = scale;
            for (int i = 0; i < exp; i++) {
                lhs *= xv;
            }
            for (int rv = rLo; rv <= rHi; rv++) {
                boolean holds = evalRel(lhs, op, rv);
                if (reified) {
                    expected.add(xv + "," + rv + "," + (holds ? 1 : 0));
                } else if (holds) {
                    expected.add(xv + "," + rv);
                }
            }
        }
        assertEquals("Power oracle mismatch (scale=" + scale + ", exp=" + exp + ", op=" + op
                + ", reified=" + reified + ")", expected, actual);
    }

    private static void verifyProductOracle(int aLo, int aHi, int bLo, int bHi, int cLo, int cHi,
            int rLo, int rHi, String op, boolean reified) {
        Model model = new Model();
        IntVar a = model.intVar("a", aLo, aHi);
        IntVar b = model.intVar("b", bLo, bHi);
        IntVar c = model.intVar("c", cLo, cHi);
        IntVar r = model.intVar("r", rLo, rHi);
        IntVar[] factors = new IntVar[]{a, b, c};
        Constraint constr = "EQ".equals(op)
                ? Constraints.productLong(factors, r)
                : Constraints.productCompareLong(factors, PropMulCompareLong.Op.valueOf(op), r);
        BoolVar flag = reified ? constr.reify() : null;
        if (!reified) {
            constr.post();
        }
        Set<String> actual = new HashSet<>();
        while (model.getSolver().solve()) {
            String key = a.getValue() + "," + b.getValue() + "," + c.getValue() + "," + r.getValue()
                    + (reified ? "," + flag.getValue() : "");
            assertTrue("Duplicate solution " + key, actual.add(key));
        }
        Set<String> expected = new HashSet<>();
        for (int av = aLo; av <= aHi; av++) {
            for (int bv = bLo; bv <= bHi; bv++) {
                for (int cv = cLo; cv <= cHi; cv++) {
                    for (int rv = rLo; rv <= rHi; rv++) {
                        boolean holds = evalRel((long) av * bv * cv, op, rv);
                        if (reified) {
                            expected.add(av + "," + bv + "," + cv + "," + rv + "," + (holds ? 1 : 0));
                        } else if (holds) {
                            expected.add(av + "," + bv + "," + cv + "," + rv);
                        }
                    }
                }
            }
        }
        assertEquals("Product oracle mismatch for " + op + " (reified=" + reified + ")", expected, actual);
    }

    private static boolean evalRel(long lhs, String op, long rhs) {
        return switch (op) {
            case "EQ" -> lhs == rhs;
            case "NQ" -> lhs != rhs;
            case "LE" -> lhs <= rhs;
            case "LT" -> lhs < rhs;
            case "GE" -> lhs >= rhs;
            case "GT" -> lhs > rhs;
            default -> throw new IllegalArgumentException(op);
        };
    }

    private static void verifyMulOracle(int aLo, int aHi, int bLo, int bHi, int rLo, int rHi,
            String op, boolean reified) {
        Model model = new Model();
        IntVar a = model.intVar("a", aLo, aHi);
        IntVar b = model.intVar("b", bLo, bHi);
        IntVar r = model.intVar("r", rLo, rHi);
        Constraint c = "EQ".equals(op)
                ? Constraints.timesLong(a, b, r)
                : Constraints.mulCompareLong(a, b, PropMulCompareLong.Op.valueOf(op), r);
        BoolVar flag = reified ? c.reify() : null;
        if (!reified) {
            c.post();
        }
        Set<String> actual = new HashSet<>();
        while (model.getSolver().solve()) {
            String key = a.getValue() + "," + b.getValue() + "," + r.getValue()
                    + (reified ? "," + flag.getValue() : "");
            assertTrue("Duplicate solution " + key, actual.add(key));
        }
        Set<String> expected = new HashSet<>();
        for (int av = aLo; av <= aHi; av++) {
            for (int bv = bLo; bv <= bHi; bv++) {
                for (int rv = rLo; rv <= rHi; rv++) {
                    boolean holds = evalRel((long) av * bv, op, rv);
                    if (reified) {
                        expected.add(av + "," + bv + "," + rv + "," + (holds ? 1 : 0));
                    } else if (holds) {
                        expected.add(av + "," + bv + "," + rv);
                    }
                }
            }
        }
        assertEquals("Mul oracle mismatch for " + op + " (reified=" + reified + ")", expected, actual);
    }

    private static void verifySquareOracle(int xLo, int xHi, int rLo, int rHi,
            String op, boolean reified) {
        Model model = new Model();
        IntVar x = model.intVar("x", xLo, xHi);
        IntVar r = model.intVar("r", rLo, rHi);
        Constraint c = "EQ".equals(op)
                ? Constraints.squareLong(r, x)
                : Constraints.squareCompareLong(x, PropSquareCompareLong.Op.valueOf(op), r);
        BoolVar flag = reified ? c.reify() : null;
        if (!reified) {
            c.post();
        }
        Set<String> actual = new HashSet<>();
        while (model.getSolver().solve()) {
            String key = x.getValue() + "," + r.getValue()
                    + (reified ? "," + flag.getValue() : "");
            assertTrue("Duplicate solution " + key, actual.add(key));
        }
        Set<String> expected = new HashSet<>();
        for (int xv = xLo; xv <= xHi; xv++) {
            for (int rv = rLo; rv <= rHi; rv++) {
                boolean holds = evalRel((long) xv * xv, op, rv);
                if (reified) {
                    expected.add(xv + "," + rv + "," + (holds ? 1 : 0));
                } else if (holds) {
                    expected.add(xv + "," + rv);
                }
            }
        }
        assertEquals("Square oracle mismatch for " + op + " (reified=" + reified + ")", expected, actual);
    }
}
