package org.clafer.ir.compiler;

import java.util.HashSet;
import java.util.Set;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.variables.IntVar;
import org.clafer.choco.constraint.Constraints;
import org.clafer.common.UnsatisfiableException;
import org.clafer.ir.IrBoolExpr;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.Irs;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #343: Choco-solver division and linear comparisons near int32
 * boundaries must retain all exact solutions across operand orders, neighboring
 * bounds, and both coalescing modes while preserving partial-element validity.
 */
public class Int32BoundaryArithmeticTest {

    @Test(timeout = 60000)
    public void issue343DivisionRetainsLowestDividendNearIntMinAcrossDivisors() {
        int[][] cases = {
            // {lowDividend, highDividend, divisor, expectedQuotient}
            {-2147483647, -2147483646, 2, -1073741823},
            {-2147483647, -2147483645, 3, -715827882},
            {-2147483647, -2147483644, 4, -536870911},
            {-2147483647, -2147483645, 5, -429496729},
            {-2147483647, -2147483646, -2, 1073741823},
            {2147483645, 2147483646, 2, 1073741822},
            {2147483645, 2147483646, -2, -1073741822}
        };
        for (int[] tc : cases) {
            int nLo = tc[0], nHi = tc[1], dVal = tc[2], qVal = tc[3];
            Set<Integer> expectedDividends = new HashSet<>();
            for (long n = nLo; n <= nHi; n++) {
                if (n / (long) dVal == (long) qVal) {
                    expectedDividends.add((int) n);
                }
            }
            assertTrue("Expected lowest dividend " + nLo + " in oracle", expectedDividends.contains(nLo));

            // Direct propagator test with multi-value divisor domain containing dVal.
            Model bare = new Model();
            IntVar bn = bare.intVar("n", nLo, nHi);
            IntVar bd = bare.intVar("d", Math.min(dVal, dVal > 0 ? 2 : -5), Math.max(dVal, dVal > 0 ? 5 : -2));
            IntVar bq = bare.intVar("q", qVal);
            Constraints.divLong(bn, bd, bq).post();
            Set<Integer> bareDividends = new HashSet<>();
            while (bare.getSolver().solve()) {
                assertEquals(dVal, bd.getValue());
                bareDividends.add(bn.getValue());
            }
            assertEquals("Bare divLong n=[" + nLo + ".." + nHi + "], d=" + dVal, expectedDividends, bareDividends);

            // Direct IR test with both coalescing modes.
            for (boolean coalesce : new boolean[]{false, true}) {
                IrIntVar n = Irs.boundInt("n", nLo, nHi);
                IrIntVar d = Irs.boundInt("d", Math.min(dVal, dVal > 0 ? 2 : -5), Math.max(dVal, dVal > 0 ? 5 : -2));
                IrModule module = new IrModule()
                        .addVariables(n, d)
                        .addConstraint(Irs.equal(Irs.div(n, d), Irs.constant(qVal)));
                Model model = new Model();
                IrSolutionMap map = IrCompiler.compile(module, model, coalesce);
                Set<Integer> actualDividends = new HashSet<>();
                while (model.getSolver().solve()) {
                    var nVar = map.getVar(n);
                    actualDividends.add(nVar.isLeft() ? nVar.getLeft() : ((IntVar) nVar.getRight()).getValue());
                }
                assertEquals("IR div coalesce=" + coalesce + " n=[" + nLo + ".." + nHi + "], d=" + dVal,
                        expectedDividends, actualDividends);
            }
        }
    }

    @Test(timeout = 60000)
    public void issue343DivReificationAndZeroQuotientWorkExactly() {
        // Reified negation: not(n / d = q) near int32 min retains the dividend values whose quotient differs.
        for (boolean coalesce : new boolean[]{false, true}) {
            IrIntVar n = Irs.boundInt("n", -2147483647, -2147483644);
            IrIntVar d = Irs.constant(2);
            // -2147483647/2 = -1073741823, -2147483646/2 = -1073741823,
            // -2147483645/2 = -1073741822, -2147483644/2 = -1073741822.
            IrModule module = new IrModule()
                    .addVariable(n)
                    .addConstraint(Irs.notEqual(Irs.div(n, d), Irs.constant(-1073741823)));
            Model model = new Model();
            IrSolutionMap map = IrCompiler.compile(module, model, coalesce);
            Set<Integer> actual = new HashSet<>();
            while (model.getSolver().solve()) {
                var nVar = map.getVar(n);
                actual.add(nVar.isLeft() ? nVar.getLeft() : ((IntVar) nVar.getRight()).getValue());
            }
            assertEquals("notEqual(div) coalesce=" + coalesce, Set.of(-2147483645, -2147483644), actual);
        }

        // Zero quotient: n / d = 0 with n in [-2, 2], d in [-3, 3] (d != 0).
        Model model = new Model();
        IntVar n = model.intVar("n", -2, 2);
        IntVar d = model.intVar("d", -3, 3);
        IntVar q = model.intVar("q", 0);
        Constraints.divLong(n, d, q).post();
        Set<String> pairs = new HashSet<>();
        while (model.getSolver().solve()) {
            assertNotEquals(0, d.getValue());
            assertEquals(0, n.getValue() / d.getValue());
            pairs.add(n.getValue() + "/" + d.getValue());
        }
        Set<String> expected = new HashSet<>();
        for (int nv = -2; nv <= 2; nv++) {
            for (int dv = -3; dv <= 3; dv++) {
                if (dv != 0 && nv / dv == 0) {
                    expected.add(nv + "/" + dv);
                }
            }
        }
        assertEquals(expected, pairs);
    }

    private static Set<Integer> solvePartialSum(boolean swapAddends, int rhs, boolean negate, boolean coalesce) {
        IrIntVar v = Irs.boundInt("v", -3, 0);
        IrIntExpr left = Irs.element(new IrIntExpr[]{Irs.constant(7)}, v);
        IrIntExpr right = Irs.element(new IrIntExpr[]{Irs.constant(-5), Irs.constant(-1)}, v);
        IrIntExpr sum = swapAddends ? Irs.add(right, left) : Irs.add(left, right);
        IrBoolExpr cmp = Irs.lessThanEqual(sum, Irs.constant(rhs));
        if (negate) {
            cmp = Irs.not(cmp);
        }
        IrModule module = new IrModule().addVariable(v).addConstraint(cmp);
        Model model = new Model();
        IrSolutionMap map;
        try {
            map = IrCompiler.compile(module, model, coalesce);
        } catch (UnsatisfiableException ex) {
            return Set.of();
        }
        Set<Integer> values = new HashSet<>();
        while (model.getSolver().solve()) {
            var vVar = map.getVar(v);
            values.add(vVar.isLeft() ? vVar.getLeft() : ((IntVar) vVar.getRight()).getValue());
        }
        return values;
    }

    @Test(timeout = 60000)
    public void issue343SumComparisonNearIntMaxIsExactForBothOperandOrdersAndCoalescingModes() {
        // Exact #343 IR reproducer across neighboring RHS values (2147483641..2147483646,
        // up to Choco-solver's IntVar.MAX_INT_BOUND), both operand orders, and both coalescing modes.
        int[] rhsValues = {100, 2147483641, 2147483642, 2147483643, 2147483644, 2147483645, 2147483646};
        for (int rhs : rhsValues) {
            for (boolean swap : new boolean[]{false, true}) {
                for (boolean coalesce : new boolean[]{false, true}) {
                    assertEquals("rhs=" + rhs + " swap=" + swap + " coalesce=" + coalesce,
                            Set.of(0), solvePartialSum(swap, rhs, false, coalesce));
                    // Negated: 7 + (-5) = 2 > rhs is always false, and out-of-range v in {-3,-2,-1} must stay excluded.
                    assertEquals("negated rhs=" + rhs + " swap=" + swap + " coalesce=" + coalesce,
                            Set.of(), solvePartialSum(swap, rhs, true, coalesce));
                }
            }
        }

        // Negative-boundary mirror: [-7][v] + [5, 1][v] >= -2147483646 (and neighboring bounds).
        int[] negRhsValues = {-2147483647, -2147483646, -2147483645, -2147483643, -2147483642, -100};
        for (int rhs : negRhsValues) {
            for (boolean swap : new boolean[]{false, true}) {
                for (boolean coalesce : new boolean[]{false, true}) {
                    IrIntVar v = Irs.boundInt("v", -3, 0);
                    IrIntExpr a = Irs.element(new IrIntExpr[]{Irs.constant(-7)}, v);
                    IrIntExpr b = Irs.element(new IrIntExpr[]{Irs.constant(5), Irs.constant(1)}, v);
                    IrIntExpr sum = swap ? Irs.add(b, a) : Irs.add(a, b);
                    IrModule module = new IrModule().addVariable(v)
                            .addConstraint(Irs.greaterThanEqual(sum, Irs.constant(rhs)));
                    Model model = new Model();
                    IrSolutionMap map = IrCompiler.compile(module, model, coalesce);
                    Set<Integer> values = new HashSet<>();
                    while (model.getSolver().solve()) {
                        var vVar = map.getVar(v);
                        values.add(vVar.isLeft() ? vVar.getLeft() : ((IntVar) vVar.getRight()).getValue());
                    }
                    assertEquals("neg rhs=" + rhs + " swap=" + swap + " coalesce=" + coalesce,
                            Set.of(0), values);
                }
            }
        }
    }

    @Test(timeout = 60000)
    public void issue343ModNearIntBoundariesRetainsExactSolutionsAndReification() {
        // Choco-solver's PropModXYZ overflows 2 * maxAbsY whenever |divisor| > Integer.MAX_VALUE / 2.
        // Verify exact remainder solutions and negated reification near [-2147483647, 2147483646].
        for (boolean coalesce : new boolean[]{false, true}) {
            IrIntVar d = Irs.boundInt("d", -2147483647, -2147483645);
            IrModule satMod = new IrModule()
                    .addVariable(d)
                    .addConstraint(Irs.equal(Irs.mod(Irs.constant(5), d), Irs.constant(5)));
            Model satModel = new Model();
            IrSolutionMap satMap = IrCompiler.compile(satMod, satModel, coalesce);
            Set<Integer> satDivisors = new HashSet<>();
            while (satModel.getSolver().solve()) {
                var dVar = satMap.getVar(d);
                satDivisors.add(dVar.isLeft() ? dVar.getLeft() : ((IntVar) dVar.getRight()).getValue());
            }
            assertEquals("5 % d = 5 coalesce=" + coalesce,
                    Set.of(-2147483647, -2147483646, -2147483645), satDivisors);

            // Reified negation: (-2147483647..-2147483646) % d != -1 over d in [2, 3].
            IrIntVar n = Irs.boundInt("n", -2147483647, -2147483646);
            IrIntVar div = Irs.boundInt("div", 2, 3);
            // -2147483647 % 2 = -1, -2147483647 % 3 = -1, -2147483646 % 2 = 0, -2147483646 % 3 = 0
            IrModule neqMod = new IrModule()
                    .addVariables(n, div)
                    .addConstraint(Irs.notEqual(Irs.mod(n, div), Irs.constant(-1)));
            Model neqModel = new Model();
            IrSolutionMap neqMap = IrCompiler.compile(neqMod, neqModel, coalesce);
            Set<String> pairs = new HashSet<>();
            while (neqModel.getSolver().solve()) {
                int nv = neqMap.getVar(n).isLeft() ? neqMap.getVar(n).getLeft() : ((IntVar) neqMap.getVar(n).getRight()).getValue();
                int dv = neqMap.getVar(div).isLeft() ? neqMap.getVar(div).getLeft() : ((IntVar) neqMap.getVar(div).getRight()).getValue();
                pairs.add(nv + "%" + dv);
            }
            assertEquals("notEqual(mod) coalesce=" + coalesce,
                    Set.of("-2147483646%2", "-2147483646%3"), pairs);
        }
    }

    @Test(timeout = 60000)
    public void propDivLongZeroQuotientStraddlingZeroWithoutZeroRetainsAllSolutions() {
        // Blocking finding #1: dividend in {-10, -1, 1, 10} does not contain 0, yet min(|n|) is 1 (not 10).
        Model model = new Model();
        IntVar n = model.intVar("n", new int[]{-10, -1, 1, 10});
        IntVar d = model.intVar("d", 2, 11);
        IntVar q = model.intVar("q", 0);
        Constraints.divLong(n, d, q).post();
        Set<String> actual = new HashSet<>();
        while (model.getSolver().solve()) {
            assertEquals(0, n.getValue() / d.getValue());
            actual.add(n.getValue() + "/" + d.getValue());
        }
        Set<String> expected = new HashSet<>();
        for (int nv : new int[]{-10, -1, 1, 10}) {
            for (int dv = 2; dv <= 11; dv++) {
                if (nv / dv == 0) {
                    expected.add(nv + "/" + dv);
                }
            }
        }
        assertEquals(expected, actual);
    }

    @Test(timeout = 60000)
    public void notDivLongAndNotModLongAreExactOnBoundedAndEnumeratedDomainsAndReification() {
        // Bounded quotient IntVar (IntervalIntVarImpl): removeValue(5) is a no-op so PropNotDivLong
        // must NOT go passive and must reject q = 5 when search instantiates q.
        Model boundedDiv = new Model();
        IntVar bn = boundedDiv.intVar("n", 10);
        IntVar bd = boundedDiv.intVar("d", 2);
        IntVar bq = boundedDiv.intVar("q", 0, 100_000, true);
        Constraints.notDivLong(bn, bd, bq).post();
        boundedDiv.arithm(bq, "=", 5).post();
        assertFalse("Bounded notDivLong(10, 2, q) with q=5 must be UNSAT", boundedDiv.getSolver().solve());

        // Bounded remainder IntVar: removeValue(1) is a no-op so PropNotModLong must stay active.
        Model boundedMod = new Model();
        IntVar mn = boundedMod.intVar("n", 11);
        IntVar md = boundedMod.intVar("d", 2);
        IntVar mr = boundedMod.intVar("r", 0, 100_000, true);
        Constraints.notModLong(mn, md, mr).post();
        boundedMod.arithm(mr, "=", 1).post();
        assertFalse("Bounded notModLong(11, 2, r) with r=1 must be UNSAT", boundedMod.getSolver().solve());

        // Reified divLong & modLong (exercises makeOpposite -> PropNotDivLong / PropNotModLong directly)
        // on both bounded and enumerated vars, with and without 0 in divisor.
        for (boolean bounded : new boolean[]{false, true}) {
            for (boolean withZero : new boolean[]{false, true}) {
                Model dm = new Model();
                IntVar n = dm.intVar("n", -4, 4, bounded);
                IntVar d = withZero ? dm.intVar("d", -2, 2, bounded) : dm.intVar("d", 1, 2, bounded);
                IntVar q = dm.intVar("q", -4, 4, bounded);
                var b = Constraints.divLong(n, d, q).reify();
                Set<String> actual = new HashSet<>();
                while (dm.getSolver().solve()) {
                    int nv = n.getValue(), dv = d.getValue(), qv = q.getValue();
                    boolean expectedHold = dv != 0 && nv / dv == qv;
                    assertEquals("reified divLong mismatch for " + nv + "/" + dv + "=" + qv,
                            expectedHold, b.getValue() == 1);
                    actual.add(nv + "/" + dv + "=" + qv + ":" + b.getValue());
                }
                int expectedCount = 9 * (withZero ? 5 : 2) * 9;
                assertEquals(expectedCount, actual.size());

                Model mm = new Model();
                IntVar mn2 = mm.intVar("n", -4, 4, bounded);
                IntVar md2 = withZero ? mm.intVar("d", -2, 2, bounded) : mm.intVar("d", 1, 2, bounded);
                IntVar mr2 = mm.intVar("r", -2, 2, bounded);
                var mb = Constraints.modLong(mn2, md2, mr2).reify();
                Set<String> mActual = new HashSet<>();
                while (mm.getSolver().solve()) {
                    int nv = mn2.getValue(), dv = md2.getValue(), rv = mr2.getValue();
                    boolean expectedHold = dv != 0 && nv % dv == rv;
                    assertEquals("reified modLong mismatch for " + nv + "%" + dv + "=" + rv,
                            expectedHold, mb.getValue() == 1);
                    mActual.add(nv + "%" + dv + "=" + rv + ":" + mb.getValue());
                }
                int mExpectedCount = 9 * (withZero ? 5 : 2) * 5;
                assertEquals(mExpectedCount, mActual.size());
            }
        }

        // IR-level reified iff with bounded quotient/remainder variable (size > 65536).
        for (boolean coalesce : new boolean[]{false, true}) {
            IrIntVar q = Irs.boundInt("q", 0, 100_000);
            IrBoolExpr b = Irs.bool("b");
            IrModule divMod = new IrModule()
                    .addVariables(q, (org.clafer.ir.IrBoolVar) b)
                    .addConstraint(Irs.ifOnlyIf(b, Irs.equal(Irs.div(Irs.constant(10), Irs.constant(2)), q)))
                    .addConstraint(Irs.not(b))
                    .addConstraint(Irs.equal(q, Irs.constant(5)));
            Model m1 = new Model();
            try {
                IrCompiler.compile(divMod, m1, coalesce);
                assertFalse("IR reified not(10/2 = q) && q = 5 must be UNSAT", m1.getSolver().solve());
            } catch (UnsatisfiableException expected) {
                // Early UNSAT is valid.
            }

            IrIntVar r = Irs.boundInt("r", 0, 100_000);
            IrBoolExpr mb = Irs.bool("mb");
            IrModule modMod = new IrModule()
                    .addVariables(r, (org.clafer.ir.IrBoolVar) mb)
                    .addConstraint(Irs.ifOnlyIf(mb, Irs.equal(Irs.mod(Irs.constant(11), Irs.constant(2)), r)))
                    .addConstraint(Irs.not(mb))
                    .addConstraint(Irs.equal(r, Irs.constant(1)));
            Model m2 = new Model();
            try {
                IrCompiler.compile(modMod, m2, coalesce);
                assertFalse("IR reified not(11%2 = r) && r = 1 must be UNSAT", m2.getSolver().solve());
            } catch (UnsatisfiableException expected) {
                // Early UNSAT is valid.
            }
        }
    }

    @Test(timeout = 60000)
    public void fitsScalarInt32AndArithmHandleFoldedRhsDuplicatesAndLeftConstantNearIntBounds() {
        // Blocking finding #4a(1): instantiated partial elements folding rhs up to Integer.MAX_VALUE
        // must not overflow PropSum.opposite() under negation/reification.
        for (boolean coalesce : new boolean[]{false, true}) {
            IrIntVar v = Irs.boundInt("v", -1, 0);
            IrIntExpr x1 = Irs.element(new IrIntExpr[]{Irs.constant(-1_000_000_000)}, v);
            IrIntExpr x2 = Irs.element(new IrIntExpr[]{Irs.constant(-1_000_000_000)}, v);
            IrIntVar y1 = Irs.boundInt("y1", -5, -1);
            IrIntVar y2 = Irs.boundInt("y2", 1_000_000_000, 1_000_000_001);
            IrIntVar y3 = Irs.boundInt("y3", 1_000_000_000, 1_000_000_001);
            // x1 + x2 + y1 + y2 + y3 <= 147_483_647 is ALWAYS TRUE (max = 1 <= 147_483_647),
            // so its negation (including under reification) must be UNSAT for v=0 and excluded for v=-1.
            IrIntExpr sum = Irs.add(x1, x2, y1, y2, y3);
            Model m = new Model();
            try {
                IrModule negMod = new IrModule()
                        .addVariables(v, y1, y2, y3)
                        .addConstraint(Irs.not(Irs.lessThanEqual(sum, Irs.constant(147_483_647))));
                IrCompiler.compile(negMod, m, coalesce);
                assertFalse("Negated folded-RHS sum must be UNSAT (coalesce=" + coalesce + ")", m.getSolver().solve());
            } catch (UnsatisfiableException expected) {
                // Early UNSAT is valid.
            }

            // Reified form ensures PropSum.opposite() is also compiled when not constant-folded at top level.
            IrBoolExpr b = Irs.bool("b");
            Model mReif = new Model();
            try {
                IrModule reifMod = new IrModule()
                        .addVariables(v, y1, y2, y3, (org.clafer.ir.IrBoolVar) b)
                        .addConstraint(Irs.ifOnlyIf(b, Irs.lessThanEqual(sum, Irs.constant(147_483_647))))
                        .addConstraint(Irs.not(b));
                IrCompiler.compile(reifMod, mReif, coalesce);
                assertFalse("Reified negated folded-RHS sum must be UNSAT (coalesce=" + coalesce + ")", mReif.getSolver().solve());
            } catch (UnsatisfiableException expected) {
                // Early UNSAT is valid.
            }

            // Blocking finding #4b: left-hand constant/instantiated variable at boundary 2147483646 / -2147483647.
            IrIntVar a = Irs.boundInt("a", 2147483645, 2147483646);
            IrIntExpr cMax = Irs.element(new IrIntExpr[]{Irs.constant(2147483646)}, v);
            IrModule ltMod = new IrModule()
                    .addVariables(v, a)
                    .addConstraint(Irs.not(Irs.lessThanEqual(cMax, a)));
            // not(2147483646 <= a)  <=>  a < 2147483646  <=>  a = 2147483645
            Model mLeft = new Model();
            IrSolutionMap mapLeft = IrCompiler.compile(ltMod, mLeft, coalesce);
            Set<Integer> leftVals = new HashSet<>();
            while (mLeft.getSolver().solve()) {
                var av = mapLeft.getVar(a);
                leftVals.add(av.isLeft() ? av.getLeft() : ((IntVar) av.getRight()).getValue());
            }
            assertEquals("not(2147483646 <= a) coalesce=" + coalesce, Set.of(2147483645), leftVals);

            // Blocking finding #4a(2): duplicate variables whose summed 32-bit coefficients would overflow
            // IntLinCombFactory.reduce (1_100_000_000 * x + 1_100_000_000 * x - 1_000_000_000 * y <= 1_000_000_000).
            // With x in [0, 1] and y = 1: x = 0 gives -1e9 <= 1e9 (SAT), x = 1 gives 1.2e9 <= 1e9 (UNSAT).
            IrIntVar x = Irs.boundInt("x", 0, 1);
            IrIntExpr yConst = Irs.element(new IrIntExpr[]{Irs.constant(1)}, v);
            var wide = org.clafer.domain.Domains.boundDomain(-1_500_000_000, 1_500_000_000);
            IrIntExpr dupSum = Irs.add(
                    Irs.mul(Irs.constant(1_100_000_000), x, wide),
                    Irs.mul(Irs.constant(-1_000_000_000), yConst, wide),
                    Irs.mul(Irs.constant(1_100_000_000), x, wide));
            IrModule dupMod = new IrModule()
                    .addVariables(v, x)
                    .addConstraint(Irs.lessThanEqual(dupSum, Irs.constant(1_000_000_000)));
            Model mDup = new Model();
            IrSolutionMap mapDup = IrCompiler.compile(dupMod, mDup, coalesce);
            Set<Integer> xVals = new HashSet<>();
            while (mDup.getSolver().solve()) {
                var xv = mapDup.getVar(x);
                xVals.add(xv.isLeft() ? xv.getLeft() : ((IntVar) xv.getRight()).getValue());
            }
            assertEquals("duplicate-var scalar overflow coalesce=" + coalesce, Set.of(0), xVals);
        }
    }

    @Test(timeout = 20000)
    public void constantDivisorModularSumsSolveQuicklyForPositiveAndNegativeDividends() {
        // Regression test for #369 review: animals/modular.cfr shape with bounded sums > 100,000
        // and constant divisor 65536 must solve (and enumerate all solutions) well within 5 s,
        // along with its mirrored non-positive dividend and negative divisor variants.
        for (int sign : new int[]{1, -1}) {
            for (int divisor : new int[]{65536, -65536}) {
                int lo = sign > 0 ? 0 : -65535;
                int hi = sign > 0 ? 65535 : 0;
                IrIntVar dog = Irs.boundInt("dog", lo, hi);
                IrIntVar cat = Irs.boundInt("cat", lo, hi);
                IrIntVar rabbit = Irs.boundInt("rabbit", lo, hi);
                IrModule module = new IrModule()
                        .addVariables(dog, cat, rabbit)
                        .addConstraint(Irs.equal(Irs.mod(Irs.add(rabbit, cat), Irs.constant(divisor)), Irs.constant(sign * 10)))
                        .addConstraint(Irs.equal(Irs.mod(Irs.add(dog, rabbit), Irs.constant(divisor)), Irs.constant(sign * 20)))
                        .addConstraint(Irs.equal(Irs.mod(Irs.add(dog, cat), Irs.constant(divisor)), Irs.constant(sign * 24)));
                Model model = new Model();
                IrSolutionMap map = IrCompiler.compile(module, model, true);
                Set<String> sols = new HashSet<>();
                while (model.getSolver().solve()) {
                    int dv = map.getVar(dog).isLeft() ? map.getVar(dog).getLeft() : ((IntVar) map.getVar(dog).getRight()).getValue();
                    int cv = map.getVar(cat).isLeft() ? map.getVar(cat).getLeft() : ((IntVar) map.getVar(cat).getRight()).getValue();
                    int rv = map.getVar(rabbit).isLeft() ? map.getVar(rabbit).getLeft() : ((IntVar) map.getVar(rabbit).getRight()).getValue();
                    assertEquals(sign * 10, (rv + cv) % divisor);
                    assertEquals(sign * 20, (dv + rv) % divisor);
                    assertEquals(sign * 24, (dv + cv) % divisor);
                    sols.add(dv + "," + cv + "," + rv);
                }
                Set<String> expected = Set.of(
                        (sign * 17) + "," + (sign * 7) + "," + (sign * 3),
                        (sign * 32785) + "," + (sign * 32775) + "," + (sign * 32771));
                assertEquals("sign=" + sign + " divisor=" + divisor, expected, sols);
            }
        }
    }

    @Test(timeout = 60000)
    public void propModLongConstantDivisorMatchesBruteForceAcrossAllSignRegimesAndBoundaries() {
        // Brute-force verify positive, negative, and straddling-zero dividends with positive/negative
        // constant divisors across both bounded and enumerated domains (including reified isEntailed).
        int[][] dividendRanges = {
            {0, 17}, {5, 19}, {10, 14}, {11, 13},
            {-17, 0}, {-19, -5}, {-14, -10}, {-13, -11},
            {-15, 15}, {-9, 7}, {-3, 3}
        };
        int[][] remRanges = {
            {0, 0}, {1, 3}, {2, 4}, {-3, -1}, {-4, -2}, {-2, 2}, {0, 4}, {-4, 0}
        };
        int[] divisors = {1, -1, 4, -4, 7, -7, 10, -10};
        for (int[] nr : dividendRanges) {
            for (int[] rr : remRanges) {
                for (int dVal : divisors) {
                    Set<String> expected = new HashSet<>();
                    for (int nv = nr[0]; nv <= nr[1]; nv++) {
                        int rv = nv % dVal;
                        if (rv >= rr[0] && rv <= rr[1]) {
                            expected.add(nv + "%" + dVal + "=" + rv);
                        }
                    }
                    for (boolean bounded : new boolean[]{false, true}) {
                        Model m = new Model();
                        IntVar n = m.intVar("n", nr[0], nr[1], bounded);
                        IntVar d = m.intVar("d", dVal);
                        IntVar r = m.intVar("r", rr[0], rr[1], bounded);
                        Constraints.modLong(n, d, r).post();
                        Set<String> actual = new HashSet<>();
                        while (m.getSolver().solve()) {
                            actual.add(n.getValue() + "%" + d.getValue() + "=" + r.getValue());
                        }
                        assertEquals("n=" + nr[0] + ".." + nr[1] + " r=" + rr[0] + ".." + rr[1]
                                + " d=" + dVal + " bounded=" + bounded, expected, actual);
                    }
                }
            }
        }

        // Enumerated dividend with holes straddling zero (exercises sign jump inside propagate loop).
        Model holeModel = new Model();
        IntVar hn = holeModel.intVar("n", new int[]{-15, -5, 2, 7, 15});
        IntVar hd = holeModel.intVar("d", 10);
        IntVar hr = holeModel.intVar("r", -2, 7);
        Constraints.modLong(hn, hd, hr).post();
        Set<String> holeActual = new HashSet<>();
        while (holeModel.getSolver().solve()) {
            holeActual.add(hn.getValue() + "=" + hr.getValue());
        }
        assertEquals(Set.of("2=2", "7=7", "15=5"), holeActual);

        // Reified constant-divisor check across feasible and infeasible intervals.
        for (int[] tc : new int[][]{
            {11, 19, 10, 0, 0},     // positive infeasible
            {-19, -11, 10, 0, 0},   // negative infeasible
            {-19, -11, -10, -5, -2},// negative feasible
            {2147483640, 2147483646, 100, 90, 95},    // int32 max boundary infeasible (would overflow 32-bit lo jump)
            {-2147483647, -2147483640, 100, -95, -90},// int32 min boundary infeasible (would overflow 32-bit hi jump)
            {-2147483647, -2147483645, 2147483646, -2147483645, 0} // int32 min boundary feasible (-2147483646 % 2147483646 = 0)
        }) {
            Model rm = new Model();
            IntVar n = rm.intVar("n", tc[0], tc[1], true);
            IntVar d = rm.intVar("d", tc[2]);
            IntVar r = rm.intVar("r", tc[3], tc[4], true);
            var b = Constraints.modLong(n, d, r).reify();
            if ((long) tc[4] - tc[3] <= 20L) {
                Set<String> expected = new HashSet<>();
                for (long nv = tc[0]; nv <= tc[1]; nv++) {
                    long mod = nv % (long) tc[2];
                    for (long rv = tc[3]; rv <= tc[4]; rv++) {
                        expected.add(nv + ":" + rv + ":" + (mod == rv ? 1 : 0));
                    }
                }
                Set<String> actual = new HashSet<>();
                while (rm.getSolver().solve()) {
                    actual.add(n.getValue() + ":" + r.getValue() + ":" + b.getValue());
                }
                assertEquals("reified tc " + tc[0] + ".." + tc[1], expected, actual);
            } else {
                // Wide remainder range near int32 min: verify b=1 holds iff n % d in [tc[3], tc[4]].
                rm.arithm(b, "=", 1).post();
                Set<Integer> satN = new HashSet<>();
                while (rm.getSolver().solve()) {
                    assertEquals(n.getValue() % d.getValue(), r.getValue());
                    satN.add(n.getValue());
                }
                Set<Integer> expectedN = new HashSet<>();
                for (long nv = tc[0]; nv <= tc[1]; nv++) {
                    long mod = nv % (long) tc[2];
                    if (mod >= tc[3] && mod <= tc[4]) {
                        expectedN.add((int) nv);
                    }
                }
                assertEquals("reified boundary tc " + tc[0] + ".." + tc[1], expectedN, satN);
            }
        }
    }
}
