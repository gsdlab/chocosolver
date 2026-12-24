package org.clafer.math;

import org.clafer.common.Util;
import static org.clafer.math.LinearEquation.equal;
import static org.clafer.math.LinearEquation.greaterThanEqual;
import static org.clafer.math.LinearEquation.lessThanEqual;
import static org.clafer.math.LinearFunctionBuilder.constant;
import static org.clafer.math.LinearFunctionBuilder.term;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 *
 * @author jimmy
 */
public class LinearSystemTest {

    @Test
    public void testCommonSubexpression() {
        Variable sil1 = new Variable("sil1", 0, 4);
        Variable sil2 = new Variable("sil2", 0, 4);
        Variable sil3 = new Variable("sil3", 0, 4);
        Variable sil4 = new Variable("sil4", 0, 4);
        Variable sil5 = new Variable("sil5", 0, 4);
        Variable sil6 = new Variable("sil6", 0, 4);
        Variable cost1 = new Variable("cost1", 0, 4);
        Variable cost2 = new Variable("cost2", 0, 4);
        Variable cost3 = new Variable("cost3", 0, 4);
        Variable cost4 = new Variable("cost4", 0, 4);
        Variable cost5 = new Variable("cost5", 0, 4);
        Variable cost6 = new Variable("cost6", 0, 4);
        Variable totalCost = new Variable("totalCost", 0, 100);

        LinearSystem s = new LinearSystem(
                greaterThanEqual(term(sil1).plusTerm(sil2), constant(4)),
                greaterThanEqual(term(sil3).plusTerm(sil4), constant(4)),
                greaterThanEqual(term(sil5).plusTerm(sil6), constant(4)),
                equal(term(sil1).plusConstant(1), term(cost1)),
                equal(term(sil2).plusConstant(1), term(cost2)),
                equal(term(sil3).plusConstant(1), term(cost3)),
                equal(term(sil4).plusConstant(1), term(cost4)),
                equal(term(sil5).plusConstant(1), term(cost5)),
                equal(term(sil6).plusConstant(1), term(cost6)),
                equal(term(cost1).plusTerm(cost2).plusTerm(cost3).plusTerm(cost4).plusTerm(cost5).plusTerm(cost6), term(totalCost))
        );
        assertTrue(Util.in(greaterThanEqual(term(totalCost), constant(18)),
                s.equalityElimination().fourierMotzkinElimination().strengthenInequalities()
                .gaussJordanElimination().dominantElimination().getEquations()));
    }

    // Currently fails.
    @Test
    public void testTransitiveInequality() {
        Variable sil1 = new Variable("sil1", 0, 4);
        Variable sil2 = new Variable("sil2", 0, 4);
        Variable sil3 = new Variable("sil3", 0, 4);
        Variable sil4 = new Variable("sil4", 0, 4);
        Variable sil5 = new Variable("sil5", 0, 4);
        Variable sil6 = new Variable("sil6", 0, 4);
        Variable cost1 = new Variable("cost1", 1, 5);
        Variable cost2 = new Variable("cost2", 1, 5);
        Variable cost3 = new Variable("cost3", 1, 5);
        Variable cost4 = new Variable("cost4", 1, 5);
        Variable cost5 = new Variable("cost5", 1, 5);
        Variable cost6 = new Variable("cost6", 1, 5);
        Variable totalCost = new Variable("totalCost", 0, 100);

        LinearSystem s = new LinearSystem(
                greaterThanEqual(term(sil1).plusTerm(sil2), constant(4)),
                greaterThanEqual(term(sil3).plusTerm(sil4), constant(4)),
                greaterThanEqual(term(sil5).plusTerm(sil6), constant(4)),
                lessThanEqual(term(sil1).plusConstant(1), term(cost1)),
                lessThanEqual(term(sil2).plusConstant(1), term(cost2)),
                lessThanEqual(term(sil3).plusConstant(1), term(cost3)),
                lessThanEqual(term(sil4).plusConstant(1), term(cost4)),
                lessThanEqual(term(sil5).plusConstant(1), term(cost5)),
                lessThanEqual(term(sil6).plusConstant(1), term(cost6)),
                equal(term(cost1).plusTerm(cost2).plusTerm(cost3).plusTerm(cost4).plusTerm(cost5).plusTerm(cost6), term(totalCost))
        );
        assertTrue(Util.in(greaterThanEqual(term(totalCost), constant(18)),
                s.equalityElimination().fourierMotzkinElimination().strengthenInequalities()
                .gaussJordanElimination().dominantElimination().getEquations()));
    }

    @Test(timeout = 5000)
    public void testIssue184FourierMotzkinTerminates() {
        Variable a = new Variable("a", 0, 1);
        Variable b = new Variable("b", 1, 2);
        Variable c = new Variable("c", 0, 1);
        Variable d = new Variable("d", 1, 2);

        LinearSystem system = new LinearSystem(
                lessThanEqual(term(d), term(c).plusTerm(b)),
                lessThanEqual(term(a).plusConstant(1), term(d)),
                lessThanEqual(term(c).plusConstant(1), term(d))
        );

        LinearSystem eliminated = system.fourierMotzkinElimination();
        assertTrue(eliminated.getEquations().length > 0);
        // Every derived inequality must hold on all 8 valid integer assignments.
        for (int va = 0; va <= 1; va++) {
            for (int vb = 1; vb <= 2; vb++) {
                for (int vc = 0; vc <= 1; vc++) {
                    for (int vd = 1; vd <= 2; vd++) {
                        if (vd <= vc + vb && va + 1 <= vd && vc + 1 <= vd) {
                            for (LinearEquation eq : eliminated.getEquations()) {
                                assertHolds(eq, a, va, b, vb, c, vc, d, vd);
                            }
                        }
                    }
                }
            }
        }
    }

    @Test(timeout = 5000)
    public void testFourierMotzkinTerminatesOnAsymptoticRationalCycle() {
        // Under unbounded rational bounds, this 4-variable system climbs asymptotically
        // with growing denominators without converging in finite steps.
        Variable v0 = new Variable("v0", -1, 2);
        Variable v1 = new Variable("v1", -1, 2);
        Variable v2 = new Variable("v2", -2, 1);
        Variable v3 = new Variable("v3", 1, 6);

        LinearSystem system = new LinearSystem(
                lessThanEqual(term(new Rational(-3), v3).plusTerm(new Rational(-3), v1).plusTerm(new Rational(3), v2), constant(1)),
                lessThanEqual(term(new Rational(-1), v0).plusTerm(new Rational(2), v3), constant(3)),
                lessThanEqual(term(new Rational(-1), v3).plusTerm(new Rational(-1), v1).plusTerm(new Rational(3), v0).plusTerm(new Rational(-2), v2), constant(1)),
                lessThanEqual(term(new Rational(3), v3).plusTerm(new Rational(-3), v1).plusTerm(new Rational(3), v0).plusTerm(new Rational(-1), v2), constant(1)),
                lessThanEqual(term(new Rational(-3), v1).plusTerm(new Rational(3), v3), constant(5)),
                lessThanEqual(term(v0).plusTerm(new Rational(-1), v1).plusTerm(new Rational(-2), v3).plusTerm(new Rational(-2), v2), constant(0)),
                lessThanEqual(term(v1).plusTerm(new Rational(3), v0).plusTerm(v2), constant(0))
        );

        LinearSystem eliminated = system.fourierMotzkinElimination();
        assertTrue(eliminated.getEquations().length > 0);
    }

    @Test(timeout = 5000)
    public void testFourierMotzkinRespectsStepLimitAndLargeDomains() {
        Variable a = new Variable("a", 0, 100_000);
        Variable b = new Variable("b", 1, 100_000);
        Variable c = new Variable("c", 0, 100_000);
        Variable d = new Variable("d", 1, 100_000);

        LinearSystem system = new LinearSystem(
                lessThanEqual(term(d), term(c).plusTerm(b)),
                lessThanEqual(term(a).plusConstant(1), term(d)),
                lessThanEqual(term(c).plusConstant(1), term(d)),
                lessThanEqual(term(new Rational(2), a), term(new Rational(3), c).plusConstant(1)),
                lessThanEqual(term(new Rational(3), c), term(new Rational(2), a).plusTerm(b))
        );

        LinearSystem bounded = system.fourierMotzkinElimination(25);
        assertTrue(bounded.getEquations().length > 0);
        LinearSystem full = system.fourierMotzkinElimination();
        assertTrue(full.getEquations().length > 0);
    }

    private static void assertHolds(LinearEquation eq,
            Variable v0, int x0, Variable v1, int x1, Variable v2, int x2, Variable v3, int x3) {
        Rational lhs = Rational.Zero;
        Rational[] cs = eq.getLeft().getCoefficients();
        Variable[] vs = eq.getLeft().getVariables();
        for (int i = 0; i < cs.length; i++) {
            int val = vs[i] == v0 ? x0 : vs[i] == v1 ? x1 : vs[i] == v2 ? x2 : x3;
            lhs = lhs.add(cs[i].mul(val));
        }
        assertTrue("Equation " + eq + " failed at (" + x0 + "," + x1 + "," + x2 + "," + x3 + ")",
                eq.getOp() == LinearEquation.Op.Equal
                        ? lhs.equals(eq.getRight())
                        : lhs.compareTo(eq.getRight()) <= 0);
    }
}
