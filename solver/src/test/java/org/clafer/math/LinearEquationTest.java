package org.clafer.math;

import static org.clafer.math.LinearEquation.equal;
import static org.clafer.math.LinearEquation.greaterThanEqual;
import static org.clafer.math.LinearEquation.lessThan;
import static org.clafer.math.LinearEquation.lessThanEqual;
import static org.clafer.math.LinearFunctionBuilder.constant;
import static org.clafer.math.LinearFunctionBuilder.term;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 * Unit tests for {@link LinearEquation#subsumes(LinearEquation)}.
 */
public class LinearEquationTest {

    @Test
    public void testContradictoryInequalitiesDoNotSubsumeEachOther() {
        Variable a = new Variable("a", 0, 2);
        Variable b = new Variable("b", 0, 2);

        LinearEquation aLtB = lessThan(term(a), term(b));
        LinearEquation bLeA = lessThanEqual(term(b), term(a));
        LinearEquation bLtA = lessThan(term(b), term(a));

        assertFalse(aLtB.subsumes(bLeA));
        assertFalse(bLeA.subsumes(aLtB));
        assertFalse(aLtB.subsumes(bLtA));
        assertFalse(bLtA.subsumes(aLtB));

        LinearEquation scaledALtB = new LinearEquation(
                new LinearFunction(new long[]{2, -2}, new Variable[]{a, b}, 0),
                LinearEquation.Op.LessThanEqual, -2, false);
        assertFalse(scaledALtB.subsumes(bLeA));
        assertFalse(bLeA.subsumes(scaledALtB));

        // Constructor scaling normalizes right != 0 by |right|, producing a non-unit negative scale (-1/2).
        LinearEquation aMinusBLeNeg2 = lessThanEqual(term(a).plusTerm(new Rational(-1), b), constant(-2));
        LinearEquation bMinusALe1 = lessThanEqual(term(b).plusTerm(new Rational(-1), a), constant(1));
        assertFalse(aMinusBLeNeg2.subsumes(bMinusALe1));
        assertFalse(bMinusALe1.subsumes(aMinusBLeNeg2));
    }

    @Test
    public void testPositiveScaleInequalitySubsumption() {
        Variable a = new Variable("a", 0, 5);
        Variable b = new Variable("b", 0, 5);

        LinearEquation aLtB = lessThan(term(a), term(b));
        LinearEquation aLeB = lessThanEqual(term(a), term(b));
        LinearEquation aLeBPlus2 = lessThanEqual(term(a), term(b).plusConstant(2));
        LinearEquation aMinusBLeNeg2 = lessThanEqual(term(a).plusTerm(new Rational(-1), b), constant(-2));

        assertTrue(aMinusBLeNeg2.subsumes(aLtB));
        assertFalse(aLtB.subsumes(aMinusBLeNeg2));
        assertTrue(aLtB.subsumes(aLeB));
        assertTrue(aLtB.subsumes(aLeBPlus2));
        assertTrue(aLeB.subsumes(aLeBPlus2));

        assertFalse(aLeB.subsumes(aLtB));
        assertFalse(aLeBPlus2.subsumes(aLeB));
        assertFalse(aLtB.subsumes(aLtB));
        assertFalse(aLeB.subsumes(aLeB));

        LinearEquation unscaledSame = new LinearEquation(
                new LinearFunction(new long[]{2, -2}, new Variable[]{a, b}, 0),
                LinearEquation.Op.LessThanEqual, 0, false);
        assertFalse(aLeB.subsumes(unscaledSame));
        assertFalse(unscaledSame.subsumes(aLeB));
    }

    @Test
    public void testSatisfiableOppositeInequalitiesDoNotSubsumeEachOther() {
        Variable a = new Variable("a", 0, 5);
        Variable b = new Variable("b", 0, 5);

        LinearEquation lower = greaterThanEqual(term(a).plusTerm(new Rational(-1), b), constant(-1));
        LinearEquation upper = lessThanEqual(term(a).plusTerm(new Rational(-1), b), constant(1));

        assertFalse(lower.subsumes(upper));
        assertFalse(upper.subsumes(lower));
    }

    @Test
    public void testEqualitySubsumesImpliedInequalitiesOnly() {
        Variable a = new Variable("a", 0, 5);
        Variable b = new Variable("b", 0, 5);

        LinearEquation eq = equal(term(a), term(b).plusConstant(1));
        LinearEquation eqFlipped = equal(term(b).plusConstant(1), term(a));

        LinearEquation impliedUpperStrict = lessThanEqual(term(a), term(b).plusConstant(2));
        LinearEquation impliedUpperTight = lessThanEqual(term(a), term(b).plusConstant(1));
        LinearEquation impliedLowerStrict = greaterThanEqual(term(a), term(b));
        LinearEquation impliedLowerTight = greaterThanEqual(term(a), term(b).plusConstant(1));
        LinearEquation contraUpper = lessThanEqual(term(a), term(b));
        LinearEquation contraLower = greaterThanEqual(term(a), term(b).plusConstant(2));

        for (LinearEquation e : new LinearEquation[]{eq, eqFlipped}) {
            assertTrue(e.subsumes(impliedUpperStrict));
            assertTrue(e.subsumes(impliedUpperTight));
            assertTrue(e.subsumes(impliedLowerStrict));
            assertTrue(e.subsumes(impliedLowerTight));
            assertFalse(e.subsumes(contraUpper));
            assertFalse(e.subsumes(contraLower));
            assertFalse(e.subsumes(eq));
            assertFalse(e.subsumes(eqFlipped));
        }

        assertFalse(impliedUpperTight.subsumes(eq));
        assertFalse(contraLower.subsumes(eq));

        // Zero right-hand side equality: a = b
        LinearEquation eqZero = equal(term(a), term(b));
        assertTrue(eqZero.subsumes(lessThanEqual(term(a), term(b))));
        assertTrue(eqZero.subsumes(lessThanEqual(term(b), term(a))));
        assertTrue(eqZero.subsumes(lessThanEqual(term(a), term(b).plusConstant(1))));
        assertTrue(eqZero.subsumes(lessThanEqual(term(b), term(a).plusConstant(1))));
        assertFalse(eqZero.subsumes(lessThan(term(a), term(b))));
        assertFalse(eqZero.subsumes(lessThan(term(b), term(a))));

        // Non-unit scale equality: 2a + 4b = 6
        LinearEquation scaledEq = new LinearEquation(
                new LinearFunction(new long[]{2, 4}, new Variable[]{a, b}, 0),
                LinearEquation.Op.Equal, 6, false);
        LinearEquation posImplied = new LinearEquation(
                new LinearFunction(new long[]{1, 2}, new Variable[]{a, b}, 0),
                LinearEquation.Op.LessThanEqual, 3, false);
        LinearEquation posContra = new LinearEquation(
                new LinearFunction(new long[]{1, 2}, new Variable[]{a, b}, 0),
                LinearEquation.Op.LessThanEqual, 2, false);
        LinearEquation negImpliedTight = new LinearEquation(
                new LinearFunction(new long[]{-1, -2}, new Variable[]{a, b}, 0),
                LinearEquation.Op.LessThanEqual, -3, false);
        LinearEquation negImpliedLoose = new LinearEquation(
                new LinearFunction(new long[]{-1, -2}, new Variable[]{a, b}, 0),
                LinearEquation.Op.LessThanEqual, -2, false);
        LinearEquation negContra = new LinearEquation(
                new LinearFunction(new long[]{-1, -2}, new Variable[]{a, b}, 0),
                LinearEquation.Op.LessThanEqual, -4, false);

        assertTrue(scaledEq.subsumes(posImplied));
        assertFalse(scaledEq.subsumes(posContra));
        assertTrue(scaledEq.subsumes(negImpliedTight));
        assertTrue(scaledEq.subsumes(negImpliedLoose));
        assertFalse(scaledEq.subsumes(negContra));
    }

    @Test
    public void testSubsumesIndependentOfVariableIterationOrder() {
        // Two distinct variables with the same name share a hash bucket, so
        // inserting them in opposite orders reverses LinearFunction's array order.
        Variable v1 = new Variable("v", 0, 5);
        Variable v2 = new Variable("v", 0, 5);

        LinearFunction f1 = new LinearFunction(new long[]{1, 2}, new Variable[]{v1, v2}, 0);
        LinearFunction f2 = new LinearFunction(new long[]{4, 2}, new Variable[]{v2, v1}, 0);
        assertNotEquals(f1.getVariables()[0], f2.getVariables()[0]);

        LinearEquation tighter = new LinearEquation(f1, LinearEquation.Op.LessThanEqual, 1, false);
        LinearEquation looser = new LinearEquation(f2, LinearEquation.Op.LessThanEqual, 4, false);
        LinearEquation opposite = new LinearEquation(f2.minus(), LinearEquation.Op.LessThanEqual, -4, false);

        assertTrue(tighter.subsumes(looser));
        assertFalse(looser.subsumes(tighter));
        assertFalse(tighter.subsumes(opposite));
        assertFalse(opposite.subsumes(tighter));

        LinearEquation eq = new LinearEquation(f1, LinearEquation.Op.Equal, 2, false);
        LinearEquation eqImpliedPos = new LinearEquation(f2, LinearEquation.Op.LessThanEqual, 4, false);
        LinearEquation eqContraPos = new LinearEquation(f2, LinearEquation.Op.LessThanEqual, 3, false);
        LinearEquation eqImpliedNeg = new LinearEquation(f2.minus(), LinearEquation.Op.LessThanEqual, -4, false);
        LinearEquation eqContraNeg = new LinearEquation(f2.minus(), LinearEquation.Op.LessThanEqual, -5, false);

        assertTrue(eq.subsumes(eqImpliedPos));
        assertFalse(eq.subsumes(eqContraPos));
        assertTrue(eq.subsumes(eqImpliedNeg));
        assertFalse(eq.subsumes(eqContraNeg));
    }

    @Test
    public void testNonProportionalAndMismatchedVariablesDoNotSubsume() {
        Variable a = new Variable("a", 0, 5);
        Variable b = new Variable("b", 0, 5);

        LinearEquation le1 = lessThanEqual(term(a).plusTerm(b), constant(1));
        LinearEquation le2 = lessThanEqual(term(a).plusTerm(new Rational(2), b), constant(5));
        LinearEquation eq1 = equal(term(a).plusTerm(b), constant(1));
        LinearEquation leNeg2 = lessThanEqual(term(new Rational(-1), a).plusTerm(new Rational(-2), b), constant(5));
        LinearEquation singleVar = lessThanEqual(term(a), constant(1));

        assertFalse(le1.subsumes(le2));
        assertFalse(eq1.subsumes(le2));
        assertFalse(eq1.subsumes(leNeg2));
        assertFalse(singleVar.subsumes(le1));
        assertFalse(le1.subsumes(singleVar));

        // Guard against explicitly constructed zero-coefficient single-variable functions.
        LinearFunction zeroCoeff = new LinearFunction(Rational.Zero, a, Rational.Zero);
        LinearEquation zeroCoeffLe = new LinearEquation(zeroCoeff, LinearEquation.Op.LessThanEqual, -1, false);
        LinearEquation zeroCoeffEq = new LinearEquation(zeroCoeff, LinearEquation.Op.Equal, 0, false);
        assertFalse(zeroCoeffLe.subsumes(singleVar));
        assertFalse(zeroCoeffEq.subsumes(singleVar));
        assertFalse(singleVar.subsumes(zeroCoeffLe));
    }

    @Test
    public void testZeroArityEquations() {
        LinearFunction zero = new LinearFunction(0);
        LinearEquation falseLe = new LinearEquation(zero, LinearEquation.Op.LessThanEqual, -1);
        LinearEquation trueLe0 = new LinearEquation(zero, LinearEquation.Op.LessThanEqual, 0);
        LinearEquation trueLe1 = new LinearEquation(zero, LinearEquation.Op.LessThanEqual, 1);
        LinearEquation trueEq = new LinearEquation(zero, LinearEquation.Op.Equal, 0);
        LinearEquation falseEqPos = new LinearEquation(zero, LinearEquation.Op.Equal, 1);
        LinearEquation falseEqNeg = new LinearEquation(zero, LinearEquation.Op.Equal, -1);

        LinearEquation[] zeroArity = {falseLe, trueLe0, trueLe1, trueEq, falseEqPos, falseEqNeg};
        for (LinearEquation e1 : zeroArity) {
            for (LinearEquation e2 : zeroArity) {
                assertFalse(e1.subsumes(e2));
            }
        }
    }
}
