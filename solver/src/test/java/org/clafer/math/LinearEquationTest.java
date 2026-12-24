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
    }

    @Test
    public void testPositiveScaleInequalitySubsumption() {
        Variable a = new Variable("a", 0, 5);
        Variable b = new Variable("b", 0, 5);

        LinearEquation aLtB = lessThan(term(a), term(b));
        LinearEquation aLeB = lessThanEqual(term(a), term(b));
        LinearEquation aLeBPlus2 = lessThanEqual(term(a), term(b).plusConstant(2));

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
    }

    @Test
    public void testZeroArityEquations() {
        LinearFunction zero = new LinearFunction(0);
        LinearEquation falseLe = new LinearEquation(zero, LinearEquation.Op.LessThanEqual, -1);
        LinearEquation trueLe0 = new LinearEquation(zero, LinearEquation.Op.LessThanEqual, 0);
        LinearEquation trueLe1 = new LinearEquation(zero, LinearEquation.Op.LessThanEqual, 1);
        LinearEquation trueEq = new LinearEquation(zero, LinearEquation.Op.Equal, 0);
        LinearEquation falseEq = new LinearEquation(zero, LinearEquation.Op.Equal, 1);

        assertTrue(falseLe.subsumes(trueLe0));
        assertTrue(trueLe0.subsumes(trueLe1));
        assertFalse(trueLe0.subsumes(falseLe));
        assertFalse(falseLe.subsumes(falseLe));
        assertTrue(trueEq.subsumes(trueLe0));
        assertTrue(trueEq.subsumes(trueLe1));
        assertFalse(trueEq.subsumes(falseLe));
        assertFalse(falseEq.subsumes(falseLe));
    }
}
