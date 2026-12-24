package org.clafer.math;

import java.util.Arrays;
import java.util.HashSet;
import java.util.Set;
import org.clafer.common.Util;
import static org.clafer.math.LinearEquation.equal;
import static org.clafer.math.LinearEquation.greaterThanEqual;
import static org.clafer.math.LinearEquation.lessThan;
import static org.clafer.math.LinearEquation.lessThanEqual;
import static org.clafer.math.LinearFunctionBuilder.constant;
import static org.clafer.math.LinearFunctionBuilder.term;
import static org.junit.Assert.assertEquals;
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

    @Test
    public void testDominantEliminationPreservesContradictoryInequalities() {
        Variable a = new Variable("a", 0, 2);
        Variable b = new Variable("b", 0, 2);
        LinearEquation aLtB = lessThan(term(a), term(b));
        LinearEquation bLeA = lessThanEqual(term(b), term(a));

        LinearSystem reduced = new LinearSystem(aLtB, bLeA).dominantElimination();

        assertEquals(Set.of(aLtB, bLeA), new HashSet<>(Arrays.asList(reduced.getEquations())));
    }

    @Test
    public void testDominantEliminationPreservesContradictoryEqualityAndInequality() {
        Variable a = new Variable("a", 0, 2);
        Variable b = new Variable("b", 0, 2);
        Variable c = new Variable("c", 0, 2);
        LinearEquation eq = equal(term(a).plusTerm(b), term(c).plusConstant(1));
        LinearEquation contra = greaterThanEqual(term(a).plusTerm(b), term(c).plusConstant(2));
        LinearEquation implied = greaterThanEqual(term(a).plusTerm(b), term(c));

        LinearSystem reduced = new LinearSystem(eq, contra, implied).dominantElimination();

        assertEquals(Set.of(eq, contra), new HashSet<>(Arrays.asList(reduced.getEquations())));
    }

    @Test
    public void testEqualityEliminationHandlesContradictoryEqualities() {
        Variable a = new Variable("a", 0, 2);
        Variable b = new Variable("b", 0, 2);
        LinearEquation eq1 = equal(term(a), term(b));
        LinearEquation eq2 = equal(term(a), term(b).plusConstant(1));

        LinearSystem reduced = new LinearSystem(eq1, eq2)
                .equalityElimination()
                .fourierMotzkinElimination()
                .strengthenInequalities()
                .gaussJordanElimination()
                .addEquations(Arrays.asList(eq1, eq2))
                .dominantElimination();

        assertEquals(Set.of(eq1, eq2), new HashSet<>(Arrays.asList(reduced.getEquations())));
    }
}
