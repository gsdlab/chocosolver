package org.clafer.choco;

import org.chocosolver.solver.Model;
import org.chocosolver.solver.Solver;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

public class ResetKeepsLimitsTest {

    @Test
    public void expiredDeadlineSurvivesRepeatedResets() {
        Model model = new Model();
        model.intVar("x", 0, 1);
        Solver solver = model.getSolver();
        ResetKeepsLimits.limitTime(solver, 0);

        for (int i = 0; i < 3; i++) {
            ResetKeepsLimits.reset(solver);
            assertFalse(solver.solve());
            assertTrue(solver.isStopCriterionMet());
        }
    }

    @Test
    public void laterLimitDoesNotReplaceAnExpiredDeadline() {
        Model model = new Model();
        model.intVar("x", 0, 1);
        Solver solver = model.getSolver();
        assertTrue(solver.solve());
        ResetKeepsLimits.limitTime(solver, 0);
        ResetKeepsLimits.limitTime(solver, 60_000);

        ResetKeepsLimits.reset(solver);
        assertFalse(solver.solve());
        assertTrue(solver.isStopCriterionMet());
    }

    @Test
    public void resetWithoutLimitsCanSearchAgain() {
        Model model = new Model();
        model.intVar("x", 0, 1);
        Solver solver = model.getSolver();
        assertTrue(solver.solve());
        assertTrue(solver.solve());
        assertFalse(solver.solve());

        ResetKeepsLimits.reset(solver);
        assertTrue(solver.solve());
        assertTrue(solver.solve());
        assertFalse(solver.solve());
        assertFalse(solver.isStopCriterionMet());
    }
}
