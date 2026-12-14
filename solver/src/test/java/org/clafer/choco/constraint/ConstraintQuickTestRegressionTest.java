package org.clafer.choco.constraint;

import org.chocosolver.solver.Model;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.IntVar;
import org.junit.Test;
import org.junit.runners.model.FrameworkMethod;
import static org.junit.Assert.*;

public class ConstraintQuickTestRegressionTest {
    @Test public void positiveEntailmentPromiseDoesNotApplyToTheOpposite() throws Throwable {
        // The selected array entry is the support value, so every value is valid.
        // The propagator conservatively reports UNDEFINED while value is unfixed.
        // Its opposite has no solution despite also reporting UNDEFINED.
        evaluate(ElementArraySupportTest.class, true);
        evaluate(ElementArraySupportTest.class, false);
    }

    @Test public void anExplicitOppositePromiseIsStillChecked() {
        AssertionError error = assertThrows(AssertionError.class,
                () -> evaluate(OppositePromise.class, false));
        assertTrue(error.getMessage(), error.getMessage().contains("Entailment is unknown"));
    }

    private static void evaluate(Class<? extends ElementArraySupportTest> type, boolean positive) throws Throwable {
        var runner = new ConstraintQuickTest(type);
        var method = new FrameworkMethod(type.getMethod("setup", IntVar.class, IntVar[].class,
                IntVar.class, int.class, int.class));
        Model model = new Model();
        Object[] args = {model.intVar("value", new int[]{-4, -3}),
                new IntVar[]{model.intVar(-3)}, model.intVar(0), 0, -3};
        runner.new QuickTest(method, type.getDeclaredConstructor().newInstance()).evaluate(model, args, positive);
    }

    public static class OppositePromise extends ElementArraySupportTest {
        @Override
        @ArcConsistent(entailed = true, opposite = true)
        @Test(timeout = 60000)
        public Constraint setup(IntVar value, IntVar[] array, IntVar index, int offset, int support) {
            return super.setup(value, array, index, offset, support);
        }
    }
}
