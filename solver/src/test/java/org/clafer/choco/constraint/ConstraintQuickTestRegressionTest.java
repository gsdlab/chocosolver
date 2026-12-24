package org.clafer.choco.constraint;

import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.IntVar;
import static org.clafer.choco.constraint.ConstraintQuickTest.$;
import org.clafer.choco.constraint.ConstraintQuickTest.Check;
import org.clafer.choco.constraint.ConstraintQuickTest.Input;
import org.clafer.test.TestUtil;
import org.junit.Test;
import org.junit.runners.model.FrameworkMethod;
import static org.junit.Assert.*;

public class ConstraintQuickTestRegressionTest {
    private static final Pattern SEED_PATTERN = Pattern.compile("\\(seed=(-?\\d+), -Dclafer\\.test\\.seed=(-?\\d+)\\)");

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

    @Test public void quickTestFailureReportsSeedAndReplaysDeterministically() throws Throwable {
        String previous = System.getProperty(TestUtil.SEED_PROPERTY);
        try {
            System.clearProperty(TestUtil.SEED_PROPERTY);
            var runner = new ConstraintQuickTest(AlwaysFailingQuick.class);
            var method = new FrameworkMethod(AlwaysFailingQuick.class.getMethod("setup", IntVar.class));

            AssertionError first = assertThrows(AssertionError.class,
                    () -> runner.new QuickTest(method, new AlwaysFailingQuick()).evaluate());
            Matcher matcher = SEED_PATTERN.matcher(first.getMessage());
            assertTrue("Expected seed in failure message: " + first.getMessage(), matcher.find());
            assertEquals(matcher.group(1), matcher.group(2));

            System.setProperty(TestUtil.SEED_PROPERTY, matcher.group(1));
            AssertionError replayed = assertThrows(AssertionError.class,
                    () -> runner.new QuickTest(method, new AlwaysFailingQuick()).evaluate());
            assertEquals(first.getMessage(), replayed.getMessage());
            assertEquals(first.getCause().getMessage(), replayed.getCause().getMessage());
        } finally {
            restoreSeedProperty(previous);
        }
    }

    @Test public void inputTestFailureReportsSeed() throws Throwable {
        String previous = System.getProperty(TestUtil.SEED_PROPERTY);
        try {
            System.setProperty(TestUtil.SEED_PROPERTY, "12345");
            var runner = new ConstraintQuickTest(AlwaysFailingInput.class);
            var setupMethod = new FrameworkMethod(AlwaysFailingInput.class.getMethod("setup", IntVar.class));
            var inputMethod = new FrameworkMethod(AlwaysFailingInput.class.getMethod("input", Model.class));

            AssertionError error = assertThrows(AssertionError.class,
                    () -> runner.new InputTest(setupMethod, new AlwaysFailingInput(), inputMethod).evaluate());
            assertTrue("Expected seed in failure message: " + error.getMessage(),
                    error.getMessage().contains("(seed=12345, -Dclafer.test.seed=12345)"));
        } finally {
            restoreSeedProperty(previous);
        }
    }

    @Test public void invalidSeedPropertyThrowsIllegalArgumentException() {
        String previous = System.getProperty(TestUtil.SEED_PROPERTY);
        try {
            System.setProperty(TestUtil.SEED_PROPERTY, "not-a-number");
            assertThrows(IllegalArgumentException.class, TestUtil::reseed);
        } finally {
            restoreSeedProperty(previous);
        }
    }

    private static void restoreSeedProperty(String previous) {
        if (previous == null) {
            System.clearProperty(TestUtil.SEED_PROPERTY);
        } else {
            System.setProperty(TestUtil.SEED_PROPERTY, previous);
        }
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

    public static class AlwaysFailingQuick {
        @Check
        public void check(int x) {
            fail("observed=" + x);
        }

        @Test
        public Constraint setup(IntVar x) {
            return x.getModel().arithm(x, "=", x);
        }
    }

    public static class AlwaysFailingInput {
        @Input(solutions = 99)
        public Object input(Model model) {
            return $(model.intVar("x", 0, 1));
        }

        @Check
        public void check(int x) {
        }

        @Test
        public Constraint setup(IntVar x) {
            return x.getModel().arithm(x, "=", x);
        }
    }
}
