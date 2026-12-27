package org.clafer.compiler;

import java.util.concurrent.TimeUnit;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import static org.clafer.ast.Asts.IntType;
import static org.clafer.ast.Asts.add;
import static org.clafer.ast.Asts.card;
import static org.clafer.ast.Asts.equal;
import static org.clafer.ast.Asts.global;
import static org.clafer.ast.Asts.joinRef;
import static org.clafer.ast.Asts.max;
import static org.clafer.ast.Asts.min;
import static org.clafer.ast.Asts.minus;
import static org.clafer.ast.Asts.mul;
import static org.clafer.ast.Asts.newModel;
import static org.clafer.ast.Asts.product;
import static org.clafer.ast.Asts.sum;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;
import org.junit.Test;

/**
 *
 * @author jimmy
 */
public class ReachedLimitTest {

    @Test(timeout = 60000)
    public void testLimitTime() {
        AstModel model = newModel();

        model.addChild("A").refTo(IntType);
        model.addChild("B").refTo(IntType);
        model.addChild("C").refTo(IntType);
        model.addChild("D").refTo(IntType);
        model.addChild("E").refTo(IntType);
        model.addChild("F").refTo(IntType);
        model.addChild("G").refTo(IntType);
        model.addChild("H").refTo(IntType);
        model.addChild("I").refTo(IntType);
        model.addChild("J").refTo(IntType);

        ClaferSolver solver = ClaferCompiler.compile(model, Scope.defaultScope(10));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.allInstances();
            fail("Expected timeout.");
        } catch (ReachedLimitException rle) {
            assertTrue(TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start) >= 1000);
        }
    }

    @Test(timeout = 60000)
    public void testLimitTimeSingleObjective() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("A").refTo(IntType);
        AstConcreteClafer b = model.addChild("B").refTo(IntType);
        AstConcreteClafer c = model.addChild("C").refTo(IntType);
        model.addConstraint(equal(
                add(mul(joinRef(a), joinRef(a), joinRef(a)),
                        mul(joinRef(b), joinRef(b), joinRef(b))),
                mul(joinRef(c), joinRef(c), joinRef(c))));

        ClaferOptimizer solver = ClaferCompiler.compile(model, Scope.defaultScope(10), Objective.maximize(joinRef(a)));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.allInstances();
            fail("Expected timeout.");
        } catch (ReachedLimitException rle) {
            assertTrue(TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start) >= 1000);
        }
    }

    @Test(timeout = 60000)
    public void testLimitTimeSingleObjectiveBestKnown() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("A").refTo(IntType);
        AstConcreteClafer b = model.addChild("B").refTo(IntType);
        AstConcreteClafer c = model.addChild("C").refToUnique(IntType);
        AstConcreteClafer d = model.addChild("D").refTo(IntType);
        AstConcreteClafer e = model.addChild("E").refToUnique(IntType);
        model.addConstraint(equal(add(joinRef(a), joinRef(b), minus(joinRef(c)), joinRef(d), minus(joinRef(e))), card(global(a))));

        ClaferOptimizer solver = ClaferCompiler.compile(model, Scope.defaultScope(10).intLow(-100).intHigh(100), Objective.maximize(joinRef(a)));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.find();
            fail("Expected timeout.");
        } catch (ReachedLimitBestKnownException rle) {
            assertTrue(TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start) >= 1000);
            while (rle.find()) {
                assertEquals(1, rle.optimalValues().length);
            }
        }
    }

    @Test(timeout = 60000)
    public void testLimitTimeMultiObjective() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("A").refTo(IntType);
        AstConcreteClafer b = model.addChild("B").refTo(IntType);
        model.addChild("C").refTo(IntType);
        model.addChild("D").refTo(IntType);
        model.addChild("E").refTo(IntType);
        model.addChild("F").refTo(IntType);
        model.addChild("G").refTo(IntType);
        model.addChild("H").refTo(IntType);
        model.addChild("I").refTo(IntType);
        model.addChild("J").refTo(IntType);

        ClaferOptimizer solver = ClaferCompiler.compile(model, Scope.defaultScope(10),
                Objective.maximize(joinRef(a)), Objective.maximize(joinRef(b)));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.allInstances();
            fail("Expected timeout.");
        } catch (ReachedLimitException rle) {
            assertTrue(TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start) >= 1000);
        }
    }

    /**
     * The optimizer resets the search for every Pareto point. The time limit is
     * for the whole search, not for each reset.
     */
    @Test(timeout = 60000)
    public void testLimitTimeAcrossResets() {
        AstModel model = newModel();

        AstConcreteClafer x = model.addChild("x").withCard(3, 3).refTo(IntType);

        ClaferOptimizer solver = ClaferCompiler.compile(model, Scope.defaultScope(10).intLow(-100).intHigh(100),
                Objective.minimize(max(joinRef(global(x)))),
                Objective.maximize(min(joinRef(global(x)))),
                Objective.minimize(sum(global(x))),
                Objective.maximize(product(global(x))));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.allInstances();
            fail("Expected timeout.");
        } catch (ReachedLimitException rle) {
            long elapsed = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
            assertTrue(elapsed >= 1000);
            assertTrue("Stopped after " + elapsed + " ms", elapsed < 10000);
        }
    }

    @Test(timeout = 60000)
    public void testLimitTimeMultipleObjectiveBestKnown() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("A").refTo(IntType);
        AstConcreteClafer b = model.addChild("B").refTo(IntType);
        AstConcreteClafer c = model.addChild("C").refToUnique(IntType);
        AstConcreteClafer d = model.addChild("D").refTo(IntType);
        AstConcreteClafer e = model.addChild("E").refToUnique(IntType);
        AstConcreteClafer f = model.addChild("F").refToUnique(IntType);
        AstConcreteClafer g = model.addChild("G").refToUnique(IntType);
        model.addConstraint(equal(add(joinRef(a), joinRef(b), minus(joinRef(c)), joinRef(d), minus(joinRef(e))), card(global(a))));

        ClaferOptimizer solver = ClaferCompiler.compile(model, Scope.defaultScope(10),
                Objective.maximize(joinRef(a)), Objective.maximize(joinRef(b)));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.find();
            fail("Expected timeout.");
        } catch (ReachedLimitBestKnownException rle) {
            while (rle.find()) {
                assertTrue(TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start) >= 1000);
                assertEquals(2, rle.optimalValues().length);
            }
        }
    }

    @Test(timeout = 60000)
    public void testLimitTimeMinUnsat() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("A").withCard(1).refTo(IntType);
        AstConcreteClafer b = model.addChild("B").withCard(1).refTo(IntType);
        AstConcreteClafer c = model.addChild("C").withCard(1).refTo(IntType);
        model.addConstraint(equal(
                mul(joinRef(a), joinRef(a), joinRef(a)),
                add(
                        mul(joinRef(b), joinRef(b), joinRef(b)),
                        mul(joinRef(c), joinRef(c), joinRef(c)))));

        // With scope 10 and intHigh 100, joinRef(A) sums up to 965 and 965^3 + 965^3
        // fits in int32 without clamping while remaining hard enough to time out at 1000 ms.
        ClaferUnsat solver = ClaferCompiler.compileUnsat(model, Scope.defaultScope(10).intLow(2).intHigh(100));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.minUnsat();
            fail("Expected timeout.");
        } catch (ReachedLimitException rle) {
            assertTrue(TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start) >= 1000);
        }
    }

    @Test(timeout = 60000)
    public void testLimitTimeUnsatCore() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("A").withCard(1).refTo(IntType);
        AstConcreteClafer b = model.addChild("B").withCard(1).refTo(IntType);
        AstConcreteClafer c = model.addChild("C").withCard(1).refTo(IntType);
        model.addConstraint(equal(
                mul(joinRef(a), joinRef(a), joinRef(a)),
                add(
                        mul(joinRef(b), joinRef(b), joinRef(b)),
                        mul(joinRef(c), joinRef(c), joinRef(c)))));

        // With scope 10 and intHigh 100, joinRef(A) sums up to 965 and 965^3 + 965^3
        // fits in int32 without clamping while remaining hard enough to time out at 1000 ms.
        ClaferUnsat solver = ClaferCompiler.compileUnsat(model, Scope.defaultScope(10).intLow(2).intHigh(100));
        long start = System.nanoTime();
        solver.limitTime(1000);
        try {
            solver.unsatCore();
            fail("Expected timeout.");
        } catch (ReachedLimitException rle) {
            assertTrue(TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start) >= 1000);
        }
    }
}
