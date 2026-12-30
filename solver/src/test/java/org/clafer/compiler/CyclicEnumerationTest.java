package org.clafer.compiler;

import java.util.Arrays;
import java.util.HashSet;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import org.clafer.ast.*;
import org.clafer.instance.*;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeBuilder;
import org.junit.Test;
import static org.clafer.ast.Asts.*;
import static org.junit.Assert.*;

public class CyclicEnumerationTest {
    private record Fixture(AstModel model, AstConcreteClafer fan, AstConcreteClafer star,
            AstConcreteClafer likes, ScopeBuilder scope) {}

    private static Fixture fixture() {
        var model = newModel();
        var person = model.addAbstract("Person");
        var celebrity = model.addAbstract("Celebrity").extending(person);
        var likes = person.addChild("likes").refTo(celebrity).withCard(Optional);
        var fan = model.addChild("Fan").extending(person).withCard(2, 2);
        var star = model.addChild("Star").extending(celebrity).withCard(2, 2);
        return new Fixture(model, fan, star, likes, Scope.defaultScope(2)
                .setScope(person, 4).setScope(celebrity, 2).setScope(likes, 4));
    }

    private static String key(InstanceModel instance, Fixture f) {
        InstanceClafer[] people = new InstanceClafer[4];
        System.arraycopy(instance.getTopClafers(f.fan), 0, people, 0, 2);
        System.arraycopy(instance.getTopClafers(f.star), 0, people, 2, 2);
        int[] targets = Arrays.stream(people).mapToInt(p -> p.getChildren().length == 0 ? -1
                : 2 + ((InstanceClafer) p.getChildren()[0].getRef()).getId()).toArray();
        return OptionalCyclicSymmetryTest.canonical(targets, 2, -1);
    }

    @Test(timeout = 30000)
    public void equivalentOptimaAndConstantObjectivesAreUnique() {
        for (boolean variable : new boolean[]{false, true}) {
            var f = fixture();
            var objectives = new Objective[]{Objective.maximize(variable ? card(global(f.likes)) : constant(0))};
            ClaferOptimizer solver = ClaferCompiler.compile(f.model, f.scope, objectives);
            Set<String> actual = new HashSet<>();
            int count = 0;
            while (solver.find()) {
                assertEquals(variable ? 4 : 0, solver.optimalValues()[0]);
                assertTrue("Every equivalent optimum is a new graph", actual.add(key(solver.instance(), f)));
                assertEquals(++count, solver.instanceCount());
            }
            Set<String> expected = new HashSet<>(OptionalCyclicSymmetryTest.oracle(2, false, false));
            if (variable) expected.removeIf(k -> k.substring(0, k.indexOf(':')).contains("-1"));
            assertEquals(expected, actual);
            assertFalse(solver.find());
            assertThrows(IllegalStateException.class, solver::instance);
        }
    }

    @Test(timeout = 30000)
    public void multipleParetoPointsAndPartiallyKnownScoresRemainComplete() {
        var f = fixture();
        var size = card(global(f.likes));
        var solver = ClaferCompiler.compile(f.model, f.scope,
                Objective.maximize(size), Objective.minimize(size), Objective.maximize(constant(7)));
        Set<String> actual = new HashSet<>();
        while (solver.find()) {
            int[] scores = solver.optimalValues();
            assertEquals(scores[0], scores[1]);
            assertEquals(7, scores[2]);
            assertTrue(actual.add(key(solver.instance(), f)));
            assertEquals(actual.size(), solver.instanceCount());
        }
        assertEquals(OptionalCyclicSymmetryTest.oracle(2, false, false), actual);
    }

    @Test(timeout = 30000)
    public void basicEnumerationAndRandomSamplingRemainRaw() {
        var f = fixture();
        var basic = ClaferCompiler.compile(f.model, f.scope, ClaferOption.Basic);
        int count = 0;
        while (basic.find()) count++;
        assertTrue(count > 30);
        assertEquals(count, basic.getInternalSolver().getSolutionCount());
        var random = ClaferCompiler.compile(f.model, f.scope,
                ClaferOption.Default.setStrategy(ClaferSearchStrategy.Random));
        for (int i = 0; i < 60; i++) assertTrue(random.find());
        assertEquals(60, random.instanceCount());
    }

    @Test(timeout = 30000)
    public void concreteDeclarationIdentityAndPrimitiveValuesArePreserved() {
        var f = fixture();
        var left = f.model.addChild("sameName").withCard(Mandatory).refTo(IntType);
        var right = f.model.addChild("sameName").withCard(Mandatory).refTo(IntType);
        var solver = ClaferCompiler.compile(f.model, f.scope.intLow(0).intHigh(1));
        Set<String> actual = new HashSet<>();
        while (solver.find()) {
            var instance = solver.instance();
            assertTrue(actual.add(key(instance, f) + ":" + instance.getTopClafer(left).getRef()
                    + ":" + instance.getTopClafer(right).getRef()));
        }
        assertEquals(30 * 4, actual.size());
    }

    @Test(timeout = 30000)
    public void objectConstantsPinIdentitiesEvenWhenFoldedAway() {
        for (boolean objective : new boolean[]{false, true}) {
            var f = fixture();
            ClaferSearch solver;
            if (objective) {
                solver = ClaferCompiler.compile(f.model, f.scope,
                        Objective.maximize(card(constant(f.star, 0))));
            } else {
                f.model.addConstraint(equal(card(constant(f.star, 0)), constant(1)));
                solver = ClaferCompiler.compile(f.model, f.scope);
            }
            int count = 0;
            while (solver.find()) count++;
            // These explicitly named atoms may not be renamed to collapse the
            // otherwise-isomorphic final pair in the original reproducer.
            assertEquals(31, count);
        }
    }

    @Test(timeout = 30000)
    public void cancellationDuringOptimalComparisonKeepsCandidateAndAllScores() {
        for (boolean bulk : new boolean[]{false, true}) {
          for (boolean fixedScore : new boolean[]{false, true}) {
            var f = fixture();
            var maximizeLikes = Objective.maximize(card(global(f.likes)));
            var objectives = fixedScore
                    ? new Objective[]{Objective.maximize(constant(7)), maximizeLikes}
                    : new Objective[]{maximizeLikes};
            var solver = ClaferCompiler.compile(f.model, f.scope, objectives);
            // Allow optimization to finish, then interrupt the new comparison
            // phase deterministically instead of relying on wall-clock races.
            solver.getInternalSolver().addStopCriterion(() -> Arrays.stream(Thread.currentThread().getStackTrace())
                    .anyMatch(frame -> frame.getClassName().equals(ReferenceInstanceFilter.class.getName())));
            var best = assertThrows(ReachedLimitBestKnownException.class, () -> {
                if (bulk) solver.allInstances(); else solver.find();
            });
            assertTrue(best.find());
            assertArrayEquals(fixedScore ? new int[]{7, 4} : new int[]{4}, best.optimalValues());
            assertFalse(key(best.instance(), f).substring(0, key(best.instance(), f).indexOf(':')).contains("-1"));
            assertFalse(best.find());
            assertEquals(0, solver.instanceCount());
            assertFalse(solver.find());
            assertThrows(IllegalStateException.class, solver::instance);
          }
        }
    }

    @Test(timeout = 30000)
    public void cancellationDuringComparisonDoesNotPublishAnInstance() {
        var f = fixture();
        var solver = ClaferCompiler.compile(f.model, f.scope);
        AtomicInteger calls = new AtomicInteger();
        ReferenceInstanceFilter filter = ReferenceInstanceFilter.create(solver.getSolutionMap(), ClaferOption.Default,
                solver.getInternalSolver());
        assertTrue(solver.find());
        InstanceModel instance = solver.instance();
        var stop = new org.chocosolver.util.criteria.Criterion() {
            @Override public boolean isMet() { return calls.incrementAndGet() > 5; }
        };
        solver.getInternalSolver().addStopCriterion(stop);
        assertThrows(ReachedLimitException.class, () -> filter.add(instance));
        solver.getInternalSolver().removeStopCriterion(stop);
        assertTrue("Interrupted comparison must not cache an incomplete graph", filter.add(instance));
        assertFalse(filter.add(instance));
        solver.getInternalSolver().addStopCriterion(() -> true);
        assertThrows(ReachedLimitException.class, solver::find);
        assertEquals(1, solver.instanceCount());
        assertFalse(solver.find());
        assertThrows(IllegalStateException.class, solver::instance);
    }
}
