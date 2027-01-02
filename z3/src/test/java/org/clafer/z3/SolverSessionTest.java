package org.clafer.z3;

import com.microsoft.z3.BoolExpr;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;
import org.clafer.frontend.SourceSpan;
import org.junit.Test;
import static org.junit.Assert.*;

public class SolverSessionTest {
    private static void track(SolverSession session, BoolExpr condition, String description) {
        session.track(condition, SourceSpan.at(1, 1), Optional.empty(), description);
    }

    @Test public void definednessFollowsMandatoryChildrenToFixedPoint() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var root = ctx.mkBoolConst("root");
            var child = ctx.mkBoolConst("child");
            var sibling = ctx.mkBoolConst("sibling");
            var leaf = ctx.mkBoolConst("leaf");
            var otherLeaf = ctx.mkBoolConst("otherLeaf");
            // Reverse dependency order and mix definitions with tracked conjunctions.
            session.define(ctx.mkImplies(ctx.mkAnd(child, sibling), ctx.mkAnd(leaf, otherLeaf)));
            track(session, ctx.mkAnd(ctx.mkImplies(root, child), ctx.mkImplies(root, sibling)),
                    "mandatory children");
            session.define(root);
            track(session, ctx.mkAnd(leaf, otherLeaf), "definedness of constraint");
            assertFalse(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessUsesScopedImplicationAssumptions() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var parent = ctx.mkBoolConst("parent");
            var child = ctx.mkBoolConst("child");
            var gate = ctx.mkBoolConst("gate");
            var leaf = ctx.mkBoolConst("leaf");
            track(session, ctx.mkImplies(ctx.mkAnd(child, gate), leaf), "mandatory leaf");
            track(session, ctx.mkImplies(parent, child), "mandatory child");
            track(session, ctx.mkAnd(ctx.mkImplies(ctx.mkAnd(parent, gate), leaf),
                    ctx.mkImplies(parent, ctx.mkImplies(gate, leaf))), "definedness of constraint");
            assertFalse(session.hasNonTrivialDefinedness());
            // Local assumptions must not make the leaf unconditionally present.
            track(session, leaf, "definedness of constraint outside parent");
            assertTrue(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessAssumptionsDoNotLeakAcrossConjuncts() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var parent = ctx.mkBoolConst("parent");
            var child = ctx.mkBoolConst("child");
            track(session, ctx.mkImplies(parent, child), "mandatory child");
            track(session, ctx.mkAnd(ctx.mkImplies(parent, child), child), "definedness of constraint");
            assertTrue(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessDoesNotSeedItsOwnProofOrUnseededCycles() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var a = ctx.mkBoolConst("a");
            var b = ctx.mkBoolConst("b");
            track(session, ctx.mkImplies(a, b), "child presence");
            track(session, ctx.mkImplies(b, a), "parent presence");
            track(session, a, "definedness of constraint one");
            track(session, b, "definedness of constraint two");
            assertTrue(session.hasNonTrivialDefinedness());
            track(session, a, "mandatory root");
            assertFalse(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessRequiresAllAntecedentAtoms() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var a = ctx.mkBoolConst("a");
            var b = ctx.mkBoolConst("b");
            var child = ctx.mkBoolConst("child");
            track(session, a, "mandatory root");
            track(session, ctx.mkImplies(ctx.mkAnd(a, b), child), "guarded child");
            track(session, child, "definedness of constraint");
            assertTrue(session.hasNonTrivialDefinedness());
            session.define(b);
            assertFalse(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessDoesNotInferIndividualDisjuncts() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var a = ctx.mkBoolConst("a");
            var b = ctx.mkBoolConst("b");
            var child = ctx.mkBoolConst("child");
            session.define(ctx.mkOr(a, b));
            track(session, ctx.mkImplies(a, child), "guarded child");
            track(session, ctx.mkImplies(ctx.mkOr(a, b), child), "definedness of constraint");
            assertTrue(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessIgnoresSearchRestrictionsAndEnumerationBlockers() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var a = ctx.mkBoolConst("a");
            var b = ctx.mkBoolConst("b");
            session.track(ctx.mkImplies(a, b), b, SourceSpan.at(1, 1), Optional.empty(), "constraint");
            session.enumeration.add(a);
            track(session, b, "definedness of constraint");
            assertTrue(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessPrecheckScalesLinearlyAcrossManyGuardedOptionalClafers() {
        int count = 800;
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            for (int i = 0; i < count; i++) {
                var p = ctx.mkBoolConst("p!" + i);
                var q = ctx.mkBoolConst("q!" + i);
                var s = ctx.mkBoolConst("s!" + i);
                var x = ctx.mkBoolConst("x!" + i);
                var y = ctx.mkBoolConst("y!" + i);
                session.define(ctx.mkImplies(p, q));
                session.define(ctx.mkImplies(q, ctx.mkAnd(s, y)));
                session.define(ctx.mkImplies(s, x));
                track(session, ctx.mkImplies(p, ctx.mkAnd(q, s, x, y)), "definedness of constraint " + i);
                // Second clause sharing the same guard exercises guard-closure memoization.
                track(session, ctx.mkImplies(p, x), "definedness of constraint extra " + i);
            }
            assertFalse(session.hasNonTrivialDefinedness());
            var stats = session.lastDefinednessStats();
            assertEquals("clauses sharing a guard reuse its closure", count, stats.guardComputations());
            assertTrue("each independent group should require only bounded AST work: " + stats,
                    stats.visitedNodes() > 0 && stats.visitedNodes() <= 20 * count);
        }
    }

    @Test public void definednessRecognizesDistinctNumeralInequalities() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            track(session, ctx.mkNot(ctx.mkEq(ctx.mkInt(2147483648L), ctx.mkInt(0))),
                    "definedness of constraint int divisor");
            track(session, ctx.mkNot(ctx.mkEq(ctx.mkBV(63, 32), ctx.mkBV(0, 32))),
                    "definedness of constraint bv divisor");
            track(session, ctx.mkNot(ctx.mkEq(ctx.mkReal(3, 2), ctx.mkReal(0))),
                    "definedness of constraint real divisor");
            assertFalse(session.hasNonTrivialDefinedness());

            // Equal numerals remain non-trivial (division by zero must still be diagnosed).
            track(session, ctx.mkNot(ctx.mkEq(ctx.mkInt(0), ctx.mkInt(0))),
                    "definedness of constraint zero divisor");
            assertTrue(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessHandlesNestedPremiseImplicationsWithoutLeakingAcrossSiblingGuards() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var a = ctx.mkBoolConst("a");
            var b = ctx.mkBoolConst("b");
            var c = ctx.mkBoolConst("c");
            var d = ctx.mkBoolConst("d");
            track(session, ctx.mkImplies(a, ctx.mkImplies(b, c)), "nested rule");
            // Satisfied under nested guard (=> a (=> b c)) and flat guard (=> (and a b) c).
            track(session, ctx.mkAnd(
                    ctx.mkImplies(a, ctx.mkImplies(b, c)),
                    ctx.mkImplies(ctx.mkAnd(a, b), c)), "definedness of constraint valid");
            assertFalse(session.hasNonTrivialDefinedness());
            // Sibling guard (=> d c) under a must not inherit b's assumption.
            track(session, ctx.mkImplies(a, ctx.mkAnd(ctx.mkImplies(b, c), ctx.mkImplies(d, c))),
                    "definedness of constraint sibling leak");
            assertTrue(session.hasNonTrivialDefinedness());
        }
    }

    @Test public void definednessSkipsLargeUntriggeredImplicationsViaFastPathAndLazyExpansion() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var root = ctx.mkBoolConst("root");
            var guard = ctx.mkBoolConst("active_guard");
            var derived = ctx.mkBoolConst("active_derived");
            track(session, root, "mandatory root");
            track(session, ctx.mkImplies(guard, derived), "active guarded rule");

            // Build 4,000 tracked implications whose guards never become true, each carrying a
            // wide nested consequent tree (mimicking tomography/social-golfer models).
            BoolExpr[] leafAtoms = new BoolExpr[16];
            for (int j = 0; j < leafAtoms.length; j++) leafAtoms[j] = ctx.mkBoolConst("leaf_" + j);
            BoolExpr wideConseq = ctx.mkAnd(leafAtoms);
            for (int d = 0; d < 4; d++) {
                wideConseq = ctx.mkImplies(ctx.mkBoolConst("inner_" + d), ctx.mkAnd(wideConseq, wideConseq));
            }
            for (int i = 0; i < 4000; i++) {
                track(session, ctx.mkImplies(ctx.mkBoolConst("inactive_" + i), wideConseq),
                        "large guarded constraint " + i);
            }

            // 1. Shallow fast path proves unconditional obligations without descending into `=>`.
            track(session, ctx.mkAnd(root, ctx.mkNot(ctx.mkEq(ctx.mkInt(5), ctx.mkInt(0)))),
                    "definedness of constraint shallow");
            assertFalse(session.hasNonTrivialDefinedness());
            assertEquals("the shallow fast path must not build a Horn closure", 0,
                    session.lastDefinednessStats().visitedNodes());

            // 2. Adding a guarded obligation triggers HornClosure, which defers all 4,000
            // untriggered consequents lazily instead of traversing their nested trees.
            track(session, ctx.mkImplies(guard, derived), "definedness of constraint guarded");
            assertFalse(session.hasNonTrivialDefinedness());
            var stats = session.lastDefinednessStats();
            assertEquals("only the active guard needs a scoped closure", 1, stats.guardComputations());
            assertTrue("inactive rules should visit only their implication and guard: " + stats,
                    stats.visitedNodes() >= 2 * 4000 && stats.visitedNodes() <= 2 * 4000 + 20);
        }
    }

    @Test public void coreConditionsAreLazyAndRetainFoldedTrueClauses() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            var x = ctx.mkBoolConst("x");
            var evaluations = new AtomicInteger();
            session.track(ctx.mkTrue(), ctx.mkTrue(), () -> {
                evaluations.incrementAndGet();
                return ctx.mkNot(x);
            }, SourceSpan.at(1, 1), Optional.empty(), "first constraint");
            assertTrue(session.unsatCore().isEmpty());
            assertEquals("satisfiable models need no fallback encoding", 0, evaluations.get());

            session.track(ctx.mkFalse(), ctx.mkFalse(), () -> x,
                    SourceSpan.at(2, 1), Optional.empty(), "second constraint");
            assertFalse(session.sat(session.base()));
            assertEquals("assertion checks keep the optimized base", 0, evaluations.get());
            assertEquals(List.of("first constraint", "second constraint"), session.unsatCore().stream()
                    .map(Z3Backend.CoreItem::description).sorted().toList());
            assertEquals(1, evaluations.get());
        }
    }

    @Test public void interruptedCoreEncodingIsInconclusiveAndLeavesBaseUsable() {
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var ctx = session.context;
            session.track(ctx.mkFalse(), ctx.mkFalse(), () -> {
                Thread.currentThread().interrupt();
                EncodingBudget.check();
                return ctx.mkFalse();
            }, SourceSpan.at(1, 1), Optional.empty(), "constraint");
            try {
                assertThrows(Z3Backend.Inconclusive.class, session::unsatCore);
            } finally {
                Thread.interrupted();
            }
            assertFalse("failed core extraction leaves base usable", session.sat(session.base()));
        }
    }
}
