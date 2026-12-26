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
