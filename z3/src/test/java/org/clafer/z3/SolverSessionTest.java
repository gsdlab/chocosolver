package org.clafer.z3;

import java.util.List;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;
import org.clafer.frontend.SourceSpan;
import org.junit.Test;
import static org.junit.Assert.*;

public class SolverSessionTest {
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
