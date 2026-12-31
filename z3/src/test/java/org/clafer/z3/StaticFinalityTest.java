package org.clafer.z3;

import com.microsoft.z3.Context;
import java.util.List;
import java.util.Map;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class StaticFinalityTest {
    private static ToIr.Result input(String source) {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return input;
    }

    @Test public void staticPresenceAndReferencesNeedNoHistoryOrTesterLatches() {
        var input = input("""
                final feature ?
                final system
                  final choice -> integer ?
                abstract finalref Ref -> integer
                final link : Ref
                """);
        var lowering = new GuardedLowering();
        var core = lowering.lower(input, true);
        assertEquals(1, TemporalFormula.pastDepth(core, lowering));
        try (var ctx = new Context()) {
            var tester = new TemporalTester(ctx, input, core, lowering, new NumericEncoding(ctx, 1),
                    Z3Options.DEFAULT, 2, true, null, null);
            assertEquals(0, new StaticFinality(tester.frames.getFirst()).pastDepth(core, lowering));
            assertTrue(tester.allLatches().toString(), tester.allLatches().isEmpty());
            assertTrue(tester.stepClauses().toString(), tester.stepClauses().isEmpty());
            assertFalse(tester.usesCapturedPrevious());
        }
    }

    @Test public void userPastOperatorsAndDynamicFinalChildrenKeepHistory() {
        for (String source : List.of("final feature ?\n[ previous (previous (some feature)) ]\n",
                "final feature ?\nassert [ previous (previous (some feature)) ]\n",
                "container ?\n  final child ?\n")) {
            var input = input(source);
            var lowering = new GuardedLowering();
            var core = lowering.lower(input, true);
            try (var ctx = new Context()) {
                var tester = new TemporalTester(ctx, input, core, lowering, new NumericEncoding(ctx, 1),
                        Z3Options.DEFAULT, 2, true, null, null);
                assertEquals(source, source.contains("previous") ? 2 : 1,
                        new StaticFinality(tester.frames.getFirst()).pastDepth(core, lowering));
                if (!source.contains("assert")) assertFalse(source, tester.allLatches().isEmpty());
            }
        }
    }

    @Test public void abstractConstraintsRetainOnlyDynamicContexts() {
        var input = input("abstract finalref Ref -> integer\nfinal fixed : Ref\nchanging : Ref ?\n");
        var lowering = new GuardedLowering();
        var core = lowering.lower(input, true);
        try (var ctx = new Context()) {
            var tester = new TemporalTester(ctx, input, core, lowering, new NumericEncoding(ctx, 1),
                    Z3Options.DEFAULT, 2, true, null, null);
            var first = tester.frames.getFirst();
            var declaration = first.declarations.get("Ref");
            var finality = new StaticFinality(first);
            for (var element : declaration.elements()) if (element instanceof Ir.Constraint c) {
                var contexts = finality.contexts(c, "Ref");
                assertEquals(1, contexts.size());
                assertEquals("changing", contexts.getFirst().declaration().name().text());
            }
            assertFalse(tester.allLatches().isEmpty());
        }
    }

    @Test public void finaltargetIsNeverDischarged() {
        var input = input("target ?\nfinaltarget link -> target ?\n");
        var lowering = new GuardedLowering();
        var core = lowering.lower(input, true);
        try (var ctx = new Context()) {
            var tester = new TemporalTester(ctx, input, core, lowering, new NumericEncoding(ctx, 1),
                    Z3Options.DEFAULT, 2, true, null, null);
            var first = tester.frames.getFirst();
            var finality = new StaticFinality(first);
            int targets = 0;
            for (var element : first.declarations.get("link").elements()) if (element instanceof Ir.Constraint c
                    && c.origin().map(o -> o.construct().equals("finaltarget")).orElse(false)) {
                targets++;
                assertFalse(finality.contexts(c, "link").isEmpty());
            }
            assertTrue(targets > 0);
            assertFalse(tester.allLatches().isEmpty());
        }
    }

    @Test public void staticFeaturesStillSupportUnboundedLivenessProofs() throws Exception {
        try (var backend = new Z3Backend(input("final feature ?\nassert [ some feature => F (some feature) ]\n"),
                new Z3Options(Map.of(), null, null, 15000, 0, 10000, true, false, 256, 2))) {
            var result = backend.checkAssertionsByKInduction(3).getFirst();
            assertEquals(result.toString(), Z3Backend.InductionStatus.PROVED, result.status());
            assertTrue(result.traceEstablished());
        }
    }
}
