package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.frontend.Ir.*;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Formula.raw counting barriers, including T2 cancellation and strict D3 definedness.
 * See clafer-semantics Denotation.lean and NextDistribution.lean, and
 * clafer-compiler-lean Backend/Alloy/Behavioral/Expressions.lean (formulaStep).
 */
public class Z3CountingBarrierTest {
    private Z3Backend backend(String source) throws Exception {
        var input = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, new Z3Options(Map.of(), null, null, 15000, 0, 10000,
                true, false, 256, 2));
    }

    private void check(String source, Z3Backend.AssertionStatus bounded,
            Z3Backend.InductionStatus unbounded) throws Exception {
        try (var b = backend(source)) {
            var result = b.checkAssertions().getFirst();
            assertEquals(source + "\n" + result, bounded, result.status());
            if (bounded == Z3Backend.AssertionStatus.COUNTEREXAMPLE
                    || bounded == Z3Backend.AssertionStatus.UNDEFINED)
                assertTrue(result.witness() instanceof Solution.Trace);
        }
        try (var b = backend(source)) {
            var result = b.checkAssertionsByKInduction(5).getFirst();
            assertEquals(source + "\n" + result, unbounded, result.status());
            if (unbounded == Z3Backend.InductionStatus.COUNTEREXAMPLE
                    || unbounded == Z3Backend.InductionStatus.UNDEFINED)
                assertNotNull(result.witness());
        }
    }

    private String dyingParent(String declarations, String assertion) {
        return declarations + "\nP ?\n  C\n    assert [ " + assertion + " ]\n"
                + "[ initially (some P) ]\n[ G (some P => X (no P)) ]\n";
    }

    @Test public void initiallyUnderOneIsClassicallyNegatedInSafetyMonitor() throws Exception {
        check("D\np ?\nassert [ previous (some root) => (one d : D | !(initially p)) ]\n",
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
    }

    @Test public void negatedNextUnderOneDoesNotCancelAtParentDeath() throws Exception {
        check(dyingParent("D", "one d : D | !(X (some root))"),
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
    }

    @Test public void xorUnderOneCountsClassicalTruth() throws Exception {
        check(dyingParent("D", "one d : D | ((X (some root)) xor (X (some root)))"),
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
    }

    @Test public void loneHasNoSpuriousCounterexampleAtParentDeath() throws Exception {
        check(dyingParent("D 2", "lone d : D | !(X (some root))"),
                Z3Backend.AssertionStatus.HOLDS, Z3Backend.InductionStatus.PROVED);
    }

    @Test public void classicalModeReachesAllBooleanConnectivesAndFutureOperators() throws Exception {
        for (String body : List.of(
                "!(F (no root))", "!(G (some root))",
                "!((some root) U (no root))", "!((some root) W (no root))",
                "(!(X (some root))) && (some root)",
                "(!(X (some root))) || (no root)",
                "(X (some root)) => (no root)",
                "(X (some root)) <=> (no root)",
                "if X (some root) then no root else some root")) {
            check(dyingParent("D", "one d : D | (" + body + ")"),
                    Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
        }
    }

    @Test public void classicalModeSurvivesNestedQuantifiersAndCapturedLets() throws Exception {
        for (String body : List.of(
                "all e : D | !(X (some root))",
                "some e : D | !(X (some root))",
                "no e : D | X (some root)",
                "one e : D | !(X (some root))",
                "let saved = D in !(X (some saved))")) {
            check(dyingParent("D", "one d : D | (" + body + ")"),
                    Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
        }
    }

    @Test public void primitiveCapturesUseClassicalDirectFrameEvaluation() throws Exception {
        check(dyingParent("x -> integer\n[ x = 1 ]", "one old : x.dref | !(X (old = 1))"),
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
        check(dyingParent("D\nx -> integer\n[ x = 1 ]",
                "one d : D | (let old = x.dref in !(X (old = 1)))"),
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
    }

    @Test public void anchorsAndPastOperatorsInsideBarriersRemainClassical() throws Exception {
        check("D\nassert [ one d : D | !(finally (no root)) ]\n",
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
        for (String body : List.of("!(previous (initially (no root)))",
                "!(once (initially (no root)))", "!(historically (initially (some root)))",
                "!((some root) since (initially (no root)))",
                "!((no root) triggered (initially (some root)))")) {
            check("D\nassert [ previous previous (some root) => (one d : D | " + body + ") ]\n",
                    Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
        }
    }

    @Test public void outerNegationAndTemporalCancellationArePreserved() throws Exception {
        for (String assertion : List.of("!(one d : D | !(X (some root)))",
                "X (one d : D | no root)", "!(X (one d : D | no root))",
                "!(X (some root))")) {
            check(dyingParent("D", assertion),
                    Z3Backend.AssertionStatus.HOLDS, Z3Backend.InductionStatus.PROVED);
        }
        check(dyingParent("D 2", "!(lone d : D | !(X (some root)))"),
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
    }

    @Test public void countingBodiesKeepStrictDefinednessAndLifetimeGuards() throws Exception {
        for (String quantifier : List.of("one", "lone")) {
            check("D\nassert [ " + quantifier + " d : D | ((no root) && (1 / 0 = 0)) ]\n"
                            + "[ G (some root) ]\n",
                    Z3Backend.AssertionStatus.UNDEFINED, Z3Backend.InductionStatus.UNDEFINED);
        }
        check(dyingParent("D", "one d : D | !(X (1 / 0 = 0))"),
                Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.InductionStatus.COUNTEREXAMPLE);
    }

    @Test public void sharedSubformulaDoesNotMixSignedAndClassicalCaches() throws Exception {
        var input = ToIr.toIr("P ?\n  C\n");
        var lowering = new GuardedLowering();
        var core = lowering.lower(input, true);
        var span = SourceSpan.at(1, 1);
        Exp root = new QuantifiedSet(span, Ir.Quantifier.SOME, new NameExp(span, "root"));
        Exp body = new Unary(span, UnaryOp.NOT, new Temporal(span, TemporalOp.X, List.of(root)));
        // An empty binding tuple lets the very same body/environment reach both cache modes.
        Exp counted = new Quantified(span, Ir.Quantifier.ONE, List.of(), body);
        for (boolean rawFirst : List.of(false, true)) try (var ctx = new Context()) {
            var numbers = new NumericEncoding(ctx, 2);
            var tester = new TemporalTester(ctx, input, core, lowering, numbers, Z3Options.DEFAULT,
                    1, true, null, null);
            var self = tester.frames.getFirst().slots.stream()
                    .filter(s -> s.declaration().name().text().equals("C")).findFirst().orElseThrow();
            var env = new ExpressionEncoder.Environment(self, Map.of());
            var bounded = new TemporalFormula(ctx, tester.frames, numbers, lowering, 1, 0);
            Exp first = rawFirst ? counted : body, second = rawFirst ? body : counted;
            var firstBounded = bounded.evaluate(first, env, 0, true);
            var secondBounded = bounded.evaluate(second, env, 0, true);
            var firstTester = tester.compileFormula(first, self.id(), Map.of(), true, false);
            var secondTester = tester.compileFormula(second, self.id(), Map.of(), true, false);
            Solver solver = ctx.mkSolver();
            solver.add(tester.all(tester.initClauses()), tester.all(tester.stateClauses()),
                    tester.all(tester.stepClauses()), self.alive(), ctx.mkNot(tester.parentPresent(self.id(), 1)));
            assertEquals(Status.SATISFIABLE, solver.check());
            // Signed !X cancels to true; raw !X is false when X cancels to true.
            BoolExpr expected = ctx.mkAnd(
                    ctx.mkEq(TemporalTester.truthOf(firstBounded), ctx.mkBool(!rawFirst)),
                    ctx.mkEq(TemporalTester.truthOf(secondBounded), ctx.mkBool(rawFirst)),
                    ctx.mkEq(firstTester.truth()[0], ctx.mkBool(!rawFirst)),
                    ctx.mkEq(secondTester.truth()[0], ctx.mkBool(rawFirst)));
            solver.add(ctx.mkNot(expected));
            assertEquals(Status.UNSATISFIABLE, solver.check());
        }
    }

    @Test public void safetyMonitorCacheKeepsRawAnchorBodiesSeparate() throws Exception {
        var input = ToIr.toIr("D\n");
        var lowering = new GuardedLowering();
        var core = lowering.lower(input, true);
        var span = SourceSpan.at(1, 1);
        Exp root = new QuantifiedSet(span, Ir.Quantifier.SOME, new NameExp(span, "root"));
        Exp body = new Unary(span, UnaryOp.NOT, new Anchor(span, true, root));
        Exp counted = new Quantified(span, Ir.Quantifier.ONE, List.of(), body);
        for (boolean rawFirst : List.of(false, true)) try (var ctx = new Context()) {
            var tester = new TemporalTester(ctx, input, core, lowering, new NumericEncoding(ctx, 2),
                    Z3Options.DEFAULT, 1, true, null, null);
            var conjunction = new Binary(span, BinaryOp.AND,
                    rawFirst ? List.of(counted, body) : List.of(body, counted));
            var compiled = new SafetyAssertionCompiler(tester).compile(
                    new Assertion(span, conjunction, Optional.empty()));
            assertNull(compiled.truthUnsupported());
            Solver solver = ctx.mkSolver();
            compiled.truth().assertInto(solver, true);
            solver.add(tester.all(tester.initClauses()), tester.all(tester.stateClauses()),
                    tester.all(tester.stepClauses()));
            assertEquals(Status.SATISFIABLE, solver.check());
            // After birth, signed !(initially root) is vacuous; raw negation is false.
            solver.add(compiled.truth().holds()[1]);
            assertEquals(Status.UNSATISFIABLE, solver.check());
        }
    }
}
