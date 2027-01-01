package org.clafer.ast;

import java.util.ArrayList;
import java.util.List;
import org.clafer.assertion.Assertion;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.clafer.ast.Asts.*;
import static org.junit.Assert.*;

public class AstPrinterBindingTest {
    @Test public void quantifiedLocalCannotCaptureAGlobalWithTheSameName() {
        var model = newModel();
        var a = model.addChild("a").withCard(1, 1).refTo(IntType);
        var ys = model.addChild("ys").withCard(1, 1).refTo(IntType);
        var local = local("a");
        var formula = all(decl(local, global(ys)), equal(joinRef(global(a)), joinRef(local)));
        model.addConstraint(equal(joinRef(global(ys)), constant(2)));
        model.addConstraint(formula);
        String printed = roundTrip(model, Scope.defaultScope(1).intLow(1).intHigh(2).toScope(), 1);
        assertTrue(printed, printed.contains("all a_1 : ys | a.dref = a_1.dref"));
        assertEquals("a", local.getName());
        assertSame(local, ((AstQuantify) formula).decls()[0].getLocals()[0]);
        String asserted = AstPrinter.print(model, new Objective[0], new Assertion[]{new Assertion(formula)});
        assertTrue(asserted, asserted.contains("assert [all a_1 : ys | a.dref = a_1.dref]"));
    }

    @Test public void nestedLocalsWithTheSameNameKeepTheirSeparateIdentities() {
        var model = newModel();
        var a = model.addChild("A").withCard(2, 2);
        var outer = local("x");
        var inner = local("x");
        model.addConstraint(all(decl(outer, global(a)), some(decl(inner, global(a)), not(equal(outer, inner)))));
        String printed = roundTrip(model, Scope.defaultScope(2).toScope(), 1);
        assertTrue(printed, printed.contains("all x : A | some x_1 : A | !(x = x_1)"));
        assertEquals("x", outer.getName());
        assertEquals("x", inner.getName());
    }

    @Test public void freshNamesAvoidGlobalsAndLocalsEncounteredLater() {
        var model = newModel();
        var a = model.addChild("a");
        var a1 = model.addChild("a_1");
        var first = local("a");
        var later = local("a_2");
        var expression = all(decl(first, global(a)), all(decl(later, global(a1)), equal(first, later)));
        String printed = AstPrinter.print(expression);
        assertEquals("all a_3 : a | all a_2 : a_1 | a_3 = a_2", printed);
        assertEquals(printed, AstPrinter.print(expression));
        // A free local belongs to the caller's environment and keeps its name.
        var free = local("a");
        assertEquals("all a_2 : a_1 | a_2 = a",
                AstPrinter.print(all(decl(first, global(a1)), equal(first, free))));
    }

    @Test public void separateQuantifiersCanReuseTheSameAstLocalWithoutChangingTheirRoundTrip() {
        var model = newModel();
        var a = model.addChild("A").withCard(2, 2);
        var x = local("x");
        model.addConstraint(and(all(decl(x, global(a)), equal(card(x), constant(1))),
                some(decl(x, global(a)), equal(card(x), constant(1)))));
        roundTrip(model, Scope.defaultScope(2).toScope(), 1);
    }

    @Test public void declarationDomainsUseEarlierBindingsBeforeIntroducingNewLocals() {
        var model = newModel();
        var a = model.addChild("A").withCard(2, 2);
        var first = local("A");
        var second = local("A");
        model.addConstraint(all(new AstDecl[]{decl(first, global(a)), decl(second, first)}, equal(first, second)));
        // Choco-solver does not solve dependent declaration domains; check their
        // printable representation and binding identity without invoking it.
        String printed = AstPrinter.print(model);
        assertTrue(printed, printed.contains("all A_1 : A, A_2 : A_1 | A_1 = A_2"));
        var parsed = ToAst.parse(printed);
        assertEquals(printed, List.of(), parsed.diagnostics());
        assertEquals(printed, AstPrinter.print(parsed.model()));
        var quantified = (AstQuantify) parsed.model().getConstraints().stream()
                .map(AstConstraint::getExpr).filter(AstQuantify.class::isInstance).findFirst().orElseThrow();
        assertSame(quantified.decls()[0].getLocals()[0], quantified.decls()[1].getBody());
    }

    private static String roundTrip(AstModel model, Scope scope, int expectedCount) {
        String printed = AstPrinter.print(model, new Objective[0], new Assertion[0]);
        var parsed = ToAst.parse(printed);
        assertEquals(printed, List.of(), parsed.diagnostics());
        assertEquals(printed, AstPrinter.print(parsed.model(), parsed.objectives(), parsed.assertions()));
        var parsedScope = ScopeFile.parse(ScopeFile.print(model, scope), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), parsed.model());
        var expected = solutions(model, scope);
        assertEquals(expected.toString(), expectedCount, expected.size());
        assertEquals(expected, solutions(parsed.model(), parsedScope));
        return printed;
    }

    private static List<String> solutions(AstModel model, Scope scope) {
        var solver = ClaferCompiler.compile(model, scope);
        List<String> values = new ArrayList<>();
        while (solver.find()) {
            assertTrue("Unexpected unbounded enumeration", values.size() < 100);
            values.add(solver.instance().toString());
        }
        return values;
    }
}
