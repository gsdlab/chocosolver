package org.clafer.alloy.solve;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.List;
import java.util.function.UnaryOperator;
import org.clafer.frontend.ExplicitPrinter;
import org.clafer.frontend.Ir;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Current navigation is relational image; captured heads keep their identities, while
 * inherited references use the nearest declared owner. Semantic contract:
 * https://github.com/gsdlab/clafer-semantics/blob/eb574e0285acff177ce0e30e5ec17bf24f3ded45/docs/behavioral-formulas.md#captured-values-and-current-navigation
 * https://github.com/gsdlab/clafer-semantics/blob/eb574e0285acff177ce0e30e5ec17bf24f3ded45/docs/spec.md#behavioral-inherited-reference-observation
 * These solver regressions check the Java implementation, not a formal refinement proof.
 */
public class AlloyUnionNavigationTest {
    private void satisfiable(String source, boolean expected) throws Exception {
        var input = ToIr.toIr(source);
        assertTrue(input.messages().toString(), input.messages().isEmpty());
        satisfiable(input, expected);
    }

    private void satisfiable(ToIr.Result input, boolean expected) throws Exception {
        var backend = new AlloyBackend(() -> input, "union-navigation.cfr", new AlloyBackend.Options(4, true, false));
        var quiet = new Repl.Io(null, new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try {
            backend.prepare();
            assertEquals(ExplicitPrinter.print(input.model()), expected, backend.next(quiet) != null);
        } finally {
            backend.quit();
        }
    }

    // Build explicit object-valued let/conditional IR from a resolved union. The surface
    // resolver currently prefers implicit integer coercion for these ambiguous forms.
    private ToIr.Result domainVariant(String source, UnaryOperator<Ir.Quantified> variant) {
        var input = ToIr.toIr(source);
        assertTrue(input.messages().toString(), input.messages().isEmpty());
        var m = input.model();
        var elements = m.elements().stream().map(e -> e instanceof Ir.Constraint c
                ? new Ir.Constraint(c.span(), variant.apply((Ir.Quantified) c.exp()), c.origin()) : e).toList();
        return new ToIr.Result(new Ir.Model(m.span(), m.options(), elements, m.objectives(), m.assertions()),
                input.diagnostics(), input.errors(), input.scopes(), input.files(), input.names(), input.warnings());
    }

    @Test public void rejectsZeroInEitherUnionReference() throws Exception {
        for (String domain : new String[]{"a ++ b", "b ++ a"}) {
            satisfiable("a -> integer = 1\nb -> integer = 0\n[all x : (" + domain + ") | x.dref != 0]\n", false);
        }
    }

    @Test public void retainsEqualReferencesOfBothUnionMembers() throws Exception {
        satisfiable("a -> integer = 1\nb -> integer = 1\n[all x : (a ++ b) | x.dref = 1]\n", true);
    }

    @Test public void findsReferenceWitnessInEitherUnionMember() throws Exception {
        for (String domain : new String[]{"a ++ b", "b ++ a"}) {
            satisfiable("a -> integer = 1\nb -> integer = 0\n[some x : (" + domain + ") | x.dref = 0]\n", true);
        }
    }

    @Test public void retainsParentsOfBothUnionMembers() throws Exception {
        satisfiable("abstract P\n  abstract C\nA : P\n  a : C\nB : P\n  b : C\n"
                + "[all x : (a ++ b) | some x.parent]\n", true);
    }

    @Test public void dereferencesBothUnionParents() throws Exception {
        satisfiable("abstract P -> integer\n  abstract C\nA : P = 1\n  a : C\nB : P = 2\n  b : C\n"
                + "[all x : (a ++ b) | x.parent.dref != 2]\n", false);
    }

    @Test public void abstractChildrenRetainActualParentReferenceTypes() throws Exception {
        satisfiable(domainVariant("abstract P\n  abstract C\nA : P -> integer = 1\n  a : C\n"
                + "B : P -> integer = 2\n  b : C\n[all x : C | some x.parent]\n", q -> {
                    var parent = ((Ir.QuantifiedSet) q.body()).set();
                    var comparison = new Ir.Binary(q.span(), Ir.BinaryOp.NE,
                            List.of(new Ir.Dref(q.span(), parent), new Ir.IntLit(q.span(), 2)));
                    return new Ir.Quantified(q.span(), q.quantifier(), q.decls(), comparison);
                }), false);
    }

    @Test public void inheritedReferencesShareTheirNearestOwner() throws Exception {
        satisfiable("abstract R -> integer\na : R = 1\nb : R = 0\n"
                + "[some x : (a ++ b) | x.dref = 0]\n", true);
        satisfiable("abstract R -> integer\na : R = 1\nb : R = 0\n"
                + "[all x : (a ++ b) | x.dref != 0]\n", false);
        satisfiable("abstract R -> integer\na : R -> integer = 1\nb : R = 0\n"
                + "[some x : (a ++ b) | x.dref = 0]\n", true);
        satisfiable("abstract R -> integer\na : R -> integer = 1\nb : R = 0\n"
                + "[all x : (a ++ b) | x.dref != 0]\n", false);
    }

    @Test public void optionalEmptyFirstBranchDoesNotHideTheOtherReference() throws Exception {
        satisfiable("a -> integer ?\nb -> integer = 0\n[no a]\n"
                + "[some x : (a ++ b) | x.dref = 0]\n", true);
    }

    @Test public void letBoundUnionsRetainEveryReference() throws Exception {
        satisfiable(domainVariant("a -> integer = 1\nb -> integer = 0\n"
                + "[some x : (a ++ b) | x.dref = 0]\n", q -> {
                    var d = q.decls().getFirst();
                    var local = new Ir.NameExp(q.span(), "xs");
                    var captured = new Ir.Call(q.span(), "let", List.of(local, d.set(), local));
                    return new Ir.Quantified(q.span(), q.quantifier(),
                            List.of(new Ir.Decl(d.span(), d.disjoint(), d.locals(), captured)), q.body());
                }), true);
    }

    @Test public void capturedReferenceImageIsBoundedBySourcesNotOwners() throws Exception {
        satisfiable("a -> integer 2\nb -> integer 2\n[a.dref = 1 ++ 2]\n[b.dref = 3 ++ 4]\n"
                + "[let vals = (a ++ b).dref in #vals = 4]\n", true);
        satisfiable("a -> integer = 1\nb -> integer = 1\n"
                + "[let vals = (a ++ b).dref in #vals = 1]\n", true);
    }

    @Test public void conditionalReceiversRetainBothBranchTypes() throws Exception {
        for (String guard : new String[]{"some a", "no a"}) {
            int expected = guard.equals("some a") ? 1 : 2;
            satisfiable(domainVariant("a -> integer = 1\nb -> integer = 2\n"
                    + "[all x : (a ++ b) | x.dref = " + expected + "]\n", q -> {
                        var d = q.decls().getFirst();
                        var alternatives = ((Ir.Binary) d.set()).operands();
                        var condition = new Ir.QuantifiedSet(q.span(), guard.equals("some a")
                                ? Ir.Quantifier.SOME : Ir.Quantifier.NO, alternatives.getFirst());
                        var choice = new Ir.IfThenElse(q.span(), condition, alternatives.get(0), alternatives.get(1));
                        return new Ir.Quantified(q.span(), q.quantifier(),
                                List.of(new Ir.Decl(d.span(), d.disjoint(), d.locals(), choice)), q.body());
                    }), true);
        }
    }

    @Test public void chainedObjectReferencesRetainBothTargetTypes() throws Exception {
        satisfiable("A -> integer = 1\nB -> integer = 0\na -> A = A\nb -> B = B\n"
                + "[all x : (a ++ b) | x.dref.dref != 0]\n", false);
        satisfiable("A -> integer = 1\nB -> integer = 0\na -> A = A\nb -> B = B\n"
                + "[some x : (a ++ b) | x.dref.dref = 0]\n", true);
    }

    @Test public void capturedUnionNavigatesCurrentReferences() throws Exception {
        satisfiable("//# OPTIONS --tl=2\na -> integer\nb -> integer\n"
                + "[initially (a = 1 && b = 0 && X (a = 0 && b = 1))]\n"
                + "[initially (all x : (a ++ b) | X (x.dref = 0))]\n", false);
        satisfiable("//# OPTIONS --tl=2\na -> integer\nb -> integer\n"
                + "[initially (a = 1 && b = 0 && X (a = 0 && b = 1))]\n"
                + "[initially (some x : (a ++ b) | X (x.dref = 1))]\n", true);
    }
}
