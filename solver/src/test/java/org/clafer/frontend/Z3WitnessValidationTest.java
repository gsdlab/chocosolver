package org.clafer.frontend;

import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

/** The independent checker must reject corrupted values and containment, not merely find some model. */
public class Z3WitnessValidationTest {
    private boolean valid(ToIr.Result input, ClaferModel instance) throws Exception {
        var ast = ToAst.toAst(Z3StaticConformanceTest.pin(input.model(), instance));
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "witness.cfr-scope")
                .applyTo(Scope.builder().toScope(), ast.model());
        return Z3StaticConformanceTest.validWitness(ast.model(), scope);
    }
    @Test public void rejectsWrongPrimitiveValue() throws Exception {
        var input = ToIr.toIr("x -> integer = 5\n");
        var type = (Ir.ClaferDecl) input.model().elements().getFirst();
        String uid = type.name().text();
        assertTrue(valid(input, new ClaferModel(List.of(new Clafer(new Id("x", 0), uid, new IntValue(5), List.of())))));
        assertFalse(valid(input, new ClaferModel(List.of(new Clafer(new Id("x", 0), uid, new IntValue(6), List.of())))));
    }
    @Test public void rejectsWrongParentPartition() throws Exception {
        var input = ToIr.toIr("P 2\n  c\n");
        var p = (Ir.ClaferDecl) input.model().elements().getFirst();
        var c = (Ir.ClaferDecl) p.elements().getFirst();
        Clafer first = new Clafer(new Id("c", 0), c.name().text(), null, List.of());
        Clafer second = new Clafer(new Id("c", 1), c.name().text(), null, List.of());
        assertTrue(valid(input, new ClaferModel(List.of(
                new Clafer(new Id("p", 0), p.name().text(), null, List.of(first)),
                new Clafer(new Id("p", 1), p.name().text(), null, List.of(second))))));
        assertFalse(valid(input, new ClaferModel(List.of(
                new Clafer(new Id("p", 0), p.name().text(), null, List.of(first, second)),
                new Clafer(new Id("p", 1), p.name().text(), null, List.of())))));
    }
    @Test public void rejectsWrongReferenceTarget() throws Exception {
        var input = ToIr.toIr("A 2\n  r -> A\n  [ r = this ]\n");
        var a = (Ir.ClaferDecl) input.model().elements().getFirst();
        var r = (Ir.ClaferDecl) a.elements().getFirst();
        for (boolean correct : List.of(true, false)) {
            Clafer first = new Clafer(new Id("a", 0), a.name().text(), null, List.of(
                    new Clafer(new Id("r", 0), r.name().text(), new AliasValue(new Id("a", correct ? 0 : 1)), List.of())));
            Clafer second = new Clafer(new Id("a", 1), a.name().text(), null, List.of(
                    new Clafer(new Id("r", 1), r.name().text(), new AliasValue(new Id("a", 1)), List.of())));
            assertEquals(correct, valid(input, new ClaferModel(List.of(first, second))));
        }
    }
}
