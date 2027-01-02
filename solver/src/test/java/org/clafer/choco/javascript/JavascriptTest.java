package org.clafer.choco.javascript;

import java.io.IOException;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.Asts;
import org.clafer.ast.Card;
import org.clafer.javascript.Javascript;
import org.clafer.javascript.JavascriptFile;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;
import org.clafer.compiler.ClaferCompiler;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 *
 * @author jimmy
 */
public class JavascriptTest {

    @Test
    public void filteredAggregatesPreserveMultiplicityAndNeutralValues() throws IOException {
        JavascriptFile file = Javascript.readModel("""
                defaultScope(3);
                intRange(-10, 20);
                var A = Clafer('A').withCard(3, 3).refTo(Int);
                A.addConstraint(equal(joinRef($this()), constant(2)));
                var sumLocal = local('x');
                Constraint(equal(filteredSum(sumLocal, global(A), some(sumLocal), joinRef(sumLocal)), constant(6)));
                var productLocal = local('x');
                Constraint(equal(filteredProduct(productLocal, global(A), some(productLocal), joinRef(productLocal)), constant(8)));
                var emptySumLocal = local('x');
                Constraint(equal(filteredSum(emptySumLocal, global(A), none(emptySumLocal), joinRef(emptySumLocal)), constant(0)));
                var emptyProductLocal = local('x');
                Constraint(equal(filteredProduct(emptyProductLocal, global(A), none(emptyProductLocal), joinRef(emptyProductLocal)), constant(1)));
                """);
        assertTrue(ClaferCompiler.compile(file.getModel(), file.getScope()).find());
    }

    @Test
    public void filteredAggregatesUseDistinctLocalsAcrossDomains() throws IOException {
        JavascriptFile file = Javascript.readModel("""
                defaultScope(3);
                intRange(-10, 30);
                var A = Clafer('A').withCard(2, 2).refTo(Int);
                A.addConstraint(equal(joinRef($this()), constant(2)));
                var B = Clafer('B').withCard(3, 3).refTo(Int);
                B.addConstraint(equal(joinRef($this()), constant(5)));
                var C = Clafer('C').withCard(3, 3);
                var n = C.addChild('n').withCard(1, 1).refTo(Int);
                C.addConstraint(equal(joinRef(join($this(), n)), constant(5)));
                // The same printed name is fine; each binding needs its own object.
                var a = local('x');
                Constraint(equal(filteredSum(a, global(A), some(a), joinRef(a)), constant(4)));
                var b = local('x');
                Constraint(equal(filteredSum(b, global(B), some(b), joinRef(b)), constant(15)));
                var c = local('x');
                Constraint(equal(filteredSum(c, global(C), some(c), joinRef(join(c, n))), constant(15)));
                """);
        assertTrue(ClaferCompiler.compile(file.getModel(), file.getScope()).find());
    }

    @Test
    public void testReadModel() throws IOException {
        JavascriptFile triple = Javascript.readModel(
                "scope({A:3, B:2, C:1})\n"
                + "defaultScope(2)\n"
                + "intRange(-10, 20);\n"
                + "stringLength(3);\n"
                + "charRange('a', 'z');\n"
                + "A = Clafer('A').withCard(1,1).refTo(Int)\n"
                + "B = Abstract('B')\n"
                + "C = B.addChild('C').extending(B).withGroupCard(0, 1)\n"
                + "min(global(A));");
        AstModel model = triple.getModel();
        Scope scope = triple.getScope();

        assertEquals(1, model.getChildren().size());
        // The first is the implicit "clafer" Clafer
        assertEquals(2, model.getAbstracts().size());

        AstConcreteClafer a = model.getChildren().get(0);
        assertEquals("A", a.getName());
        assertEquals(new Card(1, 1), a.getCard());
        assertEquals(Asts.IntType, a.getRef().getTargetType());
        assertFalse(a.getRef().isUnique());

        AstAbstractClafer b = model.getAbstracts().get(1);
        assertEquals("B", b.getName());
        assertEquals(1, b.getChildren().size());

        AstConcreteClafer c = b.getChildren().get(0);
        assertEquals("C", c.getName());
        assertEquals(b, c.getSuperClafer());
        assertEquals(new Card(0, 1), c.getGroupCard());

        assertEquals(3, scope.getScope(a));
        assertEquals(2, scope.getScope(b));
        assertEquals(1, scope.getScope(c));
        assertEquals(2, scope.getDefaultScope());
        assertEquals(-10, scope.getIntLow());
        assertEquals(20, scope.getIntHigh());
        assertEquals(3, scope.getStringLength());
        assertEquals('a', scope.getCharLow());
        assertEquals('z', scope.getCharHigh());

        Objective[] objectives = triple.getObjectives();
        assertEquals(1, objectives.length);
        assertFalse(objectives[0].isMaximize());
        assertTrue(objectives[0].isMinimize());
        assertEquals(Asts.global(a), objectives[0].getExpr());
    }
}
