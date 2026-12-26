package org.clafer.ast.analysis;

import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import static org.clafer.ast.Asts.IntType;
import static org.clafer.ast.Asts.Mandatory;
import static org.clafer.ast.Asts.Optional;
import static org.clafer.ast.Asts.add;
import static org.clafer.ast.Asts.card;
import static org.clafer.ast.Asts.constant;
import static org.clafer.ast.Asts.equal;
import static org.clafer.ast.Asts.global;
import static org.clafer.ast.Asts.in;
import static org.clafer.ast.Asts.join;
import static org.clafer.ast.Asts.joinParent;
import static org.clafer.ast.Asts.joinRef;
import static org.clafer.ast.Asts.newModel;
import static org.clafer.ast.Asts.product;
import static org.clafer.ast.Asts.some;
import static org.clafer.ast.Asts.sum;
import static org.clafer.ast.Asts.union;
import org.clafer.scope.Scope;
import org.clafer.compiler.ClaferCompiler;
import static org.junit.Assert.*;
import org.junit.Test;

/**
 *
 * @author jimmy
 */
public class TypeAnalyzerTest {

    /**
     * <pre>
     * abstract A
     *     a -> int
     * abstract B : A
     *     b -> int
     * C : B
     *     c -> int
     * D : B ?
     *     d -> int
     *
     * [(C ++ B).d.ref = 1]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinTypeException() {
        AstModel model = newModel();

        AstAbstractClafer A = model.addAbstract("A");
        AstConcreteClafer a = A.addChild("a").withCard(Mandatory).refToUnique(IntType);
        AstAbstractClafer B = model.addAbstract("B").extending(A);
        AstConcreteClafer b = B.addChild("b").withCard(Mandatory).refToUnique(IntType);
        AstConcreteClafer C = model.addChild("C").extending(B).withCard(Mandatory);
        AstConcreteClafer c = C.addChild("c").withCard(Mandatory).refToUnique(IntType);
        AstConcreteClafer D = model.addChild("D").extending(B).withCard(Optional);
        AstConcreteClafer d = D.addChild("d").withCard(Mandatory).refToUnique(IntType);
        model.addConstraint(equal(joinRef(join(union(global(C), global(B)), d)), constant(1)));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * abstract A -> int
     * abstract B : A
     * C : B
     * D -> int
     *
     * [(C ++ D).ref = 1]
     * </pre>
     */
    @Test
    public void testUpcastJoinRefOverDisjointOwners() {
        AstModel model = newModel();

        AstAbstractClafer a = model.addAbstract("A").refToUnique(IntType);
        AstAbstractClafer b = model.addAbstract("B").extending(a);
        AstConcreteClafer c = model.addChild("C").extending(b).withCard(Mandatory);
        AstConcreteClafer d = model.addChild("D").refToUnique(IntType).withCard(Mandatory);
        model.addConstraint(equal(joinRef(union(global(c), global(d))), constant(1)));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    @Test
    public void testReferenceImageOmitsNonReferenceAlternativesAndDeduplicatesValues() {
        AstModel model = newModel();
        AstConcreteClafer a = model.addChild("a").refTo(IntType).withCard(Optional);
        AstConcreteClafer b = model.addChild("b").refTo(IntType).withCard(Optional);
        AstConcreteClafer plain = model.addChild("plain").withCard(Mandatory);
        model.addConstraint(equal(card(joinRef(union(union(global(a), global(b)), global(plain)))), constant(1)));
        var solver = ClaferCompiler.compile(model, Scope.defaultScope(1).intLow(1).intHigh(1));
        int count = 0;
        while (solver.find()) assertTrue(++count <= 3);
        assertEquals(3, count);
    }

    @Test
    public void testOverlappingRefinedOwnersRemainAmbiguous() {
        AstModel model = newModel();
        AstAbstractClafer base = model.addAbstract("Base").refTo(IntType);
        AstAbstractClafer refined = model.addAbstract("Refined").extending(base).refTo(IntType);
        model.addChild("a").extending(base).withCard(Mandatory);
        model.addChild("b").extending(refined).withCard(Mandatory);
        model.addConstraint(equal(joinRef(union(global(base), global(refined))), constant(1)));
        TypeException error = assertThrows(TypeException.class,
                () -> Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer()));
        assertTrue(error.getMessage(), error.getMessage().contains("Ambiguous join"));
    }

    /**
     * <pre>
     * abstract A
     * B : A
     * C ?
     * [ C in A ++ B ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testEqualityTypeException() {
        AstModel model = newModel();

        AstAbstractClafer a = model.addAbstract("A");
        AstConcreteClafer b = model.addChild("B").extending(a).withCard(Mandatory);
        AstConcreteClafer c = model.addChild("C").withCard(Optional);
        model.addConstraint(equal(global(c), union(global(a), global(b))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A
     * B -> int
     * [#(A ++ B.ref) = 2]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testUnionWithIntTypeException() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("A").withCard(Mandatory);
        AstConcreteClafer b = model.addChild("B").withCard(Mandatory).refToUnique(IntType);
        model.addConstraint(equal(card(union(global(a), joinRef(b))), constant(2)));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * abstract A
     * B : A
     * C
     * [ C in A ++ B ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testMembershipTypeException() {
        AstModel model = newModel();

        AstAbstractClafer a = model.addAbstract("A");
        AstConcreteClafer b = model.addChild("B").extending(a).withCard(Mandatory);
        AstConcreteClafer c = model.addChild("C").withCard(Mandatory);
        model.addConstraint(in(global(c), union(global(a), global(b))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A
     *     B ?
     * C
     *     D ?
     * [ some C.B ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinNonOwnedChild() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").withCard(Mandatory);
        AstConcreteClafer b = a.addChild("b").withCard(Optional);
        AstConcreteClafer c = model.addChild("c").withCard(Mandatory);
        AstConcreteClafer d = c.addChild("d").withCard(Optional);
        model.addConstraint(some(join(global(c), b)));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> integer
     *     B ?
     * [ some A.ref.B ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinInteger() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = a.addChild("b").withCard(Optional);
        model.addConstraint(some(join(joinRef(a), b)));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A
     * [ some A.parent.parent ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinParentTopClafer() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").withCard(Mandatory);
        model.addConstraint(some(joinParent(joinParent(global(a)))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> integer
     *     B ?
     * [ some A.ref.parent ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinParentInteger() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = a.addChild("b").withCard(Optional);
        model.addConstraint(some(joinParent(joinRef(a))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A
     *     B ?
     *     C ?
     * [ some (B ++ C).parent ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinParentDifferentTypes() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").withCard(Mandatory);
        AstConcreteClafer b = a.addChild("b").withCard(Optional);
        AstConcreteClafer c = a.addChild("c").withCard(Optional);
        model.addConstraint(some(joinParent(union(global(b), global(c)))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A
     * [ some A.ref ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinRefNoRef() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").withCard(Mandatory);
        model.addConstraint(some(joinRef(a)));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> int
     * [ some A.ref.ref ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testJoinRefInteger() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").withCard(Mandatory).refToUnique(IntType);
        model.addConstraint(some(joinRef(joinRef(a))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> int
     * B -> int
     * C -> int
     * [ C.ref = (A ++ B).ref ]
     * </pre>
     */
    @Test
    public void testJoinRefDifferentTypes() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = model.addChild("b").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer c = model.addChild("c").refToUnique(IntType).withCard(Mandatory);
        model.addConstraint(equal(joinRef(c), joinRef(union(global(a), global(b)))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A
     * [ some (sum A) ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testSumNoRef() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").withCard(Mandatory);
        model.addConstraint(some(sum(global(a))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A
     * [ 3 = A ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testCompareNonInteger() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").withCard(Mandatory);
        model.addConstraint(equal(constant(3), global(a)));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> int
     * B
     * [ 3 = A.ref + B ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testArithmNonInteger() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = model.addChild("b").withCard(Mandatory);
        model.addConstraint(equal(constant(3), add(joinRef(a), global(b))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> int
     * B -> A
     * [ A = sum B ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testSumNonInteger() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = model.addChild("b").refToUnique(a).withCard(Mandatory);
        model.addConstraint(equal(global(a), sum(global(b))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> int
     * B -> int
     * C -> int
     * [ C.ref = sum (A ++ B) ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testSumDifferentTypes() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = model.addChild("b").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer c = model.addChild("c").refToUnique(IntType).withCard(Mandatory);
        model.addConstraint(equal(joinRef(c), sum(union(global(a), global(b)))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> int
     * B -> A
     * [ A = product B ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testProductNonInteger() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = model.addChild("b").refToUnique(a).withCard(Mandatory);
        model.addConstraint(equal(global(a), product(global(b))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }

    /**
     * <pre>
     * A -> int
     * B -> int
     * C -> int
     * [ C.ref = product (A ++ B) ]
     * </pre>
     */
    @Test(expected = TypeException.class)
    public void testProductDifferentTypes() {
        AstModel model = newModel();

        AstConcreteClafer a = model.addChild("a").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer b = model.addChild("b").refToUnique(IntType).withCard(Mandatory);
        AstConcreteClafer c = model.addChild("c").refToUnique(IntType).withCard(Mandatory);
        model.addConstraint(equal(joinRef(c), product(union(global(a), global(b)))));

        Analysis.analyze(model, Scope.defaultScope(1), new TypeAnalyzer());
    }
}
