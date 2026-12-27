package org.clafer.ir;

import org.chocosolver.solver.Model;
import org.chocosolver.solver.variables.SetVar;
import org.clafer.domain.Domains;
import static org.clafer.ir.Irs.EmptySet;
import static org.clafer.ir.Irs.False;
import static org.clafer.ir.Irs.True;
import static org.clafer.ir.Irs.array;
import static org.clafer.ir.Irs.boundInt;
import static org.clafer.ir.Irs.card;
import static org.clafer.ir.Irs.constant;
import static org.clafer.ir.Irs.equal;
import static org.clafer.ir.Irs.greaterThan;
import static org.clafer.ir.Irs.greaterThanEqual;
import static org.clafer.ir.Irs.lessThanEqual;
import static org.clafer.ir.Irs.notEqual;
import static org.clafer.ir.Irs.set;
import static org.clafer.ir.Irs.singleton;
import static org.clafer.ir.Irs.subarray;
import static org.clafer.ir.Irs.subsetEq;
import static org.clafer.ir.Irs.union;
import static org.clafer.ir.Irs.unionDisjoint;
import org.clafer.ir.compiler.IrCompiler;
import org.clafer.ir.compiler.IrSolutionMap;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 * @author Michał Antkiewicz
 */
public class IrsTest {

    /**
     * A constant subarray that runs past the end of the array is padded with
     * -1, as in Constraints.subarray, instead of reading past the end.
     */
    @Test
    public void testConstantSubarrayPastTheEnd() {
        IrIntArrayExpr sub = subarray(array(constant(1), constant(2), constant(3)), constant(2), constant(3));

        assertTrue(sub instanceof IrIntArrayVar);
        IrIntExpr[] elements = ((IrIntArrayVar) sub).getArray();
        assertEquals(3, elements.length);
        assertEquals(constant(3), elements[0]);
        assertEquals(constant(-1), elements[1]);
        assertEquals(constant(-1), elements[2]);
    }

    @Test
    public void testSubsetEqSimplifications() {
        IrIntVar value = boundInt("v", 0, 1);
        IrSetExpr single = singleton(value);
        IrSetVar maybeEmpty = set("s", Domains.boundDomain(0, 1), Domains.EmptyDomain, Domains.boundDomain(0, 1));
        IrSetVar nonEmpty = set("n", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(1, 2));
        IrSetVar atLeastTwo = set("two", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(2, 3));
        IrSetVar outsideKer = set("k", Domains.boundDomain(0, 2), Domains.constantDomain(2), Domains.boundDomain(1, 2));

        assertEquals(True, subsetEq(maybeEmpty, maybeEmpty));
        assertEquals(True, subsetEq(EmptySet, single));
        assertTrue(subsetEq(maybeEmpty, single) instanceof IrSubsetEq);
        assertTrue(subsetEq(nonEmpty, single) instanceof IrSetEquality);
        assertEquals(False, subsetEq(atLeastTwo, single));
        assertEquals(False, subsetEq(outsideKer, single));
    }

    @Test
    public void testSingletonSubsetEqPrunesCardinalityAtRoot() throws Exception {
        IrModule module = new IrModule();
        IrIntVar value = boundInt("v", 0, 2);
        IrSetVar sub = set("sub", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(0, 3));
        module.addConstraint(subsetEq(sub, singleton(value)));

        Model model = new Model();
        // Disable FBBT coalescing so SubsetEqDeducer does not pre-prune sub's
        // cardinality before IrCompiler.visit(IrSingleton) and PropSubsetEqCard run.
        IrSolutionMap map = IrCompiler.compile(module, model, false);
        SetVar compiledSub = map.getVar(sub).getRight();
        assertEquals(0, compiledSub.getCard().getLB());
        assertEquals(3, compiledSub.getCard().getUB());

        model.getSolver().propagate();

        assertEquals(0, compiledSub.getCard().getLB());
        assertEquals(1, compiledSub.getCard().getUB());
    }

    @Test
    public void testUnionEnvelopeDisjointnessDeduplicationAndNesting() {
        IrSetVar s0 = set("s0", Domains.constantDomain(0), Domains.EmptyDomain, Domains.ZeroOneDomain);
        IrSetVar s1 = set("s1", Domains.constantDomain(1), Domains.EmptyDomain, Domains.ZeroOneDomain);
        IrSetVar a = set("a", Domains.boundDomain(0, 1), Domains.EmptyDomain, Domains.ZeroOneDomain);
        IrSetVar b = set("b", Domains.boundDomain(0, 1), Domains.EmptyDomain, Domains.ZeroOneDomain);
        IrSetVar c = set("c", Domains.constantDomain(2), Domains.EmptyDomain, Domains.ZeroOneDomain);

        // Disjoint envelopes automatically upgrade union(...) to disjoint so card(...) lowers to IrAdd.
        IrSetExpr envDisjoint = union(s0, s1);
        assertTrue(envDisjoint instanceof IrSetUnion);
        assertTrue(((IrSetUnion) envDisjoint).isDisjoint());
        assertTrue(card(envDisjoint) instanceof IrAdd);

        // Repeated operands in non-disjoint union are deduplicated before disjointness detection.
        assertEquals(s0, union(s0, s0));
        IrSetExpr deduped = union(s0, s1, s0);
        assertTrue(deduped instanceof IrSetUnion);
        assertTrue(((IrSetUnion) deduped).isDisjoint());
        assertEquals(2, ((IrSetUnion) deduped).getOperands().length);

        // Overlapping envelopes stay non-disjoint.
        IrSetExpr overlapping = union(a, b);
        assertTrue(overlapping instanceof IrSetUnion);
        assertFalse(((IrSetUnion) overlapping).isDisjoint());
        assertTrue(card(overlapping) instanceof IrCard);

        // A non-disjoint sub-union inside unionDisjoint is preserved rather than flattened
        // into the disjoint union, so card(...) keeps card(a ∪ b) + |c|.
        IrSetExpr mixed = unionDisjoint(overlapping, c);
        assertTrue(mixed instanceof IrSetUnion);
        IrSetUnion mixedUnion = (IrSetUnion) mixed;
        assertTrue(mixedUnion.isDisjoint());
        assertEquals(2, mixedUnion.getOperands().length);
        IrIntExpr mixedCard = card(mixed);
        assertTrue(mixedCard instanceof IrAdd);
        IrIntExpr[] addends = ((IrAdd) mixedCard).getAddends();
        assertEquals(2, addends.length);
        assertTrue(addends[0] instanceof IrCard || addends[1] instanceof IrCard);
    }

    @Test
    public void testNonDisjointUnionEmptinessAndNonEmptiness() {
        IrSetVar a = set("a", Domains.boundDomain(0, 1), Domains.EmptyDomain, Domains.ZeroOneDomain);
        IrSetVar b = set("b", Domains.boundDomain(0, 1), Domains.EmptyDomain, Domains.ZeroOneDomain);
        IrSetExpr u = union(a, b);
        IrIntExpr c = card(u);
        assertTrue(c instanceof IrCard);

        IrBoolExpr emptyEq = equal(c, 0);
        assertTrue(emptyEq instanceof IrAnd);
        assertEquals(emptyEq, equal(0, c));
        assertEquals(emptyEq, lessThanEqual(c, 0));

        IrBoolExpr nonEmptyGe = greaterThanEqual(c, 1);
        assertTrue(nonEmptyGe instanceof IrOr);
        assertEquals(nonEmptyGe, greaterThan(c, 0));
        assertEquals(nonEmptyGe, notEqual(c, 0));
        assertEquals(nonEmptyGe, notEqual(0, c));
    }
}
