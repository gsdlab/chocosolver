package org.clafer.ir.analysis.deduction;

import org.clafer.domain.Domains;
import org.clafer.domain.Domain;
import static org.clafer.ir.Irs.greaterThanEqual;
import static org.clafer.ir.Irs.lessThanEqual;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrSetVar;
import static org.clafer.ir.Irs.add;
import static org.clafer.ir.Irs.bool;
import static org.clafer.ir.Irs.boundInt;
import static org.clafer.ir.Irs.card;
import static org.clafer.ir.Irs.constant;
import static org.clafer.ir.Irs.equal;
import static org.clafer.ir.Irs.greaterThan;
import static org.clafer.ir.Irs.implies;
import static org.clafer.ir.Irs.notEqual;
import static org.clafer.ir.Irs.set;
import static org.clafer.ir.Irs.unionDisjoint;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 *
 * @author jimmy
 */
public class FBBTTest {

    @Test
    public void testCoalesceIntConstant() {
        IrModule module = new IrModule();
        IrIntVar var = boundInt("var", 0, 10);
        module.addConstraint(equal(var, constant(3)));

        IrIntVar coalesced = new FBBT().propagate(module).getFst().get(var);
        assertTrue(coalesced.isConstant());
        assertEquals(3, coalesced.getLowBound());
    }

    @Test
    public void testCoalesceIntVars() {
        IrModule module = new IrModule();
        IrIntVar i1 = boundInt("i1", 0, 10);
        IrIntVar i2 = boundInt("i2", -5, 5);
        module.addConstraint(equal(i1, i2));

        Coalesce coalesce = new FBBT().propagate(module).getFst();
        IrIntVar coalesced = coalesce.get(i1);
        assertEquals(coalesced, coalesce.get(i2));
        assertEquals(Domains.boundDomain(0, 5), coalesced.getDomain());
    }

    @Test
    public void testCoalesceSetConstant() {
        IrModule module = new IrModule();
        IrSetVar var = set("s1", 0, 10);
        module.addConstraint(equal(var, constant(new int[]{3, 4, 6})));

        IrSetVar coalesced = new FBBT().propagate(module).getFst().get(var);
        assertTrue(coalesced.isConstant());
        assertEquals(Domains.enumDomain(3, 4, 6), coalesced.getEnv());
    }

    @Test
    public void testCoalesceSetVars() {
        IrModule module = new IrModule();
        IrSetVar s1 = set("s1", Domains.boundDomain(0, 10), Domains.enumDomain(1, 3), Domains.boundDomain(2, 5));
        IrSetVar s2 = set("s2", Domains.enumDomain(1, 3, 4, 5, 7, 9, 11), Domains.boundDomain(3, 5), Domains.enumDomain(5, 7));
        module.addConstraint(equal(s1, s2));

        Coalesce coalesce = new FBBT().propagate(module).getFst();
        IrSetVar coalesced = coalesce.get(s1);
        assertEquals(coalesced, coalesce.get(s2));
        assertEquals(Domains.enumDomain(1, 3, 4, 5), coalesced.getKer());
        assertEquals(Domains.enumDomain(1, 3, 4, 5, 7, 9), coalesced.getEnv());
        assertEquals(Domains.constantDomain(5), coalesced.getCard());
    }

    @Test
    public void testImplicationConstructiveDisjunction() {
        IrModule module = new IrModule();
        IrBoolVar b = bool("b");
        IrIntVar var = boundInt("var", 0, 10);
        module.addConstraint(implies(b, equal(var, 5)));
        module.addConstraint(implies(b.negate(), equal(var, 4)));

        Coalesce coalesce = new FBBT().constructiveDisjunction(b, b.negate(), module).getFst();

        assertEquals(Domains.enumDomain(4, 5), coalesce.get(var).getDomain());
    }

    @Test
    public void testAdditionConstructiveDisjunction() {
        IrModule module = new IrModule();
        IrIntVar i1 = boundInt("i1", 0, 10);
        IrIntVar i2 = boundInt("i2", 0, 10);
        IrIntVar sum = boundInt("sum", 0, 10);
        module.addConstraint(equal(add(i1, i2), sum));

        Coalesce coalesce = new FBBT().constructiveDisjunction(
                greaterThan(i1, 0), greaterThan(i2, 0), module).getFst();

        assertEquals(Domains.boundDomain(1, 10), coalesce.get(sum).getDomain());
    }

    @Test public void wideAdditionDeductionsDoNotOverflowInEitherDirection() {
        for (boolean lower : new boolean[]{true, false}) {
            IrModule module = new IrModule();
            IrIntVar[] terms = new IrIntVar[12];
            for (int i = 0; i < terms.length; i++) terms[i] = boundInt("x" + i, -100000001, 100000000);
            module.addConstraint(lower ? greaterThanEqual(add(terms), 0) : lessThanEqual(add(terms), 0));
            Coalesce result = new FBBT().propagate(module).getFst();
            for (IrIntVar term : terms) assertEquals(term.getDomain(), result.get(term).getDomain());
        }
    }

    @Test public void wideAdditionStillDeducesNecessaryBounds() {
        for (int target : new int[]{1000000000, -1000000012}) {
            IrModule module = new IrModule();
            IrIntVar[] terms = new IrIntVar[12];
            for (int i = 0; i < terms.length; i++) terms[i] = boundInt("x" + i, -100000001, 100000000);
            module.addConstraint(equal(add(terms), target));
            Coalesce result = new FBBT().propagate(module).getFst();
            Domain expected = target > 0 ? Domains.boundDomain(-100000000, 100000000)
                    : Domains.boundDomain(-100000001, 99999999);
            for (IrIntVar term : terms) assertEquals(expected, result.get(term).getDomain());
        }
    }

    @Test public void inverseOffsetIntersectsBeforeShiftingAndKeepsHoles() {
        IrModule module = new IrModule();
        IrIntVar x = boundInt("x", 0, 10);
        IrIntVar target = org.clafer.ir.Irs.domainInt("target",
                Domains.enumDomain(-1500000000, 1000000001, 1000000003));
        module.addConstraint(equal(add(x, 1000000000), target));
        assertEquals(Domains.enumDomain(1, 3), new FBBT().propagate(module).getFst().get(x).getDomain());
    }

    @Test public void inverseMinimumIntegerOffsetUsesLongArithmetic() {
        IrModule module = new IrModule();
        IrIntVar x = boundInt("x", 0, 10);
        module.addConstraint(equal(add(x, Integer.MIN_VALUE), Integer.MIN_VALUE + 3));
        assertEquals(Domains.constantDomain(3), new FBBT().propagate(module).getFst().get(x).getDomain());
    }

    @Test public void rewrittenSetUnionCardinalityConstraintTracksCardVarUpdates() {
        IrModule module = new IrModule();
        IrBoolVar flag = bool("flag");
        IrSetVar h0 = set("h0", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(0, 2));
        IrSetVar h1 = set("h1", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(0, 2));
        IrSetVar h = set("h", Domains.boundDomain(0, 2), Domains.boundDomain(0, 1), Domains.boundDomain(2, 3));

        module.addVariable(flag);
        module.addConstraint(equal(h, unionDisjoint(h0, h1)));
        module.addConstraint(notEqual(card(h0), 1));
        module.addConstraint(implies(flag, equal(h, constant(new int[]{0, 1, 2}))));
        module.addConstraint(implies(flag, equal(h0, constant(new int[]{0}))));
        module.addConstraint(implies(flag.negate(), equal(h, constant(new int[]{0, 1}))));
        module.addConstraint(implies(flag.negate(), equal(h1, constant(new int[]{}))));
        module.addConstraint(implies(flag.negate(), equal(h0, constant(new int[]{0, 1}))));

        var result = new FBBT().propagateAndConstructiveDisjunction(module);
        assertEquals(Domains.constantDomain(2), result.getFst().get(h0.getCardVar()).getDomain());
        assertEquals(Domains.constantDomain(0), result.getFst().get(h1.getCardVar()).getDomain());
        assertTrue("Expected no stale un-coalesced constraints, got: " + result.getSnd(),
                result.getSnd().getConstraints().isEmpty());
    }

    @Test public void coalescedSetEqualsTightensCardVars() {
        IrModule module = new IrModule();
        IrSetVar s1 = set("s1", Domains.enumDomain(0, 1), Domains.enumDomain(0), Domains.enumDomain(1, 2));
        IrSetVar s2 = set("s2", Domains.enumDomain(0, 2), Domains.enumDomain(0), Domains.enumDomain(1, 2));
        IrIntVar x = boundInt("x", 0, 3);
        module.addConstraint(equal(s1, s2));
        module.addConstraint(equal(add(card(s1), x), 3));

        var result = new FBBT().propagate(module);
        assertEquals(Domains.constantDomain(1), result.getFst().get(s1.getCardVar()).getDomain());
        assertEquals(Domains.constantDomain(1), result.getFst().get(s2.getCardVar()).getDomain());
        assertEquals(Domains.constantDomain(2), result.getFst().get(x).getDomain());
    }
}
