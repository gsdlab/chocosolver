package org.clafer.ir.analysis.deduction;

import org.clafer.domain.Domains;
import org.clafer.domain.Domain;
import static org.clafer.ir.Irs.greaterThanEqual;
import static org.clafer.ir.Irs.lessThanEqual;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrSetExpr;
import org.clafer.ir.IrSetVar;
import org.clafer.ir.Irs;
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
import static org.junit.Assert.assertThrows;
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

    @Test public void widePowerAndProductInverseDeductionAndOrDisjunction() {
        Domain wideRange = Domains.boundDomain(-100_000_000, 100_000_000);

        // z * z <= 3 | z = 7 narrows z from +/-1e8 to {-1, 0, 1, 7}.
        IrModule m1 = new IrModule();
        IrIntVar z1 = boundInt("z1", -100_000_000, 100_000_000);
        m1.addConstraint(org.clafer.ir.Irs.or(
                lessThanEqual(org.clafer.ir.Irs.mul(z1, z1, wideRange), constant(3)),
                equal(z1, constant(7))));
        assertEquals(Domains.enumDomain(-1, 0, 1, 7),
                new FBBT().propagateAndConstructiveDisjunction(m1).getFst().get(z1).getDomain());

        // z * z <= 3 | z * z * z = -8 narrows z to {-2, -1, 0, 1}.
        IrModule m2 = new IrModule();
        IrIntVar z2 = boundInt("z2", -100_000_000, 100_000_000);
        m2.addConstraint(org.clafer.ir.Irs.or(
                lessThanEqual(org.clafer.ir.Irs.mul(z2, z2, wideRange), constant(3)),
                equal(org.clafer.ir.Irs.mul(org.clafer.ir.Irs.mul(z2, z2, wideRange), z2, wideRange), constant(-8))));
        assertEquals(Domains.boundDomain(-2, 1),
                new FBBT().propagateAndConstructiveDisjunction(m2).getFst().get(z2).getDomain());

        // Even-power interior hole: (z * z >= 4 && z * z <= 9) | z = 7 -> {-3, -2, 2, 3, 7}.
        IrModule m3 = new IrModule();
        IrIntVar z3 = boundInt("z3", -100_000_000, 100_000_000);
        var z3Sq = org.clafer.ir.Irs.mul(z3, z3, wideRange);
        m3.addConstraint(org.clafer.ir.Irs.or(
                org.clafer.ir.Irs.and(greaterThanEqual(z3Sq, constant(4)), lessThanEqual(z3Sq, constant(9))),
                equal(z3, constant(7))));
        assertEquals(Domains.enumDomain(-3, -2, 2, 3, 7),
                new FBBT().propagateAndConstructiveDisjunction(m3).getFst().get(z3).getDomain());

        // Nonzero product x * y = 12 bounds both factors in [-12, 12] \ {0}.
        IrModule m4 = new IrModule();
        IrIntVar x = boundInt("x", -100_000_000, 100_000_000);
        IrIntVar y = boundInt("y", -100_000_000, 100_000_000);
        m4.addConstraint(equal(org.clafer.ir.Irs.mul(x, y, wideRange), constant(12)));
        Coalesce c4 = new FBBT().propagate(m4).getFst();
        assertEquals(Domains.boundDomain(-12, 12).remove(0), c4.get(x).getDomain());
        assertEquals(Domains.boundDomain(-12, 12).remove(0), c4.get(y).getDomain());

        // Impossible power equations (z^2 = 2, z^3 = 5) prune dead disjuncts cleanly.
        IrModule m5 = new IrModule();
        IrIntVar z5 = boundInt("z5", -100_000_000, 100_000_000);
        m5.addConstraint(org.clafer.ir.Irs.or(
                equal(org.clafer.ir.Irs.mul(z5, z5, wideRange), constant(2)),
                equal(z5, constant(7))));
        assertEquals(Domains.constantDomain(7),
                new FBBT().propagateAndConstructiveDisjunction(m5).getFst().get(z5).getDomain());
    }

    @Test(timeout = 5000)
    public void disjunctionPassSkipsNonWideMulAndRespectsSpeculativeBudget() {
        // 1. Many IrOr / IrOne / IrIfOnlyIf constraints coupled with large sums and no wide IrMul
        // must not trigger speculative disjunction blowup.
        IrModule nonWide = new IrModule();
        int n = 400;
        IrIntVar[] vars = new IrIntVar[n];
        IrBoolVar[] bools = new IrBoolVar[n];
        for (int i = 0; i < n; i++) {
            vars[i] = boundInt("v" + i, 0, 20);
            bools[i] = bool("b" + i);
            nonWide.addConstraint(org.clafer.ir.Irs.or(
                    equal(vars[i], constant(0)),
                    equal(vars[i], constant(10))));
            nonWide.addConstraint(org.clafer.ir.Irs.one(bools[i], bools[i].negate()));
        }
        for (int i = 0; i + 20 <= n; i += 5) {
            IrIntVar[] slice = java.util.Arrays.copyOfRange(vars, i, i + 20);
            nonWide.addConstraint(lessThanEqual(add(slice), constant(200)));
        }
        long t0 = System.nanoTime();
        new FBBT().propagateAndConstructiveDisjunction(nonWide);
        long nonWideMs = (System.nanoTime() - t0) / 1_000_000L;
        assertTrue("Expected fast FBBT on non-wide disjunctions, took " + nonWideMs + " ms",
                nonWideMs < 2000L);

        // 2. A wide-IrMul disjunction whose variable appears in >300 constraints hits the
        // speculative rewrite budget cleanly instead of rewriting the whole state, while
        // preserving the sound per-branch narrowing already accumulated for z.
        Domain wideRange = Domains.boundDomain(-100_000_000, 100_000_000);
        IrModule budgeted = new IrModule();
        IrIntVar z = boundInt("z", -100_000_000, 100_000_000);
        budgeted.addConstraint(org.clafer.ir.Irs.or(
                lessThanEqual(org.clafer.ir.Irs.mul(z, z, wideRange), constant(3)),
                equal(z, constant(7))));
        for (int i = 0; i < 320; i++) {
            IrIntVar w = boundInt("w" + i, 0, 100);
            budgeted.addConstraint(lessThanEqual(add(z, w), constant(100_000_050)));
        }
        long t1 = System.nanoTime();
        Coalesce c = new FBBT().propagateAndConstructiveDisjunction(budgeted).getFst();
        long budgetMs = (System.nanoTime() - t1) / 1_000_000L;
        assertTrue("Expected fast budget bailout on huge wide-mul state, took " + budgetMs + " ms",
                budgetMs < 2000L);
        assertEquals(Domains.enumDomain(-1, 0, 1, 7), c.get(z).getDomain());
    }

    @Test
    public void elementAndSetElementDeducersDropOutOfBoundsIndices() {
        // SetElementDeducer: ker, env, card deductions must ignore index values outside [0, array.length - 1].
        IrModule setMod = new IrModule();
        IrIntVar idx = boundInt("idx", -3, 4);
        IrSetExpr[] sets = {
            constant(new int[]{0, 1}),
            constant(new int[]{2})
        };
        IrSetExpr elem = Irs.element(Irs.array(sets), idx);
        // Require element 0 in ker -> only index 0 matches.
        setMod.addConstraint(Irs.member(constant(0), elem));
        Coalesce c1 = new FBBT().propagate(setMod).getFst();
        assertEquals(Domains.constantDomain(0), c1.get(idx).getDomain());

        // Require env subset of {2} (via set equality with {2}) -> only index 1 matches.
        IrModule envMod = new IrModule();
        IrIntVar idx2 = boundInt("idx2", -2, 3);
        envMod.addConstraint(Irs.equal(Irs.element(Irs.array(sets), idx2), constant(new int[]{2})));
        Coalesce c2 = new FBBT().propagate(envMod).getFst();
        assertEquals(Domains.constantDomain(1), c2.get(idx2).getDomain());

        // Require cardinality 2 -> only index 0 matches.
        IrModule cardMod = new IrModule();
        IrIntVar idx3 = boundInt("idx3", -4, 5);
        cardMod.addConstraint(equal(Irs.card(Irs.element(Irs.array(sets), idx3)), constant(2)));
        Coalesce c3 = new FBBT().propagate(cardMod).getFst();
        assertEquals(Domains.constantDomain(0), c3.get(idx3).getDomain());

        // ElementDeducer: integer array element deduction must ignore out-of-bounds index values.
        IrModule intMod = new IrModule();
        IrIntVar idx4 = boundInt("idx4", -3, 4);
        IrIntExpr intElem = Irs.element(new IrIntExpr[]{constant(10), constant(20)}, idx4);
        intMod.addConstraint(equal(intElem, constant(20)));
        Coalesce c4 = new FBBT().propagate(intMod).getFst();
        assertEquals(Domains.constantDomain(1), c4.get(idx4).getDomain());

        // Unsatisfiable deduction on a non-var index (e.g. IrDiv) fails cleanly instead of silently succeeding.
        IrModule unsatMod = new IrModule();
        IrIntVar d = boundInt("d", -2, 2);
        IrIntExpr q = Irs.div(d, boundInt("r", -2, 2));
        IrSetExpr qElem = Irs.element(Irs.array(sets), q);
        unsatMod.addConstraint(Irs.boolChannel(new IrBoolVar[]{Irs.True, Irs.False, Irs.True}, qElem));
        assertThrows(org.clafer.common.UnsatisfiableException.class, () -> new FBBT().propagate(unsatMod));
    }
}
