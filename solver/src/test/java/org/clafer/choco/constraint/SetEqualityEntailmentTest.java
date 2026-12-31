package org.clafer.choco.constraint;

import java.util.ArrayList;
import java.util.List;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.Solver;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.BoolVar;
import org.chocosolver.solver.variables.SetVar;
import static org.chocosolver.solver.variables.Var.dom;
import static org.chocosolver.solver.variables.Var.env;
import static org.chocosolver.solver.variables.Var.ker;
import org.chocosolver.util.ESat;
import org.clafer.choco.constraint.propagator.PropSetEqual;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import org.junit.Test;
import org.junit.runners.model.FrameworkMethod;

public class SetEqualityEntailmentTest {

    @Test
    public void ciCounterexampleFromIssue174IsFalseForEqualAndTrueForNotEqual() throws Throwable {
        Model model = new Model();
        SetVar s1 = model.setVar("Set954", ker(3, 4), env(1, 2, 3, 4));
        s1.setCard(model.intVar("|Set954|", dom(2, 3)));
        SetVar s2 = model.setVar("Set955", ker(1, 2, 3), env(-4, -3, 1, 2, 3, 4));
        s2.setCard(model.intVar("|Set955|", dom(3, 4)));

        assertEquals(ESat.FALSE, Constraints.equal(s1, s1.getCard(), s2, s2.getCard()).isSatisfied());
        assertEquals(ESat.TRUE, Constraints.notEqual(s1, s1.getCard(), s2, s2.getCard()).isSatisfied());

        // Also run through SetEqualTest's QuickTest harness directly for both polarities.
        evaluateSetEqualQuickTest(ker(3, 4), env(1, 2, 3, 4), dom(2, 3),
                ker(1, 2, 3), env(-4, -3, 1, 2, 3, 4), dom(3, 4), true);
        evaluateSetEqualQuickTest(ker(3, 4), env(1, 2, 3, 4), dom(2, 3),
                ker(1, 2, 3), env(-4, -3, 1, 2, 3, 4), dom(3, 4), false);
    }

    @Test
    public void issue174KernelUnionExceedingCardinalityIsFalse() {
        Model model = new Model();
        SetVar s1 = model.setVar("s1", ker(0, 2, 3), env(0, 2, 3));
        s1.setCard(model.intVar("|s1|", 1, 1));
        SetVar s2 = model.setVar("s2", ker(), env(0, 2, 3));
        s2.setCard(model.intVar("|s2|", 1, 3));

        assertEquals(ESat.FALSE, Constraints.equal(s1, s1.getCard(), s2, s2.getCard()).isSatisfied());
        assertEquals(ESat.TRUE, Constraints.notEqual(s1, s1.getCard(), s2, s2.getCard()).isSatisfied());
    }

    @Test
    public void cardinalityHolesBelowKernelUnionReturnFalse() throws Throwable {
        // |ker(s1) U ker(s2)| = |{0, 1}| = 2, while the only common cardinality is 1.
        Model model = new Model();
        SetVar s1 = model.setVar("s1", ker(0), env(0, 1, 2, 3));
        s1.setCard(model.intVar("|s1|", dom(1, 3)));
        SetVar s2 = model.setVar("s2", ker(1), env(0, 1, 2, 3));
        s2.setCard(model.intVar("|s2|", dom(1, 2)));

        Constraint eq = Constraints.equal(s1, s1.getCard(), s2, s2.getCard());
        Constraint neq = Constraints.notEqual(s1, s1.getCard(), s2, s2.getCard());
        assertEquals(ESat.FALSE, eq.isSatisfied());
        assertEquals(ESat.TRUE, neq.isSatisfied());

        evaluateSetEqualQuickTest(ker(0), env(0, 1, 2, 3), dom(1, 3),
                ker(1), env(0, 1, 2, 3), dom(1, 2), true);
        evaluateSetEqualQuickTest(ker(0), env(0, 1, 2, 3), dom(1, 3),
                ker(1), env(0, 1, 2, 3), dom(1, 2), false);

        // Reified equality must force the boolean variable to false on all solutions.
        Model reifModel = new Model();
        SetVar rs1 = reifModel.setVar("s1", ker(0), env(0, 1, 2, 3));
        rs1.setCard(reifModel.intVar("|s1|", dom(1, 3)));
        SetVar rs2 = reifModel.setVar("s2", ker(1), env(0, 1, 2, 3));
        rs2.setCard(reifModel.intVar("|s2|", dom(1, 2)));
        BoolVar reif = Constraints.equal(rs1, rs1.getCard(), rs2, rs2.getCard()).reify();
        Solver solver = reifModel.getSolver();
        int solutions = 0;
        while (solver.solve()) {
            assertEquals(0, reif.getValue());
            solutions++;
        }
        // s1 has C(3,0)+C(3,2)=4 assignments, s2 has C(3,0)+C(3,1)=4 assignments => 16 pairs.
        assertEquals(16, solutions);
    }

    @Test
    public void cardinalityHolesWithCommonSizeAtKernelUnionReturnUndefinedAndSolve() {
        Model model = new Model();
        SetVar s1 = model.setVar("s1", ker(0), env(0, 1, 2, 3));
        s1.setCard(model.intVar("|s1|", dom(1, 2, 4)));
        SetVar s2 = model.setVar("s2", ker(1), env(0, 1, 2, 3));
        s2.setCard(model.intVar("|s2|", dom(1, 2)));

        Constraint eq = Constraints.equal(s1, s1.getCard(), s2, s2.getCard());
        Constraint neq = Constraints.notEqual(s1, s1.getCard(), s2, s2.getCard());
        assertEquals(ESat.UNDEFINED, eq.isSatisfied());
        assertEquals(ESat.UNDEFINED, neq.isSatisfied());

        Model solveModel = new Model();
        SetVar ss1 = solveModel.setVar("s1", ker(0), env(0, 1, 2, 3));
        ss1.setCard(solveModel.intVar("|s1|", dom(1, 2, 4)));
        SetVar ss2 = solveModel.setVar("s2", ker(1), env(0, 1, 2, 3));
        ss2.setCard(solveModel.intVar("|s2|", dom(1, 2)));
        solveModel.post(Constraints.equal(ss1, ss1.getCard(), ss2, ss2.getCard()));
        Solver solver = solveModel.getSolver();
        int solutions = 0;
        while (solver.solve()) {
            solutions++;
        }
        // Only {0, 1} satisfies both kernels and cardinality 2.
        assertEquals(1, solutions);
    }

    @Test
    public void propSetEqualChecksKernelUnionWithoutAllocatingCards() {
        Model modelNoCard = new Model();
        SetVar a = modelNoCard.setVar("a", ker(0), env(0, 1, 2));
        SetVar b = modelNoCard.setVar("b", ker(1), env(0, 1, 2));
        PropSetEqual propNoCard = new PropSetEqual(a, b);
        assertEquals(ESat.UNDEFINED, propNoCard.isEntailed());
        assertFalse(a.hasCard());
        assertFalse(b.hasCard());

        Model modelWithCard = new Model();
        SetVar c = modelWithCard.setVar("c", ker(0, 1), env(0, 1, 2));
        c.setCard(modelWithCard.intVar("|c|", dom(2)));
        SetVar d = modelWithCard.setVar("d", ker(2), env(0, 1, 2));
        d.setCard(modelWithCard.intVar("|d|", dom(1, 2)));
        PropSetEqual propWithCard = new PropSetEqual(c, d);
        assertEquals(ESat.FALSE, propWithCard.isEntailed());
    }

    @Test
    public void exhaustiveSmallDomainEntailmentMatchesSolutionExistence() {
        // Exhaustively check all consistent (ker, env, card) domains over {0, 1, 2}:
        // 101 valid set domains => 101 * 101 = 10,201 ordered pairs.
        List<SetDomainSpec> specs = allSpecs(3);
        assertEquals(101, specs.size());

        int equalFalseCount = 0;
        int equalTrueCount = 0;
        int equalUndefinedCount = 0;
        int reifiedChecked = 0;

        for (SetDomainSpec left : specs) {
            for (SetDomainSpec right : specs) {
                int eqSolutions = 0;
                int neqSolutions = 0;
                for (int s1 : left.validSets) {
                    for (int s2 : right.validSets) {
                        if (s1 == s2) {
                            eqSolutions++;
                        } else {
                            neqSolutions++;
                        }
                    }
                }

                Model model = new Model();
                SetVar v1 = left.toSetVar("s1", model);
                SetVar v2 = right.toSetVar("s2", model);
                Constraint eq = Constraints.equal(v1, v1.getCard(), v2, v2.getCard());
                Constraint neq = Constraints.notEqual(v1, v1.getCard(), v2, v2.getCard());

                ESat eqSat = eq.isSatisfied();
                ESat neqSat = neq.isSatisfied();

                if (eqSat == ESat.TRUE) {
                    equalTrueCount++;
                    assertTrue("eq=TRUE requires a solution for " + left + " vs " + right, eqSolutions > 0);
                    assertEquals("eq=TRUE requires no unequal solution for " + left + " vs " + right, 0, neqSolutions);
                } else if (eqSat == ESat.FALSE) {
                    equalFalseCount++;
                    assertEquals("eq=FALSE requires no equal solution for " + left + " vs " + right, 0, eqSolutions);
                } else {
                    equalUndefinedCount++;
                    assertTrue("eq=UNDEFINED must guarantee at least one equal solution for "
                            + left + " vs " + right, eqSolutions > 0);
                }

                if (neqSat == ESat.TRUE) {
                    assertEquals("neq=TRUE requires no equal solution for " + left + " vs " + right, 0, eqSolutions);
                    assertTrue("neq=TRUE requires an unequal solution for " + left + " vs " + right, neqSolutions > 0);
                } else if (neqSat == ESat.FALSE) {
                    assertEquals("neq=FALSE requires no unequal solution for " + left + " vs " + right, 0, neqSolutions);
                    assertTrue("neq=FALSE requires an equal solution for " + left + " vs " + right, eqSolutions > 0);
                }

                // Also verify reified solver counts whenever kernels fit inside each other's envelopes
                // and cardinality domains are non-trivial (the exact boundary affected by this fix).
                if ((left.kerMask & ~right.envMask) == 0
                        && (right.kerMask & ~left.envMask) == 0
                        && (left.kerMask | right.kerMask) != left.kerMask
                        && (left.kerMask | right.kerMask) != right.kerMask) {
                    Model reifModel = new Model();
                    SetVar rv1 = left.toSetVar("s1", reifModel);
                    SetVar rv2 = right.toSetVar("s2", reifModel);
                    BoolVar b = Constraints.equal(rv1, rv1.getCard(), rv2, rv2.getCard()).reify();
                    Solver solver = reifModel.getSolver();
                    int solverEq = 0;
                    int solverNeq = 0;
                    while (solver.solve()) {
                        if (b.getValue() == 1) {
                            solverEq++;
                        } else {
                            solverNeq++;
                        }
                    }
                    assertEquals("Reified equal count mismatch for " + left + " vs " + right, eqSolutions, solverEq);
                    assertEquals("Reified notEqual count mismatch for " + left + " vs " + right, neqSolutions, solverNeq);
                    reifiedChecked++;
                }
            }
        }

        assertTrue(equalTrueCount > 0);
        assertTrue(equalFalseCount > 0);
        assertTrue(equalUndefinedCount > 0);
        assertTrue(reifiedChecked > 0);
    }

    private static void evaluateSetEqualQuickTest(
            int[] ker1, int[] env1, int[] card1,
            int[] ker2, int[] env2, int[] card2,
            boolean positive) throws Throwable {
        ConstraintQuickTest runner = new ConstraintQuickTest(SetEqualTest.class);
        FrameworkMethod method = new FrameworkMethod(SetEqualTest.class.getMethod("setup", SetVar.class, SetVar.class));
        Model model = new Model();
        SetVar s1 = model.setVar("s1", ker1, env1);
        s1.setCard(model.intVar("|s1|", card1));
        SetVar s2 = model.setVar("s2", ker2, env2);
        s2.setCard(model.intVar("|s2|", card2));
        runner.new QuickTest(method, new SetEqualTest()).evaluate(model, new Object[]{s1, s2}, positive);
    }

    private static List<SetDomainSpec> allSpecs(int universeSize) {
        List<SetDomainSpec> specs = new ArrayList<>();
        int maxMask = 1 << universeSize;
        for (int envMask = 0; envMask < maxMask; envMask++) {
            int envCard = Integer.bitCount(envMask);
            for (int kerMask = envMask; ; kerMask = (kerMask - 1) & envMask) {
                int kerCard = Integer.bitCount(kerMask);
                int cardSpan = envCard - kerCard + 1;
                for (int cardBits = 1; cardBits < (1 << cardSpan); cardBits++) {
                    int[] cardValues = new int[Integer.bitCount(cardBits)];
                    int idx = 0;
                    for (int offset = 0; offset < cardSpan; offset++) {
                        if ((cardBits & (1 << offset)) != 0) {
                            cardValues[idx++] = kerCard + offset;
                        }
                    }
                    specs.add(new SetDomainSpec(kerMask, envMask, cardValues, universeSize));
                }
                if (kerMask == 0) {
                    break;
                }
            }
        }
        return specs;
    }

    private static final class SetDomainSpec {
        final int kerMask;
        final int envMask;
        final int[] ker;
        final int[] env;
        final int[] card;
        final int[] validSets;

        SetDomainSpec(int kerMask, int envMask, int[] card, int universeSize) {
            this.kerMask = kerMask;
            this.envMask = envMask;
            this.ker = toElements(kerMask, universeSize);
            this.env = toElements(envMask, universeSize);
            this.card = card;
            int cardBitMask = 0;
            for (int c : card) {
                cardBitMask |= (1 << c);
            }
            List<Integer> sets = new ArrayList<>();
            int maxMask = 1 << universeSize;
            for (int s = 0; s < maxMask; s++) {
                if ((s & kerMask) == kerMask
                        && (s & ~envMask) == 0
                        && (cardBitMask & (1 << Integer.bitCount(s))) != 0) {
                    sets.add(s);
                }
            }
            this.validSets = sets.stream().mapToInt(Integer::intValue).toArray();
        }

        SetVar toSetVar(String name, Model model) {
            SetVar var = model.setVar(name, ker, env);
            var.setCard(model.intVar("|" + name + "|", card));
            return var;
        }

        private static int[] toElements(int mask, int universeSize) {
            int[] values = new int[Integer.bitCount(mask)];
            int idx = 0;
            for (int i = 0; i < universeSize; i++) {
                if ((mask & (1 << i)) != 0) {
                    values[idx++] = i;
                }
            }
            return values;
        }

        @Override
        public String toString() {
            return "[ker=" + java.util.Arrays.toString(ker)
                    + ", env=" + java.util.Arrays.toString(env)
                    + ", card=" + java.util.Arrays.toString(card) + "]";
        }
    }
}
