package org.clafer.choco.constraint.propagator;

import gnu.trove.set.TIntSet;
import gnu.trove.set.hash.TIntHashSet;
import java.util.Arrays;
import java.util.Random;
import org.chocosolver.solver.Cause;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.SetVar;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;
import org.junit.Test;

/**
 *
 * @author jimmy
 */
public class PropUtilTest {

    @Test
    public void testGetEnv() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar s = randSetVar("s", model);
            int[] env = PropUtil.iterateEnv(s);
            for (int j = 0; j < env.length; j++) {
                assertEquals(j + " : " + Arrays.toString(env), env[j], PropUtil.getEnv(s, j));
            }
        }
    }

    @Test
    public void testIsDomIntersectDom() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            IntVar i2 = randIntVar("i2" + i, model);

            assertEquals(
                    isIntersectBruteForce(dom(i1), dom(i2)),
                    PropUtil.isDomIntersectDom(i1, i2));
        }
    }

    @Test
    public void testIsDomIntersectEnv() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isIntersectBruteForce(dom(i1), env(i2)),
                    PropUtil.isDomIntersectEnv(i1, i2));
        }
    }

    @Test
    public void testIsDomIntersectKer() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isIntersectBruteForce(dom(i1), ker(i2)),
                    PropUtil.isDomIntersectKer(i1, i2));
        }
    }

    @Test
    public void testIsEnvIntersectEnv() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isIntersectBruteForce(env(i1), env(i2)),
                    PropUtil.isEnvIntersectEnv(i1, i2));
        }
    }

    @Test
    public void testIsEnvIntersectKer() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isIntersectBruteForce(env(i1), ker(i2)),
                    PropUtil.isEnvIntersectKer(i1, i2));
        }
    }

    @Test
    public void testIsKerIntersectKer() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isIntersectBruteForce(ker(i1), ker(i2)),
                    PropUtil.isKerIntersectKer(i1, i2));
        }
    }

    @Test
    public void testIntersectionAndUnionSize() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar s1 = randSetVar("s1" + i, model);
            SetVar s2 = randSetVar("s2" + i, model);

            TIntSet intersection = new TIntHashSet(s1.getUB().toArray());
            intersection.retainAll(s2.getUB().toArray());
            assertEquals(intersection.size(), PropUtil.intersectionSize(s1.getUB(), s2.getUB()));

            TIntSet union = new TIntHashSet(s1.getLB().toArray());
            union.addAll(s2.getLB().toArray());
            assertEquals(union.size(), PropUtil.unionSize(s1.getLB(), s2.getLB()));
        }
    }

    @Test
    public void testIsDomSubsetDom() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            IntVar i2 = randIntVar("i2" + i, model);

            assertEquals(
                    isSubsetBruteForce(dom(i1), dom(i2)),
                    PropUtil.isDomSubsetDom(i1, i2));
        }
    }

    @Test
    public void testIsDomSubsetEnv() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(i1 + "," + i2,
                    isSubsetBruteForce(dom(i1), env(i2)),
                    PropUtil.isDomSubsetEnv(i1, i2));
        }
    }

    @Test
    public void testIsDomSubsetKer() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isSubsetBruteForce(dom(i1), ker(i2)),
                    PropUtil.isDomSubsetKer(i1, i2));
        }
    }

    @Test
    public void testIsEnvSubsetDom() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            IntVar i2 = randIntVar("i2" + i, model);

            assertEquals(
                    isSubsetBruteForce(env(i1), dom(i2)),
                    PropUtil.isEnvSubsetDom(i1, i2));
        }
    }

    @Test
    public void testIsEnvSubsetEnv() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(i1 + "," + i2,
                    isSubsetBruteForce(env(i1), env(i2)),
                    PropUtil.isEnvSubsetEnv(i1, i2));
        }
    }

    @Test
    public void testIsEnvSubsetKer() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isSubsetBruteForce(env(i1), ker(i2)),
                    PropUtil.isEnvSubsetKer(i1, i2));
        }
    }

    @Test
    public void testIsKerSubsetDom() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            IntVar i2 = randIntVar("i2" + i, model);

            assertEquals(
                    isSubsetBruteForce(ker(i1), dom(i2)),
                    PropUtil.isKerSubsetDom(i1, i2));
        }
    }

    @Test
    public void testIsKerSubsetEnv() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(i1 + "," + i2,
                    isSubsetBruteForce(ker(i1), env(i2)),
                    PropUtil.isKerSubsetEnv(i1, i2));
        }
    }

    @Test
    public void testIsKerSubsetKer() {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);

            assertEquals(
                    isSubsetBruteForce(ker(i1), ker(i2)),
                    PropUtil.isKerSubsetKer(i1, i2));
        }
    }

    @Test
    public void testDomSubsetSet() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            TIntSet i2 = randSet();
            if (isIntersectBruteForce(dom(i1), set(i2))) {
                int s = i1.getDomainSize();
                boolean changed = PropUtil.domSubsetSet(i1, i2, Cause.Null);
                assertEquals(s == i1.getDomainSize(), !changed);
                assertTrue(isSubsetBruteForce(dom(i1), set(i2)));
            } else {
                try {
                    PropUtil.domSubsetSet(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testDomSubsetDom() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            IntVar i2 = randIntVar("i2" + i, model);
            if (isIntersectBruteForce(dom(i1), dom(i2))) {
                int s = i1.getDomainSize();
                boolean changed = PropUtil.domSubsetDom(i1, i2, Cause.Null);
                assertEquals(s == i1.getDomainSize(), !changed);
                assertTrue(isSubsetBruteForce(dom(i1), dom(i2)));
            } else {
                try {
                    PropUtil.domSubsetDom(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testDomSubsetEnv() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);
            if (isIntersectBruteForce(dom(i1), env(i2))) {
                int s = i1.getDomainSize();
                boolean changed = PropUtil.domSubsetEnv(i1, i2, Cause.Null);
                assertTrue(isSubsetBruteForce(dom(i1), env(i2)));
                assertEquals(s == i1.getDomainSize(), !changed);
            } else {
                try {
                    PropUtil.domSubsetEnv(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testDomSubsetKer() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            IntVar i1 = randIntVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);
            if (isIntersectBruteForce(dom(i1), ker(i2))) {
                int s = i1.getDomainSize();
                boolean changed = PropUtil.domSubsetKer(i1, i2, Cause.Null);
                assertEquals(s == i1.getDomainSize(), !changed);
                assertTrue(isSubsetBruteForce(dom(i1), ker(i2)));
            } else {
                try {
                    PropUtil.domSubsetKer(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testEnvSubsetSet() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            TIntSet i2 = randSet();
            if (isSubsetBruteForce(ker(i1), set(i2))) {
                int s = i1.getUB().size();
                boolean changed = PropUtil.envSubsetSet(i1, i2, Cause.Null);
                assertEquals(s == i1.getUB().size(), !changed);
                assertTrue(isSubsetBruteForce(env(i1), set(i2)));
            } else {
                try {
                    PropUtil.envSubsetSet(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testEnvSubsetDom() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            IntVar i2 = randIntVar("i2" + i, model);
            if (isSubsetBruteForce(ker(i1), dom(i2))) {
                int s = i1.getUB().size();
                boolean changed = PropUtil.envSubsetDom(i1, i2, Cause.Null);
                assertEquals(s == i1.getUB().size(), !changed);
                assertTrue(isSubsetBruteForce(env(i1), dom(i2)));
            } else {
                try {
                    PropUtil.envSubsetDom(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testEnvSubsetEnv() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);
            if (isSubsetBruteForce(ker(i1), env(i2))) {
                int s = i1.getUB().size();
                boolean changed = PropUtil.envSubsetEnv(i1, i2, Cause.Null);
                assertEquals(s == i1.getUB().size(), !changed);
                assertTrue(isSubsetBruteForce(env(i1), env(i2)));
            } else {
                try {
                    PropUtil.envSubsetEnv(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testEnvSubsetKer() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);
            if (isSubsetBruteForce(ker(i1), ker(i2))) {
                int s = i1.getUB().size();
                boolean changed = PropUtil.envSubsetKer(i1, i2, Cause.Null);
                assertEquals(s == i1.getUB().size(), !changed);
                assertTrue(isSubsetBruteForce(env(i1), ker(i2)));
            } else {
                try {
                    PropUtil.envSubsetKer(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    @Test
    public void testDomSubsetEnvBoundedScaleView() throws ContradictionException {
        Model model = new Model();
        IntVar sum = model.intVar("sum", -600_000, 600_000, true);
        IntVar scaled = model.mul(sum, 1000);
        int[] env = new int[201];
        for (int i = 0; i < env.length; i++) {
            env[i] = (i - 100) * 1000;
        }
        SetVar set = model.setVar("s", new int[]{}, env);

        boolean changed = PropUtil.domSubsetEnv(scaled, set, Cause.Null);
        assertTrue(changed);
        assertEquals(-100, sum.getLB());
        assertEquals(100, sum.getUB());

        // Calling again at fixpoint reports no change.
        assertEquals(false, PropUtil.domSubsetEnv(scaled, set, Cause.Null));
    }

    @Test
    public void testDomSubsetDomAndTernaryBoundedEquivalence() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 500; i++) {
            int lb = randInt();
            int ub = lb + rand.nextInt(problemSize) + 1;
            IntVar base = model.intVar("b" + i, lb, ub, true);
            IntVar sub = (i % 2 == 0) ? base : model.mul(base, (i % 4 == 1) ? 2 : -3);
            IntVar sup = randIntVar("sup" + i, model);

            int expectedMin = Integer.MAX_VALUE;
            int expectedMax = Integer.MIN_VALUE;
            for (int v : PropUtil.iterateDom(sub)) {
                if (sup.contains(v)) {
                    expectedMin = Math.min(expectedMin, v);
                    expectedMax = Math.max(expectedMax, v);
                }
            }
            assertEquals(expectedMin, PropUtil.getDomIntersectDom(sub, sup));
            assertEquals(expectedMax, PropUtil.getMaxDomIntersectDom(sub, sup));
            if (expectedMin != Integer.MAX_VALUE) {
                int origLb = sub.getLB();
                int origUb = sub.getUB();
                boolean changed = PropUtil.domSubsetDom(sub, sup, Cause.Null);
                assertEquals(expectedMin, sub.getLB());
                assertEquals(expectedMax, sub.getUB());
                assertEquals(origLb != expectedMin || origUb != expectedMax, changed);
            } else {
                try {
                    PropUtil.domSubsetDom(sub, sup, Cause.Null);
                    fail("Expected contradiction for disjoint bounded domSubsetDom");
                } catch (ContradictionException expected) {
                    // expected
                }
            }
        }

        // Verify PropTernary on a bounded result + scaled consequent matches brute-force solutions.
        Model m = new Model();
        org.chocosolver.solver.variables.BoolVar cond = m.boolVar("c");
        IntVar x = m.intVar("x", -5, 5, true);
        IntVar cons = m.mul(x, -2);
        IntVar alt = m.intVar("alt", -3, 3, true);
        IntVar res = m.intVar("res", -7, 7, true);
        new org.chocosolver.solver.constraints.Constraint("TERNARY",
                new PropTernary(cond, res, cons, alt)).post();
        java.util.Set<String> actual = new java.util.HashSet<>();
        while (m.getSolver().solve()) {
            actual.add(cond.getValue() + "," + x.getValue() + "," + alt.getValue() + "," + res.getValue());
        }
        java.util.Set<String> expected = new java.util.HashSet<>();
        for (int c = 0; c <= 1; c++) {
            for (int xv = -5; xv <= 5; xv++) {
                for (int av = -3; av <= 3; av++) {
                    int rv = c == 1 ? -2 * xv : av;
                    if (rv >= -7 && rv <= 7) {
                        expected.add(c + "," + xv + "," + av + "," + rv);
                    }
                }
            }
        }
        assertEquals(expected, actual);
    }

    @Test
    public void testKerSubsetKer() throws ContradictionException {
        Model model = new Model();
        for (int i = 0; i < 100; i++) {
            SetVar i1 = randSetVar("i1" + i, model);
            SetVar i2 = randSetVar("i2" + i, model);
            if (isSubsetBruteForce(ker(i1), env(i2))) {
                int s = i2.getLB().size();
                boolean changed = PropUtil.kerSubsetKer(i1, i2, Cause.Null);
                assertEquals(s == i2.getLB().size(), !changed);
                assertTrue(isSubsetBruteForce(ker(i1), ker(i2)));
            } else {
                try {
                    PropUtil.kerSubsetKer(i1, i2, Cause.Null);
                } catch (ContradictionException e) {
                    continue;
                }
                fail();
            }
        }
    }

    private static Domain set(TIntSet set) {
        return new SetDomain(set);
    }

    private static Domain dom(IntVar var) {
        return new IntDomain(var);
    }

    private static Domain env(SetVar var) {
        return new EnvDomain(var);
    }

    private static Domain ker(SetVar var) {
        return new KerDomain(var);
    }

    private static interface Domain {

        boolean contains(int i);

        int[] values();
    }

    private static class SetDomain implements Domain {

        private final TIntSet set;

        SetDomain(TIntSet set) {
            this.set = set;
        }

        @Override
        public boolean contains(int i) {
            return set.contains(i);
        }

        @Override
        public int[] values() {
            return set.toArray();
        }
    }

    private static class IntDomain implements Domain {

        private final IntVar var;

        IntDomain(IntVar var) {
            this.var = var;
        }

        @Override
        public boolean contains(int i) {
            return var.contains(i);
        }

        @Override
        public int[] values() {
            return PropUtil.iterateDom(var);
        }
    }

    private static class EnvDomain implements Domain {

        private final SetVar var;

        EnvDomain(SetVar var) {
            this.var = var;
        }

        @Override
        public boolean contains(int i) {
            return var.getUB().contains(i);
        }

        @Override
        public int[] values() {
            return PropUtil.iterateEnv(var);
        }
    }

    private static class KerDomain implements Domain {

        private final SetVar var;

        KerDomain(SetVar var) {
            this.var = var;
        }

        @Override
        public boolean contains(int i) {
            return var.getLB().contains(i);
        }

        @Override
        public int[] values() {
            return PropUtil.iterateKer(var);
        }
    }
    private final Random rand = new Random();
    private static final int problemSize = 10;

    private static boolean isIntersectBruteForce(Domain i1, Domain i2) {
        for (int i : i1.values()) {
            if (i2.contains(i)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isSubsetBruteForce(Domain i1, Domain i2) {
        for (int i : i1.values()) {
            if (!i2.contains(i)) {
                return false;
            }
        }
        return true;
    }

    private int randInt() {
        return rand.nextInt(problemSize * 2 + 1) - problemSize;
    }

    private TIntSet randSet() {
        int size = rand.nextInt(problemSize) + 1;
        TIntSet set = new TIntHashSet(size);
        for (int i = 0; i < size; i++) {
            set.add(randInt());
        }
        return set;
    }

    private IntVar randIntVar(String name, Model model) {
        int size = rand.nextInt(problemSize) + 1;
        TIntHashSet domain = new TIntHashSet(size);
        for (int i = 0; i < size; i++) {
            domain.add(randInt());
        }
        int[] domainArray = domain.toArray();
        Arrays.sort(domainArray);
        return model.intVar(name, domainArray);
    }

    private SetVar randSetVar(String name, Model model) {
        int size = rand.nextInt(problemSize) + 1;
        TIntHashSet env = new TIntHashSet(size);
        for (int i = 0; i < size; i++) {
            env.add(randInt());
        }
        TIntHashSet ker = new TIntHashSet(size);
        for (int i = 0; i < size; i++) {
            ker.add(randInt());
        }
        ker.retainAll(env);
        int[] envArray = env.toArray();
        Arrays.sort(envArray);
        int[] kerArray = ker.toArray();
        Arrays.sort(kerArray);
        return model.setVar(name, kerArray, envArray);
    }
}
