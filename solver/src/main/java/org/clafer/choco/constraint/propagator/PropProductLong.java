package org.clafer.choco.constraint.propagator;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe n-ary multiplication propagator
 * {@code factors[0] * ... * factors[n-1] = product} using exact
 * {@link BigInteger} arithmetic for both propagation and entailment checking.
 * Repeated factor variables are grouped by multiplicity ({@code x^k}) so even
 * powers preserve non-negativity and wide powers prune via exact {@code k}-th
 * roots without domain enumeration blowup.
 */
public class PropProductLong extends Propagator<IntVar> {

    static final long MAX_INT_ABS = 1L << 31;

    static final class GroupedFactors {
        final IntVar[] vars;
        final int[] exps;

        GroupedFactors(IntVar[] vars, int[] exps) {
            this.vars = vars;
            this.exps = exps;
        }
    }

    private final IntVar[] factors;
    private final IntVar[] groupVars;
    private final int[] groupExps;
    private final IntVar product;

    public PropProductLong(IntVar[] factors, IntVar product) {
        super(uniqueVars(factors, product), PropagatorPriority.TERNARY, false);
        this.factors = factors.clone();
        GroupedFactors grouped = groupFactors(factors);
        this.groupVars = grouped.vars;
        this.groupExps = grouped.exps;
        this.product = product;
    }

    static IntVar[] uniqueVars(IntVar[] factors, IntVar rhs) {
        Set<IntVar> unique = new LinkedHashSet<>();
        for (IntVar f : factors) {
            unique.add(f);
        }
        unique.add(rhs);
        return unique.toArray(new IntVar[0]);
    }

    static GroupedFactors groupFactors(IntVar[] factors) {
        List<IntVar> vars = new ArrayList<>(factors.length);
        List<Integer> exps = new ArrayList<>(factors.length);
        for (IntVar f : factors) {
            int idx = -1;
            for (int i = 0; i < vars.size(); i++) {
                if (vars.get(i) == f) {
                    idx = i;
                    break;
                }
            }
            if (idx >= 0) {
                exps.set(idx, exps.get(idx) + 1);
            } else {
                vars.add(f);
                exps.add(1);
            }
        }
        int[] expArr = new int[exps.size()];
        for (int i = 0; i < expArr.length; i++) {
            expArr[i] = exps.get(i);
        }
        return new GroupedFactors(vars.toArray(new IntVar[0]), expArr);
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
    }

    static BigInteger[] powerBounds(IntVar var, int exp) {
        BigInteger lo = BigInteger.valueOf(var.getLB());
        BigInteger hi = BigInteger.valueOf(var.getUB());
        if (exp == 1) {
            return new BigInteger[]{lo, hi};
        }
        if ((exp & 1) == 1) {
            return new BigInteger[]{lo.pow(exp), hi.pow(exp)};
        }
        if (lo.signum() <= 0 && hi.signum() >= 0) {
            BigInteger minVal = var.contains(0) ? BigInteger.ZERO : BigInteger.ONE;
            return new BigInteger[]{minVal, lo.pow(exp).max(hi.pow(exp))};
        }
        if (lo.signum() > 0) {
            return new BigInteger[]{lo.pow(exp), hi.pow(exp)};
        }
        return new BigInteger[]{hi.pow(exp), lo.pow(exp)};
    }

    static BigInteger[] productBounds(IntVar[] groupVars, int[] groupExps) {
        BigInteger lo = BigInteger.ONE;
        BigInteger hi = BigInteger.ONE;
        for (int i = 0; i < groupVars.length; i++) {
            BigInteger[] pb = powerBounds(groupVars[i], groupExps[i]);
            BigInteger p1 = lo.multiply(pb[0]);
            BigInteger p2 = lo.multiply(pb[1]);
            BigInteger p3 = hi.multiply(pb[0]);
            BigInteger p4 = hi.multiply(pb[1]);
            lo = p1.min(p2).min(p3.min(p4));
            hi = p1.max(p2).max(p3.max(p4));
        }
        return new BigInteger[]{lo, hi};
    }

    static BigInteger[] otherProductBounds(IntVar[] groupVars, int[] groupExps, int skip) {
        BigInteger lo = BigInteger.ONE;
        BigInteger hi = BigInteger.ONE;
        for (int i = 0; i < groupVars.length; i++) {
            if (i == skip) {
                continue;
            }
            BigInteger[] pb = powerBounds(groupVars[i], groupExps[i]);
            BigInteger p1 = lo.multiply(pb[0]);
            BigInteger p2 = lo.multiply(pb[1]);
            BigInteger p3 = hi.multiply(pb[0]);
            BigInteger p4 = hi.multiply(pb[1]);
            lo = p1.min(p2).min(p3.min(p4));
            hi = p1.max(p2).max(p3.max(p4));
        }
        return new BigInteger[]{lo, hi};
    }

    /**
     * Returns {@code min(floor(n^(1/k)), MAX_INT_ABS + 1)} for {@code n >= 0, k >= 1}.
     */
    static long floorRootCapped(BigInteger n, int k) {
        if (n.signum() <= 0) {
            return 0L;
        }
        if (k == 1) {
            return n.compareTo(BigInteger.valueOf(MAX_INT_ABS + 1L)) >= 0
                    ? MAX_INT_ABS + 1L : n.longValue();
        }
        int bits = (n.bitLength() + k - 1) / k;
        long hi = bits >= 32 ? (MAX_INT_ABS + 1L) : Math.min(MAX_INT_ABS + 1L, 1L << bits);
        long lo = 0L;
        while (lo < hi) {
            long mid = (lo + hi + 1L) >>> 1;
            if (BigInteger.valueOf(mid).pow(k).compareTo(n) <= 0) {
                lo = mid;
            } else {
                hi = mid - 1L;
            }
        }
        return lo;
    }

    /**
     * Returns {@code min(ceil(n^(1/k)), MAX_INT_ABS + 1)} for {@code n >= 0, k >= 1}.
     */
    static long ceilRootCapped(BigInteger n, int k) {
        if (n.signum() <= 0) {
            return 0L;
        }
        long r = floorRootCapped(n, k);
        if (r > MAX_INT_ABS) {
            return MAX_INT_ABS + 1L;
        }
        return BigInteger.valueOf(r).pow(k).compareTo(n) < 0 ? r + 1L : r;
    }

    static long oddFloorRootCapped(BigInteger n, int k) {
        return n.signum() >= 0 ? floorRootCapped(n, k) : -ceilRootCapped(n.negate(), k);
    }

    static long oddCeilRootCapped(BigInteger n, int k) {
        return n.signum() >= 0 ? ceilRootCapped(n, k) : -floorRootCapped(n.negate(), k);
    }

    static boolean containsLong(IntVar var, long value) {
        return value >= var.getLB() && value <= var.getUB() && var.contains((int) value);
    }

    static BigInteger floorDivBig(BigInteger num, BigInteger den) {
        BigInteger[] qr = num.divideAndRemainder(den);
        if (qr[1].signum() != 0 && (num.signum() ^ den.signum()) < 0) {
            return qr[0].subtract(BigInteger.ONE);
        }
        return qr[0];
    }

    static BigInteger ceilDivBig(BigInteger num, BigInteger den) {
        BigInteger[] qr = num.divideAndRemainder(den);
        if (qr[1].signum() != 0 && (num.signum() ^ den.signum()) >= 0) {
            return qr[0].add(BigInteger.ONE);
        }
        return qr[0];
    }

    static boolean updateLowerBoundLong(Propagator<IntVar> prop, IntVar var, long lb) throws ContradictionException {
        if (lb > var.getUB()) {
            prop.fails();
        }
        if (lb > var.getLB()) {
            return var.updateLowerBound((int) lb, prop);
        }
        return false;
    }

    static boolean updateUpperBoundLong(Propagator<IntVar> prop, IntVar var, long ub) throws ContradictionException {
        if (ub < var.getLB()) {
            prop.fails();
        }
        if (ub < var.getUB()) {
            return var.updateUpperBound((int) ub, prop);
        }
        return false;
    }

    static boolean enforcePowerUpper(Propagator<IntVar> prop, IntVar var, int exp, BigInteger upper)
            throws ContradictionException {
        if ((exp & 1) == 0) {
            if (upper.signum() < 0) {
                prop.fails();
            }
            long maxRoot = floorRootCapped(upper, exp);
            boolean changed = updateLowerBoundLong(prop, var, -maxRoot);
            changed |= updateUpperBoundLong(prop, var, maxRoot);
            return changed;
        }
        return updateUpperBoundLong(prop, var, oddFloorRootCapped(upper, exp));
    }

    static boolean enforcePowerLower(Propagator<IntVar> prop, IntVar var, int exp, BigInteger lower)
            throws ContradictionException {
        if ((exp & 1) == 0) {
            if (lower.signum() > 0) {
                long minRoot = ceilRootCapped(lower, exp);
                boolean changed = false;
                if (var.getUB() < minRoot) {
                    changed |= updateUpperBoundLong(prop, var, -minRoot);
                }
                if (var.getLB() > -minRoot) {
                    changed |= updateLowerBoundLong(prop, var, minRoot);
                }
                return changed;
            }
            return false;
        }
        return updateLowerBoundLong(prop, var, oddCeilRootCapped(lower, exp));
    }

    static boolean isSingleUninstantiatedEqualityImpossible(IntVar[] groupVars, int[] groupExps, IntVar rhs) {
        int uninstIdx = -1;
        int uninstCount = 0;
        for (int i = 0; i < groupVars.length; i++) {
            if (!groupVars[i].isInstantiated()) {
                uninstIdx = i;
                uninstCount++;
            }
        }
        if (uninstCount != 1) {
            return false;
        }
        BigInteger known = BigInteger.ONE;
        for (int i = 0; i < groupVars.length; i++) {
            if (i != uninstIdx) {
                int v = groupVars[i].getValue();
                if (v == 0) {
                    return false;
                }
                known = known.multiply(BigInteger.valueOf(v).pow(groupExps[i]));
            }
        }
        BigInteger cLo = BigInteger.valueOf(rhs.getLB());
        BigInteger cHi = BigInteger.valueOf(rhs.getUB());
        BigInteger minPow;
        BigInteger maxPow;
        if (known.signum() > 0) {
            minPow = ceilDivBig(cLo, known);
            maxPow = floorDivBig(cHi, known);
        } else {
            minPow = ceilDivBig(cHi, known);
            maxPow = floorDivBig(cLo, known);
        }
        if (minPow.compareTo(maxPow) > 0) {
            return true;
        }
        IntVar u = groupVars[uninstIdx];
        int k = groupExps[uninstIdx];
        if ((k & 1) == 0) {
            if (maxPow.signum() < 0) {
                return true;
            }
            long minR = minPow.signum() <= 0 ? 0L : ceilRootCapped(minPow, k);
            long maxR = floorRootCapped(maxPow, k);
            if (minR > maxR) {
                return true;
            }
            if (minR == maxR && !containsLong(u, minR) && !containsLong(u, -minR)) {
                return true;
            }
            return false;
        }
        long minR = oddCeilRootCapped(minPow, k);
        long maxR = oddFloorRootCapped(maxPow, k);
        if (minR > maxR || maxR < u.getLB() || minR > u.getUB()) {
            return true;
        }
        return minR == maxR && !containsLong(u, minR);
    }

    private boolean updateLowerBoundBig(IntVar var, BigInteger lb) throws ContradictionException {
        if (lb.compareTo(BigInteger.valueOf(var.getUB())) > 0) {
            fails();
        }
        if (lb.compareTo(BigInteger.valueOf(var.getLB())) > 0) {
            return var.updateLowerBound(lb.intValueExact(), this);
        }
        return false;
    }

    private boolean updateUpperBoundBig(IntVar var, BigInteger ub) throws ContradictionException {
        if (ub.compareTo(BigInteger.valueOf(var.getLB())) < 0) {
            fails();
        }
        if (ub.compareTo(BigInteger.valueOf(var.getUB())) < 0) {
            return var.updateUpperBound(ub.intValueExact(), this);
        }
        return false;
    }

    private boolean updateBoundsBig(IntVar var, BigInteger lb, BigInteger ub) throws ContradictionException {
        if (lb.compareTo(ub) > 0) {
            fails();
        }
        return updateLowerBoundBig(var, lb) | updateUpperBoundBig(var, ub);
    }

    private boolean updateBoundsLong(IntVar var, long lb, long ub) throws ContradictionException {
        if (lb > ub || lb > var.getUB() || ub < var.getLB()) {
            fails();
        }
        boolean changed = false;
        if (lb > var.getLB()) {
            changed |= var.updateLowerBound((int) lb, this);
        }
        if (ub < var.getUB()) {
            changed |= var.updateUpperBound((int) ub, this);
        }
        return changed;
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        boolean changed;
        do {
            changed = false;
            BigInteger[] prod = productBounds(groupVars, groupExps);
            changed |= updateBoundsBig(product, prod[0], prod[1]);

            BigInteger cLo = BigInteger.valueOf(product.getLB());
            BigInteger cHi = BigInteger.valueOf(product.getUB());
            for (int i = 0; i < groupVars.length; i++) {
                BigInteger[] other = otherProductBounds(groupVars, groupExps, i);
                if (other[0].signum() > 0) {
                    BigInteger minPow = cLo.signum() >= 0
                            ? ceilDivBig(cLo, other[1]) : ceilDivBig(cLo, other[0]);
                    BigInteger maxPow = cHi.signum() >= 0
                            ? floorDivBig(cHi, other[0]) : floorDivBig(cHi, other[1]);
                    if (minPow.compareTo(maxPow) > 0) {
                        fails();
                    }
                    changed |= enforcePowerLower(this, groupVars[i], groupExps[i], minPow);
                    changed |= enforcePowerUpper(this, groupVars[i], groupExps[i], maxPow);
                } else if (other[1].signum() < 0) {
                    BigInteger minPow = cHi.signum() <= 0
                            ? ceilDivBig(cHi, other[0]) : ceilDivBig(cHi, other[1]);
                    BigInteger maxPow = cLo.signum() <= 0
                            ? floorDivBig(cLo, other[1]) : floorDivBig(cLo, other[0]);
                    if (minPow.compareTo(maxPow) > 0) {
                        fails();
                    }
                    changed |= enforcePowerLower(this, groupVars[i], groupExps[i], minPow);
                    changed |= enforcePowerUpper(this, groupVars[i], groupExps[i], maxPow);
                }
            }

            if (product.getLB() > 0 || product.getUB() < 0) {
                long maxAbsProduct = Math.max(Math.abs((long) product.getLB()), Math.abs((long) product.getUB()));
                for (IntVar f : groupVars) {
                    changed |= f.removeValue(0, this);
                }
                long cap = maxAbsProduct + 1L;
                long[] minAbsPow = new long[groupVars.length];
                for (int i = 0; i < groupVars.length; i++) {
                    long lb = groupVars[i].getLB();
                    long ub = groupVars[i].getUB();
                    long base = (lb <= 0L && ub >= 0L) ? 1L : Math.min(Math.abs(lb), Math.abs(ub));
                    long p = 1L;
                    for (int e = 0; e < groupExps[i]; e++) {
                        if (base >= cap || p > cap / base) {
                            p = cap;
                            break;
                        }
                        p *= base;
                    }
                    minAbsPow[i] = p;
                }
                for (int i = 0; i < groupVars.length; i++) {
                    long otherMin = 1L;
                    for (int j = 0; j < groupVars.length; j++) {
                        if (j == i) {
                            continue;
                        }
                        if (minAbsPow[j] >= cap || otherMin > cap / minAbsPow[j]) {
                            otherMin = cap;
                            break;
                        }
                        otherMin *= minAbsPow[j];
                    }
                    long maxPowAbs = maxAbsProduct / otherMin;
                    if (maxPowAbs == 0L) {
                        fails();
                    }
                    long maxFactorAbs = floorRootCapped(BigInteger.valueOf(maxPowAbs), groupExps[i]);
                    if (maxFactorAbs == 0L) {
                        fails();
                    }
                    changed |= updateBoundsLong(groupVars[i], -maxFactorAbs, maxFactorAbs);
                }
            } else if (product.isInstantiatedTo(0)) {
                IntVar soleZero = null;
                boolean multipleZeros = false;
                for (IntVar f : groupVars) {
                    if (f.contains(0)) {
                        if (soleZero == null) {
                            soleZero = f;
                        } else {
                            multipleZeros = true;
                            break;
                        }
                    }
                }
                if (soleZero == null) {
                    fails();
                }
                if (!multipleZeros) {
                    changed |= soleZero.instantiateTo(0, this);
                }
            }
        } while (changed);
    }

    @Override
    public ESat isEntailed() {
        for (IntVar f : groupVars) {
            if (f.isInstantiatedTo(0)) {
                if (product.isInstantiatedTo(0)) {
                    return ESat.TRUE;
                }
                if (!product.contains(0)) {
                    return ESat.FALSE;
                }
                return ESat.UNDEFINED;
            }
        }
        BigInteger[] prod = productBounds(groupVars, groupExps);
        if (prod[1].compareTo(BigInteger.valueOf(product.getLB())) < 0
                || prod[0].compareTo(BigInteger.valueOf(product.getUB())) > 0) {
            return ESat.FALSE;
        }
        if (isSingleUninstantiatedEqualityImpossible(groupVars, groupExps, product)) {
            return ESat.FALSE;
        }
        if (isCompletelyInstantiated()) {
            return ESat.eval(prod[0].equals(BigInteger.valueOf(product.getValue())));
        }
        return ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < factors.length; i++) {
            if (i > 0) {
                sb.append(" * ");
            }
            sb.append(factors[i]);
        }
        return sb.append(" = ").append(product).toString();
    }
}
