package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe truncating integer division propagator {@code dividend / divisor = quotient}
 * (with {@code divisor != 0}) using 64-bit arithmetic in both bound propagation and
 * entailment checking. Avoids {@code PropDivXYZ}'s boundary loss (still present in Choco-solver 6.0.5) near
 * {@link Integer#MIN_VALUE} that drops valid lowest dividends such as
 * {@code -2147483647 / 2 = -1073741823}.
 */
public class PropDivLong extends Propagator<IntVar> {

    private final IntVar dividend;
    private final IntVar divisor;
    private final IntVar quotient;

    public PropDivLong(IntVar dividend, IntVar divisor, IntVar quotient) {
        super(new IntVar[]{dividend, divisor, quotient}, PropagatorPriority.TERNARY, false);
        this.dividend = dividend;
        this.divisor = divisor;
        this.quotient = quotient;
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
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

    /**
     * Exact {@code [min, max]} of {@code n / d} over {@code n in [nLo, nHi]} and
     * non-zero {@code d} in {@code divisor}'s bounds (excluding 0), or {@code null}
     * if no non-zero divisor exists.
     */
    static long[] quotientBounds(IntVar dividend, IntVar divisor) {
        long nLo = dividend.getLB();
        long nHi = dividend.getUB();
        int dLb = divisor.getLB();
        int dUb = divisor.getUB();
        long qMin = Long.MAX_VALUE;
        long qMax = Long.MIN_VALUE;

        // Negative divisor slice [dLb, negMax]
        if (dLb < 0) {
            int negMax = dUb < 0 ? dUb : divisor.previousValue(0);
            if (negMax >= dLb && negMax < 0) {
                long[] cs = {nLo / dLb, nLo / negMax, nHi / dLb, nHi / negMax};
                for (long v : cs) {
                    if (v < qMin) qMin = v;
                    if (v > qMax) qMax = v;
                }
            }
        }
        // Positive divisor slice [posMin, dUb]
        if (dUb > 0) {
            int posMin = dLb > 0 ? dLb : divisor.nextValue(0);
            if (posMin > 0 && posMin <= dUb) {
                long[] cs = {nLo / posMin, nLo / dUb, nHi / posMin, nHi / dUb};
                for (long v : cs) {
                    if (v < qMin) qMin = v;
                    if (v > qMax) qMax = v;
                }
            }
        }
        if (qMin > qMax) {
            return null;
        }
        return new long[]{qMin, qMax};
    }

    private static long minDividendFor(long q, long d) {
        long prod = q * d;
        long rem = Math.abs(d) - 1L;
        if (q > 0L) {
            return d > 0L ? prod : prod - rem;
        }
        if (q < 0L) {
            return d > 0L ? prod - rem : prod;
        }
        return -rem;
    }

    private static long maxDividendFor(long q, long d) {
        long prod = q * d;
        long rem = Math.abs(d) - 1L;
        if (q > 0L) {
            return d > 0L ? prod + rem : prod;
        }
        if (q < 0L) {
            return d > 0L ? prod : prod + rem;
        }
        return rem;
    }

    private boolean tightenDividend() throws ContradictionException {
        int dLb = divisor.getLB();
        int dUb = divisor.getUB();
        int qLb = quotient.getLB();
        int qUb = quotient.getUB();

        long[] dPoints = collectSignSliceEndpoints(dLb, dUb, divisor, false);
        long[] qPoints = collectSignSliceEndpoints(qLb, qUb, quotient, true);

        long nMin = Long.MAX_VALUE;
        long nMax = Long.MIN_VALUE;
        for (long d : dPoints) {
            for (long q : qPoints) {
                long lo = minDividendFor(q, d);
                long hi = maxDividendFor(q, d);
                if (lo < nMin) nMin = lo;
                if (hi > nMax) nMax = hi;
            }
        }
        return updateBoundsLong(dividend, nMin, nMax);
    }

    /**
     * Returns representative endpoints of the negative, zero (if {@code includeZero}),
     * and positive slices of {@code var}.
     */
    private static long[] collectSignSliceEndpoints(int lb, int ub, IntVar var, boolean includeZero) {
        long[] buf = new long[5];
        int count = 0;
        if (lb < 0) {
            int negMax = ub < 0 ? ub : var.previousValue(0);
            if (negMax >= lb && negMax < 0) {
                buf[count++] = lb;
                if (negMax != lb) {
                    buf[count++] = negMax;
                }
            }
        }
        if (includeZero && var.contains(0)) {
            buf[count++] = 0L;
        }
        if (ub > 0) {
            int posMin = lb > 0 ? lb : var.nextValue(0);
            if (posMin > 0 && posMin <= ub) {
                buf[count++] = posMin;
                if (ub != posMin) {
                    buf[count++] = ub;
                }
            }
        }
        long[] out = new long[count];
        System.arraycopy(buf, 0, out, 0, count);
        return out;
    }

    private static long minAbsNonZero(IntVar var) {
        int lb = var.getLB();
        int ub = var.getUB();
        long minAbs = Long.MAX_VALUE;
        if (lb < 0) {
            int negMax = ub < 0 ? ub : var.previousValue(0);
            if (negMax >= lb && negMax < 0) {
                minAbs = Math.min(minAbs, -(long) negMax);
            }
        }
        if (ub > 0) {
            int posMin = lb > 0 ? lb : var.nextValue(0);
            if (posMin > 0 && posMin <= ub) {
                minAbs = Math.min(minAbs, (long) posMin);
            }
        }
        return minAbs;
    }

    private boolean tightenDivisor() throws ContradictionException {
        int qLb = quotient.getLB();
        int qUb = quotient.getUB();
        if (quotient.contains(0)) {
            // When q = 0 is allowed, any d with |d| > |n| works; only prune if n cannot be 0
            // and all |d| <= min(|n|) fails when q can ONLY be 0.
            if (qLb == 0 && qUb == 0) {
                if (dividend.contains(0)) {
                    return false;
                }
                long minAbsN = minAbsNonZero(dividend);
                if (minAbsN == Long.MAX_VALUE) {
                    return false;
                }
                // Require |d| >= minAbsN + 1
                boolean changed = false;
                long forbiddenHi = Math.min(minAbsN, divisor.getUB());
                long forbiddenLo = Math.max(-minAbsN, divisor.getLB());
                if (forbiddenLo <= forbiddenHi) {
                    if (divisor.getLB() >= -minAbsN && divisor.getUB() <= minAbsN) {
                        fails();
                    }
                    if (divisor.getLB() >= -minAbsN) {
                        changed |= updateBoundsLong(divisor, minAbsN + 1L, divisor.getUB());
                    } else if (divisor.getUB() <= minAbsN) {
                        changed |= updateBoundsLong(divisor, divisor.getLB(), -(minAbsN + 1L));
                    }
                }
                return changed;
            }
            return false;
        }

        // Here 0 is NOT in quotient, so dividend cannot be 0 either.
        long dMin = Long.MAX_VALUE;
        long dMax = Long.MIN_VALUE;

        // Slice combinations of non-zero dividend [n1, n2] and non-zero quotient [q1, q2].
        int nLb = dividend.getLB();
        int nUb = dividend.getUB();
        long[][] nSlices = nonZeroSlices(nLb, nUb, dividend);
        long[][] qSlices = nonZeroSlices(qLb, qUb, quotient);
        for (long[] ns : nSlices) {
            long absNLo = Math.min(Math.abs(ns[0]), Math.abs(ns[1]));
            long absNHi = Math.max(Math.abs(ns[0]), Math.abs(ns[1]));
            boolean nNeg = ns[0] < 0;
            for (long[] qs : qSlices) {
                long absQLo = Math.min(Math.abs(qs[0]), Math.abs(qs[1]));
                long absQHi = Math.max(Math.abs(qs[0]), Math.abs(qs[1]));
                boolean qNeg = qs[0] < 0;
                // |n| / (|q| + 1) + 1 <= |d| <= |n| / |q|
                long absDLo = absNLo / (absQHi + 1L) + 1L;
                long absDHi = absNHi / absQLo;
                if (absDLo > absDHi) {
                    continue;
                }
                if (nNeg == qNeg) {
                    // d > 0
                    if (absDLo < dMin) dMin = absDLo;
                    if (absDHi > dMax) dMax = absDHi;
                } else {
                    // d < 0
                    if (-absDHi < dMin) dMin = -absDHi;
                    if (-absDLo > dMax) dMax = -absDLo;
                }
            }
        }
        return updateBoundsLong(divisor, dMin, dMax);
    }

    private static long[][] nonZeroSlices(int lb, int ub, IntVar var) {
        long[][] buf = new long[2][];
        int count = 0;
        if (lb < 0) {
            int negMax = ub < 0 ? ub : var.previousValue(0);
            if (negMax >= lb && negMax < 0) {
                buf[count++] = new long[]{lb, negMax};
            }
        }
        if (ub > 0) {
            int posMin = lb > 0 ? lb : var.nextValue(0);
            if (posMin > 0 && posMin <= ub) {
                buf[count++] = new long[]{posMin, ub};
            }
        }
        long[][] out = new long[count][];
        System.arraycopy(buf, 0, out, 0, count);
        return out;
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        divisor.removeValue(0, this);
        boolean changed;
        do {
            changed = false;
            long[] qb = quotientBounds(dividend, divisor);
            if (qb == null) {
                fails();
            }
            changed |= updateBoundsLong(quotient, qb[0], qb[1]);
            changed |= tightenDividend();
            changed |= tightenDivisor();
        } while (changed);
    }

    @Override
    public ESat isEntailed() {
        if (divisor.isInstantiatedTo(0)) {
            return ESat.FALSE;
        }
        long[] qb = quotientBounds(dividend, divisor);
        if (qb == null || qb[1] < quotient.getLB() || qb[0] > quotient.getUB()) {
            return ESat.FALSE;
        }
        if (!divisor.contains(0) && qb[0] == qb[1]
                && qb[0] >= Integer.MIN_VALUE && qb[0] <= Integer.MAX_VALUE
                && quotient.isInstantiatedTo((int) qb[0])) {
            return ESat.TRUE;
        }
        if (isCompletelyInstantiated()) {
            long dv = divisor.getValue();
            return ESat.eval(dv != 0L && (long) dividend.getValue() / dv == (long) quotient.getValue());
        }
        return ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        return dividend + " / " + divisor + " = " + quotient;
    }
}
