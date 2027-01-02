package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe truncating integer remainder propagator {@code dividend % divisor = remainder}
 * (with {@code divisor != 0}) using 64-bit arithmetic in both bound propagation and
 * entailment checking. Avoids {@code PropModXY}/{@code PropModXYZ} 32-bit
 * arithmetic on {@code Math.abs(Integer.MIN_VALUE)} and {@code 2 * maxAbsY},
 * which remains in Choco-solver 6.0.5, and avoids scanning wide operand domains.
 */
public class PropModLong extends Propagator<IntVar> {

    private final IntVar dividend;
    private final IntVar divisor;
    private final IntVar remainder;

    public PropModLong(IntVar dividend, IntVar divisor, IntVar remainder) {
        super(new IntVar[]{dividend, divisor, remainder}, PropagatorPriority.TERNARY, false);
        this.dividend = dividend;
        this.divisor = divisor;
        this.remainder = remainder;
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
     * Returns conservative {@code [rMin, rMax]} bounds for {@code dividend % divisor}
     * over non-zero {@code divisor} values, or {@code null} if {@code divisor} has no
     * non-zero values.
     */
    static long[] remainderBounds(IntVar dividend, IntVar divisor) {
        int dLb = divisor.getLB();
        int dUb = divisor.getUB();
        long maxAbsD = 0L;
        if (dLb < 0) {
            int negMax = dUb < 0 ? dUb : divisor.previousValue(0);
            if (negMax >= dLb && negMax < 0) {
                maxAbsD = Math.max(maxAbsD, -(long) dLb);
            }
        }
        if (dUb > 0) {
            int posMin = dLb > 0 ? dLb : divisor.nextValue(0);
            if (posMin > 0 && posMin <= dUb) {
                maxAbsD = Math.max(maxAbsD, (long) dUb);
            }
        }
        if (maxAbsD == 0L) {
            return null;
        }
        long nLo = dividend.getLB();
        long nHi = dividend.getUB();
        long limit = maxAbsD - 1L;
        long rMin;
        long rMax;
        if (nLo >= 0L) {
            rMin = 0L;
            rMax = Math.min(nHi, limit);
        } else if (nHi <= 0L) {
            rMin = Math.max(nLo, -limit);
            rMax = 0L;
        } else {
            rMin = Math.max(nLo, -limit);
            rMax = Math.min(nHi, limit);
        }
        return new long[]{rMin, rMax};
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

    /**
     * Computes exact bounds-consistent {@code [newLo, newHi]} for a non-negative dividend
     * {@code n in [lo, hi]} subject to {@code n % m in [rl, rh]} where {@code m >= 1} and
     * {@code 0 <= rl <= rh < m}. Returns {@code newLo > newHi} when infeasible.
     */
    private static long[] tightenNonNegativeDividend(long lo, long hi, long m, long rl, long rh) {
        long r = lo % m;
        if (r < rl) {
            lo += rl - r;
        } else if (r > rh) {
            lo += (m - r) + rl;
        }
        r = hi % m;
        if (r > rh) {
            hi -= r - rh;
        } else if (r < rl) {
            hi -= r + (m - rh);
        }
        return new long[]{lo, hi};
    }

    /**
     * Computes tightened {@code [newLo, newHi]} for {@code n in [lo, hi]} subject to
     * {@code n % m in [rl, rh]} where {@code m = |divisor| >= 1}, {@code -(m - 1) <= rl <= rh <= m - 1},
     * and {@code [lo, hi]} / {@code [rl, rh]} are already sign-compatible ({@code lo >= 0 => rl >= 0},
     * {@code hi <= 0 => rh <= 0}, {@code lo < 0 < hi => rl <= 0 <= rh}).
     */
    private static long[] tightenDividendForConstMod(long lo, long hi, long m, long rl, long rh) {
        if (lo >= 0L) {
            return tightenNonNegativeDividend(lo, hi, m, rl, rh);
        }
        if (hi <= 0L) {
            long[] pBounds = tightenNonNegativeDividend(-hi, -lo, m, -rh, -rl);
            return new long[]{-pBounds[1], -pBounds[0]};
        }
        // Straddling zero with rl <= 0 <= rh: prune each tail independently.
        long rHi = hi % m;
        if (rHi > rh) {
            hi -= rHi - rh;
        }
        long pHi = -lo;
        long rLo = pHi % m;
        if (rLo > -rl) {
            pHi -= rLo - (-rl);
        }
        return new long[]{-pHi, hi};
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        divisor.removeValue(0, this);
        boolean changed;
        do {
            changed = false;
            long[] rb = remainderBounds(dividend, divisor);
            if (rb == null) {
                fails();
            }
            changed |= updateBoundsLong(remainder, rb[0], rb[1]);

            // Sign and magnitude constraints from remainder back to dividend.
            if (remainder.getLB() > 0) {
                changed |= updateBoundsLong(dividend, remainder.getLB(), dividend.getUB());
            } else if (remainder.getUB() < 0) {
                changed |= updateBoundsLong(dividend, dividend.getLB(), remainder.getUB());
            }

            // When |dividend| < min(|divisor|), dividend % divisor == dividend identically.
            long minAbsD = minAbsNonZero(divisor);
            if (minAbsD == Long.MAX_VALUE) {
                fails();
            }
            if ((long) dividend.getLB() > -minAbsD && (long) dividend.getUB() < minAbsD) {
                changed |= updateBoundsLong(remainder, dividend.getLB(), dividend.getUB());
                changed |= updateBoundsLong(dividend, remainder.getLB(), remainder.getUB());
            }

            // When 0 is excluded from remainder, |divisor| must exceed min(|remainder|).
            if (!remainder.contains(0)) {
                long minAbsR = minAbsNonZero(remainder);
                if (minAbsR < Long.MAX_VALUE) {
                    if (divisor.getLB() >= -minAbsR && divisor.getUB() <= minAbsR) {
                        fails();
                    }
                    if (divisor.getLB() >= -minAbsR) {
                        changed |= updateBoundsLong(divisor, minAbsR + 1L, divisor.getUB());
                    } else if (divisor.getUB() <= minAbsR) {
                        changed |= updateBoundsLong(divisor, divisor.getLB(), -(minAbsR + 1L));
                    }
                }
            }

            // Constant-divisor O(1) bounds consistency: snap dividend endpoints to the nearest
            // values with an allowed remainder, and tighten remainder when dividend lies within
            // a single quotient block of width |divisor|.
            if (divisor.isInstantiated()) {
                long m = Math.abs((long) divisor.getValue());
                if (m == 0L) {
                    fails();
                }
                if (dividend.getLB() >= 0) {
                    changed |= updateBoundsLong(remainder, 0L, m - 1L);
                } else if (dividend.getUB() <= 0) {
                    changed |= updateBoundsLong(remainder, -(m - 1L), 0L);
                }
                if (remainder.getLB() > 0) {
                    changed |= updateBoundsLong(dividend, remainder.getLB(), dividend.getUB());
                } else if (remainder.getUB() < 0) {
                    changed |= updateBoundsLong(dividend, dividend.getLB(), remainder.getUB());
                }
                long rl = remainder.getLB();
                long rh = remainder.getUB();
                long lo = dividend.getLB();
                long hi = dividend.getUB();
                long[] dBounds = tightenDividendForConstMod(lo, hi, m, rl, rh);
                changed |= updateBoundsLong(dividend, dBounds[0], dBounds[1]);

                lo = dividend.getLB();
                hi = dividend.getUB();
                if (lo >= 0L && lo / m == hi / m) {
                    changed |= updateBoundsLong(remainder, lo % m, hi % m);
                } else if (hi <= 0L) {
                    long pLo = -hi;
                    long pHi = -lo;
                    if (pLo / m == pHi / m) {
                        changed |= updateBoundsLong(remainder, -(pHi % m), -(pLo % m));
                    }
                }
            }

            if (dividend.isInstantiated() && divisor.isInstantiated()) {
                long dv = divisor.getValue();
                if (dv == 0L) {
                    fails();
                }
                long rv = (long) dividend.getValue() % dv;
                if (rv < remainder.getLB() || rv > remainder.getUB()) {
                    fails();
                }
                remainder.instantiateTo((int) rv, this);
                setPassive();
                return;
            }
        } while (changed);
    }

    @Override
    public ESat isEntailed() {
        if (divisor.isInstantiatedTo(0)) {
            return ESat.FALSE;
        }
        long[] rb = remainderBounds(dividend, divisor);
        if (rb == null || rb[1] < remainder.getLB() || rb[0] > remainder.getUB()) {
            return ESat.FALSE;
        }
        if (divisor.isInstantiated()) {
            long m = Math.abs((long) divisor.getValue());
            long effRl = Math.max(remainder.getLB(), rb[0]);
            long effRh = Math.min(remainder.getUB(), rb[1]);
            long effLo = dividend.getLB();
            long effHi = dividend.getUB();
            if (effRl > 0L) {
                effLo = Math.max(effLo, effRl);
            } else if (effRh < 0L) {
                effHi = Math.min(effHi, effRh);
            }
            if (effLo > effHi) {
                return ESat.FALSE;
            }
            long[] dBounds = tightenDividendForConstMod(effLo, effHi, m, effRl, effRh);
            if (dBounds[0] > dBounds[1]) {
                return ESat.FALSE;
            }
        }
        if (dividend.isInstantiated() && divisor.isInstantiated()) {
            long dv = divisor.getValue();
            if (dv == 0L) {
                return ESat.FALSE;
            }
            int rv = (int) ((long) dividend.getValue() % dv);
            if (rv < remainder.getLB() || rv > remainder.getUB() || !remainder.contains(rv)) {
                return ESat.FALSE;
            }
            if (remainder.isInstantiated()) {
                return ESat.TRUE;
            }
        }
        if (isCompletelyInstantiated()) {
            long dv = divisor.getValue();
            return ESat.eval(dv != 0L && (long) dividend.getValue() % dv == (long) remainder.getValue());
        }
        return ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        return dividend + " % " + divisor + " = " + remainder;
    }
}
