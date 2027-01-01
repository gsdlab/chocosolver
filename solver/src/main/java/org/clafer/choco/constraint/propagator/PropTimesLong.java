package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe ternary multiplication propagator {@code a * b = product} using
 * 64-bit arithmetic in both propagation and entailment checking. Unlike Choco-solver's
 * built-in {@code PropTimesNaiveWithLong}, {@link #isEntailed()} uses 64-bit
 * multiplication (avoiding 32-bit wraparound such as {@code 65536 * 65536 == 0})
 * and detects disjoint product bounds immediately when reified.
 */
public class PropTimesLong extends Propagator<IntVar> {

    private final IntVar a;
    private final IntVar b;
    private final IntVar product;

    public PropTimesLong(IntVar a, IntVar b, IntVar product) {
        super(new IntVar[]{a, b, product}, PropagatorPriority.TERNARY, false);
        this.a = a;
        this.b = b;
        this.product = product;
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
    }

    static long ceilDiv(long num, long den) {
        long q = num / den;
        long r = num % den;
        if (r != 0L && (num ^ den) > 0L) {
            q++;
        }
        return q;
    }

    static long[] productBounds(IntVar x, IntVar y) {
        long xLo = x.getLB();
        long xHi = x.getUB();
        long yLo = y.getLB();
        long yHi = y.getUB();
        long p1 = xLo * yLo;
        long p2 = xLo * yHi;
        long p3 = xHi * yLo;
        long p4 = xHi * yHi;
        return new long[]{
            Math.min(Math.min(p1, p2), Math.min(p3, p4)),
            Math.max(Math.max(p1, p2), Math.max(p3, p4))
        };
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

    private boolean tightenFactor(IntVar target, IntVar other) throws ContradictionException {
        long cLo = product.getLB();
        long cHi = product.getUB();
        long oLo = other.getLB();
        long oHi = other.getUB();
        if (oLo > 0L) {
            long minT = cLo >= 0L ? ceilDiv(cLo, oHi) : ceilDiv(cLo, oLo);
            long maxT = cHi >= 0L ? Math.floorDiv(cHi, oLo) : Math.floorDiv(cHi, oHi);
            return updateBoundsLong(target, minT, maxT);
        }
        if (oHi < 0L) {
            long minT = cHi <= 0L ? ceilDiv(cHi, oLo) : ceilDiv(cHi, oHi);
            long maxT = cLo <= 0L ? Math.floorDiv(cLo, oHi) : Math.floorDiv(cLo, oLo);
            return updateBoundsLong(target, minT, maxT);
        }
        if (cLo > 0L || cHi < 0L) {
            boolean changed = other.removeValue(0, this);
            if (other.getLB() > 0 || other.getUB() < 0) {
                return true;
            }
            long maxAbs = Math.max(Math.abs(cLo), Math.abs(cHi));
            return changed | updateBoundsLong(target, -maxAbs, maxAbs);
        }
        return false;
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        boolean changed;
        do {
            changed = false;
            long[] prod = productBounds(a, b);
            changed |= updateBoundsLong(product, prod[0], prod[1]);
            changed |= tightenFactor(a, b);
            changed |= tightenFactor(b, a);
        } while (changed);
    }

    @Override
    public ESat isEntailed() {
        long[] prod = productBounds(a, b);
        if (prod[1] < product.getLB() || prod[0] > product.getUB()) {
            return ESat.FALSE;
        }
        if (a.isInstantiatedTo(0) || b.isInstantiatedTo(0)) {
            if (product.isInstantiatedTo(0)) {
                return ESat.TRUE;
            }
            if (!product.contains(0)) {
                return ESat.FALSE;
            }
        }
        if (product.isInstantiated()) {
            long pv = product.getValue();
            if (a.isInstantiated()) {
                long av = a.getValue();
                if (av != 0L) {
                    if (pv % av != 0L) {
                        return ESat.FALSE;
                    }
                    long q = pv / av;
                    if (q < b.getLB() || q > b.getUB() || !b.contains((int) q)) {
                        return ESat.FALSE;
                    }
                }
            }
            if (b.isInstantiated()) {
                long bv = b.getValue();
                if (bv != 0L) {
                    if (pv % bv != 0L) {
                        return ESat.FALSE;
                    }
                    long q = pv / bv;
                    if (q < a.getLB() || q > a.getUB() || !a.contains((int) q)) {
                        return ESat.FALSE;
                    }
                }
            }
        }
        if (isCompletelyInstantiated()) {
            return ESat.eval((long) a.getValue() * (long) b.getValue() == (long) product.getValue());
        }
        return ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        return a + " * " + b + " = " + product;
    }
}
