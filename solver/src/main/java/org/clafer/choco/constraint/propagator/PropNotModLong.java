package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Exact opposite of {@link PropModLong}: satisfied iff
 * {@code divisor == 0 || dividend % divisor != remainder}, using 64-bit arithmetic.
 */
public class PropNotModLong extends Propagator<IntVar> {

    private final IntVar dividend;
    private final IntVar divisor;
    private final IntVar remainder;

    public PropNotModLong(IntVar dividend, IntVar divisor, IntVar remainder) {
        super(new IntVar[]{dividend, divisor, remainder}, PropagatorPriority.TERNARY, false);
        this.dividend = dividend;
        this.divisor = divisor;
        this.remainder = remainder;
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        if (divisor.isInstantiatedTo(0)) {
            setPassive();
            return;
        }
        if (!divisor.contains(0)) {
            long[] rb = PropModLong.remainderBounds(dividend, divisor);
            if (rb == null || rb[1] < remainder.getLB() || rb[0] > remainder.getUB()) {
                setPassive();
                return;
            }
            if (dividend.isInstantiated() && divisor.isInstantiated()) {
                int rv = (int) ((long) dividend.getValue() % (long) divisor.getValue());
                if (rv < remainder.getLB() || rv > remainder.getUB()) {
                    setPassive();
                    return;
                }
                remainder.removeValue(rv, this);
                if (!remainder.contains(rv)) {
                    setPassive();
                }
                return;
            }
        }
        if (isCompletelyInstantiated()) {
            long dv = divisor.getValue();
            if (dv != 0L && (long) dividend.getValue() % dv == (long) remainder.getValue()) {
                fails();
            }
        }
    }

    @Override
    public ESat isEntailed() {
        if (divisor.isInstantiatedTo(0)) {
            return ESat.TRUE;
        }
        long[] rb = PropModLong.remainderBounds(dividend, divisor);
        if (rb == null || rb[1] < remainder.getLB() || rb[0] > remainder.getUB()) {
            return ESat.TRUE;
        }
        if (dividend.isInstantiated() && divisor.isInstantiated()) {
            long dv = divisor.getValue();
            if (dv == 0L) {
                return ESat.TRUE;
            }
            int rv = (int) ((long) dividend.getValue() % dv);
            if (rv < remainder.getLB() || rv > remainder.getUB() || !remainder.contains(rv)) {
                return ESat.TRUE;
            }
            if (remainder.isInstantiated()) {
                return ESat.FALSE;
            }
        }
        if (isCompletelyInstantiated()) {
            long dv = divisor.getValue();
            return ESat.eval(dv == 0L || (long) dividend.getValue() % dv != (long) remainder.getValue());
        }
        return ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        return dividend + " % " + divisor + " != " + remainder;
    }
}
