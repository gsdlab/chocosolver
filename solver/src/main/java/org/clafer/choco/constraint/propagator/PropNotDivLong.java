package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Exact opposite of {@link PropDivLong}: satisfied iff
 * {@code divisor == 0 || dividend / divisor != quotient}, using 64-bit arithmetic.
 */
public class PropNotDivLong extends Propagator<IntVar> {

    private final IntVar dividend;
    private final IntVar divisor;
    private final IntVar quotient;

    public PropNotDivLong(IntVar dividend, IntVar divisor, IntVar quotient) {
        super(new IntVar[]{dividend, divisor, quotient}, PropagatorPriority.TERNARY, false);
        this.dividend = dividend;
        this.divisor = divisor;
        this.quotient = quotient;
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
            long[] qb = PropDivLong.quotientBounds(dividend, divisor);
            if (qb == null || qb[1] < quotient.getLB() || qb[0] > quotient.getUB()) {
                setPassive();
                return;
            }
            if (qb[0] == qb[1]) {
                long q = qb[0];
                if (q < quotient.getLB() || q > quotient.getUB()) {
                    setPassive();
                    return;
                }
                quotient.removeValue((int) q, this);
                if (!quotient.contains((int) q)) {
                    setPassive();
                }
                return;
            }
        }
        if (isCompletelyInstantiated()) {
            long dv = divisor.getValue();
            if (dv != 0L && (long) dividend.getValue() / dv == (long) quotient.getValue()) {
                fails();
            }
        }
    }

    @Override
    public ESat isEntailed() {
        if (divisor.isInstantiatedTo(0)) {
            return ESat.TRUE;
        }
        long[] qb = PropDivLong.quotientBounds(dividend, divisor);
        if (qb == null || qb[1] < quotient.getLB() || qb[0] > quotient.getUB()) {
            return ESat.TRUE;
        }
        if (!divisor.contains(0) && qb[0] == qb[1]
                && qb[0] >= Integer.MIN_VALUE && qb[0] <= Integer.MAX_VALUE
                && quotient.isInstantiatedTo((int) qb[0])) {
            return ESat.FALSE;
        }
        if (isCompletelyInstantiated()) {
            long dv = divisor.getValue();
            return ESat.eval(dv == 0L || (long) dividend.getValue() / dv != (long) quotient.getValue());
        }
        return ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        return dividend + " / " + divisor + " != " + quotient;
    }
}
