package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe 64-bit comparison propagator for {@code a * b <op> rhs}
 * without requiring an auxiliary product variable.
 */
public class PropMulCompareLong extends Propagator<IntVar> {

    public enum Op {
        LE("<="),
        LT("<"),
        GE(">="),
        GT(">"),
        NQ("!=");

        private final String syntax;

        Op(String syntax) {
            this.syntax = syntax;
        }

        public String syntax() {
            return syntax;
        }

        public Op negate() {
            return switch (this) {
                case LE -> GT;
                case LT -> GE;
                case GE -> LT;
                case GT -> LE;
                case NQ -> throw new IllegalStateException("Negation of NQ is EQ");
            };
        }
    }

    private final IntVar a;
    private final IntVar b;
    private final Op op;
    private final IntVar rhs;

    public PropMulCompareLong(IntVar a, IntVar b, Op op, IntVar rhs) {
        super(new IntVar[]{a, b, rhs}, PropagatorPriority.TERNARY, false);
        this.a = a;
        this.b = b;
        this.op = op;
        this.rhs = rhs;
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
    }

    private boolean updateLowerBoundLong(IntVar var, long lb) throws ContradictionException {
        if (lb > var.getUB()) {
            fails();
        }
        if (lb > var.getLB()) {
            return var.updateLowerBound((int) lb, this);
        }
        return false;
    }

    private boolean updateUpperBoundLong(IntVar var, long ub) throws ContradictionException {
        if (ub < var.getLB()) {
            fails();
        }
        if (ub < var.getUB()) {
            return var.updateUpperBound((int) ub, this);
        }
        return false;
    }

    private boolean tightenFactorUpper(IntVar target, IntVar other, long upper) throws ContradictionException {
        long oLo = other.getLB();
        long oHi = other.getUB();
        if (oLo > 0L) {
            long maxT = upper >= 0L ? Math.floorDiv(upper, oLo) : Math.floorDiv(upper, oHi);
            return updateUpperBoundLong(target, maxT);
        }
        if (oHi < 0L) {
            long minT = upper >= 0L ? PropTimesLong.ceilDiv(upper, oHi) : PropTimesLong.ceilDiv(upper, oLo);
            return updateLowerBoundLong(target, minT);
        }
        if (upper < 0L) {
            return other.removeValue(0, this);
        }
        return false;
    }

    private boolean tightenFactorLower(IntVar target, IntVar other, long lower) throws ContradictionException {
        long oLo = other.getLB();
        long oHi = other.getUB();
        if (oLo > 0L) {
            long minT = lower > 0L ? PropTimesLong.ceilDiv(lower, oHi) : PropTimesLong.ceilDiv(lower, oLo);
            return updateLowerBoundLong(target, minT);
        }
        if (oHi < 0L) {
            long maxT = lower > 0L ? Math.floorDiv(lower, oLo) : Math.floorDiv(lower, oHi);
            return updateUpperBoundLong(target, maxT);
        }
        if (lower > 0L) {
            return other.removeValue(0, this);
        }
        return false;
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        switch (op) {
            case LE, LT -> propagateUpper(op == Op.LT ? 1L : 0L);
            case GE, GT -> propagateLower(op == Op.GT ? 1L : 0L);
            case NQ -> propagateNotEqual();
        }
    }

    private void propagateUpper(long strict) throws ContradictionException {
        boolean changed;
        do {
            changed = false;
            long[] prod = PropTimesLong.productBounds(a, b);
            changed |= updateLowerBoundLong(rhs, prod[0] + strict);

            long maxProd = (long) rhs.getUB() - strict;
            changed |= tightenFactorUpper(a, b, maxProd);
            changed |= tightenFactorUpper(b, a, maxProd);
        } while (changed);
    }

    private void propagateLower(long strict) throws ContradictionException {
        boolean changed;
        do {
            changed = false;
            long[] prod = PropTimesLong.productBounds(a, b);
            changed |= updateUpperBoundLong(rhs, prod[1] - strict);

            long minProd = (long) rhs.getLB() + strict;
            changed |= tightenFactorLower(a, b, minProd);
            changed |= tightenFactorLower(b, a, minProd);
        } while (changed);
    }

    private void propagateNotEqual() throws ContradictionException {
        long[] prod = PropTimesLong.productBounds(a, b);
        if (prod[1] < rhs.getLB() || prod[0] > rhs.getUB()) {
            setPassive();
            return;
        }
        if (a.isInstantiatedTo(0) || b.isInstantiatedTo(0)) {
            rhs.removeValue(0, this);
            if (!rhs.contains(0)) {
                setPassive();
            }
            return;
        }
        if (a.isInstantiated() && b.isInstantiated()) {
            long p = (long) a.getValue() * (long) b.getValue();
            if (p < rhs.getLB() || p > rhs.getUB()) {
                setPassive();
                return;
            }
            rhs.removeValue((int) p, this);
            if (!rhs.contains((int) p)) {
                setPassive();
            }
        } else if (a.isInstantiated() && rhs.isInstantiated()) {
            propagateNotEqualWithFactor(a.getValue(), b, rhs.getValue());
        } else if (b.isInstantiated() && rhs.isInstantiated()) {
            propagateNotEqualWithFactor(b.getValue(), a, rhs.getValue());
        }
    }

    private void propagateNotEqualWithFactor(long known, IntVar unknown, long target) throws ContradictionException {
        if (known == 0L) {
            if (target == 0L) {
                fails();
            }
            setPassive();
            return;
        }
        if (target % known != 0L) {
            setPassive();
            return;
        }
        long q = target / known;
        if (q < unknown.getLB() || q > unknown.getUB()) {
            setPassive();
            return;
        }
        unknown.removeValue((int) q, this);
        if (!unknown.contains((int) q)) {
            setPassive();
        }
    }

    @Override
    public ESat isEntailed() {
        long[] prod = PropTimesLong.productBounds(a, b);
        return switch (op) {
            case LE -> {
                if (prod[1] <= rhs.getLB()) yield ESat.TRUE;
                if (prod[0] > rhs.getUB()) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case LT -> {
                if (prod[1] <= (long) rhs.getLB() - 1L) yield ESat.TRUE;
                if (prod[0] > (long) rhs.getUB() - 1L) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case GE -> {
                if (prod[0] >= rhs.getUB()) yield ESat.TRUE;
                if (prod[1] < rhs.getLB()) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case GT -> {
                if (prod[0] >= (long) rhs.getUB() + 1L) yield ESat.TRUE;
                if (prod[1] < (long) rhs.getLB() + 1L) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case NQ -> {
                if (prod[1] < rhs.getLB() || prod[0] > rhs.getUB()) {
                    yield ESat.TRUE;
                }
                if (a.isInstantiatedTo(0) || b.isInstantiatedTo(0)) {
                    if (rhs.isInstantiatedTo(0)) {
                        yield ESat.FALSE;
                    }
                    if (!rhs.contains(0)) {
                        yield ESat.TRUE;
                    }
                }
                if (isCompletelyInstantiated()) {
                    yield ESat.eval((long) a.getValue() * (long) b.getValue() != (long) rhs.getValue());
                }
                yield ESat.UNDEFINED;
            }
        };
    }

    @Override
    public String toString() {
        return a + " * " + b + " " + op.syntax() + " " + rhs;
    }
}
