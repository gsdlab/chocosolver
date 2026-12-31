package org.clafer.choco.constraint.propagator;

import java.math.BigInteger;
import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe n-ary multiplication comparison propagator
 * {@code factors[0] * ... * factors[n-1] <op> rhs} using exact
 * {@link BigInteger} arithmetic without requiring auxiliary product variables.
 * Repeated factor variables are grouped by multiplicity ({@code x^k}) so even
 * powers preserve non-negativity and wide powers prune via exact {@code k}-th
 * roots without domain enumeration blowup.
 */
public class PropProductCompareLong extends Propagator<IntVar> {

    private final IntVar[] factors;
    private final IntVar[] groupVars;
    private final int[] groupExps;
    private final PropMulCompareLong.Op op;
    private final IntVar rhs;

    public PropProductCompareLong(IntVar[] factors, PropMulCompareLong.Op op, IntVar rhs) {
        super(PropProductLong.uniqueVars(factors, rhs), PropagatorPriority.TERNARY, false);
        this.factors = factors.clone();
        PropProductLong.GroupedFactors grouped = PropProductLong.groupFactors(factors);
        this.groupVars = grouped.vars;
        this.groupExps = grouped.exps;
        this.op = op;
        this.rhs = rhs;
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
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

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        switch (op) {
            case LE, LT -> propagateUpper(op == PropMulCompareLong.Op.LT ? BigInteger.ONE : BigInteger.ZERO);
            case GE, GT -> propagateLower(op == PropMulCompareLong.Op.GT ? BigInteger.ONE : BigInteger.ZERO);
            case NQ -> propagateNotEqual();
        }
    }

    private void propagateUpper(BigInteger strict) throws ContradictionException {
        boolean changed;
        do {
            changed = false;
            BigInteger[] prod = PropProductLong.productBounds(groupVars, groupExps);
            changed |= updateLowerBoundBig(rhs, prod[0].add(strict));

            BigInteger upper = BigInteger.valueOf(rhs.getUB()).subtract(strict);
            if (upper.signum() < 0) {
                for (IntVar f : groupVars) {
                    changed |= f.removeValue(0, this);
                }
            }
            for (int i = 0; i < groupVars.length; i++) {
                BigInteger[] other = PropProductLong.otherProductBounds(groupVars, groupExps, i);
                if (other[0].signum() > 0) {
                    BigInteger maxPow = upper.signum() >= 0
                            ? PropProductLong.floorDivBig(upper, other[0])
                            : PropProductLong.floorDivBig(upper, other[1]);
                    changed |= PropProductLong.enforcePowerUpper(this, groupVars[i], groupExps[i], maxPow);
                } else if (other[1].signum() < 0) {
                    BigInteger minPow = upper.signum() >= 0
                            ? PropProductLong.ceilDivBig(upper, other[1])
                            : PropProductLong.ceilDivBig(upper, other[0]);
                    changed |= PropProductLong.enforcePowerLower(this, groupVars[i], groupExps[i], minPow);
                }
            }
        } while (changed);
    }

    private void propagateLower(BigInteger strict) throws ContradictionException {
        boolean changed;
        do {
            changed = false;
            BigInteger[] prod = PropProductLong.productBounds(groupVars, groupExps);
            changed |= updateUpperBoundBig(rhs, prod[1].subtract(strict));

            BigInteger lower = BigInteger.valueOf(rhs.getLB()).add(strict);
            if (lower.signum() > 0) {
                for (IntVar f : groupVars) {
                    changed |= f.removeValue(0, this);
                }
            }
            for (int i = 0; i < groupVars.length; i++) {
                BigInteger[] other = PropProductLong.otherProductBounds(groupVars, groupExps, i);
                if (other[0].signum() > 0) {
                    BigInteger minPow = lower.signum() > 0
                            ? PropProductLong.ceilDivBig(lower, other[1])
                            : PropProductLong.ceilDivBig(lower, other[0]);
                    changed |= PropProductLong.enforcePowerLower(this, groupVars[i], groupExps[i], minPow);
                } else if (other[1].signum() < 0) {
                    BigInteger maxPow = lower.signum() > 0
                            ? PropProductLong.floorDivBig(lower, other[0])
                            : PropProductLong.floorDivBig(lower, other[1]);
                    changed |= PropProductLong.enforcePowerUpper(this, groupVars[i], groupExps[i], maxPow);
                }
            }
        } while (changed);
    }

    private void propagateNotEqual() throws ContradictionException {
        BigInteger[] prod = PropProductLong.productBounds(groupVars, groupExps);
        if (prod[1].compareTo(BigInteger.valueOf(rhs.getLB())) < 0
                || prod[0].compareTo(BigInteger.valueOf(rhs.getUB())) > 0) {
            setPassive();
            return;
        }
        for (IntVar f : groupVars) {
            if (f.isInstantiatedTo(0)) {
                rhs.removeValue(0, this);
                if (!rhs.contains(0)) {
                    setPassive();
                }
                return;
            }
        }
        int uninstIdx = -1;
        int uninstCount = 0;
        for (int i = 0; i < groupVars.length; i++) {
            if (!groupVars[i].isInstantiated()) {
                uninstIdx = i;
                uninstCount++;
            }
        }
        if (uninstCount == 0) {
            BigInteger p = prod[0];
            if (p.compareTo(BigInteger.valueOf(rhs.getLB())) < 0
                    || p.compareTo(BigInteger.valueOf(rhs.getUB())) > 0) {
                setPassive();
                return;
            }
            int pv = p.intValueExact();
            rhs.removeValue(pv, this);
            if (!rhs.contains(pv)) {
                setPassive();
            }
        } else if (uninstCount == 1 && rhs.isInstantiated()) {
            IntVar unknown = groupVars[uninstIdx];
            int exp = groupExps[uninstIdx];
            BigInteger known = BigInteger.ONE;
            for (int i = 0; i < groupVars.length; i++) {
                if (i != uninstIdx) {
                    known = known.multiply(BigInteger.valueOf(groupVars[i].getValue()).pow(groupExps[i]));
                }
            }
            BigInteger target = BigInteger.valueOf(rhs.getValue());
            BigInteger[] qr = target.divideAndRemainder(known);
            if (qr[1].signum() != 0) {
                setPassive();
                return;
            }
            BigInteger q = qr[0];
            if ((exp & 1) == 0) {
                if (q.signum() < 0) {
                    setPassive();
                    return;
                }
                long r = PropProductLong.floorRootCapped(q, exp);
                if (r > PropProductLong.MAX_INT_ABS || !BigInteger.valueOf(r).pow(exp).equals(q)) {
                    setPassive();
                    return;
                }
                if (r >= unknown.getLB() && r <= unknown.getUB()) {
                    unknown.removeValue((int) r, this);
                }
                if (r != 0L && -r >= unknown.getLB() && -r <= unknown.getUB()) {
                    unknown.removeValue((int) -r, this);
                }
                if (!PropProductLong.containsLong(unknown, r) && !PropProductLong.containsLong(unknown, -r)) {
                    setPassive();
                }
            } else {
                long absR = PropProductLong.floorRootCapped(q.abs(), exp);
                if (absR > PropProductLong.MAX_INT_ABS || !BigInteger.valueOf(absR).pow(exp).equals(q.abs())) {
                    setPassive();
                    return;
                }
                long root = q.signum() < 0 ? -absR : absR;
                if (root < unknown.getLB() || root > unknown.getUB()) {
                    setPassive();
                    return;
                }
                int rv = (int) root;
                unknown.removeValue(rv, this);
                if (!unknown.contains(rv)) {
                    setPassive();
                }
            }
        }
    }

    @Override
    public ESat isEntailed() {
        BigInteger[] prod = PropProductLong.productBounds(groupVars, groupExps);
        BigInteger rhsLo = BigInteger.valueOf(rhs.getLB());
        BigInteger rhsHi = BigInteger.valueOf(rhs.getUB());
        return switch (op) {
            case LE -> {
                if (prod[1].compareTo(rhsLo) <= 0) yield ESat.TRUE;
                if (prod[0].compareTo(rhsHi) > 0) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case LT -> {
                if (prod[1].compareTo(rhsLo.subtract(BigInteger.ONE)) <= 0) yield ESat.TRUE;
                if (prod[0].compareTo(rhsHi.subtract(BigInteger.ONE)) > 0) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case GE -> {
                if (prod[0].compareTo(rhsHi) >= 0) yield ESat.TRUE;
                if (prod[1].compareTo(rhsLo) < 0) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case GT -> {
                if (prod[0].compareTo(rhsHi.add(BigInteger.ONE)) >= 0) yield ESat.TRUE;
                if (prod[1].compareTo(rhsLo.add(BigInteger.ONE)) < 0) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case NQ -> {
                if (prod[1].compareTo(rhsLo) < 0 || prod[0].compareTo(rhsHi) > 0) {
                    yield ESat.TRUE;
                }
                for (IntVar f : groupVars) {
                    if (f.isInstantiatedTo(0)) {
                        if (rhs.isInstantiatedTo(0)) {
                            yield ESat.FALSE;
                        }
                        if (!rhs.contains(0)) {
                            yield ESat.TRUE;
                        }
                        yield ESat.UNDEFINED;
                    }
                }
                if (PropProductLong.isSingleUninstantiatedEqualityImpossible(groupVars, groupExps, rhs)) {
                    yield ESat.TRUE;
                }
                if (isCompletelyInstantiated()) {
                    yield ESat.eval(!prod[0].equals(BigInteger.valueOf(rhs.getValue())));
                }
                yield ESat.UNDEFINED;
            }
        };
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
        return sb.append(' ').append(op.syntax()).append(' ').append(rhs).toString();
    }
}
