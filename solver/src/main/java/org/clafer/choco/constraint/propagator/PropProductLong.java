package org.clafer.choco.constraint.propagator;

import java.math.BigInteger;
import java.util.LinkedHashSet;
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
 */
public class PropProductLong extends Propagator<IntVar> {

    private final IntVar[] factors;
    private final IntVar product;

    public PropProductLong(IntVar[] factors, IntVar product) {
        super(uniqueVars(factors, product), PropagatorPriority.TERNARY, false);
        this.factors = factors.clone();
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

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
    }

    static BigInteger[] productBounds(IntVar[] factors) {
        BigInteger lo = BigInteger.ONE;
        BigInteger hi = BigInteger.ONE;
        for (IntVar f : factors) {
            BigInteger a = BigInteger.valueOf(f.getLB());
            BigInteger b = BigInteger.valueOf(f.getUB());
            BigInteger p1 = lo.multiply(a);
            BigInteger p2 = lo.multiply(b);
            BigInteger p3 = hi.multiply(a);
            BigInteger p4 = hi.multiply(b);
            lo = p1.min(p2).min(p3.min(p4));
            hi = p1.max(p2).max(p3.max(p4));
        }
        return new BigInteger[]{lo, hi};
    }

    static BigInteger[] otherProductBounds(IntVar[] factors, int skip) {
        BigInteger lo = BigInteger.ONE;
        BigInteger hi = BigInteger.ONE;
        for (int i = 0; i < factors.length; i++) {
            if (i == skip) {
                continue;
            }
            BigInteger a = BigInteger.valueOf(factors[i].getLB());
            BigInteger b = BigInteger.valueOf(factors[i].getUB());
            BigInteger p1 = lo.multiply(a);
            BigInteger p2 = lo.multiply(b);
            BigInteger p3 = hi.multiply(a);
            BigInteger p4 = hi.multiply(b);
            lo = p1.min(p2).min(p3.min(p4));
            hi = p1.max(p2).max(p3.max(p4));
        }
        return new BigInteger[]{lo, hi};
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
            BigInteger[] prod = productBounds(factors);
            changed |= updateBoundsBig(product, prod[0], prod[1]);

            if (product.getLB() > 0 || product.getUB() < 0) {
                long maxAbsProduct = Math.max(Math.abs((long) product.getLB()), Math.abs((long) product.getUB()));
                for (IntVar f : factors) {
                    changed |= f.removeValue(0, this);
                }
                long[] minAbs = new long[factors.length];
                for (int i = 0; i < factors.length; i++) {
                    long lb = factors[i].getLB();
                    long ub = factors[i].getUB();
                    minAbs[i] = (lb <= 0L && ub >= 0L) ? 1L : Math.min(Math.abs(lb), Math.abs(ub));
                }
                long cap = maxAbsProduct + 1L;
                for (int i = 0; i < factors.length; i++) {
                    long otherMin = 1L;
                    for (int j = 0; j < factors.length; j++) {
                        if (j == i) {
                            continue;
                        }
                        if (minAbs[j] >= cap || otherMin > cap / minAbs[j]) {
                            otherMin = cap;
                            break;
                        }
                        otherMin *= minAbs[j];
                    }
                    long maxFactorAbs = maxAbsProduct / otherMin;
                    if (maxFactorAbs == 0L) {
                        fails();
                    }
                    changed |= updateBoundsLong(factors[i], -maxFactorAbs, maxFactorAbs);
                }
                BigInteger cLo = BigInteger.valueOf(product.getLB());
                BigInteger cHi = BigInteger.valueOf(product.getUB());
                for (int i = 0; i < factors.length; i++) {
                    BigInteger[] other = otherProductBounds(factors, i);
                    if (other[0].signum() > 0) {
                        BigInteger minF = cLo.signum() >= 0
                                ? ceilDivBig(cLo, other[1]) : ceilDivBig(cLo, other[0]);
                        BigInteger maxF = cHi.signum() >= 0
                                ? floorDivBig(cHi, other[0]) : floorDivBig(cHi, other[1]);
                        changed |= updateBoundsBig(factors[i], minF, maxF);
                    } else if (other[1].signum() < 0) {
                        BigInteger minF = cHi.signum() <= 0
                                ? ceilDivBig(cHi, other[0]) : ceilDivBig(cHi, other[1]);
                        BigInteger maxF = cLo.signum() <= 0
                                ? floorDivBig(cLo, other[1]) : floorDivBig(cLo, other[0]);
                        changed |= updateBoundsBig(factors[i], minF, maxF);
                    }
                }
            } else if (product.isInstantiatedTo(0)) {
                IntVar soleZero = null;
                boolean multipleZeros = false;
                for (IntVar f : factors) {
                    if (f.contains(0)) {
                        if (soleZero == null) {
                            soleZero = f;
                        } else if (soleZero != f) {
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
        for (IntVar f : factors) {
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
        BigInteger[] prod = productBounds(factors);
        if (prod[1].compareTo(BigInteger.valueOf(product.getLB())) < 0
                || prod[0].compareTo(BigInteger.valueOf(product.getUB())) > 0) {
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
