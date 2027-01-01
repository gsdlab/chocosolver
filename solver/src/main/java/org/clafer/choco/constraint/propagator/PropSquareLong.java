package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe square propagator {@code product = root * root} using 64-bit
 * arithmetic, including entailment checks on wide root domains
 * ({@code |root| >= 46341}). Prunes {@code root} immediately to
 * {@code [-floorSqrt(product.UB), floorSqrt(product.UB)]} and works with
 * Clafer's exact square-comparison opposite when reified.
 */
public class PropSquareLong extends Propagator<IntVar> {

    private final IntVar product;
    private final IntVar root;

    public PropSquareLong(IntVar product, IntVar root) {
        super(new IntVar[]{product, root}, PropagatorPriority.BINARY, false);
        this.product = product;
        this.root = root;
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.boundAndInst();
    }

    private static int floorSqrt(long n) {
        long r = (long) Math.sqrt(n);
        while ((r + 1L) * (r + 1L) <= n) {
            r++;
        }
        while (r * r > n) {
            r--;
        }
        return (int) r;
    }

    private static int ceilSqrt(long n) {
        int r = floorSqrt(n);
        return (long) r * r < n ? r + 1 : r;
    }

    private long[] squareBounds() {
        long xlb = root.getLB();
        long xub = root.getUB();
        if (xlb <= 0L && xub >= 0L) {
            return new long[]{0L, Math.max(xlb * xlb, xub * xub)};
        }
        if (xlb > 0L) {
            return new long[]{xlb * xlb, xub * xub};
        }
        return new long[]{xub * xub, xlb * xlb};
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        boolean changed;
        do {
            if (product.getUB() < 0) {
                fails();
            }
            changed = product.updateLowerBound(0, this);

            int maxRoot = floorSqrt(product.getUB());
            changed |= root.updateBounds(-maxRoot, maxRoot, this);

            long ylb = product.getLB();
            if (ylb > 0L) {
                int minRoot = ceilSqrt(ylb);
                if (root.getUB() < minRoot) {
                    changed |= root.updateUpperBound(-minRoot, this);
                }
                if (root.getLB() > -minRoot) {
                    changed |= root.updateLowerBound(minRoot, this);
                }
            }

            long[] sq = squareBounds();
            if (sq[0] > product.getUB() || sq[1] < product.getLB()) {
                fails();
            }
            if (sq[0] > product.getLB()) {
                changed |= product.updateLowerBound((int) sq[0], this);
            }
            if (sq[1] < product.getUB()) {
                changed |= product.updateUpperBound((int) sq[1], this);
            }
        } while (changed);
    }

    @Override
    public ESat isEntailed() {
        if (product.getUB() < 0) {
            return ESat.FALSE;
        }
        long[] sq = squareBounds();
        if (sq[1] < product.getLB() || sq[0] > product.getUB()) {
            return ESat.FALSE;
        }
        long ylb = Math.max(0L, product.getLB());
        int minRoot = ceilSqrt(ylb);
        int maxRoot = floorSqrt(product.getUB());
        if (minRoot > maxRoot) {
            return ESat.FALSE;
        }
        if (minRoot == maxRoot && !root.contains(minRoot) && !root.contains(-minRoot)) {
            return ESat.FALSE;
        }
        if (isCompletelyInstantiated()) {
            long r = root.getValue();
            return ESat.eval(r * r == product.getValue());
        }
        return ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        return product + " = " + root + "^2";
    }
}
