package org.clafer.choco.constraint.propagator;

import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.util.ESat;

/**
 * Overflow-safe 64-bit comparison propagator for {@code root * root <op> rhs}
 * without requiring an auxiliary product variable.
 */
public class PropSquareCompareLong extends Propagator<IntVar> {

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

    private final IntVar root;
    private final Op op;
    private final IntVar rhs;

    public PropSquareCompareLong(IntVar root, Op op, IntVar rhs) {
        super(new IntVar[]{root, rhs}, PropagatorPriority.BINARY, false);
        this.root = root;
        this.op = op;
        this.rhs = rhs;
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
            long maxSq = (long) rhs.getUB() - strict;
            if (maxSq < 0L) {
                fails();
            }
            int maxRoot = floorSqrt(maxSq);
            changed |= root.updateBounds(-maxRoot, maxRoot, this);

            long[] sq = squareBounds();
            changed |= updateLowerBoundLong(rhs, sq[0] + strict);
        } while (changed);
    }

    private void propagateLower(long strict) throws ContradictionException {
        boolean changed;
        do {
            changed = false;
            long[] sq = squareBounds();
            changed |= updateUpperBoundLong(rhs, sq[1] - strict);

            long minSq = (long) rhs.getLB() + strict;
            if (minSq > 0L) {
                int minRoot = ceilSqrt(minSq);
                if (root.getUB() < minRoot) {
                    changed |= root.updateUpperBound(-minRoot, this);
                }
                if (root.getLB() > -minRoot) {
                    changed |= root.updateLowerBound(minRoot, this);
                }
            }
        } while (changed);
    }

    private void propagateNotEqual() throws ContradictionException {
        if (rhs.getUB() < 0) {
            setPassive();
            return;
        }
        long[] sq = squareBounds();
        if (sq[1] < rhs.getLB() || sq[0] > rhs.getUB()) {
            setPassive();
            return;
        }
        if (root.isInstantiated()) {
            long r = root.getValue();
            long val = r * r;
            if (val < rhs.getLB() || val > rhs.getUB()) {
                setPassive();
                return;
            }
            rhs.removeValue((int) val, this);
            if (!rhs.contains((int) val)) {
                setPassive();
            }
        } else if (rhs.isInstantiated()) {
            long v = rhs.getValue();
            int r = floorSqrt(v);
            if ((long) r * r != v) {
                setPassive();
                return;
            }
            root.removeValue(r, this);
            if (r != 0) {
                root.removeValue(-r, this);
            }
            if (!root.contains(r) && !root.contains(-r)) {
                setPassive();
            }
        }
    }

    @Override
    public ESat isEntailed() {
        long[] sq = squareBounds();
        return switch (op) {
            case LE -> {
                if (sq[1] <= rhs.getLB()) yield ESat.TRUE;
                if (sq[0] > rhs.getUB()) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case LT -> {
                if (sq[1] <= (long) rhs.getLB() - 1L) yield ESat.TRUE;
                if (sq[0] > (long) rhs.getUB() - 1L) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case GE -> {
                if (sq[0] >= rhs.getUB()) yield ESat.TRUE;
                if (sq[1] < rhs.getLB()) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case GT -> {
                if (sq[0] >= (long) rhs.getUB() + 1L) yield ESat.TRUE;
                if (sq[1] < (long) rhs.getLB() + 1L) yield ESat.FALSE;
                yield ESat.UNDEFINED;
            }
            case NQ -> {
                if (rhs.getUB() < 0 || sq[1] < rhs.getLB() || sq[0] > rhs.getUB()) {
                    yield ESat.TRUE;
                }
                long ylb = Math.max(0L, rhs.getLB());
                int minRoot = ceilSqrt(ylb);
                int maxRoot = floorSqrt(rhs.getUB());
                if (minRoot > maxRoot
                        || (minRoot == maxRoot && !root.contains(minRoot) && !root.contains(-minRoot))) {
                    yield ESat.TRUE;
                }
                if (isCompletelyInstantiated()) {
                    long r = root.getValue();
                    yield ESat.eval(r * r != (long) rhs.getValue());
                }
                yield ESat.UNDEFINED;
            }
        };
    }

    @Override
    public String toString() {
        return root + "^2 " + op.syntax() + " " + rhs;
    }
}
