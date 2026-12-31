package org.clafer.choco.constraint;

import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.binary.PropEqualX_Y;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.SetVar;
import org.chocosolver.util.ESat;
import org.clafer.choco.constraint.propagator.PropSetEqual;
import org.clafer.choco.constraint.propagator.PropSetNotEqual;
import org.clafer.choco.constraint.propagator.PropUtil;

/**
 *
 * @author jimmy
 */
public class SetEquality extends Constraint {

    private final SetVar left, right;
    private final IntVar leftCard, rightCard;
    private final boolean equal;

    public SetEquality(SetVar left, IntVar leftCard, boolean equal, SetVar right, IntVar rightCard) {
        super(equal ? "setEqual" : "setNotEqual", equal
                ? new Propagator[]{new PropSetEqual(left, right), new PropEqualX_Y(leftCard, rightCard)}
                : new Propagator[]{new PropSetNotEqual(left, right)});
        this.left = left;
        this.leftCard = leftCard;
        this.equal = equal;
        this.right = right;
        this.rightCard = rightCard;
    }

    @Override
    public Constraint makeOpposite() {
        return new SetEquality(left, leftCard, !equal, right, rightCard);
    }

    @Override
    public ESat isSatisfied() {
        ESat satisfied = super.isSatisfied();
        if (ESat.UNDEFINED.equals(satisfied)) {
            int unionSize = PropUtil.unionSize(left.getLB(), right.getLB());
            int intersectionSize = PropUtil.intersectionSize(left.getUB(), right.getUB());
            int minCard = Math.max(unionSize, Math.max(leftCard.getLB(), rightCard.getLB()));
            int maxCard = Math.min(intersectionSize, Math.min(leftCard.getUB(), rightCard.getUB()));
            if (minCard > maxCard) {
                return ESat.eval(!equal);
            }
            int possibleCard = leftCard.nextValue(minCard - 1);
            while (possibleCard <= maxCard && !rightCard.contains(possibleCard)) {
                possibleCard = leftCard.nextValue(possibleCard);
            }
            if (possibleCard > maxCard) {
                return ESat.eval(!equal);
            }
        }
        return satisfied;
    }
}
