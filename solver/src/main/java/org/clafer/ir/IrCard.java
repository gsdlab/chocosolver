package org.clafer.ir;

import org.clafer.common.Check;
import org.clafer.domain.Domain;

/**
 *
 * @author jimmy
 */
public class IrCard extends IrAbstractInt {

    private final IrSetExpr set;

    IrCard(IrSetExpr set, Domain domain) {
        super(domain);
        this.set = Check.notNull(set);
    }

    public IrSetExpr getSet() {
        return set;
    }

    @Override
    public boolean isConstant() {
        return super.isConstant()
                && !(set instanceof IrSetElement elem && !elem.hasInBoundsIndex());
    }

    @Override
    public <A, B> B accept(IrIntExprVisitor<A, B> visitor, A a) {
        return visitor.visit(this, a);
    }

    @Override
    public boolean equals(Object obj) {
        if (obj instanceof IrCard) {
            IrCard other = (IrCard) obj;
            return set.equals(other.set);
        }
        return false;
    }

    @Override
    public int hashCode() {
        return 31 * set.hashCode();
    }

    @Override
    public String toString() {
        return "|" + set + "|";
    }
}
