package org.clafer.ir;

import java.util.Arrays;
import org.clafer.common.Check;
import org.clafer.domain.BoolDomain;

/**
 *
 * @author jimmy
 */
public class IrAcyclic extends IrAbstractBool {

    private final IrIntExpr[] edges;
    private final boolean allowAbsent;

    public IrAcyclic(IrIntExpr[] edges, BoolDomain domain) {
        this(edges, false, domain);
    }

    public IrAcyclic(IrIntExpr[] edges, boolean allowAbsent, BoolDomain domain) {
        super(domain);
        this.edges = Check.noNullsNotEmpty(edges);
        this.allowAbsent = allowAbsent;
    }

    public IrIntExpr[] getEdges() {
        return edges;
    }

    public boolean isAllowAbsent() {
        return allowAbsent;
    }

    @Override
    public IrBoolExpr negate() {
        return new IrNot(this, getDomain().invert());
    }

    @Override
    public boolean isNegative() {
        return false;
    }

    @Override
    public <A, B> B accept(IrBoolExprVisitor<A, B> visitor, A a) {
        return visitor.visit(this, a);
    }

    @Override
    public <A, B> B accept(IrIntExprVisitor<A, B> visitor, A a) {
        return visitor.visit(this, a);
    }

    @Override
    public boolean equals(Object obj) {
        if (obj instanceof IrAcyclic) {
            IrAcyclic other = (IrAcyclic) obj;
            return allowAbsent == other.allowAbsent
                    && Arrays.equals(edges, other.edges)
                    && super.equals(other);
        }
        return false;
    }

    @Override
    public int hashCode() {
        return 739 * Arrays.hashCode(edges) + (allowAbsent ? 1 : 0);
    }

    @Override
    public String toString() {
        return (allowAbsent ? "rootedAcyclic(" : "acyclic(") + Arrays.toString(edges) + ")";
    }
}
