package org.clafer.ir;

import java.math.BigInteger;
import org.clafer.common.Check;
import org.clafer.domain.Domain;

/**
 * multiplicand * multiplier
 *
 * @author jimmy
 */
public class IrMul extends IrAbstractInt {

    /**
     * Multiplication is internally represented as a binary operation unlike
     * addition and subtraction. The reason is that this makes optimizing for
     * Choco-solver easier.
     */
    private final IrIntExpr multiplicand, multiplier;
    /**
     * The intRange explicitly limits the domain of the multiplication. That is
     * it must be the case that domain is a subset of intRange. This intRange
     * needs to be stored so that any rewriting of the multiplication will
     * remember the limit. Note that this limit is only a recommendation and is
     * typically set by the end user to avoid excessive memory usage.
     */
    private final Domain intRange;
    private final long exactLow;
    private final long exactHigh;
    private final BigInteger exactLowBig;
    private final BigInteger exactHighBig;
    private final boolean exactIntDomain;

    private static final BigInteger MIN_LONG = BigInteger.valueOf(Long.MIN_VALUE);
    private static final BigInteger MAX_LONG = BigInteger.valueOf(Long.MAX_VALUE);

    IrMul(IrIntExpr multiplicand, IrIntExpr multiplier, Domain intRange, Domain domain) {
        this(multiplicand, multiplier, intRange, domain,
                domain.getLowBound(), domain.getHighBound(), true);
    }

    IrMul(IrIntExpr multiplicand, IrIntExpr multiplier, Domain intRange, Domain domain,
            long exactLow, long exactHigh, boolean exactIntDomain) {
        super(domain);
        this.multiplicand = Check.notNull(multiplicand);
        this.multiplier = Check.notNull(multiplier);
        this.intRange = intRange;
        this.exactLow = exactLow;
        this.exactHigh = exactHigh;
        this.exactLowBig = null;
        this.exactHighBig = null;
        this.exactIntDomain = exactIntDomain;
    }

    IrMul(IrIntExpr multiplicand, IrIntExpr multiplier, Domain intRange, Domain domain,
            BigInteger exactLowBig, BigInteger exactHighBig) {
        super(domain);
        this.multiplicand = Check.notNull(multiplicand);
        this.multiplier = Check.notNull(multiplier);
        this.intRange = intRange;
        this.exactLowBig = Check.notNull(exactLowBig);
        this.exactHighBig = Check.notNull(exactHighBig);
        this.exactLow = exactLowBig.max(MIN_LONG).min(MAX_LONG).longValue();
        this.exactHigh = exactHighBig.max(MIN_LONG).min(MAX_LONG).longValue();
        this.exactIntDomain = false;
    }

    public IrIntExpr getMultiplicand() {
        return multiplicand;
    }

    public IrIntExpr getMultiplier() {
        return multiplier;
    }

    public Domain getIntRange() {
        return intRange;
    }

    @Override
    public long getLowBoundLong() {
        return exactLow;
    }

    @Override
    public long getHighBoundLong() {
        return exactHigh;
    }

    @Override
    public BigInteger getLowBoundBig() {
        return exactLowBig != null ? exactLowBig : BigInteger.valueOf(exactLow);
    }

    @Override
    public BigInteger getHighBoundBig() {
        return exactHighBig != null ? exactHighBig : BigInteger.valueOf(exactHigh);
    }

    @Override
    public boolean hasExactIntDomain() {
        return exactIntDomain;
    }

    @Override
    public boolean isConstant() {
        return exactIntDomain && super.isConstant();
    }

    @Override
    public <A, B> B accept(IrIntExprVisitor< A, B> visitor, A a) {
        return visitor.visit(this, a);
    }

    @Override
    public boolean equals(Object obj) {
        if (obj instanceof IrMul) {
            IrMul other = (IrMul) obj;
            return multiplicand.equals(other.multiplicand) && multiplier.equals(other.multiplier)
                    && intRange.equals(other.intRange);
        }
        return false;
    }

    @Override
    public int hashCode() {
        return multiplicand.hashCode() ^ multiplier.hashCode() ^ intRange.hashCode();
    }

    @Override
    public String toString() {
        return "(" + multiplicand + ") * (" + multiplier + ")";
    }
}
