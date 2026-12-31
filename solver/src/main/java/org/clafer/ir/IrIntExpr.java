package org.clafer.ir;

import java.math.BigInteger;
import org.clafer.domain.Domain;

/**
 * An immutable expression that evaluates to an integer.
 *
 * @author jimmy
 */
public interface IrIntExpr extends IrExpr {

    /**
     * Domain cannot be empty.
     *
     * @return the domain of values this expression can take
     */
    public Domain getDomain();

    /**
     * @return {@code getDomain().getLowBound()}
     */
    public int getLowBound();

    /**
     * @return {@code getDomain().getHighBound()}
     */
    public int getHighBound();

    /**
     * Exact mathematical lower bound of this expression in 64-bit arithmetic.
     * Equals {@link #getLowBound()} whenever {@link #hasExactIntDomain()} is
     * {@code true}.
     *
     * @return exact lower bound in {@code long}
     */
    public default long getLowBoundLong() {
        return getLowBound();
    }

    /**
     * Exact mathematical upper bound of this expression in 64-bit arithmetic.
     * Equals {@link #getHighBound()} whenever {@link #hasExactIntDomain()} is
     * {@code true}.
     *
     * @return exact upper bound in {@code long}
     */
    public default long getHighBoundLong() {
        return getHighBound();
    }

    /**
     * Exact mathematical lower bound of this expression without width overflow.
     *
     * @return exact lower bound as {@link BigInteger}
     */
    public default BigInteger getLowBoundBig() {
        return BigInteger.valueOf(getLowBoundLong());
    }

    /**
     * Exact mathematical upper bound of this expression without width overflow.
     *
     * @return exact upper bound as {@link BigInteger}
     */
    public default BigInteger getHighBoundBig() {
        return BigInteger.valueOf(getHighBoundLong());
    }

    /**
     * Whether {@link #getDomain()} is a sound over-approximation of all
     * mathematical values this expression can take without clamping or omitting
     * values outside {@code [Integer.MIN_VALUE, Integer.MAX_VALUE - 1]}.
     *
     * @return {@code true} if {@link #getDomain()} covers all possible values
     */
    public default boolean hasExactIntDomain() {
        return true;
    }

    /**
     * Dynamic dispatch on the visitor.
     *
     * @param <A> the parameter type
     * @param <B> the return type
     * @param visitor the visitor
     * @param a the parameter
     * @return the return value
     */
    public <A, B> B accept(IrIntExprVisitor<A, B> visitor, A a);
}
