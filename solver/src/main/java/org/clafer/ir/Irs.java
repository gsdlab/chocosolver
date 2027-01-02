package org.clafer.ir;

import gnu.trove.TIntCollection;
import gnu.trove.set.TIntSet;
import gnu.trove.set.hash.TIntHashSet;
import gnu.trove.stack.TIntStack;
import gnu.trove.stack.array.TIntArrayStack;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashSet;
import java.util.List;
import java.util.Optional;
import java.util.PrimitiveIterator;
import java.util.Set;
import org.clafer.common.UnsatisfiableException;
import org.clafer.common.IntegerRangeException;
import org.clafer.common.Util;
import org.clafer.domain.Domain;
import static org.clafer.domain.Domain.constantDomain;
import org.clafer.domain.Domains;
import static org.clafer.domain.Domains.EmptyDomain;
import static org.clafer.domain.Domains.NegativeOneDomain;
import static org.clafer.domain.Domains.TrueFalseDomain;
import static org.clafer.domain.Domains.ZeroOneDomain;
import static org.clafer.domain.Domains.boundDomain;
import static org.clafer.domain.Domains.enumDomain;
import static org.clafer.domain.Domains.enumDomains;
import static org.clafer.domain.Domains.fromToDomain;

/**
 * Import this class to access all IR building functions.
 * <pre>
 * import static org.clafer.ast.Asts.*;
 * </pre>
 *
 * @author jimmy
 */
public class Irs {

    private Irs() {
    }

    /**
     *******************
     *
     * Boolean
     *
     *******************
     */
    public static final IrBoolVar True = new IrBoolVar(true);
    public static final IrBoolVar False = new IrBoolVar(false);

    public static IrBoolVar constant(boolean value) {
        return value ? True : False;
    }

    public static IrBoolVar bool(String name) {
        return new IrBoolVar(name, TrueFalseDomain);
    }

    public static IrBoolExpr not(IrBoolExpr proposition) {
        if (proposition.isConstant()) {
            // Reverse the boolean
            return proposition.getDomain().isTrue() ? False : True;
        }
        return proposition.negate();
    }

    public static IrBoolExpr and(Collection<? extends IrBoolExpr> operands) {
        return and(operands.toArray(new IrBoolExpr[operands.size()]));
    }

    public static IrBoolExpr and(IrBoolExpr... operands) {
        boolean hasNestedAnd = false;
        int nonTrueCount = 0;
        IrBoolExpr single = null;
        for (int i = 0; i < operands.length; i++) {
            IrBoolExpr operand = operands[i];
            if (operand.getDomain().isFalse()) {
                return False;
            }
            if (operand instanceof IrAnd) {
                hasNestedAnd = true;
            } else if (!operand.getDomain().isTrue()) {
                nonTrueCount++;
                single = operand;
            }
        }
        if (!hasNestedAnd) {
            if (nonTrueCount == 0) {
                return True;
            }
            if (nonTrueCount == 1) {
                return single;
            }
            IrBoolExpr[] filtered = new IrBoolExpr[nonTrueCount];
            int j = 0;
            for (int i = 0; i < operands.length; i++) {
                IrBoolExpr operand = operands[i];
                if (!operand.getDomain().isTrue()) {
                    filtered[j++] = operand;
                }
            }
            return new IrAnd(filtered, TrueFalseDomain);
        }
        List<IrBoolExpr> flatten = new ArrayList<>(operands.length);
        for (IrBoolExpr operand : operands) {
            if (operand instanceof IrAnd) {
                // Invariant: No nested IrAnd
                flatten.addAll(Arrays.asList(((IrAnd) operand).getOperands()));
            } else {
                flatten.add(operand);
            }
        }
        List<IrBoolExpr> filter = new ArrayList<>(flatten.size());
        for (IrBoolExpr operand : flatten) {
            if (operand.getDomain().isFalse()) {
                return False;
            }
            if (!operand.getDomain().isTrue()) {
                filter.add(operand);
            }
        }
        switch (filter.size()) {
            case 0:
                return True;
            case 1:
                return filter.get(0);
            default:
                return new IrAnd(filter.toArray(new IrBoolExpr[filter.size()]), TrueFalseDomain);
        }
    }

    public static IrBoolExpr lone(Collection<? extends IrBoolExpr> operands) {
        return lone(operands.toArray(new IrBoolExpr[operands.size()]));
    }

    public static IrBoolExpr lone(IrBoolExpr... operands) {
        List<IrBoolExpr> filter = new ArrayList<>(operands.length);
        int count = 0;
        for (IrBoolExpr operand : operands) {
            if (operand.getDomain().isTrue()) {
                count++;
                if (count > 1) {
                    return False;
                }
            } else if (!operand.getDomain().isFalse()) {
                filter.add(operand);
            }
        }
        assert count == 0 || count == 1;
        switch (filter.size()) {
            case 0:
                return True;
            case 1:
                return count == 0 ? True : not(filter.get(0));
            default:
                IrBoolExpr[] f = filter.toArray(new IrBoolExpr[filter.size()]);
                return count == 0
                        ? new IrLone(f, TrueFalseDomain)
                        : not(or(f));
        }
    }

    public static IrBoolExpr one(Collection<? extends IrBoolExpr> operands) {
        return one(operands.toArray(new IrBoolExpr[operands.size()]));
    }

    public static IrBoolExpr one(IrBoolExpr... operands) {
        List<IrBoolExpr> filter = new ArrayList<>(operands.length);
        int count = 0;
        for (IrBoolExpr operand : operands) {
            if (operand.getDomain().isTrue()) {
                count++;
                if (count > 1) {
                    return False;
                }
            } else if (!operand.getDomain().isFalse()) {
                filter.add(operand);
            }
        }
        assert count == 0 || count == 1;
        switch (filter.size()) {
            case 0:
                return count == 0 ? False : True;
            case 1:
                return count == 0 ? filter.get(0) : not(filter.get(0));
            case 2:
                return count == 0
                        ? xor(filter.get(0), filter.get(1))
                        : and(not(filter.get(0)), not(filter.get(1)));
            default:
                IrBoolExpr[] f = filter.toArray(new IrBoolExpr[filter.size()]);
                return count == 0
                        ? new IrOne(f, TrueFalseDomain)
                        : not(or(f));
        }
    }

    public static IrBoolExpr or(Collection<? extends IrBoolExpr> operands) {
        return or(operands.toArray(new IrBoolExpr[operands.size()]));
    }

    public static IrBoolExpr or(IrBoolExpr... operands) {
        boolean hasNestedOr = false;
        int nonFalseCount = 0;
        IrBoolExpr single = null;
        for (int i = 0; i < operands.length; i++) {
            IrBoolExpr operand = operands[i];
            if (operand.getDomain().isTrue()) {
                return True;
            }
            if (operand instanceof IrOr) {
                hasNestedOr = true;
            } else if (!operand.getDomain().isFalse()) {
                nonFalseCount++;
                single = operand;
            }
        }
        if (!hasNestedOr) {
            if (nonFalseCount == 0) {
                return False;
            }
            if (nonFalseCount == 1) {
                return single;
            }
            IrBoolExpr[] filtered = new IrBoolExpr[nonFalseCount];
            int j = 0;
            for (int i = 0; i < operands.length; i++) {
                IrBoolExpr operand = operands[i];
                if (!operand.getDomain().isFalse()) {
                    filtered[j++] = operand;
                }
            }
            return new IrOr(filtered, TrueFalseDomain);
        }
        List<IrBoolExpr> flatten = new ArrayList<>(operands.length);
        for (IrBoolExpr operand : operands) {
            if (operand instanceof IrOr) {
                // Invariant: No nested IrOr
                flatten.addAll(Arrays.asList(((IrOr) operand).getOperands()));
            } else {
                flatten.add(operand);
            }
        }
        List<IrBoolExpr> filter = new ArrayList<>(flatten.size());
        for (IrBoolExpr operand : flatten) {
            if (operand.getDomain().isTrue()) {
                return True;
            }
            if (!operand.getDomain().isFalse()) {
                filter.add(operand);
            }
        }
        switch (filter.size()) {
            case 0:
                return False;
            case 1:
                return filter.get(0);
            default:
                return new IrOr(filter.toArray(new IrBoolExpr[filter.size()]), TrueFalseDomain);
        }
    }

    public static IrBoolExpr implies(IrBoolExpr antecedent, IrBoolExpr consequent) {
        return or(not(antecedent), consequent);
    }

    public static IrBoolExpr ifThenElse(IrBoolExpr antecedent, IrBoolExpr consequent, IrBoolExpr alternative) {
        if (antecedent.getDomain().isTrue()) {
            return consequent;
        }
        if (antecedent.getDomain().isFalse()) {
            return alternative;
        }
        if (consequent.getDomain().isTrue()) {
            return or(antecedent, alternative);
        }
        if (consequent.getDomain().isFalse()) {
            return and(antecedent.negate(), alternative);
        }
        if (alternative.getDomain().isTrue()) {
            return or(antecedent.negate(), consequent);
        }
        if (alternative.getDomain().isFalse()) {
            return and(antecedent, consequent);
        }
        return new IrIfThenElse(antecedent, consequent, alternative, TrueFalseDomain);
    }

    public static IrBoolExpr ifOnlyIf(IrBoolExpr left, IrBoolExpr right) {
        if (left.equals(right)) {
            return True;
        }
        if (left.getDomain().isTrue()) {
            return right;
        }
        if (left.getDomain().isFalse()) {
            return not(right);
        }
        if (right.getDomain().isTrue()) {
            return left;
        }
        if (right.getDomain().isFalse()) {
            return not(left);
        }
        if (left.isNegative() && right.isNegative()) {
            return new IrIfOnlyIf(left.negate(), right.negate(), TrueFalseDomain);
        }
        return new IrIfOnlyIf(left, right, TrueFalseDomain);
    }

    public static IrBoolExpr xor(IrBoolExpr left, IrBoolExpr right) {
        if (left.getDomain().isTrue()) {
            return not(right);
        }
        if (left.getDomain().isFalse()) {
            return right;
        }
        if (right.getDomain().isTrue()) {
            return not(left);
        }
        if (right.getDomain().isFalse()) {
            return left;
        }
        if (left.isNegative()) {
            return ifOnlyIf(left.negate(), right);
        }
        if (right.isNegative()) {
            return ifOnlyIf(left, right.negate());
        }
        return new IrIfOnlyIf(left, right.negate(), TrueFalseDomain);
    }

    public static IrBoolExpr compare(int left, IrCompare.Op op, IrIntExpr right) {
        return compare(constant(left), op, right);
    }

    public static IrBoolExpr compare(IrIntExpr left, IrCompare.Op op, int right) {
        return compare(left, op, constant(right));
    }

    private static final BigInteger MIN_INT_BIG = BigInteger.valueOf(Integer.MIN_VALUE);
    private static final BigInteger MAX_INT_MINUS_1_BIG = BigInteger.valueOf(Integer.MAX_VALUE - 1);
    private static final BigInteger MAX_INT_MINUS_2_BIG = BigInteger.valueOf(Integer.MAX_VALUE - 2);

    private static IrMul wideMul(IrIntExpr multiplicand, IrIntExpr multiplier, Domain intRange,
            BigInteger exactLowBig, BigInteger exactHighBig) {
        int satLow = exactLowBig.max(MIN_INT_BIG).min(MAX_INT_MINUS_2_BIG).intValue();
        int satHigh = exactHighBig.max(BigInteger.valueOf(satLow + 1L)).min(MAX_INT_MINUS_1_BIG).intValue();
        return new IrMul(multiplicand, multiplier, intRange, boundDomain(satLow, satHigh),
                exactLowBig, exactHighBig);
    }

    public static boolean hasRepresentableIntSpan(IrIntExpr expr) {
        if (!expr.hasExactIntDomain()) {
            return false;
        }
        long lb = expr.getLowBound();
        long ub = expr.getHighBound();
        return lb > Integer.MIN_VALUE && ub < Integer.MAX_VALUE && ub - lb < Integer.MAX_VALUE;
    }

    public static IrIntExpr requireExactIntDomain(IrIntExpr expr, String context) {
        if (!expr.hasExactIntDomain()) {
            throw new IntegerRangeException("Choco-solver " + context + " requires bounds ["
                    + expr.getLowBoundBig() + ", " + expr.getHighBoundBig()
                    + "] outside the representable integer range [" + Integer.MIN_VALUE
                    + ", " + (Integer.MAX_VALUE - 1)
                    + "]. Use smaller integer bounds/constants or --backend z3.");
        }
        return expr;
    }

    private static void requireExactIntDomain(IrIntExpr[] exprs, String context) {
        for (IrIntExpr expr : exprs) {
            requireExactIntDomain(expr, context);
        }
    }

    private static long ceilDiv(long num, long den) {
        long q = num / den;
        long r = num % den;
        if (r != 0L && (num ^ den) > 0L) {
            q++;
        }
        return q;
    }

    private static IrBoolExpr reduceScaledWideCompare(IrMul mul, IrCompare.Op op, int k, boolean mulOnRight) {
        int c;
        IrIntExpr inner;
        if (mul.getMultiplicand().isConstant()) {
            c = mul.getMultiplicand().getLowBound();
            inner = mul.getMultiplier();
        } else if (mul.getMultiplier().isConstant()) {
            c = mul.getMultiplier().getLowBound();
            inner = mul.getMultiplicand();
        } else {
            return null;
        }
        if (c == 0 || c == 1 || c == -1) {
            return null;
        }
        switch (op) {
            case Equal:
                if (k % c != 0) {
                    return False;
                }
                return equal(inner, constant((int) ((long) k / c)));
            case NotEqual:
                if (k % c != 0) {
                    return True;
                }
                return notEqual(inner, constant((int) ((long) k / c)));
            case LessThanEqual:
                if (!mulOnRight) {
                    // c * inner <= k
                    return c > 0
                            ? lessThanEqual(inner, constant((int) Math.floorDiv((long) k, (long) c)))
                            : greaterThanEqual(inner, constant((int) ceilDiv((long) k, (long) c)));
                } else {
                    // k <= c * inner
                    return c > 0
                            ? greaterThanEqual(inner, constant((int) ceilDiv((long) k, (long) c)))
                            : lessThanEqual(inner, constant((int) Math.floorDiv((long) k, (long) c)));
                }
            default:
                return null;
        }
    }

    public static IrBoolExpr compare(IrIntExpr left, IrCompare.Op op, IrIntExpr right) {
        if (left instanceof IrMul mul && !mul.hasExactIntDomain() && right.isConstant()) {
            IrBoolExpr reduced = reduceScaledWideCompare(mul, op, right.getLowBound(), false);
            if (reduced != null) {
                return reduced;
            }
        }
        if (right instanceof IrMul mul && !mul.hasExactIntDomain() && left.isConstant()) {
            IrBoolExpr reduced = reduceScaledWideCompare(mul, op, left.getLowBound(), true);
            if (reduced != null) {
                return reduced;
            }
        }
        Domain leftDomain = left.getDomain();
        Domain rightDomain = right.getDomain();
        boolean bothExact = left.hasExactIntDomain() && right.hasExactIntDomain();
        // False folds also need defined operands: an outer negation can turn
        // them into satisfiable constraints that would otherwise lose validity.
        switch (op) {
            case Equal:
                if (left.equals(right)) {
                    return IrUtil.isAlwaysDefined(left) ? True : new IrCompare(left, op, right, TrueFalseDomain);
                }
                if (bothExact) {
                    if (!leftDomain.intersects(rightDomain)) {
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? False : new IrCompare(left, op, right, TrueFalseDomain);
                    }
                } else if (left.getHighBoundBig().compareTo(right.getLowBoundBig()) < 0
                        || left.getLowBoundBig().compareTo(right.getHighBoundBig()) > 0) {
                    return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                            ? False : new IrCompare(left, op, right, TrueFalseDomain);
                }
                if (left instanceof IrBoolExpr && right instanceof IrBoolExpr) {
                    return ifOnlyIf((IrBoolExpr) left, (IrBoolExpr) right);
                }
                if (left instanceof IrCard card && card.getSet() instanceof IrSetUnion union
                        && right.isConstant() && right.getLowBound() == 0) {
                    return unionIsEmpty(union);
                }
                if (right instanceof IrCard card && card.getSet() instanceof IrSetUnion union
                        && left.isConstant() && left.getLowBound() == 0) {
                    return unionIsEmpty(union);
                }
                break;
            case NotEqual:
                if (left.equals(right)) {
                    return IrUtil.isAlwaysDefined(left) ? False : new IrCompare(left, op, right, TrueFalseDomain);
                }
                if (bothExact) {
                    if (!leftDomain.intersects(rightDomain)) {
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? True : new IrCompare(left, op, right, TrueFalseDomain);
                    }
                } else if (left.getHighBoundBig().compareTo(right.getLowBoundBig()) < 0
                        || left.getLowBoundBig().compareTo(right.getHighBoundBig()) > 0) {
                    return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                            ? True : new IrCompare(left, op, right, TrueFalseDomain);
                }
                if (left instanceof IrBoolExpr && right instanceof IrBoolExpr) {
                    return xor((IrBoolExpr) left, (IrBoolExpr) right);
                }
                if (left instanceof IrCard card && card.getSet() instanceof IrSetUnion union
                        && right.isConstant() && right.getLowBound() == 0) {
                    return unionIsNonEmpty(union);
                }
                if (right instanceof IrCard card && card.getSet() instanceof IrSetUnion union
                        && left.isConstant() && left.getLowBound() == 0) {
                    return unionIsNonEmpty(union);
                }
                break;
            case LessThanEqual:
                if (left.equals(right)) {
                    return IrUtil.isAlwaysDefined(left) ? True : new IrCompare(left, op, right, TrueFalseDomain);
                }
                if (bothExact) {
                    if (leftDomain.getHighBound() <= rightDomain.getLowBound()) {
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? True : new IrCompare(left, op, right, TrueFalseDomain);
                    }
                    if (leftDomain.getLowBound() > rightDomain.getHighBound()) {
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? False : new IrCompare(left, op, right, TrueFalseDomain);
                    }
                    if (leftDomain.getLowBound() == rightDomain.getHighBound()) {
                        return equal(left, right);
                    }
                } else {
                    if (left.getHighBoundBig().compareTo(right.getLowBoundBig()) <= 0) {
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? True : new IrCompare(left, op, right, TrueFalseDomain);
                    }
                    int lowVsHigh = left.getLowBoundBig().compareTo(right.getHighBoundBig());
                    if (lowVsHigh > 0) {
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? False : new IrCompare(left, op, right, TrueFalseDomain);
                    }
                    if (lowVsHigh == 0) {
                        return equal(left, right);
                    }
                }
                if (left instanceof IrBoolExpr && right instanceof IrBoolExpr) {
                    return implies((IrBoolExpr) left, (IrBoolExpr) right);
                }
                if (left instanceof IrMinus && right instanceof IrMinus) {
                    return greaterThanEqual(((IrMinus) left).getExpr(), ((IrMinus) right).getExpr());
                }
                if (left.isConstant() && left.getLowBound() == 1
                        && right instanceof IrCard card && card.getSet() instanceof IrSetUnion union) {
                    return unionIsNonEmpty(union);
                }
                break;
            default:
                throw new IllegalArgumentException("Unknown op: " + op);
        }
        return new IrCompare(left, op, right, TrueFalseDomain);
    }

    public static IrBoolExpr compare(IrStringExpr left, IrStringCompare.Op op, IrStringExpr right) {
        if (left.equals(right)) {
            switch (op) {
                case Equal:
                case LessThanEqual:
                    return IrUtil.isAlwaysDefined(left) ? True : new IrStringCompare(left, op, right, TrueFalseDomain);
                case NotEqual:
                case LessThan:
                    return False;
                default:
                    throw new IllegalArgumentException();
            }
        }
        if (!left.getLength().intersects(right.getLength())) {
            switch (op) {
                case Equal:
                    return False;
                case NotEqual:
                    return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                            ? True : new IrStringCompare(left, op, right, TrueFalseDomain);
            }
        }
        int minLength = Math.min(left.getLength().getLowBound(), right.getLength().getLowBound());
        for (int i = 0; i < minLength; i++) {
            if (!left.getChars()[i].intersects(right.getChars()[i])) {
                switch (op) {
                    case Equal:
                        return False;
                    case NotEqual:
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? True : new IrStringCompare(left, op, right, TrueFalseDomain);
                }
            }
        }
        return new IrStringCompare(left, op, right, TrueFalseDomain);
    }

    public static IrBoolExpr equal(int left, IrIntExpr right) {
        return equal(constant(left), right);
    }

    public static IrBoolExpr equal(IrIntExpr left, int right) {
        return equal(left, constant(right));
    }

    public static IrBoolExpr equal(IrIntExpr left, IrIntExpr right) {
        return compare(left, IrCompare.Op.Equal, right);
    }

    public static IrBoolExpr equal(IrIntExpr[] left, IrIntExpr[] right) {
        if (left.length != right.length) {
            throw new IllegalArgumentException();
        }
        IrBoolExpr[] ands = new IrBoolExpr[left.length];
        for (int i = 0; i < ands.length; i++) {
            ands[i] = equal(left[i], right[i]);
        }
        return and(ands);
    }

    public static IrBoolExpr equality(IrIntArrayExpr left, IrArrayEquality.Op op, IrIntArrayExpr right) {
        if (op.equals(IrArrayEquality.Op.Equal) && left instanceof IrIntArrayVar && right instanceof IrIntArrayVar) {
            return equal((IrIntArrayVar) left, (IrIntArrayVar) right);
        }
        if (left.length() != right.length()) {
            throw new IllegalArgumentException();
        }
        for (int i = 0; i < left.length(); i++) {
            if (!left.getDomains()[i].intersects(right.getDomains()[i])) {
                switch (op) {
                    case Equal:
                        return False;
                    case NotEqual:
                        return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                                ? True : new IrArrayEquality(left, op, right, TrueFalseDomain);
                }
            }
        }
        return new IrArrayEquality(left, op, right, TrueFalseDomain);
    }

    public static IrBoolExpr equal(IrIntArrayVar left, IrIntArrayVar right) {
        if (left.length() != right.length()) {
            throw new IllegalArgumentException();
        }
        List<IrIntExpr> filterLeft = new ArrayList<>(left.length());
        List<IrIntExpr> filterRight = new ArrayList<>(right.length());
        for (int i = 0; i < left.length(); i++) {
            if (!left.getDomains()[i].intersects(right.getDomains()[i])) {
                return False;
            }
            if (!left.getArray()[i].equals(right.getArray()[i])
                    || !IrUtil.isAlwaysDefined(left.getArray()[i])) {
                filterLeft.add(left.getArray()[i]);
                filterRight.add(right.getArray()[i]);
            }
        }
        if (filterLeft.isEmpty()) {
            return True;
        }
        if (filterLeft.size() == 1) {
            return equal(filterLeft.get(0), filterRight.get(0));
        }
        if (filterLeft.size() == left.length()) {
            return new IrArrayEquality(left, IrArrayEquality.Op.Equal, right, TrueFalseDomain);
        }
        return new IrArrayEquality(
                array(filterLeft.toArray(new IrIntExpr[filterLeft.size()])),
                IrArrayEquality.Op.Equal,
                array(filterRight.toArray(new IrIntExpr[filterRight.size()])),
                TrueFalseDomain);
    }

    public static IrBoolExpr equal(IrIntArrayExpr left, IrIntArrayExpr right) {
        return equality(left, IrArrayEquality.Op.Equal, right);
    }

    public static IrBoolExpr equality(IrSetExpr left, IrSetEquality.Op op, IrSetExpr right) {
        switch (op) {
            case Equal:
                if (left.equals(right)) {
                    return IrUtil.isAlwaysDefined(left) ? True : new IrSetEquality(left, op, right, TrueFalseDomain);
                }
                if (!left.getKer().isSubsetOf(right.getEnv())
                        || !right.getKer().isSubsetOf(left.getEnv())) {
                    return False;
                }
                if (!left.getCard().intersects(right.getCard())) {
                    return False;
                }
                if (left.isConstant() && IrUtil.isAlwaysDefined(right)) {
                    Domain constant = left.getKer();
                    /*
                     * The idea is that integer constraints are easier to
                     * optimize than set constraints. If the expression is a top
                     * level expression than the cardinality propagator will
                     * optimize this expression away anyways.
                     */
                    if (constant.isEmpty()) {
                        return equal(card(right), 0);
                    }
                    if (constant.size() == right.getEnv().size()) {
                        return constant.isSubsetOf(right.getEnv())
                                ? equal(card(right), constant.size()) : False;
                    }
                }
                if (right.isConstant() && IrUtil.isAlwaysDefined(left)) {
                    Domain constant = right.getKer();
                    if (constant.isEmpty()) {
                        return equal(card(left), 0);
                    }
                    if (constant.size() == left.getEnv().size()) {
                        return constant.isSubsetOf(left.getEnv())
                                ? equal(card(left), constant.size()) : False;
                    }
                }
                IrIntExpr leftInt = IrUtil.asInt(left);
                if (leftInt != null) {
                    IrIntExpr rightInt = IrUtil.asInt(right);
                    if (rightInt != null) {
                        return equal(leftInt, rightInt);
                    }
                }
                break;
            case NotEqual:
                if (left.equals(right)) {
                    return False;
                }
                if (!left.getKer().isSubsetOf(right.getEnv())
                        || !right.getKer().isSubsetOf(left.getEnv())) {
                    return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                            ? True : new IrSetEquality(left, op, right, TrueFalseDomain);
                }
                if (!left.getCard().intersects(right.getCard())) {
                    return (IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right))
                            ? True : new IrSetEquality(left, op, right, TrueFalseDomain);
                }
                if (left.isConstant() && IrUtil.isAlwaysDefined(right)) {
                    Domain constant = left.getKer();
                    if (constant.isEmpty()) {
                        return notEqual(card(right), 0);
                    }
                    if (constant.size() == right.getEnv().size()) {
                        return constant.isSubsetOf(right.getEnv())
                                ? notEqual(card(right), constant.size()) : True;
                    }
                }
                if (right.isConstant() && IrUtil.isAlwaysDefined(left)) {
                    Domain constant = right.getKer();
                    if (constant.isEmpty()) {
                        return notEqual(card(left), 0);
                    }
                    if (constant.size() == left.getEnv().size()) {
                        return constant.isSubsetOf(left.getEnv())
                                ? notEqual(card(left), constant.size()) : True;
                    }
                }
                leftInt = IrUtil.asInt(left);
                if (leftInt != null) {
                    IrIntExpr rightInt = IrUtil.asInt(right);
                    if (rightInt != null) {
                        return notEqual(leftInt, rightInt);
                    }
                }
                break;
            default:
                throw new IllegalArgumentException();
        }
        return new IrSetEquality(left, op, right, TrueFalseDomain);
    }

    public static IrBoolExpr equal(IrSetExpr left, IrSetExpr right) {
        return equality(left, IrSetEquality.Op.Equal, right);
    }

    public static IrBoolExpr equal(IrSetExpr[] left, IrSetExpr[] right) {
        if (left.length != right.length) {
            throw new IllegalArgumentException();
        }
        IrBoolExpr[] ands = new IrBoolExpr[left.length];
        for (int i = 0; i < ands.length; i++) {
            ands[i] = equal(left[i], right[i]);
        }
        return and(ands);
    }

    public static IrBoolExpr equal(IrStringExpr left, IrStringExpr right) {
        return compare(left, IrStringCompare.Op.Equal, right);
    }

    public static IrBoolExpr notEqual(int left, IrIntExpr right) {
        return notEqual(constant(left), right);
    }

    public static IrBoolExpr notEqual(IrIntExpr left, int right) {
        return notEqual(left, constant(right));
    }

    public static IrBoolExpr notEqual(IrIntExpr left, IrIntExpr right) {
        return compare(left, IrCompare.Op.NotEqual, right);
    }

    public static IrBoolExpr notEqual(IrIntArrayExpr left, IrIntArrayExpr right) {
        return equality(left, IrArrayEquality.Op.NotEqual, right);
    }

    public static IrBoolExpr notEqual(IrSetExpr left, IrSetExpr right) {
        return equality(left, IrSetEquality.Op.NotEqual, right);
    }

    public static IrBoolExpr notEqual(IrStringExpr left, IrStringExpr right) {
        return compare(left, IrStringCompare.Op.NotEqual, right);
    }

    public static IrBoolExpr lessThan(int left, IrIntExpr right) {
        return lessThan(constant(left), right);
    }

    public static IrBoolExpr lessThan(IrIntExpr left, int right) {
        return lessThan(left, constant(right));
    }

    public static IrBoolExpr lessThan(IrIntExpr left, IrIntExpr right) {
        if (left.equals(right) && IrUtil.isAlwaysDefined(left)) {
            return False;
        }
        if (!left.hasExactIntDomain() || !right.hasExactIntDomain()) {
            if (left.getHighBoundBig().compareTo(right.getLowBoundBig()) < 0
                    && IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right)) {
                return True;
            }
            if (left.getLowBoundBig().compareTo(right.getHighBoundBig()) >= 0
                    && IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right)) {
                return False;
            }
            if (!left.hasExactIntDomain() && !right.hasExactIntDomain()) {
                BigInteger lo = left.getLowBoundBig().min(right.getLowBoundBig());
                BigInteger hi = left.getHighBoundBig().max(right.getHighBoundBig());
                throw new IntegerRangeException("Choco-solver integer comparison requires bounds ["
                        + lo + ", " + hi + "] outside the representable integer range ["
                        + Integer.MIN_VALUE + ", " + (Integer.MAX_VALUE - 1)
                        + "]. Use smaller integer bounds/constants or --backend z3.");
            }
            if (!left.hasExactIntDomain()) {
                return compare(left, IrCompare.Op.LessThanEqual, sub(right, 1));
            }
            return compare(add(left, 1), IrCompare.Op.LessThanEqual, right);
        }
        if (left.getHighBound() < right.getLowBound()
                && IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right)) {
            return True;
        }
        if (left.getLowBound() >= right.getHighBound()
                && IrUtil.isAlwaysDefined(left) && IrUtil.isAlwaysDefined(right)) {
            return False;
        }
        if (!hasRepresentableIntSpan(left) && hasRepresentableIntSpan(right)) {
            return compare(left, IrCompare.Op.LessThanEqual, sub(right, 1));
        }
        if (!hasRepresentableIntSpan(right) && hasRepresentableIntSpan(left)) {
            return compare(add(left, 1), IrCompare.Op.LessThanEqual, right);
        }
        if ((!left.isConstant() && (right.isConstant() || right instanceof IrAdd))
                || (left.getHighBound() == Integer.MAX_VALUE - 1 && right.getLowBound() > Integer.MIN_VALUE)) {
            return compare(left, IrCompare.Op.LessThanEqual, sub(right, 1));
        }
        return compare(add(left, 1), IrCompare.Op.LessThanEqual, right);
    }

    public static IrBoolExpr lessThanEqual(int left, IrIntExpr right) {
        return lessThanEqual(constant(left), right);
    }

    public static IrBoolExpr lessThanEqual(IrIntExpr left, int right) {
        return lessThanEqual(left, constant(right));
    }

    public static IrBoolExpr lessThanEqual(IrIntExpr left, IrIntExpr right) {
        return compare(left, IrCompare.Op.LessThanEqual, right);
    }

    public static IrBoolExpr greaterThan(int left, IrIntExpr right) {
        return greaterThan(constant(left), right);
    }

    public static IrBoolExpr greaterThan(IrIntExpr left, int right) {
        return greaterThan(left, constant(right));
    }

    public static IrBoolExpr greaterThan(IrIntExpr left, IrIntExpr right) {
        return lessThan(right, left);
    }

    public static IrBoolExpr greaterThanEqual(int left, IrIntExpr right) {
        return greaterThanEqual(constant(left), right);
    }

    public static IrBoolExpr greaterThanEqual(IrIntExpr left, int right) {
        return greaterThanEqual(left, constant(right));
    }

    public static IrBoolExpr greaterThanEqual(IrIntExpr left, IrIntExpr right) {
        return lessThanEqual(right, left);
    }

    public static IrBoolExpr member(IrIntExpr element, IrSetExpr set) {
        if (!element.hasExactIntDomain()) {
            if (set.getEnv().isEmpty()
                    || element.getHighBoundBig().compareTo(BigInteger.valueOf(set.getEnv().getLowBound())) < 0
                    || element.getLowBoundBig().compareTo(BigInteger.valueOf(set.getEnv().getHighBound())) > 0) {
                return False;
            }
            requireExactIntDomain(element, "set membership");
        }
        if (element.getDomain().isSubsetOf(set.getKer())) {
            return (IrUtil.isAlwaysDefined(element) && IrUtil.isAlwaysDefined(set))
                    ? True : new IrMember(element, set, TrueFalseDomain);
        } else if (!element.getDomain().intersects(set.getEnv())) {
            return False;
        } else if (set.getEnv().isConstant()) {
            if (element.isConstant()) {
                return equal(card(set), 1);
            } else if (set.isConstant()) {
                return equal(element, set.getEnv().getLowBound());
            }
        } else if (set.isConstant()) {
            Domain diff = element.getDomain().difference(set.getKer());
            switch (diff.size()) {
                case 0:
                    return (IrUtil.isAlwaysDefined(element) && IrUtil.isAlwaysDefined(set))
                            ? True : new IrMember(element, set, TrueFalseDomain);
                case 1:
                    return notEqual(element, diff.getLowBound());
            }
        }
        return new IrMember(element, set, TrueFalseDomain);
    }

    public static IrBoolExpr notMember(IrIntExpr element, IrSetExpr set) {
        if (!element.hasExactIntDomain()) {
            if (set.getEnv().isEmpty()
                    || element.getHighBoundBig().compareTo(BigInteger.valueOf(set.getEnv().getLowBound())) < 0
                    || element.getLowBoundBig().compareTo(BigInteger.valueOf(set.getEnv().getHighBound())) > 0) {
                if (IrUtil.isAlwaysDefined(element) && IrUtil.isAlwaysDefined(set)) {
                    return True;
                }
            }
            requireExactIntDomain(element, "set membership");
        }
        if (!element.getDomain().intersects(set.getEnv())) {
            return (IrUtil.isAlwaysDefined(element) && IrUtil.isAlwaysDefined(set))
                    ? True : new IrNotMember(element, set, TrueFalseDomain);
        } else if (element.getDomain().isSubsetOf(set.getKer())) {
            return False;
        } else if (set.getEnv().isConstant()) {
            if (element.isConstant()) {
                return equal(card(set), 0);
            } else if (set.isConstant()) {
                return notEqual(element, set.getEnv().getLowBound());
            }
        } else if (set.isConstant()) {
            Domain diff = element.getDomain().difference(set.getKer());
            switch (diff.size()) {
                case 0:
                    return False;
                case 1:
                    return equal(element, diff.getLowBound());
            }
        }
        return new IrNotMember(element, set, TrueFalseDomain);
    }

    public static IrBoolExpr subsetEq(IrSetExpr subset, IrSetExpr superset) {
        if (subset.equals(superset) || subset.getEnv().isSubsetOf(superset.getKer())) {
            return (IrUtil.isAlwaysDefined(subset) && IrUtil.isAlwaysDefined(superset))
                    ? True : new IrSubsetEq(subset, superset, TrueFalseDomain);
        }
        if (!subset.getKer().isSubsetOf(superset.getEnv())
                || subset.getCard().getLowBound() > superset.getCard().getHighBound()) {
            return False;
        }
        if (subset.getCard().getLowBound() == superset.getCard().getHighBound()) {
            return equal(subset, superset);
        }
        return new IrSubsetEq(subset, superset, TrueFalseDomain);
    }

    public static IrBoolExpr boolChannel(IrBoolExpr[] bools, IrSetExpr set) {
        if (set.getEnv().isEmpty()
                || (set.getEnv().getLowBound() >= 0 && set.getEnv().getHighBound() < bools.length)) {
            if (set.isConstant()) {
                IrBoolExpr[] ands = new IrBoolExpr[bools.length];
                for (int i = 0; i < ands.length; i++) {
                    ands[i] = equal(bools[i], set.getKer().contains(i) ? True : False);
                }
                return and(ands);
            }
            if (bools.length == 1) {
                return equal(bools[0], card(set));
            }
            TIntHashSet values = new TIntHashSet();
            Domain env = set.getEnv();
            Domain ker = set.getKer();
            boolean entailed = true;
            for (int i = 0; i < bools.length; i++) {
                if (bools[i].getDomain().isTrue()) {
                    if (values != null) {
                        values.add(i);
                    }
                    if (!env.contains(i)) {
                        return False;
                    }
                    if (!ker.contains(i)) {
                        entailed = false;
                    }
                } else if (bools[i].getDomain().isFalse()) {
                    if (ker.contains(i)) {
                        return False;
                    }
                    if (env.contains(i)) {
                        entailed = false;
                    }
                } else {
                    values = null;
                    entailed = false;
                }
            }
            if (entailed) {
                return (IrUtil.isAlwaysDefined(set)
                        && Arrays.stream(bools).allMatch(IrUtil::isAlwaysDefined))
                        ? True : new IrBoolChannel(bools, set, TrueFalseDomain);
            }
            if (values != null) {
                return equal(set, constant(enumDomain(values)));
            }
        }
        return new IrBoolChannel(bools, set, TrueFalseDomain);
    }

    public static IrBoolExpr intChannel(IrIntExpr[] ints, IrSetExpr[] sets) {
        requireExactIntDomain(ints, "integer channeling");
        if (ints.length == 0) {
            IrBoolExpr[] empty = new IrBoolExpr[sets.length];
            for (int i = 0; i < empty.length; i++) {
                empty[i] = equal(sets[i], EmptySet);
            }
            return and(empty);
        }
        if (sets.length == 0) {
            return ints.length == 0 ? True : False;
        }
        boolean entailed = true;
        for (int i = 0; i < ints.length; i++) {
            if (ints[i].isConstant()) {
                int constant = ints[i].getLowBound();
                if (constant < 0 || constant >= sets.length) {
                    return False;
                }
                IrSetExpr set = sets[constant];
                if (!set.getEnv().contains(i)) {
                    return False;
                } else if (!set.getKer().contains(i)) {
                    entailed = false;
                }
            } else {
                entailed = false;
            }
        }
        for (int i = 0; i < sets.length; i++) {
            if (sets[i].isConstant()) {
                PrimitiveIterator.OfInt iter = sets[i].getKer().iterator();
                while (iter.hasNext()) {
                    int j = iter.next();
                    if (j < 0 || j >= ints.length) {
                        return False;
                    }
                    IrIntExpr iexpr = ints[j];
                    if (!iexpr.getDomain().contains(i)) {
                        return False;
                    } else if (iexpr.getDomain().size() != 1) {
                        entailed = false;
                    }
                }
            } else {
                entailed = false;
            }
        }
        if (entailed) {
            return True;
        }
        return new IrIntChannel(ints, sets, TrueFalseDomain);
    }

    public static IrBoolExpr binPacking(IrIntExpr[] itemBins, int[] itemSizes, IrIntExpr[] binLoads) {
        requireExactIntDomain(itemBins, "bin packing");
        requireExactIntDomain(binLoads, "bin packing");
        if (itemBins.length != itemSizes.length) {
            throw new IllegalArgumentException();
        }
        for (int size : itemSizes) {
            if (size < 0) {
                throw new IllegalArgumentException("Negative bin-packing item size: " + size);
            }
        }
        if (binLoads.length == 0) {
            return itemBins.length == 0 ? True : False;
        }
        if (itemBins.length == 0) {
            IrBoolExpr[] zeros = new IrBoolExpr[binLoads.length];
            for (int i = 0; i < zeros.length; i++) {
                zeros[i] = equal(binLoads[i], Zero);
            }
            return and(zeros);
        }
        boolean allConstant = true;
        long[] constantSums = new long[binLoads.length];
        for (int i = 0; i < itemBins.length; i++) {
            if (itemBins[i].isConstant()) {
                int b = itemBins[i].getLowBound();
                if (b < 0 || b >= binLoads.length) {
                    return False;
                }
                constantSums[b] += itemSizes[i];
                if (constantSums[b] > binLoads[b].getHighBound()) {
                    return False;
                }
            } else {
                allConstant = false;
            }
        }
        if (allConstant) {
            IrBoolExpr[] eqs = new IrBoolExpr[binLoads.length];
            for (int b = 0; b < binLoads.length; b++) {
                eqs[b] = equal(binLoads[b], (int) constantSums[b]);
            }
            return and(eqs);
        }
        return new IrBinPacking(itemBins, itemSizes, binLoads, TrueFalseDomain);
    }

    public static IrBoolExpr sort(IrIntExpr... array) {
        if (array.length <= 1) {
            return True;
        }
        IrBoolExpr[] sort = new IrBoolExpr[array.length - 1];
        for (int i = 0; i < array.length - 1; i++) {
            sort[i] = lessThanEqual(array[i], array[i + 1]);
        }
        return and(sort);
    }

    public static IrBoolExpr sortStrict(IrIntExpr... array) {
        if (array.length <= 1) {
            return True;
        }
        IrBoolExpr[] sort = new IrBoolExpr[array.length - 1];
        for (int i = 0; i < array.length - 1; i++) {
            sort[i] = lessThan(array[i], array[i + 1]);
        }
        return and(sort);
    }

    public static IrBoolExpr sort(IrSetExpr[] sets, IrIntExpr[] bounds) {
        requireExactIntDomain(bounds, "set sorting");
        if (sets.length != bounds.length) {
            throw new IllegalArgumentException();
        }
        if (sets.length == 0) {
            return True;
        }
        if (bounds.length == 1 || bounds[bounds.length - 2].isConstant()) {
            int low = bounds.length == 1 ? 0 : bounds[bounds.length - 2].getLowBound();
            if (bounds[bounds.length - 1].isConstant()) {
                int high = bounds[bounds.length - 1].getLowBound();
                Domain bound = fromToDomain(low, high);

                IrSetExpr[] filterSets = Arrays.copyOf(sets, sets.length - 1);
                IrIntExpr[] filterBounds = Arrays.copyOf(bounds, bounds.length - 1);
                return and(equal(sets[sets.length - 1], constant(bound)), sort(filterSets, filterBounds));
            }
        }
        // TODO optimize
        return new IrSortSets(sets, bounds, TrueFalseDomain);
    }

    private static IrBoolExpr sortStrings(IrIntExpr[][] strings, boolean strict) {
        if (strings.length < 2) {
            return True;
        }

        boolean[] filter = new boolean[strings.length];
        for (int i = 0; i < strings.length - 1; i++) {
            if (strict) {
                switch (IrUtil.compareString(strings[i], strings[i + 1])) {
                    case LT:
                        break;
                    case GT:
                    case GE:
                    case EQ:
                        return False;
                    default:
                        filter[i] = true;
                        filter[i + 1] = true;
                }
            } else {
                switch (IrUtil.compareString(strings[i], strings[i + 1])) {
                    case LT:
                        break;
                    case GT:
                        return False;
                    default:
                        filter[i] = true;
                        filter[i + 1] = true;
                }
            }
        }
        List<IrIntExpr[]> filterStrings = new ArrayList<>(strings.length);
        for (int i = 0; i < filter.length; i++) {
            if (filter[i]) {
                filterStrings.add(strings[i]);
            }
        }
        if (filterStrings.size() != strings.length) {
            return sortStrings(filterStrings.toArray(new IrIntExpr[filterStrings.size()][]), strict);
        }

        int minLength = strings[0].length;
        for (int i = 1; i < strings.length; i++) {
            minLength = Math.min(minLength, strings[i].length);
        }
        for (int i = 0; i < minLength; i++) {
            boolean allSame = true;
            for (int j = 0; allSame && j < strings.length - 1; j++) {
                allSame &= strings[j][i].equals(strings[j + 1][i]);
            }
            if (allSame) {
                IrIntExpr[][] reducedString = new IrIntExpr[strings.length][];
                for (int k = 0; k < reducedString.length; k++) {
                    reducedString[k] = new IrIntExpr[strings[k].length - 1];
                    System.arraycopy(strings[k], 0, reducedString[k], 0, i);
                    for (int l = i + 1; l < strings[k].length; l++) {
                        reducedString[k][l - 1] = strings[k][l];
                    }
                }
                return sortStrings(reducedString, strict);
            }
        }

        if (minLength == 0) {
            return strict ? False : True;
        }
        if (minLength == 1) {
            IrIntExpr[] array = new IrIntExpr[strings.length];
            for (int i = 0; i < strings.length; i++) {
                IrIntExpr[] string = strings[i];
                if (string.length != 1) {
                    return new IrSortStrings(strings, strict, TrueFalseDomain);
                }
                array[i] = strings[i][0];
            }
            return strict ? sortStrict(array) : sort(array);
        }
        return new IrSortStrings(strings, strict, TrueFalseDomain);
    }

    public static IrBoolExpr sort(IrIntExpr[]... strings) {
        return sortStrings(strings, false);
    }

    public static IrBoolExpr sortStrict(IrIntExpr[]... strings) {
        return sortStrings(strings, true);
    }

    public static IrBoolExpr sortChannel(IrIntExpr[][] strings, IrIntExpr[] ints) {
        if (strings.length != ints.length) {
            throw new IllegalArgumentException();
        }
        for (int i = 1; i < strings.length; i++) {
            if (strings[0].length != strings[i].length) {
                throw new IllegalArgumentException();
            }
        }
        List<IrIntExpr[]> filterStrings = new ArrayList<>(strings.length);
        List<IrIntExpr> filterInts = new ArrayList<>(ints.length);
        for (int i = 0; i < ints.length; i++) {
            boolean equivalence = false;
            for (int j = i + 1; j < ints.length; j++) {
                if (IrUtil.Ordering.EQ.equals(IrUtil.compare(ints[i], ints[j]))
                        && IrUtil.Ordering.EQ.equals(IrUtil.compareString(strings[i], strings[j]))) {
                    equivalence = true;
                    break;
                }
            }
            if (!equivalence) {
                filterStrings.add(strings[i]);
                filterInts.add(ints[i]);
            }
        }
        assert !filterInts.isEmpty();
        if (filterInts.size() == 1) {
            return equal(filterInts.get(0), 0);
        }
        IrIntExpr[][] fstrings = filterStrings.toArray(new IrIntExpr[filterStrings.size()][]);
        IrIntExpr[] fints = filterInts.toArray(new IrIntExpr[filterInts.size()]);
        int[] constant = IrUtil.getConstant(fints);
        if (constant != null) {
            IrIntExpr[][] partialOrdering = new IrIntExpr[constant.length][];
            for (int i = 0; i < constant.length; i++) {
                int val = constant[i];
                if (val < 0 || val >= constant.length) {
                    return False;
                }
                if (partialOrdering[constant[i]] != null) {
                    // TODO
                    return new IrSortStringsChannel(fstrings, fints, TrueFalseDomain);
                }
                partialOrdering[constant[i]] = fstrings[i];
            }
            return sortStrict(partialOrdering);
        }
        return new IrSortStringsChannel(fstrings, fints, TrueFalseDomain);
    }

    public static IrBoolExpr allDifferent(IrIntExpr[] ints) {
        if (ints.length < 2) {
            return True;
        }
        if (ints.length == 2) {
            return notEqual(ints[0], ints[1]);
        }
        requireExactIntDomain(ints, "all-different constraint");
        Domain domain = ints[0].getDomain();
        long size = ints[0].getDomain().sizeLong();
        for (int i = 1; i < ints.length; i++) {
            domain = domain.union(ints[i].getDomain());
            size += ints[i].getDomain().sizeLong();
            if (size != domain.sizeLong()) {
                return new IrAllDifferent(ints, TrueFalseDomain);
            }
        }
        return True;
    }

    public static IrBoolExpr selectN(IrBoolExpr[] bools, IrIntExpr n) {
        requireExactIntDomain(n, "selectN constraint");
        if (bools.length == 1) {
            if (bools[0].equals(n)) {
                return True;
            }
        }
        if (n.getDomain().getLowBound() > bools.length
                || n.getDomain().getHighBound() < 0) {
            return False;
        }
        boolean entailed = true;
        Domain nDomain = n.getDomain();
        for (int i = 0; i < bools.length; i++) {
            if (bools[i].getDomain().isTrue()) {
                if (i >= nDomain.getHighBound()) {
                    return False;
                }
                if (i >= nDomain.getLowBound()) {
                    entailed = false;
                }
            } else if (bools[i].getDomain().isFalse()) {
                if (i < nDomain.getLowBound()) {
                    return False;
                }
                if (i < nDomain.getHighBound()) {
                    entailed = false;
                }
            } else {
                entailed = false;
            }
        }
        if (entailed
                && n.getDomain().getLowBound() >= 0
                && n.getDomain().getHighBound() <= bools.length) {
            return True;
        }
        if (n.isConstant()) {
            int constant = n.getLowBound();
            IrBoolExpr[] ands = new IrBoolExpr[bools.length];
            System.arraycopy(bools, 0, ands, 0, constant);
            for (int i = constant; i < bools.length; i++) {
                ands[i] = not(bools[i]);
            }
            return and(ands);
        }
        return new IrSelectN(bools, n, TrueFalseDomain);
    }

    public static IrBoolExpr acyclic(IrIntExpr[] edges) {
        return acyclic(edges, false);
    }

    public static IrBoolExpr acyclic(IrIntExpr[] edges, boolean allowAbsent) {
        requireExactIntDomain(edges, "acyclic constraint");
        if (edges.length == 0) {
            return True;
        }
        return new IrAcyclic(edges, allowAbsent, TrueFalseDomain);
    }

    public static IrBoolExpr unreachable(IrIntExpr[] edges, int from, int to) {
        requireExactIntDomain(edges, "unreachable constraint");
        return new IrUnreachable(edges, from, to, TrueFalseDomain);
    }

    public static IrBoolExpr connected(IrSetExpr nodes, IrSetArrayExpr relation, boolean directed) {
        return new IrConnected(nodes, relation, directed, TrueFalseDomain);
    }

    /*
     * TODO STRING
     */
    public static IrBoolExpr prefix(IrStringExpr prefix, IrStringExpr word) {
        if (prefix.getLength().getHighBound() == 0
                && IrUtil.isAlwaysDefined(prefix) && IrUtil.isAlwaysDefined(word)) {
            return True;
        }
        if (prefix.getLength().getLowBound() >= word.getLength().getHighBound()) {
            return equal(prefix, word);
        }
        return new IrPrefix(prefix, word, TrueFalseDomain);
    }

    /*
     * TODO STRING
     */
    public static IrBoolExpr suffix(IrStringExpr suffix, IrStringExpr word) {
        if (suffix.getLength().getHighBound() == 0
                && IrUtil.isAlwaysDefined(suffix) && IrUtil.isAlwaysDefined(word)) {
            return True;
        }
        if (suffix.getLength().getLowBound() >= word.getLength().getHighBound()) {
            return equal(suffix, word);
        }
        return new IrSuffix(suffix, word, TrueFalseDomain);
    }
    /**
     *******************
     *
     * Integer
     *
     *******************
     */
    public static final IrIntVar Zero = False;
    public static final IrIntVar One = True;

    public static IrIntVar constant(int value) {
        switch (value) {
            case 0:
                return Zero;
            case 1:
                return One;
            default:
                return new IrIntVar(value);
        }
    }

    public static IrIntVar domainInt(String name, Domain domain) {
        switch (domain.size()) {
            case 1:
                return constant(domain.getLowBound());
            case 2:
                if (domain.getLowBound() == 0 && domain.getHighBound() == 1) {
                    return new IrBoolVar(name, TrueFalseDomain);
                }
            default:
                return new IrIntVar(name, domain);
        }
    }

    public static IrIntVar boundInt(String name, int low, int high) {
        return domainInt(name, boundDomain(low, high));
    }

    public static IrIntVar enumInt(String name, int... values) {
        return domainInt(name, enumDomain(values));
    }

    public static IrIntExpr minus(IrIntExpr expr) {
        requireExactIntDomain(expr, "integer negation");
        if (expr.isConstant()) {
            long negated = -(long) expr.getLowBound();
            if (negated < Integer.MIN_VALUE || negated >= Integer.MAX_VALUE) {
                throw new IntegerRangeException("integer negation", negated, negated);
            }
            return constant((int) negated);
        }
        if (expr instanceof IrMinus) {
            IrMinus minus = (IrMinus) expr;
            return minus.getExpr();
        }
        return new IrMinus(expr, expr.getDomain().minus());

    }

    public static IrIntExpr card(IrSetExpr set) {
        if (set instanceof IrSetVar) {
            IrSetVar var = (IrSetVar) set;
            return var.getCardVar();
        } else if (set instanceof IrJoinFunction) {
            IrJoinFunction join = (IrJoinFunction) set;
            if (join.hasGlobalCardinality() && join.getGlobalCardinality().equals(1)) {
                return card(join.getTake());
            }
        } else if (set instanceof IrSetUnion) {
            IrSetUnion union = (IrSetUnion) set;
            if (union.isDisjoint()) {
                IrSetExpr[] operands = union.getOperands();
                IrIntExpr[] cards = new IrIntExpr[operands.length];
                for (int i = 0; i < cards.length; i++) {
                    cards[i] = card(operands[i]);
                }
                return add(cards);
            }
        } else if (set instanceof IrOffset) {
            IrOffset offset = (IrOffset) set;
            return card(offset.getSet());
        } else if (set instanceof IrSetTernary) {
            IrSetTernary ternary = (IrSetTernary) set;
            return ternary(ternary.getAntecedent(),
                    card(ternary.getConsequent()),
                    card(ternary.getAlternative()));
        }
        Domain domain = set.getCard();
        if (domain.isConstant() && IrUtil.isAlwaysDefined(set)) {
            return constant(domain.getLowBound());
        }
        return new IrCard(set, domain);
    }

    public static IrIntExpr add(int addend1, IrIntExpr addend2) {
        if (addend1 == 0) {
            return addend2;
        }
        return add(constant(addend1), addend2);
    }

    public static IrIntExpr add(IrIntExpr addend1, int addend2) {
        if (addend2 == 0) {
            return addend1;
        }
        return add(addend1, constant(addend2));
    }

    public static IrIntExpr add(Collection<? extends IrIntExpr> addends) {
        return add(addends.toArray(new IrIntExpr[addends.size()]));
    }

    public static IrIntExpr add(IrIntExpr... addends) {
        long constantSum = 0;
        List<IrIntExpr> filter = new ArrayList<>(addends.length);
        for (IrIntExpr addend : addends) {
            if (addend instanceof IrAdd) {
                IrAdd add = (IrAdd) addend;
                // Invariant: No nested IrAdd or constants
                filter.addAll(Arrays.asList(add.getAddends()));
                constantSum += add.getOffset();
            } else {
                if (addend.isConstant()) {
                    constantSum += addend.getLowBound();
                } else {
                    filter.add(addend);
                }
            }
        }
        if (constantSum < Integer.MIN_VALUE || constantSum >= Integer.MAX_VALUE) {
            throw new IntegerRangeException("integer addition constant offset", constantSum, constantSum);
        }
        int constants = (int) constantSum;
        if (filter.isEmpty()) {
            return constant(constants);
        }
        if (filter.size() == 1) {
            IrIntExpr first = filter.get(0);
            if (constants == 0) {
                return first;
            }
            requireExactIntDomain(first, "integer addition");
            return new IrAdd(new IrIntExpr[]{first}, constants,
                    first.getDomain().offset(constants));
        }
        for (IrIntExpr term : filter) {
            requireExactIntDomain(term, "integer addition");
        }
        Domain domain = filter.stream().map(IrIntExpr::getDomain).reduce(
                constantDomain(constants), Domain::add);
        return new IrAdd(filter.toArray(new IrIntExpr[filter.size()]), constants, domain);
    }

    public static IrIntExpr sub(int minuend, IrIntExpr subtrahend) {
        if (minuend == 0) {
            return minus(subtrahend);
        }
        return sub(constant(minuend), subtrahend);
    }

    public static IrIntExpr sub(IrIntExpr minuend, int subtrahend) {
        if (subtrahend == 0) {
            return minuend;
        }
        return sub(minuend, constant(subtrahend));
    }

    public static IrIntExpr sub(Collection<? extends IrIntExpr> subtrahends) {
        return sub(subtrahends.toArray(new IrIntExpr[subtrahends.size()]));
    }

    public static IrIntExpr sub(IrIntExpr... subtrahends) {
        if (subtrahends.length == 0) {
            return Zero;
        }
        IrIntExpr[] flip = new IrIntExpr[subtrahends.length];
        flip[0] = subtrahends[0];
        for (int i = 1; i < flip.length; i++) {
            flip[i] = minus(subtrahends[i]);
        }
        return add(flip);
    }

    public static IrIntExpr mul(int multiplicand, IrIntExpr multiplier, Domain intRange) {
        if (multiplicand == 1) {
            return multiplier;
        }
        return mul(constant(multiplicand), multiplier, intRange);
    }

    public static IrIntExpr mul(IrIntExpr multiplicand, int multiplier, Domain intRange) {
        if (multiplier == 1) {
            return multiplicand;
        }
        return mul(multiplicand, constant(multiplier), intRange);
    }

    private static int mulTwo(int a, int b) {
        long ma = a;
        long mb = b;
        long mul = ma * mb;
        // A Domain cannot have Integer.MAX_VALUE as its high bound (it stores high + 1).
        if (mul >= Integer.MAX_VALUE) {
            return Integer.MAX_VALUE - 1;
        } else if (mul < Integer.MIN_VALUE) {
            return Integer.MIN_VALUE;
        }
        return (int) mul;
    }

    public static IrIntExpr mul(Collection<? extends IrIntExpr> multiplicands, Domain intRange) {
        return mul(multiplicands.toArray(new IrIntExpr[multiplicands.size()]), intRange);
    }

    public static IrIntExpr mul(IrIntExpr multiplicand, IrIntExpr multiplier, Domain intRange) {
        if (multiplicand.isConstant()) {
            switch (multiplicand.getLowBound()) {
                case -1:
                    return minus(multiplier);
                case 0:
                    if (IrUtil.isAlwaysDefined(multiplier)) {
                        return multiplicand;
                    }
                    break;
                case 1:
                    return multiplier;
            }
        }
        if (multiplier.isConstant()) {
            switch (multiplier.getLowBound()) {
                case -1:
                    return minus(multiplicand);
                case 0:
                    if (IrUtil.isAlwaysDefined(multiplicand)) {
                        return multiplier;
                    }
                    break;
                case 1:
                    return multiplicand;
            }
        }
        if (multiplicand.isConstant() && multiplier.isConstant()) {
            long product = (long) multiplicand.getLowBound() * (long) multiplier.getLowBound();
            if (product < Integer.MIN_VALUE || product >= Integer.MAX_VALUE) {
                throw new IntegerRangeException("integer multiplication", product, product);
            }
            return constant((int) product);
        }
        if (multiplicand.isConstant() || multiplier.isConstant()) {
            int scale = multiplicand.isConstant() ? multiplicand.getLowBound() : multiplier.getLowBound();
            IrIntExpr other = multiplicand.isConstant() ? multiplier : multiplicand;
            if (!other.hasExactIntDomain()) {
                BigInteger s = BigInteger.valueOf(scale);
                BigInteger a = s.multiply(other.getLowBoundBig());
                BigInteger b = s.multiply(other.getHighBoundBig());
                return wideMul(multiplicand, multiplier, intRange, a.min(b), a.max(b));
            }
            long a = (long) scale * other.getLowBound();
            long b = (long) scale * other.getHighBound();
            long low = Math.min(a, b);
            long high = Math.max(a, b);
            if (low < Integer.MIN_VALUE || high >= Integer.MAX_VALUE) {
                throw new IntegerRangeException("integer scaling", low, high);
            }
            Domain exactBounds = boundDomain((int) low, (int) high);
            Domain domain;
            long otherSize = other.getDomain().sizeLong();
            if (otherSize <= 16 || (otherSize <= intRange.sizeLong() && otherSize <= (1 << 16))) {
                TIntSet domainSet = new TIntHashSet();
                PrimitiveIterator.OfInt iter = other.getDomain().iterator();
                while (iter.hasNext()) {
                    domainSet.add((int) ((long) scale * iter.nextInt()));
                }
                domain = enumDomain(domainSet);
            } else {
                domain = exactBounds;
            }
            return new IrMul(multiplicand, multiplier, intRange, domain, low, high, true);
        }
        if (!multiplicand.hasExactIntDomain() || !multiplier.hasExactIntDomain()) {
            BigInteger l1 = multiplicand.getLowBoundBig();
            BigInteger h1 = multiplicand.getHighBoundBig();
            BigInteger l2 = multiplier.getLowBoundBig();
            BigInteger h2 = multiplier.getHighBoundBig();
            BigInteger exactLowBig;
            BigInteger exactHighBig;
            if (multiplicand.equals(multiplier)) {
                BigInteger ll = l1.multiply(l1);
                BigInteger hh = h1.multiply(h1);
                exactLowBig = (l1.signum() <= 0 && h1.signum() >= 0) ? BigInteger.ZERO : ll.min(hh);
                exactHighBig = ll.max(hh);
            } else {
                BigInteger p1 = l1.multiply(l2);
                BigInteger p2 = l1.multiply(h2);
                BigInteger p3 = h1.multiply(l2);
                BigInteger p4 = h1.multiply(h2);
                exactLowBig = p1.min(p2).min(p3.min(p4));
                exactHighBig = p1.max(p2).max(p3.max(p4));
            }
            return wideMul(multiplicand, multiplier, intRange, exactLowBig, exactHighBig);
        }
        long low1 = multiplicand.getLowBound();
        long high1 = multiplicand.getHighBound();
        long low2 = multiplier.getLowBound();
        long high2 = multiplier.getHighBound();
        long exactLow;
        long exactHigh;
        if (multiplicand.equals(multiplier)) {
            long ll = low1 * low1;
            long hh = high1 * high1;
            exactLow = (low1 <= 0L && high1 >= 0L) ? 0L : Math.min(ll, hh);
            exactHigh = Math.max(ll, hh);
        } else {
            long ll = low1 * low2;
            long lh = low1 * high2;
            long hl = high1 * low2;
            long hh = high1 * high2;
            exactLow = Math.min(Math.min(ll, lh), Math.min(hl, hh));
            exactHigh = Math.max(Math.max(ll, lh), Math.max(hl, hh));
        }
        if (exactLow < Integer.MIN_VALUE || exactHigh >= Integer.MAX_VALUE) {
            // Keep exact 64-bit bounds without clamping to intRange or throwing a
            // false UnsatisfiableException; consumers either compare directly in
            // 64-bit arithmetic or reject unmaterializable auxiliaries with
            // IntegerRangeException.
            int satLow = (int) Math.max(Integer.MIN_VALUE, Math.min(Integer.MAX_VALUE - 2L, exactLow));
            int satHigh = (int) Math.max(satLow + 1L, Math.min(Integer.MAX_VALUE - 1L, exactHigh));
            return new IrMul(multiplicand, multiplier, intRange, boundDomain(satLow, satHigh),
                    exactLow, exactHigh, false);
        }
        Domain exactBounds = boundDomain((int) exactLow, (int) exactHigh);
        Domain domain;
        long m0 = multiplicand.getDomain().sizeLong();
        long m1 = multiplier.getDomain().sizeLong();
        // Enumerate the products of small domains, but not of large ones, e.g.
        // a decimal times a constant over the default range of decimals.
        if (multiplicand.equals(multiplier) && m0 <= (1 << 16)
                && (m0 <= 16 || (m0 * m0 <= intRange.sizeLong() && m0 * m0 <= (1 << 16)))) {
            TIntSet domainSet = new TIntHashSet();
            PrimitiveIterator.OfInt iter0 = multiplicand.getDomain().iterator();
            while (iter0.hasNext()) {
                long i0 = iter0.next();
                domainSet.add((int) (i0 * i0));
            }
            domain = enumDomain(domainSet);
            if (domain.isConstant() && IrUtil.isAlwaysDefined(multiplicand)) {
                return constant(domain.getLowBound());
            }
            exactLow = domain.getLowBound();
            exactHigh = domain.getHighBound();
        } else if (!multiplicand.equals(multiplier) && m0 <= (1 << 16) && m1 <= (1 << 16)
                && (m0 * m1 <= 16 || (m0 * m1 <= intRange.sizeLong() && m0 * m1 <= 1 << 16))) {
            TIntSet domainSet = new TIntHashSet();
            PrimitiveIterator.OfInt iter0 = multiplicand.getDomain().iterator();
            // TODO: implement domain.mul
            while (iter0.hasNext()) {
                long i0 = iter0.next();
                PrimitiveIterator.OfInt iter1 = multiplier.getDomain().iterator();
                while (iter1.hasNext()) {
                    long i1 = iter1.next();
                    domainSet.add((int) (i0 * i1));
                }
            }
            domain = enumDomain(domainSet);
            if (domain.isConstant()
                    && IrUtil.isAlwaysDefined(multiplicand)
                    && IrUtil.isAlwaysDefined(multiplier)) {
                return constant(domain.getLowBound());
            }
            exactLow = domain.getLowBound();
            exactHigh = domain.getHighBound();
        } else {
            domain = exactBounds;
        }
        return new IrMul(multiplicand, multiplier, intRange, domain,
                exactLow, exactHigh, true);
    }

    public static Domain mulBoundDomain(Domain multiplicandDomain, Domain multiplierDomain) {
        int low1 = multiplicandDomain.getLowBound();
        int high1 = multiplicandDomain.getHighBound();
        int low2 = multiplierDomain.getLowBound();
        int high2 = multiplierDomain.getHighBound();
        int ll = mulTwo(low1, low2);
        int lh = mulTwo(low1, high2);
        int hl = mulTwo(high1, low2);
        int hh = mulTwo(high1, high2);
        return boundDomain(
                Util.min(ll, lh, hl, hh),
                Util.max(ll, lh, hl, hh));
    }

    public static IrIntExpr mul(IrIntExpr[] multiplicands, Domain intRange) {
        if (multiplicands.length == 0) {
            return One;
        }
        IrIntExpr product = multiplicands[0];
        for (int i = 1; i < multiplicands.length; i++) {
            product = mul(product, multiplicands[i], intRange);
        }
        return product;
    }

    public static IrIntExpr div(int dividend, IrIntExpr divisor) {
        return div(constant(dividend), divisor);
    }

    public static IrIntExpr div(IrIntExpr dividend, int divisor) {
        if (divisor == 1) {
            return dividend;
        }
        return div(dividend, constant(divisor));
    }

    public static IrIntExpr div(IrIntExpr dividend, IrIntExpr divisor) {
        requireExactIntDomain(dividend, "integer division");
        requireExactIntDomain(divisor, "integer division");
        if (dividend.isConstant() && dividend.getLowBound() == 0
                && !divisor.getDomain().contains(0)
                && IrUtil.isAlwaysDefined(divisor)) {
            return dividend;
        }
        if (divisor.isConstant() && divisor.getLowBound() == 1) {
            return dividend;
        }
        if (divisor.isConstant() && divisor.getLowBound() == 0) {
            throw new UnsatisfiableException();
        }
        if (dividend.isConstant() && divisor.isConstant()) {
            long value = (long) dividend.getLowBound() / (long) divisor.getLowBound();
            if (value < Integer.MIN_VALUE || value >= Integer.MAX_VALUE) {
                throw new IntegerRangeException("integer division", value, value);
            }
            return constant((int) value);
        }
        long dLow = dividend.getDomain().getLowBound();
        long dHigh = dividend.getDomain().getHighBound();
        Domain divisorDomain = divisor.getDomain();
        Domain negDiv = divisorDomain.boundHigh(-1);
        Domain posDiv = divisorDomain.boundLow(1);
        long min = Long.MAX_VALUE;
        long max = Long.MIN_VALUE;
        if (!negDiv.isEmpty()) {
            long[] rs = {negDiv.getLowBound(), negDiv.getHighBound()};
            for (long r : rs) {
                long q1 = dLow / r;
                long q2 = dHigh / r;
                min = Math.min(min, Math.min(q1, q2));
                max = Math.max(max, Math.max(q1, q2));
            }
        }
        if (!posDiv.isEmpty()) {
            long[] rs = {posDiv.getLowBound(), posDiv.getHighBound()};
            for (long r : rs) {
                long q1 = dLow / r;
                long q2 = dHigh / r;
                min = Math.min(min, Math.min(q1, q2));
                max = Math.max(max, Math.max(q1, q2));
            }
        }
        if (min > max) {
            throw new UnsatisfiableException();
        }
        if (min < Integer.MIN_VALUE || max >= Integer.MAX_VALUE) {
            throw new IntegerRangeException("integer division", min, max);
        }
        if (min == max && !divisorDomain.contains(0)
                && IrUtil.isAlwaysDefined(dividend)
                && IrUtil.isAlwaysDefined(divisor)) {
            return constant((int) min);
        }
        return new IrDiv(dividend, divisor, boundDomain((int) min, (int) max));
    }

    /**
     * The largest magnitude of the result of a decimal multiplication or
     * division. Choco-solver rejects domains wider than {@code Integer.MAX_VALUE}.
     */
    private static final long DecimalArithmBound = Integer.MAX_VALUE / 2 - 1;

    /**
     * Multiplication or division of decimals scaled by {@code one}, rounded
     * half away from zero.
     *
     * @param op multiplication or division
     * @param left the multiplicand or dividend
     * @param right the multiplier or divisor
     * @param one the integer representing the decimal 1
     * @param decimalRange the range of decimals, limits the result
     * @return {@code round(left * right / one)} or
     * {@code round(left * one / right)}
     */
    public static IrIntExpr decimalArithm(IrDecimalArithm.Op op, IrIntExpr left, IrIntExpr right,
            int one, Domain decimalRange) {
        requireExactIntDomain(left, "decimal arithmetic");
        requireExactIntDomain(right, "decimal arithmetic");
        boolean mul = op == IrDecimalArithm.Op.Mul;
        if (left.isConstant() && right.isConstant()) {
            long l = left.getLowBound();
            long r = right.getLowBound();
            if (!mul && r == 0) {
                throw new UnsatisfiableException();
            }
            long value = mul ? Util.divRound(l * r, one) : Util.divRound(l * one, r);
            // Not limited to the range of decimals, see below; e.g. the product of
            // the uninitialized reference of a Clafer that does not exist.
            return constant((int) Math.max(-DecimalArithmBound, Math.min(DecimalArithmBound, value)));
        }
        if (right.isConstant() && right.getLowBound() == one) {
            return left;
        }
        if (mul && left.isConstant() && left.getLowBound() == one) {
            return right;
        }
        if (mul && ((left.isConstant() && left.getLowBound() == 0 && IrUtil.isAlwaysDefined(right))
                || (right.isConstant() && right.getLowBound() == 0 && IrUtil.isAlwaysDefined(left)))) {
            return Zero;
        }
        long low = Long.MAX_VALUE;
        long high = Long.MIN_VALUE;
        long[] ls = {left.getLowBound(), left.getHighBound()};
        if (mul) {
            for (long l : ls) {
                for (long r : new long[]{right.getLowBound(), right.getHighBound()}) {
                    long value = Util.divRound(l * r, one);
                    low = Math.min(low, value);
                    high = Math.max(high, value);
                }
            }
        } else {
            // The divisor is not zero: the bounds of each sign of the divisor.
            List<long[]> parts = new ArrayList<>(2);
            if (right.getLowBound() < 0) {
                parts.add(new long[]{right.getLowBound(), Math.min(right.getHighBound(), -1)});
            }
            if (right.getHighBound() > 0) {
                parts.add(new long[]{Math.max(right.getLowBound(), 1), right.getHighBound()});
            }
            if (parts.isEmpty()) {
                throw new UnsatisfiableException();
            }
            for (long[] part : parts) {
                for (long l : ls) {
                    for (long r : part) {
                        long value = Util.divRound(l * one, r);
                        low = Math.min(low, value);
                        high = Math.max(high, value);
                    }
                }
            }
        }
        // The result is not limited to the range of decimals: an operand can be
        // the uninitialized reference of a Clafer that does not exist, e.g. in
        // [ all i : Item | i.dref * 1.5 <= 30 ], and the product must not fail
        // then. Saturated so that Choco-solver accepts the domain.
        low = Math.max(low, -DecimalArithmBound);
        high = Math.min(high, DecimalArithmBound);
        return new IrDecimalArithm(op, left, right, one, decimalRange, boundDomain((int) low, (int) high));
    }

    public static IrIntExpr mod(IrIntExpr dividend, IrIntExpr divisor) {
        requireExactIntDomain(dividend, "integer remainder");
        requireExactIntDomain(divisor, "integer remainder");
        // A partial expression can have only zero in its result domain without
        // being a constant. It still cannot be a valid remainder divisor.
        if (divisor.getDomain().isConstant() && divisor.getLowBound() == 0) {
            throw new UnsatisfiableException();
        }
        if (dividend.isConstant() && dividend.getLowBound() == 0
                && !divisor.getDomain().contains(0)
                && IrUtil.isAlwaysDefined(divisor)) {
            return dividend;
        }
        if (dividend.isConstant() && divisor.isConstant()) {
            return constant(dividend.getLowBound() % divisor.getLowBound());
        }
        long dLow = divisor.getDomain().getLowBound();
        long dHigh = divisor.getDomain().getHighBound();
        long maxAbsD = Math.max(Math.abs(dLow), Math.abs(dHigh));
        long limit = maxAbsD - 1L;
        long nLo = dividend.getDomain().getLowBound();
        long nHi = dividend.getDomain().getHighBound();
        long min;
        long max;
        if (nLo >= 0L) {
            min = 0L;
            max = Math.min(nHi, limit);
        } else if (nHi <= 0L) {
            min = Math.max(nLo, -limit);
            max = 0L;
        } else {
            min = Math.max(nLo, -limit);
            max = Math.min(nHi, limit);
        }
        return new IrMod(dividend, divisor, boundDomain((int) min, (int) max));
    }

    public static IrIntExpr element(IrIntExpr[] array, IrIntExpr index) {
        return element(array(array), index);
    }

    public static IrIntExpr element(IrIntArrayExpr array, IrIntExpr index) {
        requireExactIntDomain(index, "array element");
        Domain valid = index.getDomain().boundBetween(0, array.length() - 1);
        if (valid.isEmpty()) {
            throw new UnsatisfiableException();
        }
        IrIntArrayExpr $array = subArray(array, 0, valid.getHighBound() + 1);

        if (index.isConstant()) {
            return get($array, index.getLowBound());
        } else if (index instanceof IrBoolExpr && $array.length() >= 2) {
            return ternary((IrBoolExpr) index, get($array, 1), get($array, 0));
        }

        Optional<Domain> domain = Util.mapWithin(
                valid.stream(), $array.getDomains())
                .reduce(Domain::union);
        assert domain.isPresent();
        IrElement element = new IrElement($array, index, domain.get());
        return IrUtil.asConstant(element);
    }

    public static IrIntExpr count(int value, IrIntArrayExpr array) {
        List<IrIntExpr> filter = new ArrayList<>();
        int count = 0;
        for (IrIntExpr i : IrUtil.asArray(array)) {
            if (i.equals(constant(value))) {
                count++;
            } else if (i.getDomain().contains(value)) {
                filter.add(i);
            }
        }
        switch (filter.size()) {
            case 0:
                return constant(count);
            case 1:
                return add(equal(value, filter.get(0)), count);
            default:
                return add(
                        new IrCount(value,
                                array.length() == filter.size() ? array : intArray(filter),
                                boundDomain(0, filter.size())),
                        count);
        }
    }

    public static IrIntExpr countNotEqual(int value, IrIntArrayExpr array) {
        return sub(array.length(), count(value, array));
    }

    public static IrIntExpr max(IrSetExpr set, int defaultValue) {
        if (set.getCard().getHighBound() == 0 && IrUtil.isAlwaysDefined(set)) {
            return constant(defaultValue);
        }
        if (set instanceof IrSingleton) {
            IrSingleton singleton = (IrSingleton) set;
            return singleton.getValue();
        }
        Domain domain = set.getEnv();
        if (!set.getKer().isEmpty()) {
            domain = domain.boundLow(set.getKer().getHighBound());
        }
        return IrUtil.asConstant(new IrSetMax(set, defaultValue, set.getCard().getLowBound() > 0
                ? domain : domain.insert(defaultValue)));
    }

    public static IrIntExpr min(IrSetExpr set, int defaultValue) {
        if (set.getCard().getHighBound() == 0 && IrUtil.isAlwaysDefined(set)) {
            return constant(defaultValue);
        }
        if (set instanceof IrSingleton) {
            IrSingleton singleton = (IrSingleton) set;
            return singleton.getValue();
        }
        Domain domain = set.getEnv();
        if (!set.getKer().isEmpty()) {
            domain = domain.boundHigh(set.getKer().getLowBound());
        }
        return IrUtil.asConstant(new IrSetMin(set, defaultValue, set.getCard().getLowBound() > 0
                ? domain : domain.insert(defaultValue)));
    }

    public static IrIntExpr sum(IrSetExpr set) {
        if (set.getCard().getHighBound() == 0 && IrUtil.isAlwaysDefined(set)) {
            return Zero;
        }
        if (set.getCard().getHighBound() == 1) {
            return min(set, 0);
        }
        if (set instanceof IrSingleton) {
            IrSingleton singleton = (IrSingleton) set;
            return singleton.getValue();
        }

        long sum = 0;
        PrimitiveIterator.OfInt kerIter = set.getKer().iterator();
        while (kerIter.hasNext()) {
            sum += kerIter.nextInt();
        }
        long count = set.getKer().sizeLong();

        // Calculate low
        long low = sum;
        long lowCount = count;
        PrimitiveIterator.OfInt envIter = set.getEnv().iterator();
        while (lowCount < set.getCard().getHighBound() && envIter.hasNext()) {
            int env = envIter.next();
            if (env >= 0 && lowCount >= set.getCard().getLowBound()) {
                break;
            }
            if (!set.getKer().contains(env)) {
                low += env;
                lowCount++;
            }
        }

        // Calculate high
        long high = sum;
        long highCount = count;
        envIter = set.getEnv().iterator(false);
        while (highCount < set.getCard().getHighBound() && envIter.hasNext()) {
            int env = envIter.next();
            if (env <= 0 && highCount >= set.getCard().getLowBound()) {
                break;
            }
            if (!set.getKer().contains(env)) {
                high += env;
                highCount++;
            }
        }

        if (low < Integer.MIN_VALUE || high >= Integer.MAX_VALUE) {
            throw new IntegerRangeException("set sum", low, high);
        }
        return new IrSetSum(set, boundDomain((int) low, (int) high));
    }

    public static IrIntExpr ternary(IrBoolExpr antecedent, IrIntExpr consequent, IrIntExpr alternative) {
        if (antecedent.getDomain().isTrue()) {
            return consequent;
        }
        if (antecedent.getDomain().isFalse()) {
            return alternative;
        }
        if (consequent.equals(alternative)) {
            return consequent;
        }
        requireExactIntDomain(consequent, "conditional integer expression");
        requireExactIntDomain(alternative, "conditional integer expression");
        Domain domain = consequent.getDomain().union(alternative.getDomain());
        return new IrTernary(antecedent, consequent, alternative, domain);
    }

    public static IrIntExpr length(IrStringExpr string) {
        if (string instanceof IrStringVar) {
            return ((IrStringVar) string).getLengthVar();
        }
        return new IrLength(string, string.getLength());
    }

    /**
     *******************
     *
     * Set
     *
     *******************
     */
    public static final IrSetVar EmptySet = new IrSetVar(EmptyDomain);

    public static IrSetVar set(String name, int lowEnv, int highEnv) {
        return set(name, boundDomain(lowEnv, highEnv));
    }

    public static IrSetVar set(String name, int lowEnv, int highEnv, int lowKer, int highKer) {
        return set(name, boundDomain(lowEnv, highEnv), boundDomain(lowKer, highKer));
    }

    public static IrSetVar set(String name, int lowEnv, int highEnv, int[] ker) {
        return set(name, boundDomain(lowEnv, highEnv), enumDomain(ker));
    }

    public static IrSetVar set(String name, int[] env) {
        return set(name, enumDomain(env));
    }

    public static IrSetVar set(String name, int[] env, int lowKer, int highKer) {
        return set(name, enumDomain(env), boundDomain(lowKer, highKer));
    }

    public static IrSetVar set(String name, int[] env, int[] ker) {
        return set(name, enumDomain(env), enumDomain(ker));
    }

    public static IrSetVar set(String name, Domain env) {
        return set(name, env, EmptyDomain);
    }

    public static IrSetVar set(String name, Domain env, Domain ker) {
        return set(name, env, ker, boundDomain(ker.size(), env.size()));
    }

    public static IrSetVar set(String name, Domain env, Domain ker, Domain card) {
        return set(name, env, ker, domainInt("|" + name + "|", card));
    }

    public static IrSetVar set(String name, Domain env, Domain ker, IrIntVar card) {
        IrSetVar var = new IrSetVar(name, env, ker, card);
        if (var.isConstant()) {
            return constant(var.getKer());
        }
        return var;
    }

    public static IrSetVar constant(int[] value) {
        return constant(enumDomain(value));
    }

    public static IrSetVar constant(TIntCollection value) {
        return constant(enumDomain(value));
    }

    public static IrSetVar constant(TIntSet value) {
        return constant(enumDomain(value));
    }

    public static IrSetVar constant(Domain value) {
        if (value.isEmpty()) {
            return EmptySet;
        }
        return new IrSetVar(value);
    }

    public static IrSetExpr singleton(IrIntExpr value) {
        requireExactIntDomain(value, "singleton set");
        if (value.isConstant()) {
            return constant(constantDomain(value.getLowBound()));
        }
        return new IrSingleton(value, value.getDomain(), EmptyDomain);
    }

    public static IrSetExpr singletonFilter(IrIntExpr value, int filter) {
        requireExactIntDomain(value, "singleton set");
        if (!value.getDomain().contains(filter)) {
            return singleton(value);
        }
        if (value.isConstant()) {
            return value.getLowBound() == filter ? EmptySet : singleton(value);
        }
        return new IrSingletonFilter(value, filter, value.getDomain().remove(filter), EmptyDomain, ZeroOneDomain);
    }

    public static IrSetExpr arrayToSet(IrIntExpr[] array, Integer globalCardinality) {
        requireExactIntDomain(array, "set construction");
        switch (array.length) {
            case 0:
                return EmptySet;
            case 1:
                return singleton(array[0]);
            default:
                Domain env = array[0].getDomain();
                for (int i = 1; i < array.length; i++) {
                    env = env.union(array[i].getDomain());
                }
                TIntSet values = new TIntHashSet();
                for (IrIntExpr i : array) {
                    if (i.isConstant()) {
                        values.add(i.getLowBound());
                    }
                }
                Domain ker = enumDomain(values);
                int lowCard = Math.max(
                        globalCardinality == null ? 1 : divRoundUp(array.length, globalCardinality),
                        ker.size());
                int highCard = Math.min(array.length, env.size());
                if (lowCard > highCard) {
                    assert globalCardinality > 0;
                    throw new UnsatisfiableException();
                }
                Domain card = boundDomain(lowCard, highCard);
                return IrUtil.asConstant(new IrArrayToSet(array, env, ker, card, globalCardinality));
        }
    }

    public static IrSetExpr element(IrSetArrayExpr array, IrIntExpr index) {
        requireExactIntDomain(index, "set array element");
        Domain valid = index.getDomain().boundBetween(0, array.length() - 1);
        if (valid.isEmpty()) {
            throw new UnsatisfiableException();
        }
        IrSetArrayExpr $array = subArray(array, 0, valid.getHighBound() + 1);
        if (index.isConstant()) {
            return get($array, index.getLowBound());
        } else if (index instanceof IrBoolExpr && $array.length() >= 2) {
            return ternary((IrBoolExpr) index, get($array, 1), get($array, 0));
        }

        PrimitiveIterator.OfInt iter = valid.iterator();
        assert iter.hasNext();

        int val = iter.next();
        Domain env = $array.getEnvs()[val];
        Domain ker = $array.getKers()[val];
        Domain card = $array.getCards()[val];
        while (iter.hasNext()) {
            val = iter.next();
            env = env.union($array.getEnvs()[val]);
            ker = ker.intersection($array.getKers()[val]);
            card = card.union($array.getCards()[val]);
        }
        IrSetElement element = new IrSetElement($array, index, env, ker, card);
        return IrUtil.asConstant(element);
    }

    /**
     * Relational join.
     *
     * Union{for all i in take} children[i]
     *
     * @param take
     * @param children
     * @param injective
     * @return the join expression take.children
     */
    public static IrSetExpr joinRelation(IrSetExpr take, IrSetArrayExpr children, boolean injective) {
        Domain takeEnv = take.getEnv();
        Domain takeKer = take.getKer();
        Domain takeCard = take.getCard();

        if (takeEnv.isEmpty()) {
            return EmptySet;
        }
        IrSetArrayExpr $children = subArray(children, 0, takeEnv.getHighBound() + 1);

        IrIntExpr[] ints = IrUtil.asInts($children);
        if (ints != null) {
            return joinFunction(take, ints, injective ? 1 : null);
        }

        boolean identityOrEmpty = true;
        int maxIdentity = -1;
        int minEmpty = Integer.MAX_VALUE;
        PrimitiveIterator.OfInt idIter = takeEnv.iterator();
        while (idIter.hasNext()) {
            int val = idIter.next();
            if (val < 0 || val >= $children.length()) {
                identityOrEmpty = false;
                break;
            }
            IrSetExpr child = get($children, val);
            if (child.isConstant() && child.getKer().size() == 1 && child.getKer().getLowBound() == val) {
                if (val > maxIdentity) {
                    maxIdentity = val;
                }
            } else if (child.isConstant() && child.getKer().isEmpty()) {
                if (val < minEmpty) {
                    minEmpty = val;
                }
            } else {
                identityOrEmpty = false;
                break;
            }
        }
        if (identityOrEmpty && maxIdentity < minEmpty) {
            if (maxIdentity < 0) {
                return EmptySet;
            }
            return minEmpty == Integer.MAX_VALUE ? take : mask(take, 0, maxIdentity + 1);
        }

        if (take.isConstant()) {
            int[] array = takeKer.getValues();
            IrSetExpr[] to = new IrSetExpr[array.length];
            for (int i = 0; i < to.length; i++) {
                // TODO optimize
                to[i] = get($children, array[i]);
            }
            return union(to, injective);
        }

        if (take instanceof IrSingleton) {
            IrSingleton singleton = (IrSingleton) take;
            return element(children, singleton.getValue());
        }

        // Compute env
        Domain env = Util.map(
                takeEnv.stream(), $children.getEnvs())
                .reduce(Domain::union).orElse(EmptyDomain);

        // Compute ker
        Domain ker = Util.map(
                takeKer.stream(), $children.getKers())
                .reduce(Domain::union).orElse(EmptyDomain);

        // Compute card
        int index = 0;
        int[] childrenLowCards = new int[takeEnv.size() - takeKer.size()];
        int[] childrenHighCards = new int[takeEnv.size() - takeKer.size()];
        int cardLow = 0, cardHigh = 0;

        PrimitiveIterator.OfInt iter = takeEnv.iterator();
        while (iter.hasNext()) {
            int val = iter.next();
            Domain childDomain = $children.getCards()[val];
            if (takeKer.contains(val)) {
                cardLow = injective
                        ? cardLow + childDomain.getLowBound()
                        : Math.max(cardLow, childDomain.getLowBound());
                cardHigh += childDomain.getHighBound();
            } else {
                childrenLowCards[index] = childDomain.getLowBound();
                childrenHighCards[index] = childDomain.getHighBound();
                index++;
            }
        }
        assert index == childrenLowCards.length;
        assert index == childrenHighCards.length;

        Arrays.sort(childrenLowCards);
        Arrays.sort(childrenHighCards);

        for (int i = 0; i < takeCard.getLowBound() - takeKer.size(); i++) {
            cardLow = injective
                    ? cardLow + childrenLowCards[i]
                    : Math.max(cardLow, childrenLowCards[i]);
        }
        for (int i = 0; i < takeCard.getHighBound() - takeKer.size(); i++) {
            cardHigh += childrenHighCards[childrenHighCards.length - 1 - i];
        }
        cardLow = Math.max(cardLow, ker.size());
        cardHigh = Math.min(cardHigh, env.size());
        Domain card = boundDomain(cardLow, cardHigh);

        return IrUtil.asConstant(new IrJoinRelation(take, $children, env, ker, card, injective));
    }

    public static IrSetExpr joinFunction(IrSetExpr take, IrIntExpr[] refs, Integer globalCardinality) {
        return joinFunction(take, array(refs), globalCardinality);
    }

    private static boolean isIdentityRelation(IrIntArrayExpr refs) {
        for (int i = 0; i < refs.length(); i++) {
            Domain domain = refs.getDomains()[i];
            if (!domain.isConstant() || domain.getLowBound() != i) {
                return false;
            }
        }
        return true;
    }

    public static IrSetExpr joinFunction(IrSetExpr take, IrIntArrayExpr refs, Integer globalCardinality) {
        Domain takeEnv = take.getEnv();
        Domain takeKer = take.getKer();
        Domain takeCard = take.getCard();

        if (takeEnv.isEmpty()) {
            return EmptySet;
        }
        IrIntArrayExpr $refs = subArray(refs, 0, takeEnv.getHighBound() + 1);

        if (take.isConstant()) {
            int[] array = takeKer.getValues();
            IrIntExpr[] to = new IrIntExpr[array.length];
            for (int i = 0; i < to.length; i++) {
                to[i] = get($refs, array[i]);
            }
            return arrayToSet(to, globalCardinality);
        }

        if (isIdentityRelation($refs)) {
            return take;
        }

        if (take instanceof IrSingleton) {
            IrSingleton singleton = (IrSingleton) take;
            return singleton(element(refs, singleton.getValue()));
        }

        // Compute env
        Domain env = Util.map(
                takeEnv.stream(), refs.getDomains())
                .reduce(Domain::union).orElse(EmptyDomain);

        // Compute ker
        Domain ker = Util.map(
                takeKer.stream(), refs.getDomains())
                .filter(Domain::isConstant).reduce(Domain::union).orElse(EmptyDomain);

        // Compute card
        int lowTakeCard = takeCard.getLowBound();
        int highTakeCard = takeCard.getHighBound();
        Domain card;
        if (globalCardinality == null) {
            card = lowTakeCard == 0
                    ? boundDomain(Math.max(0, ker.size()), Math.min(highTakeCard, env.size()))
                    : boundDomain(Math.max(1, ker.size()), Math.min(highTakeCard, env.size()));
        } else {
            card = boundDomain(
                    divRoundUp(Math.max(lowTakeCard, ker.size()), globalCardinality),
                    Math.min(highTakeCard, env.size()));
        }

        return IrUtil.asConstant(new IrJoinFunction(take, $refs, env, ker, card, globalCardinality));
    }

    private static int divRoundUp(int a, int b) {
        assert a >= 0;
        assert b > 0;

        return (a + b - 1) / b;
    }

    public static IrSetExpr difference(IrSetExpr minuend, IrSetExpr subtrahend) {
        Domain env = minuend.getEnv().difference(subtrahend.getKer());
        Domain ker = minuend.getKer().difference(subtrahend.getEnv());
        int low = Math.max(0, minuend.getCard().getLowBound() - subtrahend.getCard().getHighBound());
        int high = minuend.getCard().getHighBound();
        Domain card = boundDomain(Math.max(low, ker.size()), Math.min(high, env.size()));
        return new IrSetDifference(minuend, subtrahend, env, ker, card);
    }

    public static IrSetExpr intersection(IrSetExpr... operands) {
        List<IrSetExpr> flatten = new ArrayList<>(operands.length);
        for (IrSetExpr operand : operands) {
            if (operand instanceof IrSetIntersection) {
                // Invariant: No nested IrSetIntersection
                flatten.addAll(Arrays.asList(((IrSetIntersection) operand).getOperands()));
            } else {
                flatten.add(operand);
            }
        }
        Domain constants = null;
        List<IrSetExpr> filter = new ArrayList<>();
        for (IrSetExpr operand : flatten) {
            if (operand.isConstant()) {
                if (constants == null) {
                    constants = operand.getKer();
                } else {
                    constants = constants.intersection(operand.getKer());
                }
            } else {
                filter.add(operand);
            }
        }
        if (constants != null) {
            filter.add(constant(constants));
        }
        IrSetExpr[] ops = filter.toArray(new IrSetExpr[filter.size()]);
        switch (ops.length) {
            case 0:
                return EmptySet;
            case 1:
                return ops[0];
            default:
                Domain env = ops[0].getEnv();
                Domain ker = ops[0].getKer();
                int low = 0;
                int high = ops[0].getCard().getHighBound();
                for (int i = 1; i < ops.length; i++) {
                    env = env.intersection(ops[i].getEnv());
                    ker = ker.intersection(ops[i].getKer());
                    high = Math.max(high, ops[i].getCard().getHighBound());
                }
                Domain card = boundDomain(
                        Math.max(low, ker.size()),
                        Math.min(high, env.size()));
                return new IrSetIntersection(ops, env, ker, card);
        }
    }

    private static IrBoolExpr unionIsEmpty(IrSetUnion union) {
        IrSetExpr[] operands = union.getOperands();
        IrBoolExpr[] empty = new IrBoolExpr[operands.length];
        for (int i = 0; i < operands.length; i++) {
            empty[i] = equal(card(operands[i]), 0);
        }
        return and(empty);
    }

    private static IrBoolExpr unionIsNonEmpty(IrSetUnion union) {
        IrSetExpr[] operands = union.getOperands();
        IrBoolExpr[] nonEmpty = new IrBoolExpr[operands.length];
        for (int i = 0; i < operands.length; i++) {
            nonEmpty[i] = greaterThanEqual(card(operands[i]), 1);
        }
        return or(nonEmpty);
    }

    private static boolean areEnvelopesDisjoint(IrSetExpr[] ops) {
        if (ops.length <= 1) {
            return true;
        }
        Domain seen = ops[0].getEnv();
        for (int i = 1; i < ops.length; i++) {
            Domain opEnv = ops[i].getEnv();
            if (seen.intersects(opEnv)) {
                return false;
            }
            seen = seen.union(opEnv);
        }
        return true;
    }

    public static IrSetExpr union(IrSetExpr... operands) {
        return union(operands, false);
    }

    public static IrSetExpr unionDisjoint(IrSetExpr... operands) {
        return union(operands, true);
    }

    public static IrSetExpr union(IrSetExpr[] operands, boolean disjoint) {
        List<IrSetExpr> flatten = new ArrayList<>(operands.length);
        boolean allDisjoint = disjoint;
        for (IrSetExpr operand : operands) {
            if (operand instanceof IrSetUnion union) {
                if (allDisjoint && !union.isDisjoint()) {
                    flatten.add(union);
                } else {
                    // Invariant: No nested IrSetUnion of matching disjointness
                    flatten.addAll(Arrays.asList(union.getOperands()));
                }
            } else {
                flatten.add(operand);
            }
        }
        Domain constants = Domains.EmptyDomain;
        List<IrSetExpr> filter = new ArrayList<>();
        Set<IrSetExpr> seen = allDisjoint ? null : new HashSet<>();
        for (IrSetExpr operand : flatten) {
            if (operand.isConstant()) {
                constants = constants.union(operand.getKer());
            } else if (seen == null || seen.add(operand)) {
                filter.add(operand);
            }
        }
        if (!constants.isEmpty()) {
            filter.add(constant(constants));
        }
        IrSetExpr[] ops = filter.toArray(new IrSetExpr[filter.size()]);
        switch (ops.length) {
            case 0:
                return EmptySet;
            case 1:
                return ops[0];
            default:
                if (!allDisjoint && areEnvelopesDisjoint(ops)) {
                    allDisjoint = true;
                }
                Domain env = ops[0].getEnv();
                Domain ker = ops[0].getKer();
                Domain operandCard = ops[0].getCard();
                int low = operandCard.getLowBound();
                int high = operandCard.getHighBound();
                for (int i = 1; i < ops.length; i++) {
                    env = env.union(ops[i].getEnv());
                    ker = ker.union(ops[i].getKer());
                    operandCard = ops[i].getCard();
                    low = allDisjoint
                            ? low + operandCard.getLowBound()
                            : Math.max(low, operandCard.getLowBound());
                    high += operandCard.getHighBound();
                }
                int cardLow = Math.max(low, ker.size());
                int cardHigh = Math.min(high, env.size());
                if (cardLow > cardHigh) {
                    throw new IllegalSetException();
                }
                Domain card = boundDomain(cardLow, cardHigh);
                return IrUtil.asConstant(new IrSetUnion(ops, env, ker, card, allDisjoint));
        }
    }

    public static IrSetExpr offset(IrSetExpr set, int offset) {
        if (offset == 0) {
            return set;
        }
        if (set instanceof IrOffset) {
            IrOffset nested = (IrOffset) set;
            return offset(nested.getSet(), offset + nested.getOffset());
        }
        Domain env = set.getEnv().offset(offset);
        Domain ker = set.getKer().offset(offset);
        Domain card = set.getCard();
        return IrUtil.asConstant(new IrOffset(set, offset, env, ker, card));
    }

    public static IrSetExpr mask(IrSetExpr set, int from, int to) {
        if (from > to) {
            throw new IllegalArgumentException();
        }
        if (from == to || set.getEnv().isEmpty()) {
            return EmptySet;
        }
        if (from <= set.getEnv().getLowBound() && to > set.getEnv().getHighBound()) {
            return offset(set, -from);
        }
        Domain env = set.getEnv().offset(-from).boundBetween(0, to - from - 1);
        Domain ker = set.getKer().offset(-from).boundBetween(0, to - from - 1);
        Domain card = boundDomain(ker.size(), Math.min(env.size(), set.getCard().getHighBound()));
        return IrUtil.asConstant(new IrMask(set, from, to, env, ker, card));
    }

    public static IrSetExpr ternary(IrBoolExpr antecedent, IrSetExpr consequent, IrSetExpr alternative) {
        if (antecedent.getDomain().isTrue()) {
            return consequent;
        }
        if (antecedent.getDomain().isFalse()) {
            return alternative;
        }
        if (consequent.equals(alternative)) {
            return consequent;
        }
        Domain env = consequent.getEnv().union(alternative.getEnv());
        Domain ker = consequent.getKer().intersection(alternative.getKer());
        Domain card = consequent.getCard().union(alternative.getCard());
        return new IrSetTernary(antecedent, consequent, alternative, env, ker, card);
    }

    public static IrSetExpr containsTernary(IrSetExpr antecedent, int x, IrSetExpr consequent) {
        if (antecedent.getKer().contains(x)) {
            return consequent;
        }
        if (!antecedent.getEnv().contains(x)) {
            return EmptySet;
        }
        return new IrContainsSetTernary(antecedent, x, consequent, consequent.getEnv(), EmptyDomain, consequent.getCard().insert(0));
    }

    /**
     *******************
     *
     * Array
     *
     *******************
     */
    public static IrIntArrayExpr array(IrIntExpr... array) {
        requireExactIntDomain(array, "integer array");
        return new IrIntArrayVar(array);
    }

    public static IrIntArrayExpr intArray(List<IrIntExpr> array) {
        IrIntExpr[] elems = array.toArray(new IrIntExpr[array.size()]);
        requireExactIntDomain(elems, "integer array");
        return new IrIntArrayVar(elems);
    }

    public static IrSetArrayExpr array(IrSetExpr... array) {
        return new IrSetArrayVar(array);
    }

    public static IrSetArrayExpr setArray(List<IrSetExpr> array) {
        return new IrSetArrayVar(array.toArray(new IrSetExpr[array.size()]));
    }

    public static IrIntExpr get(IrIntArrayExpr expr, int index) {
        if (expr instanceof IrIntArrayVar) {
            IrIntArrayVar var = (IrIntArrayVar) expr;
            return var.getArray()[index];
        }
        return IrUtil.asConstant(new IrElement(expr, constant(index), expr.getDomains()[index]));
    }

    public static IrSetExpr get(IrSetArrayExpr expr, int index) {
        if (expr instanceof IrSetArrayVar) {
            IrSetArrayVar var = (IrSetArrayVar) expr;
            return var.getArray()[index];
        }
        return IrUtil.asConstant(new IrSetElement(expr, constant(index), expr.getEnvs()[index], expr.getKers()[index], expr.getCards()[index]));
    }

    public static IrIntArrayExpr subArray(IrIntArrayExpr expr, int from, int to) {
        if (from == 0 && to == expr.length()) {
            return expr;
        }
        IrIntExpr[] array = new IrIntExpr[to - from];
        for (int i = from; i < to; i++) {
            array[i - from] = get(expr, i);
        }
        return array(array);
    }

    public static IrSetArrayExpr subArray(IrSetArrayExpr expr, int from, int to) {
        if (from == 0 && to == expr.length()) {
            return expr;
        }
        IrSetExpr[] array = new IrSetExpr[to - from];
        for (int i = from; i < to; i++) {
            array[i - from] = get(expr, i);
        }
        return array(array);
    }

    public static IrSetArrayExpr cons(IrSetExpr left, IrSetArrayExpr right) {
        IrSetExpr[] array = new IrSetExpr[1 + right.length()];
        array[0] = left;
        for (int i = 0; i < right.length(); i++) {
            array[1 + i] = get(right, i);
        }
        return array(array);
    }

    public static IrIntArrayExpr snoc(IrIntArrayExpr left, IrIntExpr right) {
        IrIntExpr[] array = new IrIntExpr[left.length() + 1];
        for (int i = 0; i < left.length(); i++) {
            array[i] = get(left, i);
        }
        array[left.length()] = right;
        return array(array);
    }

    public static IrSetArrayExpr snoc(IrSetArrayExpr left, IrSetExpr right) {
        IrSetExpr[] array = new IrSetExpr[left.length() + 1];
        for (int i = 0; i < left.length(); i++) {
            array[i] = get(left, i);
        }
        array[left.length()] = right;
        return array(array);
    }

    public static IrSetArrayExpr concat(IrSetArrayExpr left, IrSetArrayExpr right) {
        IrSetExpr[] array = new IrSetExpr[left.length() + right.length()];
        for (int i = 0; i < left.length(); i++) {
            array[i] = get(left, i);
        }
        for (int i = 0; i < right.length(); i++) {
            array[left.length() + i] = get(right, i);
        }
        return array(array);
    }

    public static IrSetArrayExpr filterNotEqual(IrIntArrayExpr expr, int value) {
        IrSetExpr[] array = new IrSetExpr[expr.length()];
        for (int i = 0; i < array.length; i++) {
            IrIntExpr element = get(expr, i);
            array[i] = singletonFilter(element, value);
        }
        return array(array);
    }

    public static IrSetArrayExpr domainRestriction(IrSetExpr domain, IrSetArrayExpr relation) {
        IrSetExpr[] array = new IrSetExpr[relation.length()];
        for (int i = 0; i < array.length; i++) {
            array[i] = containsTernary(domain, i, get(relation, i));
        }
        return array(array);
    }

    public static IrSetArrayExpr rangeRestriction(IrSetArrayExpr relation, IrSetExpr range) {
        IrSetExpr[] array = new IrSetExpr[relation.length()];
        for (int i = 0; i < array.length; i++) {
            array[i] = intersection(get(relation, i), range);
        }
        return array(array);
    }

    public static IrSetArrayExpr inverse(IrSetArrayExpr relation, int length) {
        TIntSet[] envs = new TIntSet[length];
        TIntSet[] kers = new TIntSet[length];
        for (int i = 0; i < length; i++) {
            envs[i] = new TIntHashSet();
            kers[i] = new TIntHashSet();
        }
        for (int i = 0; i < relation.length(); i++) {
            PrimitiveIterator.OfInt iter = relation.getEnvs()[i].iterator();
            while (iter.hasNext()) {
                int val = iter.next();
                if (val < envs.length) {
                    envs[val].add(i);
                }
            }
            iter = relation.getKers()[i].iterator();
            while (iter.hasNext()) {
                int val = iter.next();
                if (val < kers.length) {
                    kers[val].add(i);
                }
            }
        }
        Domain[] cards = new Domain[length];
        for (int i = 0; i < cards.length; i++) {
            cards[i] = boundDomain(kers[i].size(), envs[i].size());
        }
        return new IrInverse(relation, enumDomains(envs), enumDomains(kers), cards);
    }

    public static IrSetArrayExpr transitiveClosure(IrSetArrayExpr relation, boolean reflexive) {
        int n = relation.length();
        Domain[] envs = new Domain[n];
        Domain[] kers = new Domain[n];
        Domain[] cards = new Domain[n];

        for (int i = 0; i < n; i++) {
            TIntSet env = reachable(relation.getEnvs(), i, reflexive);
            TIntSet ker = reachable(relation.getKers(), i, reflexive);
            envs[i] = enumDomain(env);
            kers[i] = enumDomain(ker);
            cards[i] = boundDomain(kers[i].size(), envs[i].size());
        }
        return new IrTransitiveClosure(relation, reflexive, envs, kers, cards);
    }

    /**
     * The nodes reachable from the node in one or more steps of the relation, and the node
     * itself if reflexive. A node is visited when it is first reached, so the search continues
     * past the direct successors (gsdlab/chocosolver#47).
     */
    private static TIntSet reachable(Domain[] relation, int from, boolean reflexive) {
        TIntSet reached = new TIntHashSet();
        if (reflexive) {
            reached.add(from);
        }
        TIntStack q = new TIntArrayStack(relation.length);
        q.push(from);
        while (q.size() > 0) {
            int node = q.pop();
            if (node < relation.length) {
                relation[node].stream().filter(reached::add).forEach(q::push);
            }
        }
        return reached;
    }

    /**
     *******************
     *
     * String
     *
     *******************
     */
    public static final IrStringVar EmptyString = new IrStringVar("", new IrIntVar[0], Zero);

    public static IrStringVar constant(String value) {
        if (value.length() == 0) {
            return EmptyString;
        }
        IrIntVar[] chars = new IrIntVar[value.length()];
        for (int i = 0; i < chars.length; i++) {
            chars[i] = constant(value.charAt(i));
        }
        IrIntVar length = constant(value.length());
        return new IrStringVar(value, chars, length);
    }

    public static IrStringVar string(String name, IrIntVar[] chars, IrIntVar length) {
        if (length.isConstant()) {
            char[] string = new char[chars.length];
            for (int i = 0; string != null && i < string.length; i++) {
                if (chars[i].isConstant()) {
                    string[i] = (char) chars[i].getLowBound();
                } else {
                    string = null;
                }
            }
            if (string != null) {
                return constant(new String(string, 0, length.getLowBound()));
            }
        }
        int lengthHigh = length.getDomain().getHighBound();
        if (lengthHigh < 0) {
            throw new IllegalArgumentException();
        }
        int maxLength = chars.length - 1;
        while (maxLength >= lengthHigh && Zero.equals(chars[maxLength])) {
            maxLength--;
        }
        if (maxLength + 1 < chars.length) {
            chars = Arrays.copyOf(chars, maxLength + 1);
        }
        return new IrStringVar(name, chars, length);
    }

    public static IrStringVar string(String name, Domain charDomain, int maxLength) {
        Domain domain = charDomain.insert(0);
        IrIntVar[] chars = new IrIntVar[maxLength];
        for (int i = 0; i < maxLength; i++) {
            chars[i] = domainInt(name + "[" + i + "]", domain);
        }
        return string(name, chars, boundInt("|" + name + "|", 0, maxLength));
    }

    public static IrStringExpr element(IrStringExpr[] array, IrIntExpr index) {
        requireExactIntDomain(index, "string array element");
        Domain valid = index.getDomain().boundBetween(0, array.length - 1);
        if (valid.isEmpty()) {
            throw new UnsatisfiableException();
        }
        IrStringExpr[] $array = valid.getHighBound() + 1 < array.length
                ? Arrays.copyOf(array, valid.getHighBound() + 1)
                : array.clone();
        for (int i = 0; i < $array.length; i++) {
            if (!valid.contains(i)) {
                $array[i] = EmptyString;
            }
        }

        if (index.isConstant()) {
            return $array[index.getLowBound()];
        }
        PrimitiveIterator.OfInt iter = valid.iterator();
        assert iter.hasNext();

        Domain length = EmptyDomain;
        Domain[] chars = new Domain[IrUtil.maxLength($array)];
        Arrays.fill(chars, EmptyDomain);
        while (iter.hasNext()) {
            int val = iter.next();
            IrStringExpr string = $array[val];
            length = length.union(string.getLength());
            for (int i = 0; i < string.getChars().length; i++) {
                chars[i] = chars[i].union(string.getChars()[i]);
            }
        }
        for (int i = 0; i < chars.length; i++) {
            if (i < length.getLowBound()) {
                chars[i] = chars[i].remove(0);
            } else {
                assert i < length.getHighBound();
                chars[i] = chars[i].insert(0);
            }
        }
        return new IrStringElement($array, index, chars, length);
    }

    public static IrStringExpr concat(IrStringExpr left, IrStringExpr right) {
        Domain leftLength = left.getLength();
        Domain[] leftChars = left.getChars();
        Domain rightLength = right.getLength();
        Domain[] rightChars = right.getChars();

        if (leftLength.getHighBound() == 0 && IrUtil.isAlwaysDefined(left)) {
            return right;
        }
        if (rightLength.getHighBound() == 0 && IrUtil.isAlwaysDefined(right)) {
            return left;
        }

        Domain length;
        if (leftLength.isConstant()) {
            length = rightLength.offset(leftLength.getLowBound());
        } else if (rightLength.isConstant()) {
            length = leftLength.offset(rightLength.getLowBound());
        } else {
            length = boundDomain(
                    leftLength.getLowBound() + rightLength.getLowBound(),
                    leftLength.getHighBound() + rightLength.getHighBound());
        }
        Domain[] charDomains = new Domain[length.getHighBound()];
        int i;
        for (i = 0; i < leftLength.getLowBound(); i++) {
            charDomains[i] = leftChars[i];
        }
        Domain union = EmptyDomain;
        for (; i < leftLength.getHighBound(); i++) {
            int j = i - leftLength.getLowBound();
            if (j < rightChars.length) {
                union = union.union(rightChars[j]);
            }
            charDomains[i] = leftChars[i].union(union);
        }
        for (; i < charDomains.length; i++) {
            int j = i - leftLength.getLowBound();
            int k = i - leftLength.getHighBound();
            assert k < rightChars.length;
            charDomains[i] = union(rightChars, k, Math.min(j + 1, rightChars.length));
        }
        for (i = length.getLowBound(); i < charDomains.length; i++) {
            charDomains[i] = charDomains[i].insert(0);
        }
        return IrUtil.asConstant(new IrConcat(left, right, charDomains, length));
    }

    public static IrIntArrayExpr subarray(IrIntArrayExpr array, IrIntExpr index, IrIntExpr sublength) {
        requireExactIntDomain(index, "subarray");
        requireExactIntDomain(sublength, "subarray");
        if (index.isConstant()) {
            if (sublength.isConstant()) {
                IrIntExpr[] subarray = new IrIntExpr[array.length()];
                for (int i = 0; i < sublength.getLowBound(); i++) {
                    int j = index.getLowBound() + i;
                    // Past the end of the array is padding, as in Constraints.subarray.
                    subarray[i] = j < array.length() ? get(array, j) : constant(-1);
                }
                for (int i = sublength.getLowBound(); i < subarray.length; i++) {
                    subarray[i] = constant(-1);
                }
                return array(subarray);
            }
        }
        Domain[] charDomains = new Domain[array.length()];
        for (int i = 0; i < charDomains.length; i++) {
            charDomains[i] = i < sublength.getHighBound() && index.getLowBound() + i < charDomains.length
                    ? union(array.getDomains(),
                            index.getLowBound() + i,
                            Integer.min(index.getHighBound() + i + 1, charDomains.length))
                    : NegativeOneDomain;
            if (i >= sublength.getLowBound()) {
                charDomains[i] = charDomains[i].insert(-1);
            }
        }
        return new IrSubarray(array, index, sublength, charDomains);
    }

    private static Domain union(Domain[] domains, int start, int end) {
        assert start < end;
        Domain union = domains[start];
        for (int i = start + 1; i < end; i++) {
            union = union.union(domains[i]);
        }
        return union;
    }
}
