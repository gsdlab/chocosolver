package org.clafer.ir;

import java.math.BigInteger;
import java.util.Arrays;
import java.util.HashSet;
import java.util.Set;
import org.clafer.domain.Domain;

/**
 *
 * @author jimmy
 */
public class IrUtil {

    private IrUtil() {
    }

    public static Integer getConstant(IrIntArrayExpr is, int index) {
        Domain domain = is.getDomains()[index];
        return domain.isConstant() ? domain.getLowBound() : null;
    }

    public static int[] getConstant(IrIntExpr[] is) {
        if (is.length == 0) {
            return new int[0];
        }
        if (is[0].isConstant()) {
            int[] constant = new int[is.length];
            constant[0] = is[0].getLowBound();
            for (int i = 1; i < is.length; i++) {
                if (is[i].isConstant()) {
                    constant[i] = is[i].getLowBound();
                } else {
                    return null;
                }
            }
            return constant;
        }
        return null;
    }

    public static IrIntExpr asConstant(IrIntExpr i) {
        return i.isConstant() ? Irs.constant(i.getLowBound()) : i;
    }

    public static IrSetExpr asConstant(IrSetExpr s) {
        return s.isConstant() ? Irs.constant(s.getKer()) : s;
    }

    public static IrIntExpr asInt(IrSetExpr set) {
        if (set instanceof IrSingleton) {
            return ((IrSingleton) set).getValue();
        }
        if (set.isConstant() && set.getKer().isConstant()) {
            return Irs.constant(set.getKer().getLowBound());
        }
        return null;
    }

    public static IrIntExpr[] asInts(IrSetArrayExpr sets) {
        if (sets.length() == 0) {
            return new IrIntExpr[0];
        }
        if (sets instanceof IrSetArrayVar) {
            return asInts(((IrSetArrayVar) sets).getArray());
        }
        return null;
    }

    public static IrIntExpr[] asInts(IrSetExpr[] sets) {
        if (sets.length == 0) {
            return new IrIntExpr[0];
        }
        IrIntExpr asInt = asInt(sets[0]);
        if (asInt == null) {
            return null;
        }
        IrIntExpr[] ints = new IrIntExpr[sets.length];
        ints[0] = asInt;
        for (int i = 1; i < sets.length; i++) {
            asInt = asInt(sets[i]);
            if (asInt == null) {
                return null;
            }
            ints[i] = asInt;
        }
        return ints;
    }

    public static IrIntExpr[] asArray(IrIntArrayExpr array) {
        // TODO: remove
        if (array instanceof IrIntArrayVar) {
            return ((IrIntArrayVar) array).getArray();
        }
        IrIntExpr[] asArray = new IrIntExpr[array.length()];
        for (int i = 0; i < asArray.length; i++) {
            asArray[i] = Irs.get(array, i);
        }
        return asArray;
    }

    public static IrSetExpr[] asArray(IrSetArrayExpr array) {
        if (array instanceof IrSetArrayVar) {
            return ((IrSetArrayVar) array).getArray();
        }
        IrSetExpr[] asArray = new IrSetExpr[array.length()];
        for (int i = 0; i < asArray.length; i++) {
            asArray[i] = Irs.get(array, i);
        }
        return asArray;
    }

    public static IrStringExpr asConstant(IrStringExpr s) {
        if (!s.isConstant() || s.getLength().size() != 1) {
            return s;
        }
        int length = s.getLength().getLowBound();
        char[] string = new char[length];
        for (int i = 0; i < length; i++) {
            if (s.getChars()[i].size() != 1) {
                return s;
            }
            int chari = s.getChars()[i].getLowBound();
            if (chari < Character.MIN_VALUE
                    || chari > Character.MAX_VALUE
                    || chari == 0) {
                return s;
            }
            string[i] = (char) chari;
        }
        for (int i = length; i < s.getChars().length; i++) {
            if (s.getChars()[i].size() != 1
                    || s.getChars()[i].getLowBound() != 0) {
                return s;
            }
        }
        return Irs.constant(new String(string));
    }

    public static int maxLength(IrStringExpr... strings) {
        int maxLength = 0;
        for (IrStringExpr string : strings) {
            maxLength = Math.max(maxLength, string.getChars().length);
        }
        return maxLength;
    }

    public static Ordering compare(IrIntExpr a, IrIntExpr b) {
        if (a.equals(b)) {
            return Ordering.EQ;
        }
        if (a.isConstant() && b.isConstant() && a.getLowBound() == b.getLowBound()) {
            return Ordering.EQ;
        }
        if (a.hasExactIntDomain() && b.hasExactIntDomain()) {
            int aLb = a.getLowBound();
            int aUb = a.getHighBound();
            int bLb = b.getLowBound();
            int bUb = b.getHighBound();
            if (aLb > bUb) {
                return Ordering.GT;
            }
            if (aLb >= bUb) {
                return Ordering.GE;
            }
            if (aUb < bLb) {
                return Ordering.LT;
            }
            if (aUb <= bLb) {
                return Ordering.LE;
            }
            return Ordering.UNKNOWN;
        }
        BigInteger aLb = a.getLowBoundBig();
        BigInteger aUb = a.getHighBoundBig();
        BigInteger bLb = b.getLowBoundBig();
        BigInteger bUb = b.getHighBoundBig();
        int lbCmp = aLb.compareTo(bUb);
        if (lbCmp > 0) {
            return Ordering.GT;
        }
        if (lbCmp == 0) {
            return Ordering.GE;
        }
        int ubCmp = aUb.compareTo(bLb);
        if (ubCmp < 0) {
            return Ordering.LT;
        }
        if (ubCmp == 0) {
            return Ordering.LE;
        }
        return Ordering.UNKNOWN;
    }

    public static Ordering compareString(IrIntExpr[] a, IrIntExpr[] b) {
        return compareString(a, b, 0);
    }

    public static Ordering compareString(IrIntExpr[] a, IrIntExpr[] b, int index) {
        if (index == a.length) {
            return a.length == b.length ? Ordering.EQ : Ordering.LT;
        }
        if (index == b.length) {
            assert a.length != b.length;
            return Ordering.GT;
        }
        Ordering ord = compare(a[index], b[index]);
        switch (ord) {
            case EQ:
                return compareString(a, b, index + 1);
            case LE:
                switch (compareString(a, b, index + 1)) {
                    case LT:
                        return Ordering.LT;
                    case LE:
                    case EQ:
                        return Ordering.LE;
                    default:
                        return Ordering.UNKNOWN;
                }
            case GE:
                switch (compareString(a, b, index + 1)) {
                    case GT:
                        return Ordering.GT;
                    case GE:
                    case EQ:
                        return Ordering.GE;
                    default:
                        return Ordering.UNKNOWN;
                }
            default:
                return ord;
        }
    }

    public static IrIntExpr[] pad(IrIntExpr[] chars, int length) {
        if (length < chars.length) {
            throw new IllegalArgumentException();
        }
        if (length == chars.length) {
            return chars;
        }
        IrIntExpr[] pad = Arrays.copyOf(chars, length);
        Arrays.fill(pad, chars.length, pad.length, Irs.Zero);
        return pad;
    }

    public static Set<IrVar> getVariables(IrBoolExpr constraint) {
        Set<IrVar> variables = new HashSet<>();
        constraint.accept(VariableFinder, variables);
        return variables;
    }

    private static final long WIDE_MUL_OPERAND_SIZE = 1L << 10;

    /**
     * Returns {@code true} if {@code mul} has non-exact/unrepresentable bounds
     * or multiplies two non-constant operands where at least one has a wide domain.
     */
    public static boolean isWideMul(IrMul mul) {
        if (!mul.hasExactIntDomain() || !Irs.hasRepresentableIntSpan(mul)) {
            return true;
        }
        IrIntExpr a = mul.getMultiplicand();
        IrIntExpr b = mul.getMultiplier();
        if (!a.isConstant() && !b.isConstant()) {
            long aSize = a.hasExactIntDomain() ? a.getDomain().sizeLong() : Long.MAX_VALUE;
            long bSize = b.hasExactIntDomain() ? b.getDomain().sizeLong() : Long.MAX_VALUE;
            return aSize > WIDE_MUL_OPERAND_SIZE || bSize > WIDE_MUL_OPERAND_SIZE;
        }
        return false;
    }

    public static boolean isAlwaysDefined(IrExpr expr) {
        if (expr instanceof IrVar) {
            return true;
        }
        boolean[] partial = new boolean[]{false};
        if (expr instanceof IrIntExpr intExpr) {
            PartialExprFinder.traverse(intExpr, partial);
        } else if (expr instanceof IrSetExpr setExpr) {
            PartialExprFinder.traverse(setExpr, partial);
        } else if (expr instanceof IrStringExpr stringExpr) {
            PartialExprFinder.traverse(stringExpr, partial);
        } else if (expr instanceof IrIntArrayExpr intArrayExpr) {
            PartialExprFinder.traverse(intArrayExpr, partial);
        } else if (expr instanceof IrSetArrayExpr setArrayExpr) {
            PartialExprFinder.traverse(setArrayExpr, partial);
        }
        return !partial[0];
    }

    private static final IrTraverser<boolean[]> PartialExprFinder
            = new IrTraverser<boolean[]>() {

                @Override
                public void traverse(IrBoolExpr expr, boolean[] partial) {
                    if (!partial[0]) {
                        super.traverse(expr, partial);
                    }
                }

                @Override
                public void traverse(IrIntExpr expr, boolean[] partial) {
                    if (!partial[0]) {
                        super.traverse(expr, partial);
                    }
                }

                @Override
                public void traverse(IrSetExpr expr, boolean[] partial) {
                    if (!partial[0]) {
                        super.traverse(expr, partial);
                    }
                }

                @Override
                public void traverse(IrStringExpr expr, boolean[] partial) {
                    if (!partial[0]) {
                        super.traverse(expr, partial);
                    }
                }

                @Override
                public void traverse(IrIntArrayExpr expr, boolean[] partial) {
                    if (!partial[0]) {
                        super.traverse(expr, partial);
                    }
                }

                @Override
                public void traverse(IrSetArrayExpr expr, boolean[] partial) {
                    if (!partial[0]) {
                        super.traverse(expr, partial);
                    }
                }

                @Override
                public Void visit(IrNot ir, boolean[] partial) {
                    traverse(ir.getExpr(), partial);
                    return null;
                }

                @Override
                public Void visit(IrSortSets ir, boolean[] partial) {
                    traverse(ir.getSets(), partial);
                    traverse(ir.getBounds(), partial);
                    return null;
                }

                @Override
                public Void visit(IrConnected ir, boolean[] partial) {
                    traverse(ir.getNodes(), partial);
                    traverse(ir.getRelation(), partial);
                    return null;
                }

                @Override
                public Void visit(IrElement ir, boolean[] partial) {
                    if (!ir.hasInBoundsIndex()) {
                        partial[0] = true;
                        return null;
                    }
                    return super.visit(ir, partial);
                }

                @Override
                public Void visit(IrSetElement ir, boolean[] partial) {
                    if (!ir.hasInBoundsIndex()) {
                        partial[0] = true;
                        return null;
                    }
                    return super.visit(ir, partial);
                }

                @Override
                public Void visit(IrStringElement ir, boolean[] partial) {
                    if (!ir.hasInBoundsIndex()) {
                        partial[0] = true;
                        return null;
                    }
                    return super.visit(ir, partial);
                }

                @Override
                public Void visit(IrDiv ir, boolean[] partial) {
                    if (ir.getDivisor().getDomain().contains(0)) {
                        partial[0] = true;
                        return null;
                    }
                    return super.visit(ir, partial);
                }

                @Override
                public Void visit(IrMod ir, boolean[] partial) {
                    if (ir.getDivisor().getDomain().contains(0)) {
                        partial[0] = true;
                        return null;
                    }
                    return super.visit(ir, partial);
                }

                @Override
                public Void visit(IrDecimalArithm ir, boolean[] partial) {
                    if (ir.getOp() == IrDecimalArithm.Op.Div
                            && ir.getRight().getDomain().contains(0)) {
                        partial[0] = true;
                        return null;
                    }
                    return super.visit(ir, partial);
                }
            };

    public static boolean containsWideMul(IrBoolExpr expr) {
        boolean[] found = new boolean[]{false};
        WideMulFinder.traverse(expr, found);
        return found[0];
    }

    private static final IrTraverser<boolean[]> WideMulFinder
            = new IrTraverser<boolean[]>() {

                @Override
                public void traverse(IrBoolExpr expr, boolean[] found) {
                    if (!found[0]) {
                        super.traverse(expr, found);
                    }
                }

                @Override
                public void traverse(IrIntExpr expr, boolean[] found) {
                    if (!found[0]) {
                        super.traverse(expr, found);
                    }
                }

                @Override
                public void traverse(IrSetExpr expr, boolean[] found) {
                    if (!found[0]) {
                        super.traverse(expr, found);
                    }
                }

                @Override
                public void traverse(IrStringExpr expr, boolean[] found) {
                    if (!found[0]) {
                        super.traverse(expr, found);
                    }
                }

                @Override
                public Void visit(IrNot ir, boolean[] found) {
                    traverse(ir.getExpr(), found);
                    return null;
                }

                @Override
                public Void visit(IrSortSets ir, boolean[] found) {
                    traverse(ir.getSets(), found);
                    traverse(ir.getBounds(), found);
                    return null;
                }

                @Override
                public Void visit(IrConnected ir, boolean[] found) {
                    traverse(ir.getNodes(), found);
                    traverse(ir.getRelation(), found);
                    return null;
                }

                @Override
                public Void visit(IrMul ir, boolean[] found) {
                    if (isWideMul(ir)) {
                        found[0] = true;
                        return null;
                    }
                    return super.visit(ir, found);
                }
            };

    public static enum Ordering {

        LT,
        LE,
        GT,
        GE,
        EQ,
        UNKNOWN;
    }

    private static final IrTraverser<Set<IrVar>> VariableFinder
            = new IrTraverser<Set<IrVar>>() {

                @Override
                public Void visit(IrBoolVar ir, Set<IrVar> a) {
                    a.add(ir);
                    return super.visit(ir, a);
                }

                @Override
                public Void visit(IrIntVar ir, Set<IrVar> a) {
                    a.add(ir);
                    return super.visit(ir, a);
                }

                @Override
                public Void visit(IrSetVar ir, Set<IrVar> a) {
                    a.add(ir);
                    return super.visit(ir, a);
                }

                @Override
                public Void visit(IrStringVar ir, Set<IrVar> a) {
                    a.add(ir);
                    return super.visit(ir, a);
                }
            };
}
