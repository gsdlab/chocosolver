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
        byte cached = getCachedAlwaysDefined(expr);
        if (cached != 0) {
            return cached > 0;
        }
        boolean defined;
        if (expr instanceof IrIntExpr intExpr) {
            defined = intExpr.accept(AlwaysDefinedVisitor, null);
        } else if (expr instanceof IrSetExpr setExpr) {
            defined = setExpr.accept(AlwaysDefinedVisitor, null);
        } else if (expr instanceof IrStringExpr stringExpr) {
            defined = stringExpr.accept(AlwaysDefinedVisitor, null);
        } else if (expr instanceof IrIntArrayExpr intArrayExpr) {
            defined = intArrayExpr.accept(AlwaysDefinedVisitor, null);
        } else if (expr instanceof IrSetArrayExpr setArrayExpr) {
            defined = setArrayExpr.accept(AlwaysDefinedVisitor, null);
        } else {
            defined = true;
        }
        setCachedAlwaysDefined(expr, defined);
        return defined;
    }

    private static boolean allAlwaysDefined(IrExpr[] exprs) {
        for (IrExpr expr : exprs) {
            if (!isAlwaysDefined(expr)) {
                return false;
            }
        }
        return true;
    }

    private static boolean allAlwaysDefined(IrExpr[][] exprs) {
        for (IrExpr[] row : exprs) {
            if (!allAlwaysDefined(row)) {
                return false;
            }
        }
        return true;
    }

    private static byte getCachedAlwaysDefined(IrExpr expr) {
        if (expr instanceof IrAbstractInt a) {
            return a.alwaysDefined;
        }
        if (expr instanceof IrAbstractBool a) {
            return a.alwaysDefined;
        }
        if (expr instanceof IrAbstractSet a) {
            return a.alwaysDefined;
        }
        if (expr instanceof IrAbstractString a) {
            return a.alwaysDefined;
        }
        if (expr instanceof IrAbstractIntArray a) {
            return a.alwaysDefined;
        }
        if (expr instanceof IrAbstractSetArray a) {
            return a.alwaysDefined;
        }
        return 0;
    }

    private static void setCachedAlwaysDefined(IrExpr expr, boolean defined) {
        byte value = (byte) (defined ? 1 : -1);
        if (expr instanceof IrAbstractInt a) {
            a.alwaysDefined = value;
        } else if (expr instanceof IrAbstractBool a) {
            a.alwaysDefined = value;
        } else if (expr instanceof IrAbstractSet a) {
            a.alwaysDefined = value;
        } else if (expr instanceof IrAbstractString a) {
            a.alwaysDefined = value;
        } else if (expr instanceof IrAbstractIntArray a) {
            a.alwaysDefined = value;
        } else if (expr instanceof IrAbstractSetArray a) {
            a.alwaysDefined = value;
        }
    }

    private static final AlwaysDefinedCheck AlwaysDefinedVisitor = new AlwaysDefinedCheck();

    private static final class AlwaysDefinedCheck implements
            IrIntExprVisitor<Void, Boolean>,
            IrSetExprVisitor<Void, Boolean>,
            IrStringExprVisitor<Void, Boolean>,
            IrIntArrayExprVisitor<Void, Boolean>,
            IrSetArrayExprVisitor<Void, Boolean> {

        @Override public Boolean visit(IrRegister ir, Void a) { return true; }
        @Override public Boolean visit(IrBoolVar ir, Void a) { return true; }
        @Override public Boolean visit(IrNot ir, Void a) { return isAlwaysDefined(ir.getExpr()); }
        @Override public Boolean visit(IrAnd ir, Void a) { return allAlwaysDefined(ir.getOperands()); }
        @Override public Boolean visit(IrLone ir, Void a) { return allAlwaysDefined(ir.getOperands()); }
        @Override public Boolean visit(IrOne ir, Void a) { return allAlwaysDefined(ir.getOperands()); }
        @Override public Boolean visit(IrOr ir, Void a) { return allAlwaysDefined(ir.getOperands()); }
        @Override public Boolean visit(IrIfThenElse ir, Void a) {
            return isAlwaysDefined(ir.getAntecedent())
                    && isAlwaysDefined(ir.getConsequent())
                    && isAlwaysDefined(ir.getAlternative());
        }
        @Override public Boolean visit(IrIfOnlyIf ir, Void a) {
            return isAlwaysDefined(ir.getLeft()) && isAlwaysDefined(ir.getRight());
        }
        @Override public Boolean visit(IrCompare ir, Void a) {
            return isAlwaysDefined(ir.getLeft()) && isAlwaysDefined(ir.getRight());
        }
        @Override public Boolean visit(IrArrayEquality ir, Void a) {
            return isAlwaysDefined(ir.getLeft()) && isAlwaysDefined(ir.getRight());
        }
        @Override public Boolean visit(IrSetEquality ir, Void a) {
            return isAlwaysDefined(ir.getLeft()) && isAlwaysDefined(ir.getRight());
        }
        @Override public Boolean visit(IrStringCompare ir, Void a) {
            return isAlwaysDefined(ir.getLeft()) && isAlwaysDefined(ir.getRight());
        }
        @Override public Boolean visit(IrMember ir, Void a) {
            return isAlwaysDefined(ir.getElement()) && isAlwaysDefined(ir.getSet());
        }
        @Override public Boolean visit(IrNotMember ir, Void a) {
            return isAlwaysDefined(ir.getElement()) && isAlwaysDefined(ir.getSet());
        }
        @Override public Boolean visit(IrSubsetEq ir, Void a) {
            return isAlwaysDefined(ir.getSubset()) && isAlwaysDefined(ir.getSuperset());
        }
        @Override public Boolean visit(IrBoolChannel ir, Void a) {
            return isAlwaysDefined(ir.getSet()) && allAlwaysDefined(ir.getBools());
        }
        @Override public Boolean visit(IrIntChannel ir, Void a) {
            return allAlwaysDefined(ir.getInts()) && allAlwaysDefined(ir.getSets());
        }
        @Override public Boolean visit(IrBinPacking ir, Void a) {
            return allAlwaysDefined(ir.getItemBins()) && allAlwaysDefined(ir.getBinLoads());
        }
        @Override public Boolean visit(IrSortStrings ir, Void a) { return allAlwaysDefined(ir.getStrings()); }
        @Override public Boolean visit(IrSortSets ir, Void a) {
            return allAlwaysDefined(ir.getSets()) && allAlwaysDefined(ir.getBounds());
        }
        @Override public Boolean visit(IrSortStringsChannel ir, Void a) {
            return allAlwaysDefined(ir.getStrings()) && allAlwaysDefined(ir.getInts());
        }
        @Override public Boolean visit(IrAllDifferent ir, Void a) { return allAlwaysDefined(ir.getOperands()); }
        @Override public Boolean visit(IrSelectN ir, Void a) {
            return isAlwaysDefined(ir.getN()) && allAlwaysDefined(ir.getBools());
        }
        @Override public Boolean visit(IrAcyclic ir, Void a) { return allAlwaysDefined(ir.getEdges()); }
        @Override public Boolean visit(IrUnreachable ir, Void a) { return allAlwaysDefined(ir.getEdges()); }
        @Override public Boolean visit(IrConnected ir, Void a) {
            return isAlwaysDefined(ir.getNodes()) && isAlwaysDefined(ir.getRelation());
        }
        @Override public Boolean visit(IrPrefix ir, Void a) {
            return isAlwaysDefined(ir.getPrefix()) && isAlwaysDefined(ir.getWord());
        }
        @Override public Boolean visit(IrSuffix ir, Void a) {
            return isAlwaysDefined(ir.getSuffix()) && isAlwaysDefined(ir.getWord());
        }
        @Override public Boolean visit(IrIntVar ir, Void a) { return true; }
        @Override public Boolean visit(IrMinus ir, Void a) { return isAlwaysDefined(ir.getExpr()); }
        @Override public Boolean visit(IrCard ir, Void a) { return isAlwaysDefined(ir.getSet()); }
        @Override public Boolean visit(IrAdd ir, Void a) { return allAlwaysDefined(ir.getAddends()); }
        @Override public Boolean visit(IrMul ir, Void a) {
            return isAlwaysDefined(ir.getMultiplicand()) && isAlwaysDefined(ir.getMultiplier());
        }
        @Override public Boolean visit(IrDiv ir, Void a) {
            return !ir.getDivisor().getDomain().contains(0)
                    && isAlwaysDefined(ir.getDividend())
                    && isAlwaysDefined(ir.getDivisor());
        }
        @Override public Boolean visit(IrDecimalArithm ir, Void a) {
            return (ir.getOp() != IrDecimalArithm.Op.Div || !ir.getRight().getDomain().contains(0))
                    && isAlwaysDefined(ir.getLeft())
                    && isAlwaysDefined(ir.getRight());
        }
        @Override public Boolean visit(IrMod ir, Void a) {
            return !ir.getDivisor().getDomain().contains(0)
                    && isAlwaysDefined(ir.getDividend())
                    && isAlwaysDefined(ir.getDivisor());
        }
        @Override public Boolean visit(IrElement ir, Void a) {
            return ir.hasInBoundsIndex()
                    && isAlwaysDefined(ir.getIndex())
                    && isAlwaysDefined(ir.getArray());
        }
        @Override public Boolean visit(IrCount ir, Void a) { return isAlwaysDefined(ir.getArray()); }
        @Override public Boolean visit(IrSetMax ir, Void a) { return isAlwaysDefined(ir.getSet()); }
        @Override public Boolean visit(IrSetMin ir, Void a) { return isAlwaysDefined(ir.getSet()); }
        @Override public Boolean visit(IrSetSum ir, Void a) { return isAlwaysDefined(ir.getSet()); }
        @Override public Boolean visit(IrTernary ir, Void a) {
            return isAlwaysDefined(ir.getAntecedent())
                    && isAlwaysDefined(ir.getConsequent())
                    && isAlwaysDefined(ir.getAlternative());
        }
        @Override public Boolean visit(IrLength ir, Void a) { return isAlwaysDefined(ir.getString()); }
        @Override public Boolean visit(IrSetVar ir, Void a) { return true; }
        @Override public Boolean visit(IrSingleton ir, Void a) { return isAlwaysDefined(ir.getValue()); }
        @Override public Boolean visit(IrSingletonFilter ir, Void a) { return isAlwaysDefined(ir.getValue()); }
        @Override public Boolean visit(IrArrayToSet ir, Void a) { return allAlwaysDefined(ir.getArray()); }
        @Override public Boolean visit(IrSetElement ir, Void a) {
            return ir.hasInBoundsIndex()
                    && isAlwaysDefined(ir.getIndex())
                    && isAlwaysDefined(ir.getArray());
        }
        @Override public Boolean visit(IrJoinRelation ir, Void a) {
            return isAlwaysDefined(ir.getTake()) && isAlwaysDefined(ir.getChildren());
        }
        @Override public Boolean visit(IrJoinFunction ir, Void a) {
            return isAlwaysDefined(ir.getTake()) && isAlwaysDefined(ir.getRefs());
        }
        @Override public Boolean visit(IrSetDifference ir, Void a) {
            return isAlwaysDefined(ir.getMinuend()) && isAlwaysDefined(ir.getSubtrahend());
        }
        @Override public Boolean visit(IrSetIntersection ir, Void a) { return allAlwaysDefined(ir.getOperands()); }
        @Override public Boolean visit(IrSetUnion ir, Void a) { return allAlwaysDefined(ir.getOperands()); }
        @Override public Boolean visit(IrOffset ir, Void a) { return isAlwaysDefined(ir.getSet()); }
        @Override public Boolean visit(IrMask ir, Void a) { return isAlwaysDefined(ir.getSet()); }
        @Override public Boolean visit(IrSetTernary ir, Void a) {
            return isAlwaysDefined(ir.getAntecedent())
                    && isAlwaysDefined(ir.getConsequent())
                    && isAlwaysDefined(ir.getAlternative());
        }
        @Override public Boolean visit(IrContainsSetTernary ir, Void a) {
            return isAlwaysDefined(ir.getAntecedent()) && isAlwaysDefined(ir.getConsequent());
        }
        @Override public Boolean visit(IrStringVar ir, Void a) { return true; }
        @Override public Boolean visit(IrStringElement ir, Void a) {
            return ir.hasInBoundsIndex()
                    && isAlwaysDefined(ir.getIndex())
                    && allAlwaysDefined(ir.getArray());
        }
        @Override public Boolean visit(IrConcat ir, Void a) {
            return isAlwaysDefined(ir.getLeft()) && isAlwaysDefined(ir.getRight());
        }
        @Override public Boolean visit(IrIntArrayVar ir, Void a) { return allAlwaysDefined(ir.getArray()); }
        @Override public Boolean visit(IrSubarray ir, Void a) {
            return isAlwaysDefined(ir.getArray())
                    && isAlwaysDefined(ir.getIndex())
                    && isAlwaysDefined(ir.getSublength());
        }
        @Override public Boolean visit(IrSetArrayVar ir, Void a) { return allAlwaysDefined(ir.getArray()); }
        @Override public Boolean visit(IrInverse ir, Void a) { return isAlwaysDefined(ir.getRelation()); }
        @Override public Boolean visit(IrTransitiveClosure ir, Void a) { return isAlwaysDefined(ir.getRelation()); }
    }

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
