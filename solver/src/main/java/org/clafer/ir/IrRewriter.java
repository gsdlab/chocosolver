package org.clafer.ir;

import org.clafer.common.UnsatisfiableException;
import org.clafer.common.Util;
import static org.clafer.ir.Irs.EmptySet;
import static org.clafer.ir.Irs.False;
import static org.clafer.ir.Irs.True;
import static org.clafer.ir.Irs.acyclic;
import static org.clafer.ir.Irs.add;
import static org.clafer.ir.Irs.allDifferent;
import static org.clafer.ir.Irs.decimalArithm;
import static org.clafer.ir.Irs.and;
import static org.clafer.ir.Irs.array;
import static org.clafer.ir.Irs.arrayToSet;
import static org.clafer.ir.Irs.binPacking;
import static org.clafer.ir.Irs.boolChannel;
import static org.clafer.ir.Irs.card;
import static org.clafer.ir.Irs.compare;
import static org.clafer.ir.Irs.concat;
import static org.clafer.ir.Irs.connected;
import static org.clafer.ir.Irs.constant;
import static org.clafer.ir.Irs.containsTernary;
import static org.clafer.ir.Irs.count;
import static org.clafer.ir.Irs.difference;
import static org.clafer.ir.Irs.div;
import static org.clafer.ir.Irs.element;
import static org.clafer.ir.Irs.equality;
import static org.clafer.ir.Irs.ifOnlyIf;
import static org.clafer.ir.Irs.ifThenElse;
import static org.clafer.ir.Irs.intChannel;
import static org.clafer.ir.Irs.intersection;
import static org.clafer.ir.Irs.inverse;
import static org.clafer.ir.Irs.joinFunction;
import static org.clafer.ir.Irs.joinRelation;
import static org.clafer.ir.Irs.length;
import static org.clafer.ir.Irs.lone;
import static org.clafer.ir.Irs.mask;
import static org.clafer.ir.Irs.max;
import static org.clafer.ir.Irs.member;
import static org.clafer.ir.Irs.min;
import static org.clafer.ir.Irs.minus;
import static org.clafer.ir.Irs.mod;
import static org.clafer.ir.Irs.mul;
import static org.clafer.ir.Irs.not;
import static org.clafer.ir.Irs.notMember;
import static org.clafer.ir.Irs.offset;
import static org.clafer.ir.Irs.one;
import static org.clafer.ir.Irs.or;
import static org.clafer.ir.Irs.prefix;
import static org.clafer.ir.Irs.selectN;
import static org.clafer.ir.Irs.set;
import static org.clafer.ir.Irs.singleton;
import static org.clafer.ir.Irs.singletonFilter;
import static org.clafer.ir.Irs.sort;
import static org.clafer.ir.Irs.sortChannel;
import static org.clafer.ir.Irs.sortStrict;
import static org.clafer.ir.Irs.string;
import static org.clafer.ir.Irs.subarray;
import static org.clafer.ir.Irs.subsetEq;
import static org.clafer.ir.Irs.suffix;
import static org.clafer.ir.Irs.sum;
import static org.clafer.ir.Irs.ternary;
import static org.clafer.ir.Irs.transitiveClosure;
import static org.clafer.ir.Irs.union;
import static org.clafer.ir.Irs.unreachable;

/**
 *
 * @param <T> the parameter type
 * @author jimmy
 */
public abstract class IrRewriter<T>
        implements IrIntExprVisitor<T, IrIntExpr>,
        IrSetExprVisitor<T, IrSetExpr>,
        IrStringExprVisitor<T, IrStringExpr>,
        IrIntArrayExprVisitor<T, IrIntArrayExpr>,
        IrSetArrayExprVisitor<T, IrSetArrayExpr> {

    protected static <T> boolean changed(T t1, T t2) {
        if (t1 == t2) {
            return false;
        }
        assert !t1.equals(t2) : "Likely not optimized, the rewriter duplicated an object. Possible false negative.";
        return true;
    }

    protected static <T> boolean changed(T[] t1, T[] t2) {
        if (t1 == t2) {
            return false;
        }
        if (t1.length != t2.length) {
            return true;
        }
        for (int i = 0; i < t1.length; i++) {
            if (changed(t1[i], t2[i])) {
                return true;
            }
        }
        return false;
    }

    protected static <T> boolean changed(T[][] t1, T[][] t2) {
        if (t1 == t2) {
            return false;
        }
        if (t1.length != t2.length) {
            return true;
        }
        for (int i = 0; i < t1.length; i++) {
            if (changed(t1[i], t2[i])) {
                return true;
            }
        }
        return false;
    }

    public IrModule rewrite(IrModule module, T t) {
        IrModule optModule = new IrModule(module.getConstraints().size());
        for (IrBoolExpr constraint : module.getConstraints()) {
            optModule.addConstraint(rewrite(constraint, t));
        }
        return optModule;
    }

    public IrBoolExpr rewrite(IrBoolExpr expr, T t) {
        return (IrBoolExpr) expr.accept(this, t);
    }

    public IrBoolExpr[] rewrite(IrBoolExpr[] exprs, T t) {
        IrBoolExpr[] rewritten = null;
        for (int i = 0; i < exprs.length; i++) {
            IrBoolExpr r = rewrite(exprs[i], t);
            if (rewritten != null) {
                rewritten[i] = r;
            } else if (changed(exprs[i], r)) {
                rewritten = exprs.clone();
                rewritten[i] = r;
            }
        }
        return rewritten == null ? exprs : rewritten;
    }

    public IrIntExpr rewrite(IrIntExpr expr, T t) {
        return expr.accept(this, t);
    }

    public IrIntExpr[] rewrite(IrIntExpr[] exprs, T t) {
        IrIntExpr[] rewritten = null;
        for (int i = 0; i < exprs.length; i++) {
            IrIntExpr r = rewrite(exprs[i], t);
            if (rewritten != null) {
                rewritten[i] = r;
            } else if (changed(exprs[i], r)) {
                rewritten = exprs.clone();
                rewritten[i] = r;
            }
        }
        return rewritten == null ? exprs : rewritten;
    }

    public IrIntExpr[][] rewrite(IrIntExpr[][] exprs, T t) {
        IrIntExpr[][] rewritten = new IrIntExpr[exprs.length][];
        for (int i = 0; i < rewritten.length; i++) {
            rewritten[i] = rewrite(exprs[i], t);
        }
        return rewritten;
    }

    public IrSetExpr rewrite(IrSetExpr expr, T t) {
        return expr.accept(this, t);
    }

    public IrSetExpr[] rewrite(IrSetExpr[] exprs, T t) {
        IrSetExpr[] rewritten = null;
        for (int i = 0; i < exprs.length; i++) {
            IrSetExpr r = rewrite(exprs[i], t);
            if (rewritten != null) {
                rewritten[i] = r;
            } else if (changed(exprs[i], r)) {
                rewritten = exprs.clone();
                rewritten[i] = r;
            }
        }
        return rewritten == null ? exprs : rewritten;
    }

    public IrSetExpr[][] rewrite(IrSetExpr[][] exprs, T t) {
        IrSetExpr[][] rewritten = new IrSetExpr[exprs.length][];
        for (int i = 0; i < rewritten.length; i++) {
            rewritten[i] = rewrite(exprs[i], t);
        }
        return rewritten;
    }

    public IrStringExpr rewrite(IrStringExpr expr, T t) {
        return expr.accept(this, t);
    }

    public IrStringExpr[] rewrite(IrStringExpr[] exprs, T t) {
        IrStringExpr[] rewritten = new IrStringExpr[exprs.length];
        for (int i = 0; i < rewritten.length; i++) {
            rewritten[i] = rewrite(exprs[i], t);
        }
        return rewritten;
    }

    public IrStringExpr[][] rewrite(IrStringExpr[][] exprs, T t) {
        IrStringExpr[][] rewritten = new IrStringExpr[exprs.length][];
        for (int i = 0; i < rewritten.length; i++) {
            rewritten[i] = rewrite(exprs[i], t);
        }
        return rewritten;
    }

    public IrIntArrayExpr rewrite(IrIntArrayExpr expr, T t) {
        return expr.accept(this, t);
    }

    public IrSetArrayExpr rewrite(IrSetArrayExpr expr, T t) {
        return expr.accept(this, t);
    }

    @Override
    public IrIntExpr visit(IrRegister ir, T a) {
        IrVar variable = ir.getVariable();
        if (variable instanceof IrBoolVar) {
            variable = (IrVar) rewrite((IrBoolVar) variable, a);
        } else if (variable instanceof IrIntVar) {
            variable = (IrVar) rewrite((IrIntVar) variable, a);
        } else if (variable instanceof IrSetVar) {
            variable = (IrVar) rewrite((IrSetVar) variable, a);
        } else {
            variable = (IrVar) rewrite((IrStringVar) variable, a);
        }
        return changed(ir.getVariable(), variable)
                ? new IrRegister(variable)
                : ir;
    }

    @Override
    public IrBoolVar visit(IrBoolVar ir, T a) {
        return ir;
    }

    @Override
    public IrBoolExpr visit(IrNot ir, T a) {
        IrBoolExpr expr = rewrite(ir.getExpr(), a);
        return changed(ir.getExpr(), expr)
                ? not(expr)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrAnd ir, T a) {
        IrBoolExpr[] operands = ir.getOperands();
        IrBoolExpr[] rewritten = null;
        UnsatisfiableException deferred = null;
        for (int i = 0; i < operands.length; i++) {
            IrBoolExpr r;
            try {
                r = rewrite(operands[i], a);
            } catch (UnsatisfiableException e) {
                if (deferred == null) {
                    deferred = e;
                }
                continue;
            }
            if (r.getDomain().isFalse()) {
                return False;
            }
            if (deferred == null) {
                if (rewritten != null) {
                    rewritten[i] = r;
                } else if (changed(operands[i], r)) {
                    rewritten = operands.clone();
                    rewritten[i] = r;
                }
            }
        }
        if (deferred != null) {
            throw deferred;
        }
        return rewritten == null ? ir : and(rewritten);
    }

    @Override
    public IrBoolExpr visit(IrLone ir, T a) {
        IrBoolExpr[] operands = rewrite(ir.getOperands(), a);
        return changed(ir.getOperands(), operands)
                ? lone(operands)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrOne ir, T a) {
        IrBoolExpr[] operands = rewrite(ir.getOperands(), a);
        return changed(ir.getOperands(), operands)
                ? one(operands)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrOr ir, T a) {
        IrBoolExpr[] operands = ir.getOperands();
        IrBoolExpr[] rewritten = null;
        UnsatisfiableException deferred = null;
        for (int i = 0; i < operands.length; i++) {
            IrBoolExpr r;
            try {
                r = rewrite(operands[i], a);
            } catch (UnsatisfiableException e) {
                if (deferred == null) {
                    deferred = e;
                }
                continue;
            }
            if (r.getDomain().isTrue()) {
                return True;
            }
            if (deferred == null) {
                if (rewritten != null) {
                    rewritten[i] = r;
                } else if (changed(operands[i], r)) {
                    rewritten = operands.clone();
                    rewritten[i] = r;
                }
            }
        }
        if (deferred != null) {
            throw deferred;
        }
        return rewritten == null ? ir : or(rewritten);
    }

    @Override
    public IrBoolExpr visit(IrIfThenElse ir, T a) {
        IrBoolExpr antecedent = rewrite(ir.getAntecedent(), a);
        if (antecedent.getDomain().isTrue()) {
            return rewrite(ir.getConsequent(), a);
        }
        if (antecedent.getDomain().isFalse()) {
            return rewrite(ir.getAlternative(), a);
        }
        IrBoolExpr consequent = rewrite(ir.getConsequent(), a);
        IrBoolExpr alternative = rewrite(ir.getAlternative(), a);
        return changed(ir.getAntecedent(), antecedent)
                || changed(ir.getConsequent(), consequent)
                || changed(ir.getAlternative(), alternative)
                        ? ifThenElse(antecedent, consequent, alternative)
                        : ir;
    }

    @Override
    public IrBoolExpr visit(IrIfOnlyIf ir, T a) {
        IrBoolExpr left = rewrite(ir.getLeft(), a);
        IrBoolExpr right = rewrite(ir.getRight(), a);
        return changed(ir.getLeft(), left) || changed(ir.getRight(), right)
                ? ifOnlyIf(left, right)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrCompare ir, T a) {
        IrIntExpr left = rewrite(ir.getLeft(), a);
        IrIntExpr right = rewrite(ir.getRight(), a);
        return changed(ir.getLeft(), left) || changed(ir.getRight(), right)
                ? compare(left, ir.getOp(), right)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrArrayEquality ir, T a) {
        IrIntArrayExpr left = rewrite(ir.getLeft(), a);
        IrIntArrayExpr right = rewrite(ir.getRight(), a);
        return changed(ir.getLeft(), left) || changed(ir.getRight(), right)
                ? equality(left, ir.getOp(), right)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrSetEquality ir, T a) {
        IrSetExpr left = rewrite(ir.getLeft(), a);
        IrSetExpr right = rewrite(ir.getRight(), a);
        return changed(ir.getLeft(), left) || changed(ir.getRight(), right)
                ? equality(left, ir.getOp(), right)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrStringCompare ir, T a) {
        IrStringExpr left = rewrite(ir.getLeft(), a);
        IrStringExpr right = rewrite(ir.getRight(), a);
        return changed(ir.getLeft(), left) || changed(ir.getRight(), right)
                ? compare(left, ir.getOp(), right)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrMember ir, T a) {
        IrIntExpr element = rewrite(ir.getElement(), a);
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getElement(), element) || changed(ir.getSet(), set)
                ? member(element, set)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrNotMember ir, T a) {
        IrIntExpr element = rewrite(ir.getElement(), a);
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getElement(), element) || changed(ir.getSet(), set)
                ? notMember(element, set)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrSubsetEq ir, T a) {
        IrSetExpr subset = rewrite(ir.getSubset(), a);
        IrSetExpr superset = rewrite(ir.getSuperset(), a);
        return changed(ir.getSubset(), subset) || changed(ir.getSuperset(), superset)
                ? subsetEq(subset, superset)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrBoolChannel ir, T a) {
        IrBoolExpr[] bools = rewrite(ir.getBools(), a);
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getBools(), bools) || changed(ir.getSet(), set)
                ? boolChannel(bools, set)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrIntChannel ir, T a) {
        IrIntExpr[] ints = rewrite(ir.getInts(), a);
        IrSetExpr[] sets = rewrite(ir.getSets(), a);
        return changed(ir.getInts(), ints) || changed(ir.getSets(), sets)
                ? intChannel(ints, sets)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrBinPacking ir, T a) {
        IrIntExpr[] itemBins = rewrite(ir.getItemBins(), a);
        IrIntExpr[] binLoads = rewrite(ir.getBinLoads(), a);
        return changed(ir.getItemBins(), itemBins) || changed(ir.getBinLoads(), binLoads)
                ? binPacking(itemBins, ir.getItemSizes(), binLoads)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrSortStrings ir, T a) {
        IrIntExpr[][] strings = rewrite(ir.getStrings(), a);
        return changed(ir.getStrings(), strings)
                ? (ir.isStrict() ? sortStrict(strings) : sort(strings))
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrSortSets ir, T a) {
        IrSetExpr[] sets = rewrite(ir.getSets(), a);
        IrIntExpr[] bounds = rewrite(ir.getBounds(), a);
        return changed(ir.getSets(), sets) || changed(ir.getBounds(), bounds)
                ? sort(sets, bounds)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrSortStringsChannel ir, T a) {
        IrIntExpr[][] strings = rewrite(ir.getStrings(), a);
        IrIntExpr[] ints = rewrite(ir.getInts(), a);
        return changed(ir.getStrings(), strings) || changed(ir.getInts(), ints)
                ? sortChannel(strings, ints)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrAllDifferent ir, T a) {
        IrIntExpr[] operands = rewrite(ir.getOperands(), a);
        return changed(ir.getOperands(), operands)
                ? allDifferent(operands)
                : ir;
    }

    @Override
    public IrBoolExpr visit(IrSelectN ir, T a) {
        IrBoolExpr[] bools = rewrite(ir.getBools(), a);
        IrIntExpr n = rewrite(ir.getN(), a);
        return changed(ir.getBools(), bools) || changed(ir.getN(), n)
                ? selectN(bools, n)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrAcyclic ir, T a) {
        IrIntExpr[] edges = rewrite(ir.getEdges(), a);
        return changed(ir.getEdges(), edges)
                ? acyclic(edges, ir.isAllowAbsent())
                : ir;
    }

    @Override
    public IrIntExpr visit(IrUnreachable ir, T a) {
        IrIntExpr[] edges = rewrite(ir.getEdges(), a);
        return changed(ir.getEdges(), edges)
                ? unreachable(edges, ir.getFrom(), ir.getTo())
                : ir;
    }

    @Override
    public IrIntExpr visit(IrPrefix ir, T a) {
        IrStringExpr prefix = rewrite(ir.getPrefix(), a);
        IrStringExpr word = rewrite(ir.getWord(), a);
        return changed(ir.getPrefix(), prefix)
                || changed(ir.getWord(), word)
                        ? prefix(prefix, word)
                        : ir;
    }

    @Override
    public IrIntExpr visit(IrSuffix ir, T a) {
        IrStringExpr suffix = rewrite(ir.getSuffix(), a);
        IrStringExpr word = rewrite(ir.getWord(), a);
        return changed(ir.getSuffix(), suffix)
                || changed(ir.getWord(), word)
                        ? suffix(suffix, word)
                        : ir;
    }

    @Override
    public IrIntVar visit(IrIntVar ir, T a) {
        return ir;
    }

    @Override
    public IrIntExpr visit(IrMinus ir, T a) {
        IrIntExpr expr = rewrite(ir.getExpr(), a);
        return changed(ir.getExpr(), expr)
                ? minus(expr)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrCard ir, T a) {
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getSet(), set)
                ? card(set)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrAdd ir, T a) {
        IrIntExpr[] addends = rewrite(ir.getAddends(), a);
        return changed(ir.getAddends(), addends)
                ? add(Util.cons(constant(ir.getOffset()), addends))
                : ir;
    }

    @Override
    public IrIntExpr visit(IrMul ir, T a) {
        IrIntExpr multiplicand = rewrite(ir.getMultiplicand(), a);
        IrIntExpr multiplier = rewrite(ir.getMultiplier(), a);
        return changed(ir.getMultiplicand(), multiplicand) || changed(ir.getMultiplier(), multiplier)
                ? mul(multiplicand, multiplier, ir.getIntRange())
                : ir;
    }

    @Override
    public IrIntExpr visit(IrDiv ir, T a) {
        IrIntExpr dividend = rewrite(ir.getDividend(), a);
        IrIntExpr divisor = rewrite(ir.getDivisor(), a);
        return changed(ir.getDividend(), dividend) || changed(ir.getDivisor(), divisor)
                ? div(dividend, divisor)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrDecimalArithm ir, T a) {
        IrIntExpr left = rewrite(ir.getLeft(), a);
        IrIntExpr right = rewrite(ir.getRight(), a);
        return changed(ir.getLeft(), left) || changed(ir.getRight(), right)
                ? decimalArithm(ir.getOp(), left, right, ir.getOne(), ir.getDecimalRange())
                : ir;
    }

    @Override
    public IrIntExpr visit(IrMod ir, T a) {
        IrIntExpr dividend = rewrite(ir.getDividend(), a);
        IrIntExpr divisor = rewrite(ir.getDivisor(), a);
        return changed(ir.getDividend(), dividend) || changed(ir.getDivisor(), divisor)
                ? mod(dividend, divisor)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrElement ir, T a) {
        IrIntArrayExpr array = rewrite(ir.getArray(), a);
        IrIntExpr index = rewrite(ir.getIndex(), a);
        return changed(ir.getArray(), array) || changed(ir.getIndex(), index)
                ? element(array, index)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrCount ir, T a) {
        IrIntArrayExpr array = rewrite(ir.getArray(), a);
        return changed(ir.getArray(), array)
                ? count(ir.getValue(), array)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrSetMax ir, T a) {
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getSet(), set)
                ? max(set, ir.getDefaultValue())
                : ir;
    }

    @Override
    public IrIntExpr visit(IrSetMin ir, T a) {
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getSet(), set)
                ? min(set, ir.getDefaultValue())
                : ir;
    }

    @Override
    public IrIntExpr visit(IrSetSum ir, T a) {
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getSet(), set)
                ? sum(set)
                : ir;
    }

    @Override
    public IrIntExpr visit(IrTernary ir, T a) {
        IrBoolExpr antecedent = rewrite(ir.getAntecedent(), a);
        if (antecedent.getDomain().isTrue()) {
            return rewrite(ir.getConsequent(), a);
        }
        if (antecedent.getDomain().isFalse()) {
            return rewrite(ir.getAlternative(), a);
        }
        IrIntExpr consequent = rewrite(ir.getConsequent(), a);
        IrIntExpr alternative = rewrite(ir.getAlternative(), a);
        return changed(ir.getAntecedent(), antecedent)
                || changed(ir.getConsequent(), consequent)
                || changed(ir.getAlternative(), alternative)
                        ? ternary(antecedent, consequent, alternative)
                        : ir;
    }

    @Override
    public IrIntExpr visit(IrLength ir, T a) {
        IrStringExpr string = rewrite(ir.getString(), a);
        return changed(ir.getString(), string)
                ? length(string)
                : ir;
    }

    @Override
    public IrSetVar visit(IrSetVar ir, T a) {
        IrIntVar card = (IrIntVar) rewrite(ir.getCardVar(), a);
        return changed(ir.getCardVar(), card)
                ? set(ir.getName(), ir.getEnv(), ir.getKer(), card)
                : ir;
    }

    @Override
    public IrSetExpr visit(IrSingleton ir, T a) {
        IrIntExpr value = rewrite(ir.getValue(), a);
        return changed(ir.getValue(), value)
                ? singleton(value)
                : ir;
    }

    @Override
    public IrSetExpr visit(IrSingletonFilter ir, T a) {
        IrIntExpr value = rewrite(ir.getValue(), a);
        return changed(ir.getValue(), value)
                ? singletonFilter(value, ir.getFilter())
                : ir;
    }

    @Override
    public IrSetExpr visit(IrArrayToSet ir, T a) {
        IrIntExpr[] array = rewrite(ir.getArray(), a);
        return changed(ir.getArray(), array)
                ? arrayToSet(array, ir.getGlobalCardinality())
                : ir;
    }

    @Override
    public IrSetExpr visit(IrSetElement ir, T a) {
        IrSetArrayExpr array = rewrite(ir.getArray(), a);
        IrIntExpr index = rewrite(ir.getIndex(), a);
        return changed(ir.getArray(), array) || changed(ir.getIndex(), index)
                ? element(array, index)
                : ir;
    }

    @Override
    public IrSetExpr visit(IrJoinRelation ir, T a) {
        IrSetExpr take = rewrite(ir.getTake(), a);
        IrSetArrayExpr children = rewrite(ir.getChildren(), a);
        return changed(ir.getTake(), take) || changed(ir.getChildren(), children)
                ? joinRelation(take, children, ir.isInjective())
                : ir;
    }

    @Override
    public IrSetExpr visit(IrJoinFunction ir, T a) {
        IrSetExpr take = rewrite(ir.getTake(), a);
        IrIntArrayExpr refs = rewrite(ir.getRefs(), a);
        return changed(ir.getTake(), take) || changed(ir.getRefs(), refs)
                ? joinFunction(take, refs, ir.getGlobalCardinality())
                : ir;
    }

    @Override
    public IrSetExpr visit(IrSetDifference ir, T a) {
        IrSetExpr minuend = rewrite(ir.getMinuend(), a);
        IrSetExpr subtrahend = rewrite(ir.getSubtrahend(), a);
        return changed(ir.getMinuend(), minuend) || changed(ir.getSubtrahend(), subtrahend)
                ? difference(minuend, subtrahend)
                : ir;
    }

    @Override
    public IrSetExpr visit(IrSetIntersection ir, T a) {
        IrSetExpr[] operands = rewrite(ir.getOperands(), a);
        return changed(ir.getOperands(), operands)
                ? intersection(operands)
                : ir;
    }

    @Override
    public IrSetExpr visit(IrSetUnion ir, T a) {
        IrSetExpr[] operands = rewrite(ir.getOperands(), a);
        return changed(ir.getOperands(), operands)
                ? union(operands, ir.isDisjoint())
                : ir;
    }

    @Override
    public IrSetExpr visit(IrOffset ir, T a) {
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getSet(), set)
                ? offset(set, ir.getOffset())
                : ir;
    }

    @Override
    public IrSetExpr visit(IrMask ir, T a) {
        IrSetExpr set = rewrite(ir.getSet(), a);
        return changed(ir.getSet(), set)
                ? mask(set, ir.getFrom(), ir.getTo())
                : ir;
    }

    @Override
    public IrSetExpr visit(IrSetTernary ir, T a) {
        IrBoolExpr antecedent = rewrite(ir.getAntecedent(), a);
        if (antecedent.getDomain().isTrue()) {
            return rewrite(ir.getConsequent(), a);
        }
        if (antecedent.getDomain().isFalse()) {
            return rewrite(ir.getAlternative(), a);
        }
        IrSetExpr consequent = rewrite(ir.getConsequent(), a);
        IrSetExpr alternative = rewrite(ir.getAlternative(), a);
        return changed(ir.getAntecedent(), antecedent)
                || changed(ir.getConsequent(), consequent)
                || changed(ir.getAlternative(), alternative)
                        ? ternary(antecedent, consequent, alternative)
                        : ir;
    }

    @Override
    public IrSetExpr visit(IrContainsSetTernary ir, T a) {
        IrSetExpr antecedent = rewrite(ir.getAntecedent(), a);
        if (IrUtil.isAlwaysDefined(antecedent)) {
            if (!antecedent.getEnv().contains(ir.getX())) {
                return EmptySet;
            }
            if (antecedent.getKer().contains(ir.getX())) {
                return rewrite(ir.getConsequent(), a);
            }
        }
        IrSetExpr consequent = rewrite(ir.getConsequent(), a);
        return changed(ir.getAntecedent(), antecedent)
                || changed(ir.getConsequent(), consequent)
                        ? containsTernary(antecedent, ir.getX(), consequent)
                        : ir;
    }

    @Override
    public IrStringVar visit(IrStringVar ir, T a) {
        IrIntVar[] chars = Util.<IrIntVar>cast(rewrite(ir.getCharVars(), a));
        IrIntVar length = (IrIntVar) rewrite(ir.getLengthVar(), a);
        return changed(ir.getCharVars(), chars)
                || changed(ir.getLengthVar(), length)
                        ? string(ir.getName(), chars, length)
                        : ir;
    }

    @Override
    public IrStringExpr visit(IrConcat ir, T a) {
        IrStringExpr left = rewrite(ir.getLeft(), a);
        IrStringExpr right = rewrite(ir.getRight(), a);
        return changed(ir.getLeft(), left) || changed(ir.getRight(), right)
                ? concat(left, right)
                : ir;
    }

    @Override
    public IrStringExpr visit(IrStringElement ir, T a) {
        IrStringExpr[] array = rewrite(ir.getArray(), a);
        IrIntExpr index = rewrite(ir.getIndex(), a);
        return changed(ir.getArray(), array) || changed(ir.getIndex(), index)
                ? element(array, index)
                : ir;
    }

    @Override
    public IrIntArrayExpr visit(IrIntArrayVar ir, T a) {
        IrIntExpr[] array = rewrite(ir.getArray(), a);
        return changed(ir.getArray(), array)
                ? array(array)
                : ir;
    }

    @Override
    public IrIntArrayExpr visit(IrSubarray ir, T a) {
        IrIntArrayExpr array = rewrite(ir.getArray(), a);
        IrIntExpr index = rewrite(ir.getIndex(), a);
        IrIntExpr sublength = rewrite(ir.getSublength(), a);
        return changed(array, ir.getArray()) || changed(index, ir.getIndex()) || changed(sublength, ir.getSublength())
                ? subarray(array, index, sublength)
                : ir;
    }

    @Override
    public IrSetArrayExpr visit(IrSetArrayVar ir, T a) {
        IrSetExpr[] array = rewrite(ir.getArray(), a);
        return changed(ir.getArray(), array)
                ? array(array)
                : ir;
    }

    @Override
    public IrSetArrayExpr visit(IrInverse ir, T a) {
        IrSetArrayExpr relation = rewrite(ir.getRelation(), a);
        return changed(ir.getRelation(), relation)
                ? inverse(relation, ir.getEnvs().length)
                : ir;
    }

    @Override
    public IrSetArrayExpr visit(IrTransitiveClosure ir, T a) {
        IrSetArrayExpr relation = rewrite(ir.getRelation(), a);
        return changed(ir.getRelation(), relation)
                ? transitiveClosure(relation, ir.isReflexive())
                : ir;
    }

    @Override
    public IrIntExpr visit(IrConnected ir, T a) {
        IrSetExpr nodes = rewrite(ir.getNodes(), a);
        IrSetArrayExpr edges = rewrite(ir.getRelation(), a);
        return changed(ir.getNodes(), nodes) || changed(ir.getRelation(), edges)
                ? connected(nodes, edges, ir.isDirected())
                : ir;
    }
}
