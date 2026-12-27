package org.clafer.ir.analysis.deduction;

import gnu.trove.iterator.TIntIterator;
import gnu.trove.list.array.TIntArrayList;
import gnu.trove.map.hash.TIntObjectHashMap;
import gnu.trove.set.hash.TIntHashSet;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.collection.Pair;
import org.clafer.common.IntegerRangeException;
import org.clafer.common.UnsatisfiableException;
import org.clafer.domain.Domain;
import org.clafer.domain.Domains;
import org.clafer.ir.IllegalIntException;
import org.clafer.ir.IllegalSetException;
import org.clafer.ir.IllegalStringException;
import org.clafer.ir.IrAcyclic;
import org.clafer.ir.IrAdd;
import org.clafer.ir.IrAllDifferent;
import org.clafer.ir.IrAnd;
import org.clafer.ir.IrArrayEquality;
import org.clafer.ir.IrArrayToSet;
import org.clafer.ir.IrBinPacking;
import org.clafer.ir.IrBoolChannel;
import org.clafer.ir.IrBoolExpr;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrCard;
import org.clafer.ir.IrCompare;
import org.clafer.ir.IrConnected;
import org.clafer.ir.IrCount;
import org.clafer.ir.IrElement;
import org.clafer.ir.IrIfOnlyIf;
import org.clafer.ir.IrIfThenElse;
import org.clafer.ir.IrIntChannel;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrJoinFunction;
import org.clafer.ir.IrJoinRelation;
import org.clafer.ir.IrMember;
import org.clafer.ir.IrMinus;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrMul;
import org.clafer.ir.IrNot;
import org.clafer.ir.IrNotMember;
import org.clafer.ir.IrOffset;
import org.clafer.ir.IrOne;
import org.clafer.ir.IrOr;
import org.clafer.ir.IrRegister;
import org.clafer.ir.IrSelectN;
import org.clafer.ir.IrSetDifference;
import org.clafer.ir.IrSetElement;
import org.clafer.ir.IrSetEquality;
import org.clafer.ir.IrSetMin;
import org.clafer.ir.IrSetTernary;
import org.clafer.ir.IrSetUnion;
import org.clafer.ir.IrSetVar;
import org.clafer.ir.IrSingleton;
import org.clafer.ir.IrSortSets;
import org.clafer.ir.IrSortStrings;
import org.clafer.ir.IrSortStringsChannel;
import org.clafer.ir.IrStringCompare;
import org.clafer.ir.IrStringVar;
import org.clafer.ir.IrSubsetEq;
import org.clafer.ir.IrTernary;
import org.clafer.ir.IrTraverser;
import org.clafer.ir.IrUtil;
import org.clafer.ir.IrVar;
import org.clafer.ir.Irs;

/**
 * Feasibility-based bounds tightening.
 *
 * In addition, removes some non-bounds as well and coalesces variables when
 * possible.
 *
 * @author jimmy
 */
public class FBBT {

    private static final int HYP_ID = -1;
    private static final IrBoolExpr SATISFIED = Irs.True;
    private static final int MAX_OR_DISJUNCTION_OPERANDS = 8;
    private static final int MAX_OR_DISJUNCTION_PASSES = 4;
    private static final int MAX_DISJUNCTION_SPECULATIVE_REWRITES = 256;
    private static final int MAX_DISJUNCTION_SPECULATIVE_ITERS = 32;
    private static final long MAX_DISJUNCTION_ENUM_SIZE = 1L << 16;
    private static final long MAX_DISJUNCTION_ENUM_SPAN = 1L << 28;

    private final Map<Class<?>, BoolDeducer<?>> boolDeducers;
    private final Map<Class<?>, IntDeducer<?>> intDeducers;
    private final Map<Class<?>, SetDeducer<?>> setDeducers;

    public FBBT() {
        boolDeducers = new HashMap<>();
        boolDeducers.put(IrAcyclic.class, new AcyclicDeducer());
        boolDeducers.put(IrAllDifferent.class, new AllDifferentDeducer());
        boolDeducers.put(IrAnd.class, new AndDeducer());
        boolDeducers.put(IrArrayEquality.class, new ArrayEqualityDeducer());
        boolDeducers.put(IrBinPacking.class, new BinPackingDeducer());
        boolDeducers.put(IrBoolChannel.class, new BoolChannelDeducer());
        boolDeducers.put(IrBoolVar.class, new BoolVarDeducer());
        boolDeducers.put(IrCompare.class, new CompareDeducer());
        boolDeducers.put(IrIfOnlyIf.class, new IfOnlyIfDeducer());
        boolDeducers.put(IrIntChannel.class, new IntChannelDeducer());
        boolDeducers.put(IrMember.class, new MemberDeducer());
        boolDeducers.put(IrNot.class, new NotDeducer());
        boolDeducers.put(IrNotMember.class, new NotMemberDeducer());
        boolDeducers.put(IrSelectN.class, new SelectNDeducer());
        boolDeducers.put(IrSetEquality.class, new SetEqualityDeducer());
        boolDeducers.put(IrStringCompare.class, new StringCompareDeducer());
        boolDeducers.put(IrSortSets.class, new SortSetsDeducer());
        boolDeducers.put(IrSortStrings.class, new SortStringsDeducer());
        boolDeducers.put(IrSortStringsChannel.class, new SortStringsChannelDeducer());
        boolDeducers.put(IrSubsetEq.class, new SubsetEqDeducer());
        intDeducers = new HashMap<>();
        intDeducers.put(IrAdd.class, new AddDeducer());
        intDeducers.put(IrCard.class, new CardDeducer());
        intDeducers.put(IrCount.class, new CountDeducer());
        intDeducers.put(IrElement.class, new ElementDeducer());
        intDeducers.put(IrMinus.class, new MinusDeducer());
        intDeducers.put(IrMul.class, new MulDeducer());
        intDeducers.put(IrSetMin.class, new SetMinDeducer());
        intDeducers.put(IrTernary.class, new TernaryDeducer());
        setDeducers = new HashMap<>();
        setDeducers.put(IrArrayToSet.class, new ArrayToSetDeducer());
        setDeducers.put(IrJoinFunction.class, new JoinFunctionDeducer());
        setDeducers.put(IrJoinRelation.class, new JoinRelationDeducer());
        setDeducers.put(IrOffset.class, new OffsetDeducer());
        setDeducers.put(IrSetDifference.class, new SetDifferenceDeducer());
        setDeducers.put(IrSetElement.class, new SetElementDeducer());
        setDeducers.put(IrSetTernary.class, new SetTernaryDeducer());
        setDeducers.put(IrSetUnion.class, new SetUnionDeducer());
        setDeducers.put(IrSingleton.class, new SingletonDeducer());
    }

    public Pair<Coalesce, IrModule> propagate(IrModule module) {
        IndexedState state = new IndexedState(module);
        CoalesceBuilder total = new CoalesceBuilder();
        propagateAll(state, total);
        return new Pair<>(total.toCoalesce(), state.toModule());
    }

    public Pair<Coalesce, IrModule> propagateAndConstructiveDisjunction(IrModule module) {
        IndexedState state = new IndexedState(module);
        CoalesceBuilder total = new CoalesceBuilder();
        propagateAll(state, total);

        List<IrBoolVar> registeredBools = new ArrayList<>();
        for (int i = 0; i < state.constraints.length; i++) {
            IrBoolExpr expr = state.constraints[i];
            if (expr instanceof IrRegister) {
                IrVar var = ((IrRegister) expr).getVariable();
                if (var instanceof IrBoolVar) {
                    registeredBools.add((IrBoolVar) var);
                }
            }
        }

        Set<IrVar> processed = new HashSet<>();
        for (int i = 0, n = registeredBools.size(); i < n; i++) {
            IrBoolVar bool = total.get(registeredBools.get(i));
            if (!bool.isConstant() && processed.add(bool)) {
                constructiveDisjunctionAtFixpoint(bool, bool.negate(), state, total);
            }
        }

        for (int pass = 0; pass < MAX_OR_DISJUNCTION_PASSES; pass++) {
            boolean progress = false;
            for (int i = 0; i < state.constraints.length; i++) {
                IrBoolExpr expr = state.constraints[i];
                if (expr != null) {
                    IrBoolExpr[] branches = extractDisjunctionBranches(expr, processed);
                    if (branches != null && constructiveDisjunctionBranchesAtFixpoint(branches, state, total)) {
                        progress = true;
                    }
                }
            }
            if (!progress) {
                break;
            }
        }

        return new Pair<>(total.toCoalesce(), state.toModule());
    }

    public Pair<Coalesce, IrModule> constructiveDisjunction(IrBoolExpr case1, IrBoolExpr case2, IrModule module) {
        IndexedState state = new IndexedState(module);
        Deduction deduction = new Deduction(boolDeducers, intDeducers, setDeducers);

        for (int i = 0; i < state.constraints.length; i++) {
            IrBoolExpr expr = state.constraints[i];
            if (expr != null) {
                deduction.tautology(expr);
            }
        }
        assert deduction.checkInvariants();

        try {
            Coalesce coalesce1 = propagateSpeculative(state, deduction, case1);
            try {
                Coalesce coalesce2 = propagateSpeculative(state, deduction, case2);
                combineCoalesces(coalesce1, coalesce2, deduction);
            } catch (UnsatisfiableException e) {
                deduction.contradiction(case2);
            }
        } catch (UnsatisfiableException e) {
            deduction.contradiction(case1);
        } catch (IntegerRangeException e) {
            // Speculative tightening hit an unrepresentable constant intermediate;
            // fall back to propagating only the non-speculative deduction.
        }

        CoalesceBuilder total = new CoalesceBuilder();
        propagateDeductionPermanent(deduction, state, total);
        return new Pair<>(total.toCoalesce(), state.toModule());
    }

    private void constructiveDisjunctionAtFixpoint(
            IrBoolExpr case1,
            IrBoolExpr case2,
            IndexedState state,
            CoalesceBuilder total) {
        Deduction deduction = new Deduction(boolDeducers, intDeducers, setDeducers);
        try {
            Coalesce coalesce1 = propagateSpeculative(state, null, case1);
            try {
                Coalesce coalesce2 = propagateSpeculative(state, null, case2);
                combineCoalesces(coalesce1, coalesce2, deduction);
            } catch (UnsatisfiableException e) {
                deduction.contradiction(case2);
            }
        } catch (UnsatisfiableException e) {
            deduction.contradiction(case1);
        } catch (IntegerRangeException e) {
            // Speculative tightening hit an unrepresentable constant intermediate
            // (e.g. a branch narrowing x to 60000 inside x * x); skip constructive
            // disjunction for this boolean rather than aborting compilation.
            return;
        }

        if (!deduction.isEmpty()) {
            propagateDeductionPermanent(deduction, state, total);
        }
    }

    private static IrBoolVar boolLiteralVar(IrBoolExpr expr) {
        if (expr instanceof IrBoolVar var) {
            return var;
        }
        if (expr instanceof IrNot not && not.getExpr() instanceof IrBoolVar var) {
            return var;
        }
        return null;
    }

    private static boolean shouldRunOrConstructiveDisjunction(IrOr or, Set<IrVar> processed) {
        IrBoolExpr[] operands = or.getOperands();
        if (operands.length < 2 || operands.length > MAX_OR_DISJUNCTION_OPERANDS) {
            return false;
        }
        if (operands.length == 2) {
            IrBoolVar v0 = boolLiteralVar(operands[0]);
            IrBoolVar v1 = boolLiteralVar(operands[1]);
            if ((v0 != null && processed.contains(v0)) || (v1 != null && processed.contains(v1))) {
                return false;
            }
        }
        boolean allProcessedBoolLiterals = true;
        for (IrBoolExpr operand : operands) {
            IrBoolVar var = boolLiteralVar(operand);
            if (var == null || !processed.contains(var)) {
                allProcessedBoolLiterals = false;
                break;
            }
        }
        return !allProcessedBoolLiterals;
    }

    private static boolean allBoolLiterals(IrBoolExpr[] operands) {
        for (IrBoolExpr operand : operands) {
            if (boolLiteralVar(operand) == null) {
                return false;
            }
        }
        return true;
    }

    private static IrBoolExpr[] extractDisjunctionBranches(IrBoolExpr expr, Set<IrVar> processed) {
        if (expr instanceof IrOr or) {
            IrBoolExpr[] operands = or.getOperands();
            if (!shouldRunOrConstructiveDisjunction(or, processed) || allBoolLiterals(operands)
                    || !IrUtil.containsWideMul(or)) {
                return null;
            }
            return operands;
        }
        if (expr instanceof IrOne one) {
            IrBoolExpr[] operands = one.getOperands();
            if (operands.length < 2 || operands.length > MAX_OR_DISJUNCTION_OPERANDS
                    || allBoolLiterals(operands) || !IrUtil.containsWideMul(one)) {
                return null;
            }
            return operands;
        }
        if (expr instanceof IrIfThenElse ite) {
            IrBoolVar condVar = boolLiteralVar(ite.getAntecedent());
            if ((condVar != null && processed.contains(condVar)) || !IrUtil.containsWideMul(ite)) {
                return null;
            }
            return new IrBoolExpr[]{
                Irs.and(ite.getAntecedent(), ite.getConsequent()),
                Irs.and(ite.getAntecedent().negate(), ite.getAlternative())
            };
        }
        if (expr instanceof IrIfOnlyIf iff) {
            IrBoolVar leftVar = boolLiteralVar(iff.getLeft());
            IrBoolVar rightVar = boolLiteralVar(iff.getRight());
            if ((leftVar != null && rightVar != null)
                    || (leftVar != null && processed.contains(leftVar))
                    || (rightVar != null && processed.contains(rightVar))
                    || !IrUtil.containsWideMul(iff)) {
                return null;
            }
            return new IrBoolExpr[]{
                Irs.and(iff.getLeft(), iff.getRight()),
                Irs.and(iff.getLeft().negate(), iff.getRight().negate())
            };
        }
        return null;
    }

    private boolean constructiveDisjunctionBranchesAtFixpoint(
            IrBoolExpr[] operands,
            IndexedState state,
            CoalesceBuilder total) {
        int k = operands.length;
        Deduction[] initDeductions = new Deduction[k];
        boolean[] dead = new boolean[k];
        int aliveCount = 0;
        int lastAlive = -1;
        boolean anyAliveEmpty = false;
        for (int j = 0; j < k; j++) {
            Deduction d = new Deduction(boolDeducers, intDeducers, setDeducers);
            try {
                d.tautology(operands[j]);
                assert d.checkInvariants();
                initDeductions[j] = d;
                aliveCount++;
                lastAlive = j;
                if (d.isEmpty()) {
                    anyAliveEmpty = true;
                }
            } catch (UnsatisfiableException e) {
                dead[j] = true;
            } catch (IntegerRangeException e) {
                return false;
            }
        }
        if (aliveCount == 0) {
            throw new UnsatisfiableException();
        }
        if (aliveCount == 1) {
            Deduction forced = initDeductions[lastAlive];
            for (int j = 0; j < k; j++) {
                if (dead[j]) {
                    forced.contradiction(operands[j]);
                }
            }
            if (!forced.isEmpty()) {
                propagateDeductionPermanent(forced, state, total);
                return true;
            }
            return false;
        }
        if (anyAliveEmpty) {
            return false;
        }

        List<Coalesce> coalesces = new ArrayList<>(aliveCount);
        List<IrBoolExpr> survivingOps = new ArrayList<>(aliveCount);
        List<IrBoolExpr> deadOps = new ArrayList<>();
        Set<IrIntVar> commonInts = null;
        Set<IrSetVar> commonSets = null;

        for (int j = 0; j < k; j++) {
            if (dead[j]) {
                deadOps.add(operands[j]);
                continue;
            }
            try {
                Coalesce c = propagateSpeculativeWithDeduction(
                        state, initDeductions[j], operands[j],
                        MAX_DISJUNCTION_SPECULATIVE_REWRITES,
                        MAX_DISJUNCTION_SPECULATIVE_ITERS);
                coalesces.add(c);
                survivingOps.add(operands[j]);
                if (coalesces.size() == 1) {
                    commonInts = new HashSet<>(c.intMap().keySet());
                    commonSets = new HashSet<>(c.setMap().keySet());
                } else {
                    commonInts.retainAll(c.intMap().keySet());
                    commonSets.retainAll(c.setMap().keySet());
                    if (commonInts.isEmpty() && commonSets.isEmpty()) {
                        return false;
                    }
                }
            } catch (UnsatisfiableException e) {
                deadOps.add(operands[j]);
            } catch (IntegerRangeException e) {
                return false;
            }
        }

        if (survivingOps.isEmpty()) {
            throw new UnsatisfiableException();
        }
        Deduction deduction = new Deduction(boolDeducers, intDeducers, setDeducers);
        for (IrBoolExpr dOp : deadOps) {
            deduction.contradiction(dOp);
        }
        if (survivingOps.size() == 1) {
            deduction.tautology(survivingOps.get(0));
        } else {
            combineCoalesces(coalesces, commonInts, commonSets, deduction);
        }
        if (!deduction.isEmpty()) {
            propagateDeductionPermanent(deduction, state, total);
            return true;
        }
        return false;
    }

    private static Domain safeDisjunctionUnion(Domain a, Domain b) {
        Domain union = a.union(b);
        if (!union.isBounded()) {
            long span = (long) union.getHighBound() - (long) union.getLowBound();
            if (union.sizeLong() > MAX_DISJUNCTION_ENUM_SIZE || span > MAX_DISJUNCTION_ENUM_SPAN) {
                return Domains.boundDomain(union.getLowBound(), union.getHighBound());
            }
        }
        return union;
    }

    private static void combineCoalesces(
            List<Coalesce> coalesces,
            Set<IrIntVar> commonInts,
            Set<IrSetVar> commonSets,
            Deduction deduction) {
        if (commonInts != null && !commonInts.isEmpty()) {
            for (IrIntVar key : commonInts) {
                Domain combine = coalesces.get(0).intMap().get(key).getDomain();
                for (int i = 1; i < coalesces.size(); i++) {
                    combine = safeDisjunctionUnion(combine, coalesces.get(i).intMap().get(key).getDomain());
                }
                deduction.within(key, combine);
            }
        }
        if (commonSets != null && !commonSets.isEmpty()) {
            for (IrSetVar key : commonSets) {
                IrSetVar first = coalesces.get(0).setMap().get(key);
                Domain combineKer = first.getKer();
                Domain combineEnv = first.getEnv();
                Domain combineCard = first.getCard();
                for (int i = 1; i < coalesces.size(); i++) {
                    IrSetVar next = coalesces.get(i).setMap().get(key);
                    combineKer = combineKer.intersection(next.getKer());
                    combineEnv = combineEnv.union(next.getEnv());
                    combineCard = safeDisjunctionUnion(combineCard, next.getCard());
                }
                deduction.kerContains(key, combineKer);
                deduction.envSubsetOf(key, combineEnv);
                deduction.cardWithin(key, combineCard);
            }
        }
    }

    private static void combineCoalesces(Coalesce coalesce1, Coalesce coalesce2, Deduction deduction) {
        Map<IrIntVar, IrIntVar> ints1 = coalesce1.intMap();
        Map<IrIntVar, IrIntVar> ints2 = coalesce2.intMap();
        if (!ints1.isEmpty() && !ints2.isEmpty()) {
            Map<IrIntVar, IrIntVar> smaller = ints1.size() <= ints2.size() ? ints1 : ints2;
            Map<IrIntVar, IrIntVar> larger = smaller == ints1 ? ints2 : ints1;
            for (Map.Entry<IrIntVar, IrIntVar> entry : smaller.entrySet()) {
                IrIntVar key = entry.getKey();
                IrIntVar value2 = larger.get(key);
                if (value2 != null) {
                    Domain combine = safeDisjunctionUnion(entry.getValue().getDomain(), value2.getDomain());
                    deduction.within(key, combine);
                }
            }
        }

        Map<IrSetVar, IrSetVar> sets1 = coalesce1.setMap();
        Map<IrSetVar, IrSetVar> sets2 = coalesce2.setMap();
        if (!sets1.isEmpty() && !sets2.isEmpty()) {
            Map<IrSetVar, IrSetVar> smaller = sets1.size() <= sets2.size() ? sets1 : sets2;
            Map<IrSetVar, IrSetVar> larger = smaller == sets1 ? sets2 : sets1;
            for (Map.Entry<IrSetVar, IrSetVar> entry : smaller.entrySet()) {
                IrSetVar key = entry.getKey();
                IrSetVar value2 = larger.get(key);
                if (value2 != null) {
                    IrSetVar value1 = entry.getValue();
                    Domain combineKer = value1.getKer().intersection(value2.getKer());
                    Domain combineEnv = value1.getEnv().union(value2.getEnv());
                    Domain combineCard = value1.getCard().union(value2.getCard());
                    deduction.kerContains(key, combineKer);
                    deduction.envSubsetOf(key, combineEnv);
                    deduction.cardWithin(key, combineCard);
                }
            }
        }
    }

    private void propagateAll(IndexedState state, CoalesceBuilder total) {
        try {
            Deduction deduction = new Deduction(boolDeducers, intDeducers, setDeducers);
            for (int i = 0; i < state.constraints.length; i++) {
                IrBoolExpr expr = state.constraints[i];
                if (expr != null) {
                    deduction.tautology(expr);
                }
            }
            assert deduction.checkInvariants();
            propagateDeductionPermanent(deduction, state, total);
        } catch (IllegalIntException | IllegalSetException | IllegalStringException e) {
            throw new UnsatisfiableException(e);
        }
    }

    private void propagateDeductionPermanent(
            Deduction initialDeduction,
            IndexedState state,
            CoalesceBuilder total) {
        try {
            Coalesce cur = initialDeduction.applyIndexed(
                    state::setsForCard,
                    state::stringsForLength,
                    state.hasStrings);
            if (cur.isEmpty()) {
                return;
            }
            total.compose(cur);

            List<IrBoolExpr> changed = new ArrayList<>();
            TIntHashSet affectedIds = new TIntHashSet();
            while (!cur.isEmpty()) {
                changed.clear();
                affectedIds.clear();
                state.apply(cur, affectedIds, changed);
                if (changed.isEmpty()) {
                    break;
                }
                Deduction next = new Deduction(boolDeducers, intDeducers, setDeducers);
                for (int i = 0, n = changed.size(); i < n; i++) {
                    next.tautology(changed.get(i));
                }
                assert next.checkInvariants();
                cur = next.applyIndexed(
                        state::setsForCard,
                        state::stringsForLength,
                        state.hasStrings);
                if (!cur.isEmpty()) {
                    total.compose(cur);
                }
            }
        } catch (IllegalIntException | IllegalSetException | IllegalStringException e) {
            throw new UnsatisfiableException(e);
        }
    }

    private Coalesce propagateSpeculative(
            IndexedState base,
            Deduction baseDeduction,
            IrBoolExpr hypothesis) {
        try {
            Deduction deduction = baseDeduction == null
                    ? new Deduction(boolDeducers, intDeducers, setDeducers)
                    : new Deduction(baseDeduction);
            deduction.tautology(hypothesis);
            assert deduction.checkInvariants();

            if (deduction.isEmpty()) {
                return new Coalesce();
            }

            return propagateSpeculativeWithDeduction(base, deduction, hypothesis,
                    Integer.MAX_VALUE, Integer.MAX_VALUE);
        } catch (IllegalIntException | IllegalSetException | IllegalStringException e) {
            throw new UnsatisfiableException(e);
        }
    }

    private Coalesce propagateSpeculativeWithDeduction(
            IndexedState base,
            Deduction deduction,
            IrBoolExpr hypothesis,
            int maxRewrites,
            int maxIterations) {
        try {
            SpeculativeOverlay overlay = new SpeculativeOverlay(base, hypothesis);
            Coalesce cur = deduction.applyIndexed(
                    overlay::activeSetsForCard,
                    overlay::activeStringsForLength,
                    base.hasStrings);
            if (cur.isEmpty()) {
                return cur;
            }

            CoalesceBuilder acc = new CoalesceBuilder();
            acc.compose(cur);

            List<IrBoolExpr> changed = new ArrayList<>();
            TIntHashSet affectedIds = new TIntHashSet();
            int remainingBudget = maxRewrites;
            int iterations = 0;
            while (!cur.isEmpty()) {
                if (iterations++ >= maxIterations) {
                    // Everything already in acc is a sound over-approximation for this branch.
                    break;
                }
                changed.clear();
                affectedIds.clear();
                int rewritten;
                try {
                    rewritten = overlay.apply(cur, affectedIds, changed, remainingBudget);
                } catch (IntegerRangeException e) {
                    // Substituting a branch's narrowed constant into an unrelated
                    // constraint (e.g. z = 100000000 into z * z <= 3) can overflow
                    // constant folding. Everything already in acc is a sound
                    // over-approximation for this branch, so stop propagating here.
                    break;
                }
                if (rewritten < 0) {
                    // Hit speculative rewrite budget before rewriting affected constraints;
                    // keep the sound narrowing already accumulated in acc.
                    break;
                }
                if (remainingBudget != Integer.MAX_VALUE) {
                    remainingBudget -= rewritten;
                }
                if (changed.isEmpty()) {
                    break;
                }
                Deduction next = new Deduction(boolDeducers, intDeducers, setDeducers);
                try {
                    for (int i = 0, n = changed.size(); i < n; i++) {
                        next.tautology(changed.get(i));
                    }
                    assert next.checkInvariants();
                    cur = next.applyIndexed(
                            overlay::activeSetsForCard,
                            overlay::activeStringsForLength,
                            base.hasStrings);
                } catch (IntegerRangeException e) {
                    break;
                }
                if (!cur.isEmpty()) {
                    acc.compose(cur);
                }
            }
            return acc.toCoalesce();
        } catch (IllegalIntException | IllegalSetException | IllegalStringException e) {
            throw new UnsatisfiableException(e);
        }
    }

    private static void addOccurrence(Map<IrIntVar, TIntArrayList> map, IrIntVar var, int id) {
        TIntArrayList list = map.get(var);
        if (list == null) {
            list = new TIntArrayList(4);
            map.put(var, list);
            list.add(id);
        } else if (list.isEmpty() || list.getQuick(list.size() - 1) != id) {
            list.add(id);
        }
    }

    private static void addOccurrence(Map<IrSetVar, TIntArrayList> map, IrSetVar var, int id) {
        TIntArrayList list = map.get(var);
        if (list == null) {
            list = new TIntArrayList(4);
            map.put(var, list);
            list.add(id);
        } else if (list.isEmpty() || list.getQuick(list.size() - 1) != id) {
            list.add(id);
        }
    }

    private static Set<IrIntVar> collectNonConstantIntValues(Map<IrIntVar, IrIntVar> map) {
        Set<IrIntVar> result = null;
        for (IrIntVar v : map.values()) {
            if (!v.isConstant()) {
                if (result == null) {
                    result = new HashSet<>();
                }
                result.add(v);
            }
        }
        return result;
    }

    private static Set<IrSetVar> collectNonConstantSetValues(Map<IrSetVar, IrSetVar> map) {
        Set<IrSetVar> result = null;
        for (IrSetVar v : map.values()) {
            if (!v.isConstant()) {
                if (result == null) {
                    result = new HashSet<>();
                }
                result.add(v);
            }
        }
        return result;
    }

    private static final class CoalesceBuilder {

        private final Map<IrIntVar, IrIntVar> forwardInts = new HashMap<>();
        private final Map<IrIntVar, List<IrIntVar>> reverseInts = new HashMap<>();
        private final Map<IrSetVar, IrSetVar> forwardSets = new HashMap<>();
        private final Map<IrSetVar, List<IrSetVar>> reverseSets = new HashMap<>();

        void compose(Coalesce delta) {
            if (delta.isEmpty()) {
                return;
            }
            composeMap(forwardInts, reverseInts, delta.intMap());
            composeMap(forwardSets, reverseSets, delta.setMap());
        }

        private static <T extends IrVar> void composeMap(
                Map<T, T> forward,
                Map<T, List<T>> reverse,
                Map<T, T> delta) {
            if (delta.isEmpty()) {
                return;
            }
            for (Map.Entry<T, T> entry : delta.entrySet()) {
                T oldRep = entry.getKey();
                T newRep = entry.getValue();
                List<T> sources = reverse.remove(oldRep);
                if (sources != null) {
                    for (int i = 0, n = sources.size(); i < n; i++) {
                        forward.put(sources.get(i), newRep);
                    }
                }
                forward.put(oldRep, newRep);
                if (!newRep.isConstant()) {
                    List<T> targetList = reverse.get(newRep);
                    if (targetList == null) {
                        if (sources != null) {
                            sources.add(oldRep);
                            reverse.put(newRep, sources);
                        } else {
                            List<T> list = new ArrayList<>(2);
                            list.add(oldRep);
                            reverse.put(newRep, list);
                        }
                    } else {
                        if (sources != null) {
                            targetList.addAll(sources);
                        }
                        targetList.add(oldRep);
                    }
                }
            }
        }

        IrBoolVar get(IrBoolVar var) {
            return (IrBoolVar) forwardInts.getOrDefault(var, var);
        }

        Coalesce toCoalesce() {
            if (forwardInts.isEmpty() && forwardSets.isEmpty()) {
                return new Coalesce();
            }
            return new Coalesce(forwardInts, forwardSets);
        }
    }

    /**
     * Traverser covering every expression child visited by {@link org.clafer.ir.IrRewriter},
     * including {@link IrNot}, {@link IrSortSets#getBounds()}, and {@link IrConnected#getNodes()}.
     */
    private abstract static class CompleteIrTraverser<T> extends IrTraverser<T> {

        @Override
        public Void visit(IrNot ir, T a) {
            traverse(ir.getExpr(), a);
            return null;
        }

        @Override
        public Void visit(IrSortSets ir, T a) {
            traverse(ir.getSets(), a);
            traverse(ir.getBounds(), a);
            return null;
        }

        @Override
        public Void visit(IrConnected ir, T a) {
            traverse(ir.getNodes(), a);
            traverse(ir.getRelation(), a);
            return null;
        }
    }

    private static final class IndexedState {

        final IrBoolExpr[] constraints;
        final Map<IrIntVar, TIntArrayList> intOccurrences = new HashMap<>();
        final Map<IrSetVar, TIntArrayList> setOccurrences = new HashMap<>();
        final Map<IrIntVar, Set<IrSetVar>> cardVarToSets = new HashMap<>();
        final Map<IrIntVar, Set<IrStringVar>> lengthVarToStrings = new HashMap<>();
        final Map<IrIntVar, Set<IrStringVar>> intVarToStrings = new HashMap<>();
        boolean hasStrings = false;

        private final CompleteIrTraverser<Integer> initialIndexer = new CompleteIrTraverser<Integer>() {

            @Override
            public Void visit(IrBoolVar ir, Integer id) {
                if (!ir.isConstant()) {
                    addOccurrence(intOccurrences, ir, id);
                }
                return null;
            }

            @Override
            public Void visit(IrIntVar ir, Integer id) {
                if (!ir.isConstant()) {
                    addOccurrence(intOccurrences, ir, id);
                }
                return null;
            }

            @Override
            public Void visit(IrSetVar ir, Integer id) {
                if (!ir.isConstant()) {
                    addOccurrence(setOccurrences, ir, id);
                    IrIntVar cardVar = ir.getCardVar();
                    if (!cardVar.isConstant()) {
                        addOccurrence(intOccurrences, cardVar, id);
                        cardVarToSets.computeIfAbsent(cardVar, k -> new HashSet<>()).add(ir);
                    }
                }
                return null;
            }

            @Override
            public Void visit(IrStringVar ir, Integer id) {
                if (!ir.isConstant()) {
                    registerStringVar(ir);
                    for (IrIntVar c : ir.getCharVars()) {
                        if (!c.isConstant()) {
                            addOccurrence(intOccurrences, c, id);
                        }
                    }
                    IrIntVar len = ir.getLengthVar();
                    if (!len.isConstant()) {
                        addOccurrence(intOccurrences, len, id);
                    }
                }
                return null;
            }
        };

        IndexedState(IrModule module) {
            Collection<IrBoolExpr> c = module.getConstraints();
            this.constraints = c.toArray(new IrBoolExpr[c.size()]);
            for (int i = 0; i < constraints.length; i++) {
                IrBoolExpr expr = constraints[i];
                if (expr != null) {
                    initialIndexer.traverse(expr, i);
                }
            }
        }

        private void registerStringVar(IrStringVar ir) {
            hasStrings = true;
            IrIntVar len = ir.getLengthVar();
            if (!len.isConstant()) {
                lengthVarToStrings.computeIfAbsent(len, k -> new HashSet<>()).add(ir);
                intVarToStrings.computeIfAbsent(len, k -> new HashSet<>()).add(ir);
            }
            for (IrIntVar ch : ir.getCharVars()) {
                if (!ch.isConstant()) {
                    intVarToStrings.computeIfAbsent(ch, k -> new HashSet<>()).add(ir);
                }
            }
        }

        private void unregisterStringVar(IrStringVar ir) {
            Set<IrStringVar> lenSet = lengthVarToStrings.get(ir.getLengthVar());
            if (lenSet != null) {
                lenSet.remove(ir);
                if (lenSet.isEmpty()) {
                    lengthVarToStrings.remove(ir.getLengthVar());
                }
            }
            Set<IrStringVar> intLenSet = intVarToStrings.get(ir.getLengthVar());
            if (intLenSet != null) {
                intLenSet.remove(ir);
                if (intLenSet.isEmpty()) {
                    intVarToStrings.remove(ir.getLengthVar());
                }
            }
            for (IrIntVar ch : ir.getCharVars()) {
                Set<IrStringVar> chSet = intVarToStrings.get(ch);
                if (chSet != null) {
                    chSet.remove(ir);
                    if (chSet.isEmpty()) {
                        intVarToStrings.remove(ch);
                    }
                }
            }
        }

        Iterable<IrSetVar> setsForCard(IrIntVar cardVar) {
            return cardVarToSets.get(cardVar);
        }

        Iterable<IrStringVar> stringsForLength(IrIntVar lengthVar) {
            return lengthVarToStrings.get(lengthVar);
        }

        void apply(Coalesce coalesce, TIntHashSet affectedIds, List<IrBoolExpr> changed) {
            Map<IrIntVar, IrIntVar> intMap = coalesce.intMap();
            Map<IrSetVar, IrSetVar> setMap = coalesce.setMap();

            for (IrIntVar oldVar : intMap.keySet()) {
                TIntArrayList ids = intOccurrences.remove(oldVar);
                if (ids != null) {
                    for (int i = 0, n = ids.size(); i < n; i++) {
                        affectedIds.add(ids.getQuick(i));
                    }
                }
            }
            for (IrSetVar oldVar : setMap.keySet()) {
                TIntArrayList ids = setOccurrences.remove(oldVar);
                if (ids != null) {
                    for (int i = 0, n = ids.size(); i < n; i++) {
                        affectedIds.add(ids.getQuick(i));
                    }
                }
            }

            if (!setMap.isEmpty()) {
                for (Map.Entry<IrSetVar, IrSetVar> entry : setMap.entrySet()) {
                    IrSetVar oldSet = entry.getKey();
                    IrSetVar newSet = entry.getValue();
                    Set<IrSetVar> oldCardSets = cardVarToSets.get(oldSet.getCardVar());
                    if (oldCardSets != null) {
                        oldCardSets.remove(oldSet);
                        if (oldCardSets.isEmpty()) {
                            cardVarToSets.remove(oldSet.getCardVar());
                        }
                    }
                    if (!newSet.isConstant() && !newSet.getCardVar().isConstant()) {
                        cardVarToSets.computeIfAbsent(newSet.getCardVar(), k -> new HashSet<>()).add(newSet);
                    }
                }
            }

            if (hasStrings && !intMap.isEmpty()) {
                Set<IrStringVar> affectedStrings = null;
                for (IrIntVar oldVar : intMap.keySet()) {
                    Set<IrStringVar> strs = intVarToStrings.get(oldVar);
                    if (strs != null) {
                        if (affectedStrings == null) {
                            affectedStrings = new HashSet<>();
                        }
                        affectedStrings.addAll(strs);
                    }
                }
                if (affectedStrings != null) {
                    for (IrStringVar oldStr : affectedStrings) {
                        unregisterStringVar(oldStr);
                        IrStringVar newStr = (IrStringVar) coalesce.rewrite(oldStr, null);
                        if (!newStr.isConstant()) {
                            registerStringVar(newStr);
                        }
                    }
                }
            }

            Set<IrIntVar> newInts = collectNonConstantIntValues(intMap);
            Set<IrSetVar> newSets = collectNonConstantSetValues(setMap);
            CompleteIrTraverser<Integer> newVarIndexer = (newInts != null || newSets != null)
                    ? createFilteredIndexer(intOccurrences, setOccurrences, newInts, newSets)
                    : null;

            TIntIterator iter = affectedIds.iterator();
            while (iter.hasNext()) {
                int id = iter.next();
                IrBoolExpr oldExpr = constraints[id];
                if (oldExpr == null) {
                    continue;
                }
                IrBoolExpr newExpr = coalesce.rewrite(oldExpr, null);
                if (newExpr.getDomain().isFalse()) {
                    throw new UnsatisfiableException();
                } else if (newExpr.getDomain().isTrue()) {
                    constraints[id] = null;
                } else if (newExpr != oldExpr) {
                    constraints[id] = newExpr;
                    changed.add(newExpr);
                    if (newVarIndexer != null) {
                        newVarIndexer.traverse(newExpr, id);
                    }
                }
            }
        }

        IrModule toModule() {
            IrModule module = new IrModule();
            for (int i = 0; i < constraints.length; i++) {
                if (constraints[i] != null) {
                    module.addConstraint(constraints[i]);
                }
            }
            return module;
        }
    }

    private static CompleteIrTraverser<Integer> createFilteredIndexer(
            Map<IrIntVar, TIntArrayList> intOcc,
            Map<IrSetVar, TIntArrayList> setOcc,
            Set<IrIntVar> targetInts,
            Set<IrSetVar> targetSets) {
        return new CompleteIrTraverser<Integer>() {

            @Override
            public Void visit(IrBoolVar ir, Integer id) {
                if (targetInts != null && targetInts.contains(ir)) {
                    addOccurrence(intOcc, ir, id);
                }
                return null;
            }

            @Override
            public Void visit(IrIntVar ir, Integer id) {
                if (targetInts != null && targetInts.contains(ir)) {
                    addOccurrence(intOcc, ir, id);
                }
                return null;
            }

            @Override
            public Void visit(IrSetVar ir, Integer id) {
                if (targetSets != null && targetSets.contains(ir)) {
                    addOccurrence(setOcc, ir, id);
                }
                if (targetInts != null && !ir.isConstant()) {
                    IrIntVar cardVar = ir.getCardVar();
                    if (!cardVar.isConstant() && targetInts.contains(cardVar)) {
                        addOccurrence(intOcc, cardVar, id);
                    }
                }
                return null;
            }

            @Override
            public Void visit(IrStringVar ir, Integer id) {
                if (targetInts != null) {
                    for (IrIntVar c : ir.getCharVars()) {
                        if (targetInts.contains(c)) {
                            addOccurrence(intOcc, c, id);
                        }
                    }
                    if (targetInts.contains(ir.getLengthVar())) {
                        addOccurrence(intOcc, ir.getLengthVar(), id);
                    }
                }
                return null;
            }
        };
    }

    private static final class SpeculativeOverlay {

        private final IndexedState base;
        private IrBoolExpr hypExpr;
        private boolean hypInitialized = false;
        private final TIntObjectHashMap<IrBoolExpr> overrides = new TIntObjectHashMap<>();
        private Map<IrIntVar, TIntArrayList> extraIntOcc;
        private Map<IrSetVar, TIntArrayList> extraSetOcc;
        private Set<IrSetVar> replacedSets;
        private Map<IrIntVar, Set<IrSetVar>> extraCardToSets;
        private Set<IrStringVar> replacedStrings;
        private Map<IrIntVar, Set<IrStringVar>> extraLenToStrings;
        private Map<IrIntVar, Set<IrStringVar>> extraIntToStrings;

        SpeculativeOverlay(IndexedState base, IrBoolExpr hypothesis) {
            this.base = base;
            this.hypExpr = hypothesis;
        }

        Iterable<IrSetVar> activeSetsForCard(IrIntVar cardVar) {
            Set<IrSetVar> baseSets = base.cardVarToSets.get(cardVar);
            Set<IrSetVar> extraSets = extraCardToSets == null ? null : extraCardToSets.get(cardVar);
            if (replacedSets == null && extraSets == null) {
                return baseSets;
            }
            if (baseSets == null && extraSets == null) {
                return null;
            }
            List<IrSetVar> result = null;
            if (baseSets != null) {
                for (IrSetVar s : baseSets) {
                    if (replacedSets == null || !replacedSets.contains(s)) {
                        if (result == null) {
                            result = new ArrayList<>();
                        }
                        result.add(s);
                    }
                }
            }
            if (extraSets != null) {
                for (IrSetVar s : extraSets) {
                    if (replacedSets == null || !replacedSets.contains(s)) {
                        if (result == null) {
                            result = new ArrayList<>();
                        }
                        result.add(s);
                    }
                }
            }
            return result;
        }

        Iterable<IrStringVar> activeStringsForLength(IrIntVar lenVar) {
            Set<IrStringVar> baseStrs = base.lengthVarToStrings.get(lenVar);
            Set<IrStringVar> extraStrs = extraLenToStrings == null ? null : extraLenToStrings.get(lenVar);
            if (replacedStrings == null && extraStrs == null) {
                return baseStrs;
            }
            if (baseStrs == null && extraStrs == null) {
                return null;
            }
            List<IrStringVar> result = null;
            if (baseStrs != null) {
                for (IrStringVar s : baseStrs) {
                    if (replacedStrings == null || !replacedStrings.contains(s)) {
                        if (result == null) {
                            result = new ArrayList<>();
                        }
                        result.add(s);
                    }
                }
            }
            if (extraStrs != null) {
                for (IrStringVar s : extraStrs) {
                    if (replacedStrings == null || !replacedStrings.contains(s)) {
                        if (result == null) {
                            result = new ArrayList<>();
                        }
                        result.add(s);
                    }
                }
            }
            return result;
        }

        private void indexAllIntoExtra(IrBoolExpr expr, int id) {
            if (extraIntOcc == null) {
                extraIntOcc = new HashMap<>();
            }
            if (extraSetOcc == null) {
                extraSetOcc = new HashMap<>();
            }
            CompleteIrTraverser<Integer> traverser = new CompleteIrTraverser<Integer>() {

                @Override
                public Void visit(IrBoolVar ir, Integer cid) {
                    if (!ir.isConstant()) {
                        addOccurrence(extraIntOcc, ir, cid);
                    }
                    return null;
                }

                @Override
                public Void visit(IrIntVar ir, Integer cid) {
                    if (!ir.isConstant()) {
                        addOccurrence(extraIntOcc, ir, cid);
                    }
                    return null;
                }

                @Override
                public Void visit(IrSetVar ir, Integer cid) {
                    if (!ir.isConstant()) {
                        addOccurrence(extraSetOcc, ir, cid);
                        IrIntVar cardVar = ir.getCardVar();
                        if (!cardVar.isConstant()) {
                            addOccurrence(extraIntOcc, cardVar, cid);
                        }
                    }
                    return null;
                }

                @Override
                public Void visit(IrStringVar ir, Integer cid) {
                    if (!ir.isConstant()) {
                        for (IrIntVar c : ir.getCharVars()) {
                            if (!c.isConstant()) {
                                addOccurrence(extraIntOcc, c, cid);
                            }
                        }
                        IrIntVar len = ir.getLengthVar();
                        if (!len.isConstant()) {
                            addOccurrence(extraIntOcc, len, cid);
                        }
                    }
                    return null;
                }
            };
            traverser.traverse(expr, id);
        }

        int apply(Coalesce coalesce, TIntHashSet affectedIds, List<IrBoolExpr> changed, int maxRewrites) {
            Map<IrIntVar, IrIntVar> intMap = coalesce.intMap();
            Map<IrSetVar, IrSetVar> setMap = coalesce.setMap();

            for (IrIntVar oldVar : intMap.keySet()) {
                TIntArrayList baseIds = base.intOccurrences.get(oldVar);
                if (baseIds != null) {
                    for (int i = 0, n = baseIds.size(); i < n; i++) {
                        affectedIds.add(baseIds.getQuick(i));
                    }
                }
                if (extraIntOcc != null) {
                    TIntArrayList extraIds = extraIntOcc.remove(oldVar);
                    if (extraIds != null) {
                        for (int i = 0, n = extraIds.size(); i < n; i++) {
                            affectedIds.add(extraIds.getQuick(i));
                        }
                    }
                }
            }
            for (IrSetVar oldVar : setMap.keySet()) {
                TIntArrayList baseIds = base.setOccurrences.get(oldVar);
                if (baseIds != null) {
                    for (int i = 0, n = baseIds.size(); i < n; i++) {
                        affectedIds.add(baseIds.getQuick(i));
                    }
                }
                if (extraSetOcc != null) {
                    TIntArrayList extraIds = extraSetOcc.remove(oldVar);
                    if (extraIds != null) {
                        for (int i = 0, n = extraIds.size(); i < n; i++) {
                            affectedIds.add(extraIds.getQuick(i));
                        }
                    }
                }
            }
            if (affectedIds.size() > maxRewrites) {
                return -1;
            }

            if (!setMap.isEmpty()) {
                if (replacedSets == null) {
                    replacedSets = new HashSet<>();
                }
                for (Map.Entry<IrSetVar, IrSetVar> entry : setMap.entrySet()) {
                    replacedSets.add(entry.getKey());
                    IrSetVar newSet = entry.getValue();
                    if (!newSet.isConstant() && !newSet.getCardVar().isConstant()) {
                        if (extraCardToSets == null) {
                            extraCardToSets = new HashMap<>();
                        }
                        extraCardToSets.computeIfAbsent(newSet.getCardVar(), k -> new HashSet<>()).add(newSet);
                    }
                }
            }

            if (base.hasStrings && !intMap.isEmpty()) {
                Set<IrStringVar> affectedStrings = null;
                for (IrIntVar oldVar : intMap.keySet()) {
                    Set<IrStringVar> baseStrs = base.intVarToStrings.get(oldVar);
                    if (baseStrs != null) {
                        for (IrStringVar s : baseStrs) {
                            if (replacedStrings == null || !replacedStrings.contains(s)) {
                                if (affectedStrings == null) {
                                    affectedStrings = new HashSet<>();
                                }
                                affectedStrings.add(s);
                            }
                        }
                    }
                    if (extraIntToStrings != null) {
                        Set<IrStringVar> exStrs = extraIntToStrings.get(oldVar);
                        if (exStrs != null) {
                            for (IrStringVar s : exStrs) {
                                if (replacedStrings == null || !replacedStrings.contains(s)) {
                                    if (affectedStrings == null) {
                                        affectedStrings = new HashSet<>();
                                    }
                                    affectedStrings.add(s);
                                }
                            }
                        }
                    }
                }
                if (affectedStrings != null) {
                    if (replacedStrings == null) {
                        replacedStrings = new HashSet<>();
                    }
                    for (IrStringVar oldStr : affectedStrings) {
                        replacedStrings.add(oldStr);
                        IrStringVar newStr = (IrStringVar) coalesce.rewrite(oldStr, null);
                        if (!newStr.isConstant()) {
                            IrIntVar len = newStr.getLengthVar();
                            if (!len.isConstant()) {
                                if (extraLenToStrings == null) {
                                    extraLenToStrings = new HashMap<>();
                                }
                                extraLenToStrings.computeIfAbsent(len, k -> new HashSet<>()).add(newStr);
                                if (extraIntToStrings == null) {
                                    extraIntToStrings = new HashMap<>();
                                }
                                extraIntToStrings.computeIfAbsent(len, k -> new HashSet<>()).add(newStr);
                            }
                            for (IrIntVar ch : newStr.getCharVars()) {
                                if (!ch.isConstant()) {
                                    if (extraIntToStrings == null) {
                                        extraIntToStrings = new HashMap<>();
                                    }
                                    extraIntToStrings.computeIfAbsent(ch, k -> new HashSet<>()).add(newStr);
                                }
                            }
                        }
                    }
                }
            }

            Set<IrIntVar> newInts = collectNonConstantIntValues(intMap);
            Set<IrSetVar> newSets = collectNonConstantSetValues(setMap);
            CompleteIrTraverser<Integer> newVarIndexer = null;
            if (newInts != null || newSets != null) {
                if (newInts != null && extraIntOcc == null) {
                    extraIntOcc = new HashMap<>();
                }
                if (newSets != null && extraSetOcc == null) {
                    extraSetOcc = new HashMap<>();
                }
                newVarIndexer = createFilteredIndexer(extraIntOcc, extraSetOcc, newInts, newSets);
            }

            if (!hypInitialized) {
                hypInitialized = true;
                if (hypExpr != null) {
                    IrBoolExpr newHyp = coalesce.rewrite(hypExpr, null);
                    if (newHyp.getDomain().isFalse()) {
                        throw new UnsatisfiableException();
                    } else if (newHyp.getDomain().isTrue()) {
                        hypExpr = null;
                    } else {
                        boolean hypChanged = newHyp != hypExpr;
                        hypExpr = newHyp;
                        if (hypChanged) {
                            changed.add(newHyp);
                        }
                        indexAllIntoExtra(newHyp, HYP_ID);
                    }
                }
            }

            int rewritten = 0;
            TIntIterator iter = affectedIds.iterator();
            while (iter.hasNext()) {
                int id = iter.next();
                if (id == HYP_ID) {
                    if (hypExpr == null) {
                        continue;
                    }
                    rewritten++;
                    IrBoolExpr newHyp = coalesce.rewrite(hypExpr, null);
                    if (newHyp.getDomain().isFalse()) {
                        throw new UnsatisfiableException();
                    } else if (newHyp.getDomain().isTrue()) {
                        hypExpr = null;
                    } else if (newHyp != hypExpr) {
                        hypExpr = newHyp;
                        changed.add(newHyp);
                        if (newVarIndexer != null) {
                            newVarIndexer.traverse(newHyp, HYP_ID);
                        }
                    }
                    continue;
                }
                IrBoolExpr oldExpr = overrides.get(id);
                if (oldExpr == SATISFIED) {
                    continue;
                }
                if (oldExpr == null) {
                    oldExpr = base.constraints[id];
                    if (oldExpr == null) {
                        continue;
                    }
                }
                rewritten++;
                IrBoolExpr newExpr = coalesce.rewrite(oldExpr, null);
                if (newExpr.getDomain().isFalse()) {
                    throw new UnsatisfiableException();
                } else if (newExpr.getDomain().isTrue()) {
                    overrides.put(id, SATISFIED);
                } else if (newExpr != oldExpr) {
                    overrides.put(id, newExpr);
                    changed.add(newExpr);
                    if (newVarIndexer != null) {
                        newVarIndexer.traverse(newExpr, id);
                    }
                }
            }
            return rewritten;
        }
    }
}
