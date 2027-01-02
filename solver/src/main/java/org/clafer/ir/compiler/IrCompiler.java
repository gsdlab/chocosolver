package org.clafer.ir.compiler;

import gnu.trove.set.hash.TIntHashSet;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.constraints.Operator;
import org.chocosolver.solver.constraints.nary.sum.PropScalarWithLong;
import org.chocosolver.solver.constraints.nary.sum.SumConstraint;
import org.chocosolver.solver.variables.BoolVar;
import org.chocosolver.solver.variables.CStringVar;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.SetVar;
import org.chocosolver.solver.variables.view.integer.IntAffineView;
import static org.chocosolver.solver.variables.Var.mapCard;
import static org.chocosolver.solver.variables.Var.mapChars;
import static org.chocosolver.solver.variables.Var.mapLength;
import org.chocosolver.util.ESat;
import org.clafer.choco.constraint.Constraints;
import org.clafer.choco.constraint.propagator.PropMulCompareLong;
import org.clafer.choco.constraint.propagator.PropSquareCompareLong;
import org.clafer.collection.Pair;
import org.clafer.common.Check;
import org.clafer.common.IntegerRangeException;
import org.clafer.common.Util;
import org.clafer.domain.BoolDomain;
import org.clafer.domain.Domain;
import org.clafer.ir.IrAcyclic;
import org.clafer.ir.IrAdd;
import org.clafer.ir.IrAllDifferent;
import org.clafer.ir.IrAnd;
import org.clafer.ir.IrArrayEquality;
import org.clafer.ir.IrArrayToSet;
import org.clafer.ir.IrBinPacking;
import org.clafer.ir.IrBoolChannel;
import org.clafer.ir.IrBoolExpr;
import org.clafer.ir.IrBoolExprVisitor;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrCard;
import org.clafer.ir.IrCompare;
import org.clafer.ir.IrConcat;
import org.clafer.ir.IrConnected;
import org.clafer.ir.IrContainsSetTernary;
import org.clafer.ir.IrCount;
import org.clafer.ir.IrDecimalArithm;
import org.clafer.ir.IrDiv;
import org.clafer.ir.IrElement;
import org.clafer.ir.IrExpr;
import org.clafer.ir.IrIfOnlyIf;
import org.clafer.ir.IrIfThenElse;
import org.clafer.ir.IrIntArrayExpr;
import org.clafer.ir.IrIntArrayExprVisitor;
import org.clafer.ir.IrIntArrayVar;
import org.clafer.ir.IrIntChannel;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrIntExprVisitor;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrInverse;
import org.clafer.ir.IrJoinFunction;
import org.clafer.ir.IrJoinRelation;
import org.clafer.ir.IrLength;
import org.clafer.ir.IrLone;
import org.clafer.ir.IrMask;
import org.clafer.ir.IrMember;
import org.clafer.ir.IrMinus;
import org.clafer.ir.IrMod;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrMul;
import org.clafer.ir.IrNot;
import org.clafer.ir.IrNotMember;
import org.clafer.ir.IrOffset;
import org.clafer.ir.IrOne;
import org.clafer.ir.IrOr;
import org.clafer.ir.IrPrefix;
import org.clafer.ir.IrRegister;
import org.clafer.ir.IrSelectN;
import org.clafer.ir.IrSetArrayExpr;
import org.clafer.ir.IrSetArrayExprVisitor;
import org.clafer.ir.IrSetArrayVar;
import org.clafer.ir.IrSetDifference;
import org.clafer.ir.IrSetElement;
import org.clafer.ir.IrSetEquality;
import org.clafer.ir.IrSetExpr;
import org.clafer.ir.IrSetExprVisitor;
import org.clafer.ir.IrSetIntersection;
import org.clafer.ir.IrSetMax;
import org.clafer.ir.IrSetMin;
import org.clafer.ir.IrSetSum;
import org.clafer.ir.IrSetTernary;
import org.clafer.ir.IrSetUnion;
import org.clafer.ir.IrSetVar;
import org.clafer.ir.IrSingleton;
import org.clafer.ir.IrSingletonFilter;
import org.clafer.ir.IrSortSets;
import org.clafer.ir.IrSortStrings;
import org.clafer.ir.IrSortStringsChannel;
import org.clafer.ir.IrStringCompare;
import org.clafer.ir.IrStringElement;
import org.clafer.ir.IrStringExpr;
import org.clafer.ir.IrStringExprVisitor;
import org.clafer.ir.IrStringVar;
import org.clafer.ir.IrSubarray;
import org.clafer.ir.IrSubsetEq;
import org.clafer.ir.IrSuffix;
import org.clafer.ir.IrTernary;
import org.clafer.ir.IrTransitiveClosure;
import org.clafer.ir.IrUnreachable;
import org.clafer.ir.IrUtil;
import org.clafer.ir.IrVar;
import org.clafer.ir.Irs;
import static org.clafer.ir.Irs.not;
import org.clafer.ir.analysis.CommonSubexpression;
import org.clafer.ir.analysis.DisjunctiveScheduling;
import org.chocosolver.solver.variables.Task;
import org.clafer.ir.analysis.DuplicateConstraints;
import org.clafer.ir.analysis.LinearEquationOptimizer;
import org.clafer.ir.analysis.Optimizer;
import org.clafer.ir.analysis.deduction.Coalesce;
import org.clafer.ir.analysis.deduction.FBBT;

/**
 * Compile from IR to Choco-solver.
 *
 * @author jimmy
 */
public class IrCompiler {

    private final Model model;
    private final boolean coalesceVariables;
    private int varNum = 0;

    private IrCompiler(Model model, boolean coalesceVariables) {
        this.model = Check.notNull(model);
        this.coalesceVariables = coalesceVariables;
    }

    public static IrSolutionMap compile(IrModule in, Model out) {
        return compile(in, out, true);
    }

    public static IrSolutionMap compile(IrModule in, Model out, boolean coalesceVariables) {
        return compileOptimized(Optimizer.optimize(in), out, coalesceVariables);
    }

    public static IrSolutionMap compileOptimized(IrModule optModule, Model out, boolean coalesceVariables) {
        IrCompiler compiler = new IrCompiler(out, coalesceVariables);
        return compiler.compileOptimized(optModule);
    }

    private IrSolutionMap compileOptimized(IrModule optModule) {
        var schedules = DisjunctiveScheduling.find(optModule);
        Coalesce coalesce = new Coalesce();
        if (coalesceVariables) {
            Pair<Coalesce, IrModule> coalescePair = new FBBT().propagateAndConstructiveDisjunction(optModule);
            coalesce = coalescePair.getFst();
            optModule = coalescePair.getSnd();

            optModule = DuplicateConstraints.removeDuplicates(optModule);
        }
        optModule = LinearEquationOptimizer.optimize(optModule);
        commonSubexpressions.addAll(CommonSubexpression.findCommonSubexpressions(optModule));
        commonSubexpressions.removeIf(expr -> expr instanceof IrIntExpr intExpr && !canMaterializeIntVar(intExpr));

        for (IrBoolExpr constraint : optModule.getConstraints()) {
            Constraint c = compileAsConstraint(constraint);
            if (ESat.TRUE.equals(c.isSatisfied())) {
                // Not posted, so that the solver does not report it as free.
                c.ignore();
                // TODO
//                assert constraint instanceof IrRegister;
            } else {
                post(c);
            }
        }

        for (var schedule : schedules) {
            Task[] tasks = new Task[schedule.size()];
            IntVar[] heights = new IntVar[tasks.length];
            for (int i = 0; i < tasks.length; i++) {
                var activity = schedule.get(i);
                tasks[i] = new Task(compile(coalesce.get(activity.start())), activity.duration());
                heights[i] = model.intVar(1);
            }
            model.cumulative(tasks, heights, model.intVar(1), false, false).post();
        }
        return new IrSolutionMap(coalesce, intVarMap, setVarMap);
    }

    private final Map<IrIntVar, IntVar> intVarMap = new HashMap<>();
    private final Map<IrSetVar, SetVar> setVarMap = new HashMap<>();
    private final Map<IrStringVar, CStringVar> stringVarMap = new HashMap<>();
    private final Map<TIntHashSet, SetVar> cachedSetConstants = new HashMap<>();
    private final Map<IntVar, IntVar> cachedMinus = new HashMap<>();
    private final Map<Pair<IntVar, Integer>, IntVar> cachedOffset = new HashMap<>();
    private final Map<Pair<IntVar, Integer>, IntVar> cachedScale = new HashMap<>();
    private final Set<IrExpr> commonSubexpressions = new HashSet<>();
    private final Map<IrIntExpr, IntVar> cachedCommonIntSubexpressions = new HashMap<>();
    private final Map<IrSetExpr, SetVar> cachedCommonSetSubexpressions = new HashMap<>();
    private final Map<IrStringExpr, CStringVar> cachedCommonStringSubexpressions = new HashMap<>();
    private final Map<IrIntArrayExpr, IntVar[]> cachedCommonIntArraySubexpressions = new HashMap<>();
    private final Map<IrSetArrayExpr, SetVar[]> cachedCommonSetArraySubexpressions = new HashMap<>();

    private void post(Constraint constraint) {
        model.post(constraint);
    }

    private BoolVar boolVar(String name, BoolDomain domain) {
        if (domain.isTrue()) {
            return model.boolVar(true);
        }
        if (domain.isFalse()) {
            return model.boolVar(false);
        }
        return model.boolVar(name);
    }

    private IntVar intVar(String name, Domain domain) {
        int lb = domain.getLowBound();
        int ub = domain.getHighBound();
        // Choco-solver rejects endpoints at MIN_VALUE / MAX_VALUE and wraps getDomainSize()
        // when ub - lb + 1 exceeds Integer.MAX_VALUE.
        if (lb <= Integer.MIN_VALUE || ub >= Integer.MAX_VALUE) {
            throw new IntegerRangeException("integer variable " + name, lb, ub);
        }
        if ((long) ub - (long) lb >= Integer.MAX_VALUE) {
            throw new IntegerRangeException("Choco-solver integer variable " + name + " has bounds ["
                    + lb + ", " + ub + "] whose span exceeds Choco-solver's representable integer range width. "
                    + "Use smaller integer bounds/constants or --backend z3.");
        }
        if (domain.isConstant()) {
            switch (lb) {
                case 0:
                    return model.boolVar(false);
                case 1:
                    return model.boolVar(true);
                default:
                    return model.intVar(lb);
            }
        }
        if (lb == 0 && ub == 1) {
            return model.boolVar(name);
        }
        if (domain.isBounded()) {
            // An enumerated domain of a large interval, e.g. the default range of
            // decimals, would take a bitset per variable.
            return model.intVar(name, lb, ub,
                    domain.sizeLong() > LargeDomain);
        }
        return model.intVar(name, domain.getValues());
    }

    /**
     * Intervals with more values are bounded domains in Choco-solver.
     */
    private static final int LargeDomain = 1 << 16;
    /**
     * Maximum envelope size for Choco-solver's enumerated SetVar representation.
     * Larger envelopes would exhaust heap memory or overflow Trove's hash table.
     */
    private static final int MaxSetEnvelope = 1 << 24;

    private static void checkSetEnvelope(String name, Domain env) {
        if (env.sizeLong() > MaxSetEnvelope) {
            throw new IntegerRangeException("Choco-solver set envelope " + name + " has " + env.sizeLong()
                    + " elements (bounds [" + env.getLowBound() + ", " + env.getHighBound()
                    + "]), exceeding Choco-solver's representable set size " + MaxSetEnvelope
                    + ". Use smaller integer bounds/constants or --backend z3.");
        }
    }

    private SetVar setVar(String name, Domain env, Domain ker) {
        checkSetEnvelope(name, env);
        if (env.sizeLong() == ker.sizeLong()) {
            int[] values = ker.getValues();
            TIntHashSet valueSet = new TIntHashSet(values);
            SetVar var = cachedSetConstants.get(valueSet);
            if (var == null) {
                var = model.setVar(values);
                cachedSetConstants.put(valueSet, var);
            }
            return var;
        }
        return model.setVar(name, ker.getValues(), env.getValues());
    }

    private SetVar setVar(String name, Domain env, Domain ker, Domain card) {
        checkSetEnvelope(name, env);
        if (card.getLowBound() == env.sizeLong()) {
            return model.setVar(env.getValues());
        }
        if (card.getHighBound() == ker.sizeLong()) {
            return model.setVar(ker.getValues());
        }
        SetVar set = setVar(name, env, ker);
        // TODO: not always needed
        set.setCard(model.intVar("|" + name + "|", card.getValues()));
        return set;
    }

    private CStringVar cstring(String name, Domain[] chars, Domain length) {
        IntVar[] $chars = new IntVar[chars.length];
        for (int i = 0; i < $chars.length; i++) {
            $chars[i] = intVar(name + "[" + i + "]", chars[i]);
        }
        IntVar $length = intVar("|" + name + "|", length);
        return new CStringVar($chars, $length);
    }

    private BoolVar numBoolVar(String name) {
        return boolVar(name + "#" + varNum++, BoolDomain.TrueFalseDomain);
    }

    private IntVar numIntVar(String name, Domain domain) {
        return intVar(name + "#" + varNum++, domain);
    }

    private SetVar numSetVar(String name, Domain env, Domain ker) {
        return setVar(name + "#" + varNum++, env, ker);
    }

    private SetVar numSetVar(String name, Domain env, Domain ker, Domain card) {
        return setVar(name + "#" + varNum++, env, ker, card);
    }

    private SetVar[] numSetVars(String name, Domain[] envs, Domain[] kers, Domain[] cards) {
        SetVar[] sets = new SetVar[envs.length];
        for (int i = 0; i < sets.length; i++) {
            sets[i] = setVar(name + "[" + i + "]#" + varNum++, envs[i], kers[i], cards[i]);
        }
        return sets;
    }

    private CStringVar numCstring(String name, Domain[] chars, Domain length) {
        return cstring(name + "#" + varNum++, chars, length);
    }

    private BoolVar getBoolVar(IrBoolVar var) {
        BoolVar boolVar = (BoolVar) intVarMap.get(var);
        if (boolVar == null) {
            boolVar = boolVar(var.getName(), var.getDomain());
            intVarMap.put(var, boolVar);
        }
        return boolVar;
    }

    private IntVar getIntVar(IrIntVar var) {
        IntVar intVar = intVarMap.get(var);
        if (intVar == null) {
            intVar = intVar(var.getName(), var.getDomain());
            intVarMap.put(var, intVar);
        }
        return intVar;
    }

    private SetVar getSetVar(IrSetVar var) {
        SetVar setVar = setVarMap.get(var);
        if (setVar == null) {
            if (var.isConstant()) {
                setVar = setVar(var.getName(), var.getKer(), var.getKer());
            } else {
                IntVar setCardVar = getIntVar(var.getCardVar());
                setVar = setVar(var.getName(), var.getEnv(), var.getKer());
                setVar.setCard(setCardVar);
            }
            setVarMap.put(var, setVar);
        }
        return setVar;
    }

    private BoolVar asBoolVar(Object obj) {
        if (obj instanceof Constraint) {
            return asBoolVar((Constraint) obj);
        }
        return (BoolVar) obj;
    }

    private BoolVar asBoolVar(Constraint op) {
        return op.reify();
    }

    private BoolVar compileAsBoolVar(IrBoolExpr expr) {
        return asBoolVar(expr.accept(boolExprCompiler, BoolVarNoReify));
    }

    private BoolVar[] compileAsBoolVars(IrBoolExpr[] exprs) {
        BoolVar[] vars = new BoolVar[exprs.length];
        for (int i = 0; i < vars.length; i++) {
            vars[i] = compileAsBoolVar(exprs[i]);
        }
        return vars;
    }

    private IntVar compileAsIntVar(IrBoolExpr expr) {
        return asBoolVar(expr.accept(boolExprCompiler, BoolVarNoReify));
    }

    private IntVar[] compileAsIntVars(IrBoolExpr[] exprs) {
        IntVar[] vars = new IntVar[exprs.length];
        for (int i = 0; i < vars.length; i++) {
            vars[i] = compileAsIntVar(exprs[i]);
        }
        return vars;
    }

    private Constraint asConstraint(Object obj) {
        if (obj instanceof BoolVar) {
            return asConstraint((BoolVar) obj);
        }
        return (Constraint) obj;
    }

    private Constraint asConstraint(BoolVar var) {
        return _arithm(var, "=", 1);
    }

    private Constraint compileAsConstraint(IrBoolExpr expr) {
        return asConstraint(expr.accept(boolExprCompiler, ConstraintNoReify));
    }

    private Constraint compileAsConstraint(IrBoolExpr expr, BoolVar reify) {
        BoolArg arg = new BoolArg(reify, Preference.Constraint);
        Object result = expr.accept(boolExprCompiler, arg);
        if (result instanceof Constraint) {
            Constraint constraint = (Constraint) result;
            if (arg.hasReify()) {
                // The compliation failed to reify, explicitly reify now.
                return _arithm(arg.useReify(), "=", constraint.reify());
            }
            return constraint;
        }
        BoolVar var = (BoolVar) result;
        if (arg.hasReify()) {
            return _arithm(arg.useReify(), "=", var);
        }
        return asConstraint(var);
    }

    private IntVar compileAsEqualVar(IrIntExpr expr, IntVar value) {
        Object result = commonSubexpressions.contains(expr)
                ? compile(expr)
                : expr.accept(intExprCompiler, value);
        if (result instanceof IntVar) {
            return _arithm((IntVar) result, "=", value).reify();
        }
        return ((Constraint) result).reify();
    }

    private Constraint compileAsEqual(IrIntExpr expr, IntVar value, BoolVar reify) {
        Object result = commonSubexpressions.contains(expr)
                ? compile(expr)
                : expr.accept(intExprCompiler, value);
        if (result instanceof IntVar) {
            // The compliation failed to reify, explicitly reify now.
            Constraint eq = _arithm(value, "=", (IntVar) result);
            return _arithm(reify, "=", eq.reify());
        }
        return _arithm(((Constraint) result).reify(), "=", reify);
    }

    private IntVar compileAsNotEqualVar(IrIntExpr expr, IntVar value) {
        Object result = commonSubexpressions.contains(expr)
                ? compile(expr)
                : expr.accept(intExprCompiler, value);
        if (result instanceof IntVar) {
            return _arithm((IntVar) result, "!=", value).reify();
        }
        return ((Constraint) result).reify().not();
    }

    private Constraint compileAsNotEqual(IrIntExpr expr, IntVar value, BoolVar reify) {
        Object result = commonSubexpressions.contains(expr)
                ? compile(expr)
                : expr.accept(intExprCompiler, value);
        if (result instanceof IntVar) {
            // The compliation failed to reify, explicitly reify now.
            Constraint notEq = _arithm(value, "!=", (IntVar) result);
            return _arithm(reify, "=", notEq.reify());
        }
        return _arithm(((Constraint) result).reify(), "!=", reify);
    }

    private Constraint compileAsConstraint(IrIntExpr expr, IntVar reify) {
        Object result = commonSubexpressions.contains(expr)
                ? compile(expr)
                : expr.accept(intExprCompiler, reify);
        if (result instanceof IntVar) {
            // The compliation failed to reify, explicitly reify now.
            return _arithm(reify, "=", (IntVar) result);
        }
        return (Constraint) result;
    }

    private Constraint compileAsConstraint(IrSetExpr expr, SetVar reify) {
        Object result = commonSubexpressions.contains(expr)
                ? compile(expr)
                : expr.accept(setExprCompiler, reify);
        if (result instanceof SetVar) {
            SetVar set = (SetVar) result;
            // The compliation failed to reify, explicitly reify now.
            return _equal(reify, set);
        }
        return (Constraint) result;
    }

    private Constraint compileAsConstraint(IrIntArrayExpr expr, IntVar[] reify) {
        Object result = commonSubexpressions.contains(expr)
                ? compile(expr)
                : expr.accept(intArrayExprCompiler, reify);
        if (result instanceof IntVar[]) {
            IntVar[] array = (IntVar[]) result;
            // The compliation failed to reify, explicitly reify now.
            return Constraints.equal(reify, array);
        }
        return (Constraint) result;
    }

    private Constraint compileArithm(IrIntExpr a, Rel op, long b) {
        if (!fitsStrictInt(b)) {
            return _scalarLong(new IntVar[]{compile(a)}, new long[]{1L}, op.getSyntax(), b);
        }
        return compileArithm(a, op, Irs.constant((int) b));
    }

    private Constraint compileArithm(IrIntExpr a, Rel op, IrIntExpr b) {
        if (a instanceof IrMinus) {
            IrMinus minus = (IrMinus) a;
            // -a ◁ b <=> a + b ▷ 0
            return compileArithm(minus.getExpr(), Arithm.ADD, b, op.reverse(), 0);
        }
        if (b instanceof IrMinus) {
            IrMinus minus = (IrMinus) b;
            // a ◁ -b <=> a + b ◁ 0
            return compileArithm(a, Arithm.ADD, minus.getExpr(), op, 0);
        }
        if (a instanceof IrNot) {
            IrNot not = (IrNot) a;
            // !a ◁ b <=> 1 - a ◁ b <=> a + b ▷ 1
            return compileArithm(not.getExpr(), Arithm.ADD, b, op.reverse(), 1);
        }
        if (b instanceof IrNot) {
            IrNot not = (IrNot) b;
            // a ◁ !b <=> a ◁ 1 - b <=> a + b ◁ 1
            return compileArithm(a, Arithm.ADD, not.getExpr(), op, 1);
        }
        // A strict comparison can shift a representable bound to MIN_VALUE.
        // Keep that bound as a long scalar rather than an invalid Choco-solver IntVar.
        if (b.isConstant() && !fitsStrictInt(b.getLowBound())) {
            return compileArithm(a, op, (long) b.getLowBound());
        }
        if (a.isConstant() && !fitsStrictInt(a.getLowBound())) {
            return compileArithm(b, op.reverse(), (long) a.getLowBound());
        }
        switch (op) {
            case EQ:
                if (a.hasExactIntDomain() && b.hasExactIntDomain()
                        && !a.getDomain().intersects(b.getDomain())) {
                    // Keep partial operands defined, but do not compile an expression
                    // into an impossible result variable (e.g. a tiny quotient into
                    // an extreme constant, which can overflow Choco-solver's division views).
                    return _arithm(compile(a), "=", compile(b));
                }
                if (b instanceof IrVar) {
                    return compileAsConstraint(a, compile(b));
                }
                return compileAsConstraint(b, compile(a));
            case NQ:
                if (a instanceof IrVar && b instanceof IrVar) {
                    return _arithm(compile(a), "!=", compile(b));
                }
                if (a instanceof IrBoolExpr && b instanceof IrBoolExpr) {
                    IrBoolExpr boolA = (IrBoolExpr) a;
                    IrBoolExpr boolB = (IrBoolExpr) b;
                    if (boolA instanceof IrCompare) {
                        return compileAsConstraint(boolA.negate(), compileAsIntVar(boolB));
                    }
                    if (boolB instanceof IrCompare) {
                        return compileAsConstraint(boolB.negate(), compileAsIntVar(boolA));
                    }
                    if (boolA instanceof IrBoolVar) {
                        return compileAsConstraint(boolB, compileAsIntVar(boolA.negate()));
                    }
                    return compileAsConstraint(boolA, compileAsIntVar(boolB.negate()));
                }
        }
        return _arithm(compile(a), op.getSyntax(), compile(b));
    }

    private Constraint compileArithm(IrIntExpr a, Rel op1, IrIntExpr b, Arithm op2, long c) {
        if (c == 0) {
            return compileArithm(a, op1, b);
        }
        if (a.isConstant()) {
            long constant = a.getLowBound();
            // a ◁ b + c <=> b ▷ a - c
            // a ◁ b - c <=> b ▷ a + c
            return compileArithm(b, op1.reverse(), op2.negate().compute(constant, c));
        }
        if (b.isConstant()) {
            long constant = b.getLowBound();
            return compileArithm(a, op1, op2.compute(constant, c));
        }
        if (a instanceof IrMinus) {
            IrMinus minus = (IrMinus) a;
            // -a ◁ b + c <=> a + b ▷ -c
            // -a ◁ b - c <=> a + b ▷ c
            return compileArithm(minus.getExpr(), Arithm.ADD, b, op1.reverse(),
                    Arithm.ADD.equals(op2) ? -c : c);
        }
        if (b instanceof IrMinus) {
            IrMinus minus = (IrMinus) b;
            // a ◁ -b + c <=> a + b ▷ c
            // a ◁ -b - c <=> a + b ▷ -c
            return compileArithm(a, Arithm.ADD, minus.getExpr(), op1.reverse(),
                    Arithm.ADD.equals(op2) ? c : -c);
        }
        if (a instanceof IrAdd) {
            IrAdd add = (IrAdd) a;
            IrIntExpr[] addends = add.getAddends();
            if (addends.length == 1) {
                // a + d ◁ b + c <=> a ◁ b + (c - d)
                // a + d ◁ b - c <=> a ◁ b - (c + d)
                return compileArithm(addends[0], op1, b, op2,
                        Arithm.ADD.equals(op2) ? c - add.getOffset() : c + add.getOffset());
            }
        }
        if (b instanceof IrAdd) {
            IrAdd add = (IrAdd) b;
            IrIntExpr[] addends = add.getAddends();
            if (addends.length == 1) {
                // a ◁ b + d + c <=> a ◁ b + (c + d)
                // a ◁ b + d - c <=> a ◁ b - (c - d)
                return compileArithm(a, op1, addends[0], op2,
                        Arithm.ADD.equals(op2) ? c + add.getOffset() : c - add.getOffset());
            }
        }
        if (a instanceof IrNot) {
            IrNot not = (IrNot) a;
            // !a ◁ b + c <=> 1 - a ◁ b + c <=> a + b ▷ 1 - c
            // !a ◁ b - c <=> 1 - a ◁ b - c <=> a + b ▷ 1 + c
            return compileArithm(not.getExpr(), Arithm.ADD, b, op1.reverse(),
                    Arithm.ADD.equals(op2) ? 1L - c : 1L + c);
        }
        if (b instanceof IrNot) {
            IrNot not = (IrNot) b;
            // a ◁ !b + c <=> a ◁ 1 - b + c <=> a + b ▷ 1 + c
            // a ◁ !b - c <=> a ◁ 1 - b - c <=> a + b ▷ 1 - c
            return compileArithm(a, Arithm.ADD, not.getExpr(), op1.reverse(),
                    Arithm.ADD.equals(op2) ? 1L + c : 1L - c);
        }
        if (!fitsStrictInt(c)) {
            long rhs = Arithm.ADD.equals(op2) ? c : -c;
            return _scalarLong(new IntVar[]{compile(a), compile(b)}, new long[]{1L, -1L}, op1.getSyntax(), rhs);
        }
        return _arithm(compile(a), op1.getSyntax(), compile(b), op2.getSyntax(), (int) c);
    }

    private Constraint compileArithm(IrIntExpr a, Arithm op1, IrIntExpr b, Rel op2, long c) {
        if (a.isConstant()) {
            long constant = a.getLowBound();
            // a + b ◁ c <=> b ◁ c - a
            // a - b ◁ c <=> b ▷ a - c
            return Arithm.ADD.equals(op1)
                    ? compileArithm(b, op2, c - constant)
                    : compileArithm(b, op2.reverse(), constant - c);
        }
        if (b.isConstant()) {
            // a + b ◁ c <=> a ◁ c - b
            // a - b ◁ c <=> a ◁ c + b
            long constant = b.getLowBound();
            return compileArithm(a, op2, op1.negate().compute(c, constant));
        }
        if (b instanceof IrMinus) {
            IrMinus minus = (IrMinus) b;
            // a + (-b) ◁ c <=> a - b ◁ c
            // a - (-b) ◁ c <=> a + b ◁ c
            return compileArithm(a, op1.negate(), minus.getExpr(), op2, c);
        }
        if (a instanceof IrAdd) {
            IrAdd add = (IrAdd) a;
            IrIntExpr[] addends = add.getAddends();
            if (addends.length == 1) {
                // a + d + b ◁ c <=> a + b ◁ (c - d)
                // a + d - b ◁ c <=> a - b ◁ (c - d)
                return compileArithm(addends[0], op1, b, op2, c - add.getOffset());
            }
        }
        if (b instanceof IrAdd) {
            IrAdd add = (IrAdd) b;
            IrIntExpr[] addends = add.getAddends();
            if (addends.length == 1) {
                // a + b + d ◁ c <=> a + b ◁ (c - d)
                // a - (b + d) ◁ c <=> a - b ◁ (c + d)
                return compileArithm(a, op1, addends[0], op2,
                        Arithm.ADD.equals(op1) ? c - add.getOffset() : c + add.getOffset());
            }
        }
        switch (op1) {
            case ADD:
                if (a instanceof IrNot) {
                    IrNot not = (IrNot) a;
                    // !a + b ◁ c <=> 1 - a + b ◁ c <=> b ◁ a + c - 1
                    return compileArithm(b, op2, not.getExpr(), Arithm.ADD, c - 1L);
                }
                if (b instanceof IrNot) {
                    IrNot not = (IrNot) b;
                    // a + !b ◁ c <=> a + 1 - b ◁ c <=> a ◁ b + c - 1
                    return compileArithm(a, op2, not.getExpr(), Arithm.ADD, c - 1L);
                }
                if (a instanceof IrMinus) {
                    IrMinus minus = (IrMinus) a;
                    // (-a) + b ◁ c <=> b - a ◁ c
                    return compileArithm(b, Arithm.MINUS, minus.getExpr(), op2, c);
                }
                break;
            case MINUS:
                if (a instanceof IrNot) {
                    IrNot not = (IrNot) a;
                    // !a - b ◁ c <=> 1 - a - b ◁ c <=> -a - b ◁ c - 1 <=> a + b ▷ 1 - c
                    return compileArithm(not.getExpr(), Arithm.ADD, b, op2.reverse(), 1L - c);
                }
                if (b instanceof IrNot) {
                    IrNot not = (IrNot) b;
                    // a - !b ◁ c <=> a - 1 + b ◁ c <=> a + b ◁ c + 1
                    return compileArithm(a, Arithm.ADD, not.getExpr(), op2, c + 1L);
                }
                if (a instanceof IrMinus) {
                    IrMinus minus = (IrMinus) a;
                    // (-a) - b ◁ c <=> a + b ▷ -c
                    return compileArithm(minus.getExpr(), Arithm.ADD, b, op2.reverse(), -c);
                }
                break;
        }
        if (!fitsStrictInt(c)) {
            long[] coeffs = new long[]{1L, Arithm.ADD.equals(op1) ? 1L : -1L};
            return _scalarLong(new IntVar[]{compile(a), compile(b)}, coeffs, op2.getSyntax(), c);
        }
        return _arithm(compile(a), op1.getSyntax(), compile(b), op2.getSyntax(), (int) c);
    }

    private Constraint compileArithm(IrIntExpr a, IrCompare.Op op, IrIntExpr b) {
        return compileArithm(a, Rel.from(op), b);
    }

    private Constraint compileArithm(IrIntExpr a, IrCompare.Op op1, IrIntExpr b, Arithm op2, long c) {
        return compileArithm(a, Rel.from(op1), b, op2, c);
    }

    private Constraint compileArithm(IrIntExpr a, Arithm op1, IrIntExpr b, IrCompare.Op op2, long c) {
        return compileArithm(a, op1, b, Rel.from(op2), c);
    }

    private Constraint compileArithm(long c, IrCompare.Op op1, IrIntExpr a, Arithm op2, IrIntExpr b) {
        return compileArithm(b, op2, a, Rel.from(op1).reverse(), c);
    }

    private Constraint compileArithm(long c, Arithm op1, IrIntExpr a, IrCompare.Op op2, IrIntExpr b) {
        return compileArithm(b, Rel.from(op2).reverse(), a, op1, c);
    }

    private Object compile(IrBoolExpr expr) {
        return expr.accept(boolExprCompiler, ConstraintNoReify);
    }

    private IntVar compile(IrIntExpr expr) {
        IntVar var = cachedCommonIntSubexpressions.get(expr);
        if (var == null) {
            var = (IntVar) expr.accept(intExprCompiler, null);
            if (commonSubexpressions.contains(expr)) {
                cachedCommonIntSubexpressions.put(expr, var);
            }
        }
        return var;
    }

    private IntVar[] compile(IrIntExpr[] exprs) {
        IntVar[] vars = new IntVar[exprs.length];
        for (int i = 0; i < vars.length; i++) {
            vars[i] = compile(exprs[i]);
        }
        return vars;
    }

    private SetVar compile(IrSetExpr expr) {
        SetVar set = cachedCommonSetSubexpressions.get(expr);
        if (set == null) {
            set = (SetVar) expr.accept(setExprCompiler, null);
            if (commonSubexpressions.contains(expr)) {
                cachedCommonSetSubexpressions.put(expr, set);
            }
        }
        return set;
    }

    private SetVar[] compile(IrSetExpr[] exprs) {
        SetVar[] vars = new SetVar[exprs.length];
        for (int i = 0; i < vars.length; i++) {
            vars[i] = compile(exprs[i]);
        }
        return vars;
    }

    private CStringVar compile(IrStringExpr expr) {
        CStringVar string = cachedCommonStringSubexpressions.get(expr);
        if (string == null) {
            string = (CStringVar) expr.accept(stringExprCompiler, null);
            if (commonSubexpressions.contains(expr)) {
                cachedCommonStringSubexpressions.put(expr, string);
            }
        }
        return string;
    }

    private CStringVar[] compile(IrStringExpr[] exprs) {
        CStringVar[] vars = new CStringVar[exprs.length];
        for (int i = 0; i < vars.length; i++) {
            vars[i] = compile(exprs[i]);
        }
        return vars;
    }

    private IntVar[] compile(IrIntArrayExpr expr) {
        IntVar[] ints = cachedCommonIntArraySubexpressions.get(expr);
        if (ints == null) {
            ints = (IntVar[]) expr.accept(intArrayExprCompiler, null);
            if (commonSubexpressions.contains(expr)) {
                cachedCommonIntArraySubexpressions.put(expr, ints);
            }
        }
        return ints;
    }

    private SetVar[] compile(IrSetArrayExpr expr) {
        SetVar[] sets = cachedCommonSetArraySubexpressions.get(expr);
        if (sets == null) {
            sets = (SetVar[]) expr.accept(setArrayExprCompiler, null);
            if (commonSubexpressions.contains(expr)) {
                cachedCommonSetArraySubexpressions.put(expr, sets);
            }
        }
        return sets;
    }

    private final IrBoolExprVisitor<BoolArg, Object> boolExprCompiler = new IrBoolExprVisitor<BoolArg, Object>() {
        @Override
        public Object visit(IrRegister ir, BoolArg a) {
            IrVar variable = ir.getVariable();
            if (variable instanceof IrBoolVar) {
                compile((IrBoolVar) variable);
            } else if (variable instanceof IrIntVar) {
                compile((IrIntVar) variable);
            } else if (variable instanceof IrSetVar) {
                compile((IrSetVar) variable);
            } else {
                compile((IrStringVar) variable);
            }
            return model.trueConstraint();
        }

        @Override
        public Object visit(IrBoolVar ir, BoolArg a) {
            return getBoolVar(ir);
        }

        @Override
        public Object visit(IrNot ir, BoolArg a) {
            Object expr = compile(ir.getExpr());
            if (expr instanceof Constraint) {
                return ((Constraint) expr).getOpposite();
            }
            BoolVar var = (BoolVar) expr;
            if (a.hasReify()) {
                return _arithm(a.useReify(), "!=", var);
            }
            return Preference.Constraint.equals(a.getPreference())
                    ? _arithm(var, "=", 0)
                    : var.not();
        }

        @Override
        public Object visit(IrAnd ir, BoolArg a) {
            IrBoolExpr[] operands = ir.getOperands();
            switch (operands.length) {
                case 1:
                    // delegate
                    return operands[0].accept(this, a);
                case 2:
                    return compileArithm(operands[0], Arithm.ADD, operands[1], Rel.EQ, 2);
                default:
                    return Constraints.and(compileAsBoolVars(ir.getOperands()));
            }
        }

        @Override
        public Object visit(IrLone ir, BoolArg a) {
            IrBoolExpr[] operands = ir.getOperands();
            switch (operands.length) {
                case 1:
                    return model.trueConstraint();
                case 2:
                    return compileArithm(operands[0], Arithm.ADD, operands[1], Rel.LE, 1);
                default:
                    return Constraints.lone(compileAsBoolVars(ir.getOperands()));
            }
        }

        @Override
        public Object visit(IrOne ir, BoolArg a) {
            IrBoolExpr[] operands = ir.getOperands();
            switch (operands.length) {
                case 1:
                    // delegate
                    return operands[0].accept(this, a);
                case 2:
                    return compileArithm(operands[0], Arithm.ADD, operands[1], Rel.EQ, 1);
                default:
                    return Constraints.one(compileAsBoolVars(ir.getOperands()));
            }
        }

        @Override
        public Object visit(IrOr ir, BoolArg a) {
            IrBoolExpr[] operands = ir.getOperands();
            switch (operands.length) {
                case 1:
                    // delegate
                    return operands[0].accept(this, a);
                case 2:
                    return operands[1].isNegative()
                            ? compileArithm(not(operands[1]), Rel.LE, operands[0])
                            : compileArithm(not(operands[0]), Rel.LE, operands[1]);
                default:
                    return Constraints.or(compileAsBoolVars(ir.getOperands()));
            }
        }

        @Override
        public Object visit(IrIfThenElse ir, BoolArg a) {
            BoolVar antecedent = compileAsBoolVar(ir.getAntecedent());
            BoolVar consequent = compileAsBoolVar(ir.getConsequent());
            BoolVar alternative = compileAsBoolVar(ir.getAlternative());
            return _ifThenElse(antecedent, consequent, alternative);
        }

        @Override
        public Object visit(IrIfOnlyIf ir, BoolArg a) {
            IrBoolExpr left = ir.getLeft();
            IrBoolExpr right = ir.getRight();
            if (left.isNegative()) {
                return compileArithm(ir.getLeft().negate(), Rel.NQ, ir.getRight());
            }
            if (right.isNegative()) {
                return compileArithm(ir.getLeft(), Rel.NQ, ir.getRight().negate());
            }
            return compileArithm(ir.getLeft(), Rel.EQ, ir.getRight());
        }

        @Override
        public Object visit(IrCompare ir, BoolArg a) {
            IrCompare.Op op = ir.getOp();
            IrIntExpr left = ir.getLeft();
            IrIntExpr right = ir.getRight();
            List<IrIntExpr> leftFactors = flattenMulFactors(left);
            if (leftFactors != null
                    && (!canMaterializeIntVar(left)
                        || ((IrCompare.Op.Equal.equals(op) || IrCompare.Op.NotEqual.equals(op))
                            && !commonSubexpressions.contains(left)))
                    && canMaterializeIntVar(right)) {
                return compileMulCompare(leftFactors, op, right, false, a);
            }
            List<IrIntExpr> rightFactors = flattenMulFactors(right);
            if (rightFactors != null
                    && (!canMaterializeIntVar(right)
                        || ((IrCompare.Op.Equal.equals(op) || IrCompare.Op.NotEqual.equals(op))
                            && !commonSubexpressions.contains(right)))
                    && canMaterializeIntVar(left)) {
                return compileMulCompare(rightFactors, op, left, true, a);
            }
            if ((hasScaledMul(left) || hasScaledMul(right)) && linearCompareCanOverflowInt32(left, right)) {
                return compileLinearCompare(left, op, right, a);
            }
            if (left instanceof IrAdd) {
                IrAdd add = (IrAdd) left;
                IrIntExpr[] addends = add.getAddends();
                if (addends.length == 1) {
                    long negOffset = -(long) add.getOffset();
                    if (!fitsStrictInt(negOffset)) {
                        return compileLinearCompare(left, op, right, a);
                    }
                    return compileArithm(addends[0], Arithm.MINUS, right, op, (int) negOffset);
                }
                if (addends.length == 2) {
                    if (right.isConstant()) {
                        long rhs = (long) right.getLowBound() - add.getOffset();
                        if (!fitsStrictInt(rhs)) {
                            return compileLinearCompare(left, op, right, a);
                        }
                        return compileArithm(addends[0], Arithm.ADD, addends[1], op, (int) rhs);
                    }
                }
                if (addends.length >= 2 && IrCompare.Op.LessThanEqual.equals(op)
                        && !commonSubexpressions.contains(left)) {
                    if (right.isConstant()) {
                        long rhs = (long) right.getLowBound() - add.getOffset();
                        Pair<int[], IrIntExpr[]> coeffs = getCoefficients(addends);
                        return _scalarLong(compile(coeffs.getSnd()), toLongArray(coeffs.getFst()), "<=", rhs);
                    } else if (add.getOffset() == 0 && !(right instanceof IrAdd)) {
                        Pair<int[], IrIntExpr[]> coeffs = getCoefficients(addends);
                        return _scalar(compile(coeffs.getSnd()), coeffs.getFst(), "<=", compile(right));
                    }
                }
            }
            if (right instanceof IrAdd) {
                IrAdd add = (IrAdd) right;
                IrIntExpr[] addends = add.getAddends();
                if (addends.length == 1) {
                    if (!fitsStrictInt(add.getOffset())) {
                        return compileLinearCompare(left, op, right, a);
                    }
                    return compileArithm(left, Arithm.MINUS, addends[0], op, add.getOffset());
                }
                if (addends.length == 2) {
                    if (left.isConstant()) {
                        long rhs = (long) left.getLowBound() - add.getOffset();
                        if (!fitsStrictInt(rhs)) {
                            return compileLinearCompare(left, op, right, a);
                        }
                        return compileArithm((int) rhs, op, addends[0], Arithm.ADD, addends[1]);
                    }
                }
                if (addends.length >= 2 && IrCompare.Op.LessThanEqual.equals(op)
                        && !commonSubexpressions.contains(right)) {
                    if (left.isConstant()) {
                        long rhs = (long) left.getLowBound() - add.getOffset();
                        Pair<int[], IrIntExpr[]> coeffs = getCoefficients(addends);
                        return _scalarLong(compile(coeffs.getSnd()), toLongArray(coeffs.getFst()), ">=", rhs);
                    } else if (add.getOffset() == 0 && !(left instanceof IrAdd)) {
                        Pair<int[], IrIntExpr[]> coeffs = getCoefficients(addends);
                        return _scalar(compile(coeffs.getSnd()), coeffs.getFst(), ">=", compile(left));
                    }
                }
            }
            if (IrCompare.Op.Equal.equals(op)) {
                if (a.hasReify()) {
                    BoolVar reify = a.useReify();
                    return right instanceof IrIntVar
                            ? compileAsEqual(left, compile(right), reify)
                            : compileAsEqual(right, compile(left), reify);
                }
                if (a.getPreference().equals(Preference.BoolVar)) {
                    return right instanceof IrIntVar
                            ? compileAsEqualVar(left, compile(right))
                            : compileAsEqualVar(right, compile(left));
                }
            } else if (IrCompare.Op.NotEqual.equals(op)) {
                if (a.hasReify()) {
                    BoolVar reify = a.useReify();
                    return right instanceof IrIntVar
                            ? compileAsNotEqual(left, compile(right), reify)
                            : compileAsNotEqual(right, compile(left), reify);
                }
                if (a.getPreference().equals(Preference.BoolVar)) {
                    return right instanceof IrIntVar
                            ? compileAsNotEqualVar(left, compile(right))
                            : compileAsNotEqualVar(right, compile(left));
                }
            }
            return compileArithm(left, op, right);
        }

        @Override
        public Object visit(IrArrayEquality ir, BoolArg a) {
            switch (ir.getOp()) {
                case Equal:
                    if (ir.getRight() instanceof IrIntArrayVar) {
                        return compileAsConstraint(ir.getLeft(), compile(ir.getRight()));
                    }
                    return compileAsConstraint(ir.getRight(), compile(ir.getLeft()));
                case NotEqual:
                    return compileAsConstraint(ir.getRight(), compile(ir.getLeft())).getOpposite();
                default:
                    throw new IllegalArgumentException("Unexpected operator.");
            }
        }

        @Override
        public Object visit(IrSetEquality ir, BoolArg a) {
            switch (ir.getOp()) {
                case Equal:
                    if (ir.getRight() instanceof IrSetVar) {
                        return compileAsConstraint(ir.getLeft(), compile(ir.getRight()));
                    }
                    return compileAsConstraint(ir.getRight(), compile(ir.getLeft()));
                case NotEqual:
                    return _not_equal(compile(ir.getLeft()), compile(ir.getRight()));
                default:
                    throw new IllegalArgumentException("Unexpected operator.");
            }
        }

        @Override
        public Object visit(IrStringCompare ir, BoolArg a) {
            CStringVar string1 = compile(ir.getLeft());
            CStringVar string2 = compile(ir.getRight());
            switch (ir.getOp()) {
                case Equal:
                    return Constraints.equal(
                            string1.getChars(), string1.getLength(),
                            string2.getChars(), string2.getLength());
                case NotEqual:
                    return Constraints.notEqual(
                            string1.getChars(), string1.getLength(),
                            string2.getChars(), string2.getLength());
                case LessThan:
                    return Constraints.lessThan(string1.getChars(), string2.getChars());
                case LessThanEqual:
                    return Constraints.lessThanEqual(string1.getChars(), string2.getChars());
                default:
                    throw new IllegalArgumentException("Unexpected operator.");
            }
        }

        @Override
        public Object visit(IrMember ir, BoolArg a) {
            return _member(compile(ir.getElement()), compile(ir.getSet()));
        }

        @Override
        public Object visit(IrNotMember ir, BoolArg a) {
            return _not_member(compile(ir.getElement()), compile(ir.getSet()));
        }

        @Override
        public Object visit(IrSubsetEq ir, BoolArg a) {
            return _subset_eq(compile(ir.getSubset()), compile(ir.getSuperset()));
        }

        @Override
        public Constraint visit(IrBoolChannel ir, BoolArg a) {
            BoolVar[] bools = compileAsBoolVars(ir.getBools());
            SetVar set = compile(ir.getSet());
            return model.setBoolsChanneling(bools, set);
        }

        @Override
        public Constraint visit(IrIntChannel ir, BoolArg a) {
            IntVar[] ints = compile(ir.getInts());
            SetVar[] sets = compile(ir.getSets());
            return Constraints.intChannel(sets, ints);
        }

        @Override
        public Constraint visit(IrBinPacking ir, BoolArg a) {
            IntVar[] itemBins = compile(ir.getItemBins());
            IntVar[] binLoads = compile(ir.getBinLoads());
            return model.binPacking(itemBins, ir.getItemSizes(), binLoads, 0);
        }

        @Override
        public Object visit(IrSortStrings ir, BoolArg a) {
            IntVar[][] strings = new IntVar[ir.getStrings().length][];
            for (int i = 0; i < strings.length; i++) {
                strings[i] = compile(ir.getStrings()[i]);
            }
            return ir.isStrict() ? _lex_chain_less(strings) : _lex_chain_less_eq(strings);
        }

        @Override
        public Object visit(IrSortSets ir, BoolArg a) {
            SetVar[] sets = compile(ir.getSets());
            IntVar[] bounds = compile(ir.getBounds());
            return Constraints.sortedSets(sets, mapCard(sets), bounds);
        }

        @Override
        public Object visit(IrSortStringsChannel ir, BoolArg a) {
            IntVar[][] strings = new IntVar[ir.getStrings().length][];
            for (int i = 0; i < strings.length; i++) {
                strings[i] = compile(ir.getStrings()[i]);
            }
            return _lex_chain_channel(strings, compile(ir.getInts()));
        }

        @Override
        public Constraint visit(IrAllDifferent ir, BoolArg a) {
            IrIntExpr[] operands = ir.getOperands();

            IntVar[] $operands = new IntVar[operands.length];
            for (int i = 0; i < $operands.length; i++) {
                $operands[i] = compile(operands[i]);
            }
            return _all_different($operands);
        }

        @Override
        public Constraint visit(IrSelectN ir, BoolArg a) {
            BoolVar[] bools = compileAsBoolVars(ir.getBools());
            IntVar n = compile(ir.getN());
            return Constraints.selectN(bools, n);
        }

        @Override
        public Object visit(IrAcyclic ir, BoolArg a) {
            IntVar[] edges = compile(ir.getEdges());
            return Constraints.acyclic(edges, ir.isAllowAbsent());
        }

        @Override
        public Object visit(IrConnected ir, BoolArg a) {
            SetVar[] relation = compile(ir.getRelation());
            SetVar nodes = compile(ir.getNodes());
            //TODO handle directed graph in the future
            return Constraints.connected(nodes, relation, ir.isDirected());
        }

        @Override
        public Object visit(IrUnreachable ir, BoolArg a) {
            IntVar[] edges = compile(ir.getEdges());
            return Constraints.unreachable(edges, ir.getFrom(), ir.getTo());
        }

        @Override
        public Object visit(IrPrefix ir, BoolArg a) {
            CStringVar prefix = compile(ir.getPrefix());
            CStringVar word = compile(ir.getWord());
            return Constraints.prefix(
                    prefix.getChars(), prefix.getLength(),
                    word.getChars(), word.getLength());
        }

        @Override
        public Object visit(IrSuffix ir, BoolArg a) {
            CStringVar suffix = compile(ir.getSuffix());
            CStringVar word = compile(ir.getWord());
            return Constraints.suffix(
                    suffix.getChars(), suffix.getLength(),
                    word.getChars(), word.getLength());
        }
    };
    private final IrIntExprVisitor<IntVar, Object> intExprCompiler = new IrIntExprVisitor<IntVar, Object>() {
        @Override
        public IntVar visit(IrIntVar ir, IntVar reify) {
            return getIntVar(ir);
        }

        @Override
        public IntVar visit(IrMinus ir, IntVar reify) {
            IntVar expr = compile(ir.getExpr());
            return _minus(expr);
        }

        @Override
        public Object visit(IrCard ir, IntVar reify) {
            SetVar set = compile(ir.getSet());
            return set.getCard();
        }

        @Override
        public Object visit(IrAdd ir, IntVar reify) {
            int offset = ir.getOffset();
            IrIntExpr[] addends = ir.getAddends();
            switch (addends.length) {
                case 0:
                    // This case should have already been optimized earlier.
                    if (!fitsStrictInt(offset)) {
                        throw new IntegerRangeException("integer constant", offset, offset);
                    }
                    return model.intVar(offset);
                case 1:
                    if (reify == null) {
                        return _offset(compile(addends[0]), offset);
                    }
                    return _arithm(reify, "-", compile(addends[0]), "=", offset);
                default:
                    Pair<int[], IrIntExpr[]> coeffs = getCoefficients(addends);
                    int[] coefficients = coeffs.getFst();
                    IntVar[] operands = compile(coeffs.getSnd());
                    if (reify == null) {
                        IntVar sum = numIntVar("Sum", ir.getDomain().offset(-(long) offset));
                        post(_scalar(sum, coefficients, operands));
                        return _offset(sum, offset);
                    }
                    if (offset != 0) {
                        if (!fitsStrictInt(offset)) {
                            IntVar[] vars = Arrays.copyOf(operands, operands.length + 1);
                            vars[operands.length] = reify;
                            long[] longCoeffs = Arrays.copyOf(toLongArray(coefficients), coefficients.length + 1);
                            longCoeffs[coefficients.length] = -1L;
                            return _scalarLong(vars, longCoeffs, "=", -(long) offset);
                        }
                        coefficients = Util.cons(1, coefficients);
                        operands = Util.cons(model.intVar(offset), operands);
                    }
                    return _scalar(reify, coefficients, operands);
            }
        }

        @Override
        public Object visit(IrMul ir, IntVar reify) {
            IrIntExpr multiplicand = ir.getMultiplicand();
            IrIntExpr multiplier = ir.getMultiplier();
            if (multiplicand.isConstant()) {
                int c = multiplicand.getLowBound();
                switch (c) {
                    case 0:
                        compile(multiplier);
                        return reify == null ? model.intVar(0) : _arithm(reify, "=", 0);
                    case 1:
                        return reify == null ? compile(multiplier) : compileAsConstraint(multiplier, reify);
                    default:
                        if (!ir.hasExactIntDomain()) {
                            Irs.requireExactIntDomain(ir, "integer scaling");
                        }
                        if (reify != null) {
                            return _scalarLong(new IntVar[]{compile(multiplier), reify}, new long[]{c, -1L}, "=", 0L);
                        }
                        return _scale(compile(multiplier), c);
                }
            }
            if (multiplier.isConstant()) {
                int c = multiplier.getLowBound();
                switch (c) {
                    case 0:
                        compile(multiplicand);
                        return reify == null ? model.intVar(0) : _arithm(reify, "=", 0);
                    case 1:
                        return reify == null ? compile(multiplicand) : compileAsConstraint(multiplicand, reify);
                    default:
                        if (!ir.hasExactIntDomain()) {
                            Irs.requireExactIntDomain(ir, "integer scaling");
                        }
                        if (reify != null) {
                            return _scalarLong(new IntVar[]{compile(multiplicand), reify}, new long[]{c, -1L}, "=", 0L);
                        }
                        return _scale(compile(multiplicand), c);
                }
            }
            if (reify != null) {
                List<IrIntExpr> factors = flattenMulFactors(ir);
                if (factors != null) {
                    if (factors.size() == 2) {
                        return _times(compile(factors.get(0)), compile(factors.get(1)), reify);
                    }
                    return Constraints.productLong(compile(factors.toArray(new IrIntExpr[0])), reify);
                }
                return _times(compile(multiplicand), compile(multiplier), reify);
            }
            if (!ir.hasExactIntDomain()) {
                Irs.requireExactIntDomain(ir, "integer multiplication");
            }
            IntVar product = numIntVar("Mul", ir.getDomain());
            post(_times(compile(multiplicand), compile(multiplier), product));
            return product;
        }

        @Override
        public Object visit(IrDiv ir, IntVar reify) {
            IrIntExpr dividend = ir.getDividend();
            IrIntExpr divisor = ir.getDivisor();
            if (reify == null) {
                IntVar quotient = numIntVar("Div", ir.getDomain());
                post(_div(compile(dividend), compile(divisor), quotient));
                return quotient;
            }
            return _div(compile(dividend), compile(divisor), reify);
        }

        @Override
        public Object visit(IrDecimalArithm ir, IntVar reify) {
            IntVar left = compile(ir.getLeft());
            IntVar right = compile(ir.getRight());
            IntVar result = reify == null ? numIntVar("Decimal" + ir.getOp(), ir.getDomain()) : reify;
            Constraint constraint = ir.getOp() == IrDecimalArithm.Op.Mul
                    ? Constraints.decimalMul(left, right, result, ir.getOne())
                    : Constraints.decimalDiv(left, right, result, ir.getOne());
            if (reify == null) {
                post(constraint);
                return result;
            }
            return constraint;
        }

        @Override
        public Object visit(IrMod ir, IntVar reify) {
            IrIntExpr dividend = ir.getDividend();
            IrIntExpr divisor = ir.getDivisor();
            if (reify == null) {
                IntVar remainder = numIntVar("Mod", ir.getDomain());
                post(_mod(compile(dividend), compile(divisor), remainder));
                return remainder;
            }
            return _mod(compile(dividend), compile(divisor), reify);
        }

        @Override
        public Object visit(IrElement ir, IntVar reify) {
            if (reify == null) {
                IntVar element = numIntVar("Element", ir.getDomain());
                post(_element(compile(ir.getIndex()), compile(ir.getArray()), element));
                return element;
            }
            return _element(compile(ir.getIndex()), compile(ir.getArray()), reify);
        }

        @Override
        public Object visit(IrCount ir, IntVar reify) {
            IntVar[] array = compile(ir.getArray());
            if (reify == null) {
                IntVar count = numIntVar("Count", ir.getDomain());
                post(model.count(ir.getValue(), array, count));
                return count;
            }
            return model.count(ir.getValue(), array, reify);
        }

        @Override
        public Object visit(IrSetMax ir, IntVar reify) {
            SetVar set = compile(ir.getSet());
            if (reify == null) {
                IntVar max = numIntVar("SetMax", ir.getDomain());
                post(Constraints.max(set, set.getCard(), max, ir.getDefaultValue()));
                return max;
            }
            return Constraints.max(set, set.getCard(), reify, ir.getDefaultValue());
        }

        @Override
        public Object visit(IrSetMin ir, IntVar reify) {
            SetVar set = compile(ir.getSet());
            if (reify == null) {
                IntVar min = numIntVar("SetMin", ir.getDomain());
                post(Constraints.min(set, set.getCard(), min, ir.getDefaultValue()));
                return min;
            }
            return Constraints.min(set, set.getCard(), reify, ir.getDefaultValue());
        }

        @Override
        public Object visit(IrSetSum ir, IntVar reify) {
            if (ir.getSet() instanceof IrArrayToSet ats
                    && ats.getEnv().sizeLong() > LargeDomain
                    && (!ats.hasGlobalCardinality() || ats.getGlobalCardinality() >= ats.getArray().length)) {
                // Lower wide-domain set sums directly over the array elements rather than
                // materializing an enumerated SetVar over millions of integers.
                IntVar[] array = compile(ats.getArray());
                IntVar[] terms = new IntVar[array.length];
                terms[0] = array[0];
                for (int i = 1; i < array.length; i++) {
                    BoolVar[] distinct = new BoolVar[i];
                    for (int j = 0; j < i; j++) {
                        distinct[j] = _arithm(array[i], "!=", array[j]).reify();
                    }
                    BoolVar isFirst = i == 1 ? distinct[0] : Constraints.and(distinct).reify();
                    Domain elemDomain = ats.getArray()[i].getDomain();
                    Domain termDomain = Domain.boundDomain(
                            Math.min(0, elemDomain.getLowBound()),
                            Math.max(0, elemDomain.getHighBound()));
                    IntVar term = numIntVar("SetSumTerm", termDomain);
                    post(_times(isFirst, array[i], term));
                    terms[i] = term;
                }
                if (reify == null) {
                    IntVar sum = numIntVar("SetSum", ir.getDomain());
                    post(_sum(terms, "=", sum));
                    return sum;
                }
                return _sum(terms, "=", reify);
            }
            SetVar set = compile(ir.getSet());
            if (reify == null) {
                IntVar sum = numIntVar("SetSum", ir.getDomain());
                post(Constraints.setSum(set, set.getCard(), sum));
                return sum;
            }
            return Constraints.setSum(set, set.getCard(), reify);
        }

        @Override
        public Object visit(IrTernary ir, IntVar reify) {
            BoolVar antecedent = compileAsBoolVar(ir.getAntecedent());
            IntVar consequent = compile(ir.getConsequent());
            IntVar alternative = compile(ir.getAlternative());
            if (reify == null) {
                IntVar ternary = numIntVar("Ternary", ir.getDomain());
                post(Constraints.ternary(antecedent, ternary, consequent, alternative));
                return ternary;
            }
            return Constraints.ternary(antecedent, reify, consequent, alternative);
        }

        @Override
        public Object visit(IrLength ir, IntVar a) {
            CStringVar string = compile(ir.getString());
            return string.getLength();
        }

        private Object compileBool(IrBoolExpr expr, IntVar a) {
            if (a instanceof BoolVar) {
                return compileAsConstraint(expr, (BoolVar) a);
            }
            IntVar var = compileAsIntVar(expr);
            return a == null ? var : _arithm(var, "=", a);
        }

        @Override
        public Object visit(IrRegister ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrBoolVar ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrNot ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrAnd ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrLone ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrOne ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrOr ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrIfThenElse ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrIfOnlyIf ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrCompare ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrArrayEquality ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrSetEquality ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrStringCompare ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrMember ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrNotMember ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrSubsetEq ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrBoolChannel ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrIntChannel ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrBinPacking ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrSortStrings ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrSortSets ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrSortStringsChannel ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrAllDifferent ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrSelectN ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrAcyclic ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrConnected ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrUnreachable ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrPrefix ir, IntVar a) {
            return compileBool(ir, a);
        }

        @Override
        public Object visit(IrSuffix ir, IntVar a) {
            return compileBool(ir, a);
        }
    };
    private final IrSetExprVisitor<SetVar, Object> setExprCompiler = new IrSetExprVisitor<SetVar, Object>() {
        @Override
        public Object visit(IrSetVar ir, SetVar reify) {
            return getSetVar(ir);
        }

        @Override
        public Object visit(IrSingleton ir, SetVar reify) {
            IntVar value = compile(ir.getValue());
            if (reify == null) {
                SetVar singleton = numSetVar("Singleton", ir.getEnv(), ir.getKer(), ir.getCard());
                post(Constraints.singleton(value, singleton, singleton.getCard()));
                return singleton;
            }
            return Constraints.singleton(value, reify, reify.getCard());
        }

        @Override
        public Object visit(IrSingletonFilter ir, SetVar reify) {
            IntVar value = compile(ir.getValue());
            int filter = ir.getFilter();
            if (reify == null) {
                SetVar singleton = numSetVar("SingletonFilter", ir.getEnv(), ir.getKer(), ir.getCard());
                post(Constraints.singletonFilter(value, singleton, singleton.getCard(), filter));
                return singleton;
            }
            return Constraints.singletonFilter(value, reify, reify.getCard(), filter);
        }

        @Override
        public Object visit(IrArrayToSet ir, SetVar reify) {
            IntVar[] array = compile(ir.getArray());
            if (reify == null) {
                SetVar set = numSetVar("ArrayToSet", ir.getEnv(), ir.getKer(), ir.getCard());
                post(Constraints.arrayToSet(array, set, set.getCard(), ir.getGlobalCardinality()));
                return set;
            }
            return Constraints.arrayToSet(array, reify, reify.getCard(), ir.getGlobalCardinality());
        }

        @Override
        public Object visit(IrSetElement ir, SetVar reify) {
            SetVar[] array = compile(ir.getArray());
            IntVar index = compile(ir.getIndex());
            if (reify == null) {
                SetVar set = numSetVar("Element", ir.getEnv(), ir.getKer(), ir.getCard());
                post(Constraints.element(index, array, mapCard(array), set, set.getCard()));
                return set;
            }
            return Constraints.element(index, array, mapCard(array), reify, reify.getCard());
        }

        @Override
        public Object visit(IrJoinRelation ir, SetVar reify) {
            SetVar take = compile(ir.getTake());
            SetVar[] children = compile(ir.getChildren());
            if (reify == null) {
                SetVar joinRelation = numSetVar("JoinRelation", ir.getEnv(), ir.getKer(), ir.getCard());
                if (ir.isInjective()) {
                    post(Constraints.joinInjectiveRelation(take, take.getCard(),
                            children, mapCard(children), joinRelation, joinRelation.getCard()));
                    return joinRelation;
                } else {
                    post(Constraints.joinRelation(take, children, joinRelation));
                    return joinRelation;
                }
            }
            if (ir.isInjective()) {
                return Constraints.joinInjectiveRelation(take, take.getCard(),
                        children, mapCard(children), reify, reify.getCard());
            }
            return Constraints.joinRelation(take, children, reify);
        }

        @Override
        public Object visit(IrJoinFunction ir, SetVar reify) {
            SetVar take = compile(ir.getTake());
            IntVar[] refs = compile(ir.getRefs());
            if (reify == null) {
                SetVar joinFunction = numSetVar("JoinFunction", ir.getEnv(), ir.getKer(), ir.getCard());
                post(Constraints.joinFunction(take, take.getCard(), refs, joinFunction, joinFunction.getCard(), ir.getGlobalCardinality()));
                return joinFunction;
            }
            return Constraints.joinFunction(take, take.getCard(), refs, reify, reify.getCard(), ir.getGlobalCardinality());
        }

        @Override
        public Object visit(IrSetDifference ir, SetVar reify) {
            SetVar minuend = compile(ir.getMinuend());
            SetVar subtrahend = compile(ir.getSubtrahend());
            if (reify == null) {
                SetVar difference = numSetVar("Difference", ir.getEnv(), ir.getKer(), ir.getCard());
                post(_difference(minuend, subtrahend, difference));
                return difference;
            }
            return _difference(minuend, subtrahend, reify);
        }

        @Override
        public Object visit(IrSetIntersection ir, SetVar reify) {
            SetVar[] operands = compile(ir.getOperands());
            if (reify == null) {
                SetVar intersection = numSetVar("Intersection", ir.getEnv(), ir.getKer(), ir.getCard());
                post(_intersection(operands, intersection));
                return intersection;
            }
            return _intersection(operands, reify);
        }

        @Override
        public Object visit(IrSetUnion ir, SetVar reify) {
            SetVar[] operands = compile(ir.getOperands());
            if (reify == null) {
                SetVar union = numSetVar("Union", ir.getEnv(), ir.getKer(), ir.getCard());
                post(_union(operands, union, ir.isDisjoint()));
                return union;
            }
            return _union(operands, reify, ir.isDisjoint());
        }

        @Override
        public Object visit(IrOffset ir, SetVar reify) {
            SetVar set = compile(ir.getSet());
            if (reify == null) {
                SetVar offset = numSetVar("Offset", ir.getEnv(), ir.getKer());
                offset.setCard(set.getCard());
                post(_offset(set, offset, ir.getOffset()));
                return offset;
            }
            return _offset(set, reify, ir.getOffset());
        }

        @Override
        public Object visit(IrMask ir, SetVar reify) {
            SetVar set = compile(ir.getSet());
            if (reify == null) {
                SetVar mask = numSetVar("Mask", ir.getEnv(), ir.getKer(), ir.getCard());
                post(_mask(set, mask, ir.getFrom(), ir.getTo()));
                return mask;
            }
            return _mask(set, reify, ir.getFrom(), ir.getTo());
        }

        @Override
        public Object visit(IrSetTernary ir, SetVar reify) {
            BoolVar antecedent = compileAsBoolVar(ir.getAntecedent());
            SetVar consequent = compile(ir.getConsequent());
            SetVar alternative = compile(ir.getAlternative());
            if (reify == null) {
                SetVar ternary = numSetVar("Ternary", ir.getEnv(), ir.getKer(), ir.getCard());
                post(Constraints.ternary(antecedent, ternary, consequent, alternative));
                return ternary;
            }
            return Constraints.ternary(antecedent, reify, consequent, alternative);
        }

        @Override
        public Object visit(IrContainsSetTernary ir, SetVar reify) {
            SetVar antecedent = compile(ir.getAntecedent());
            SetVar consequent = compile(ir.getConsequent());
            if (reify == null) {
                SetVar ternary = numSetVar("ContainsTernary", ir.getEnv(), ir.getKer(), ir.getCard());
                post(Constraints.containsImpliesEqualTest(antecedent, ir.getX(), ternary, ternary.getCard(), consequent, consequent.getCard()));
                return ternary;
            }
            return Constraints.containsImpliesEqualTest(antecedent, ir.getX(), reify, reify.getCard(), consequent, consequent.getCard());
        }
    };

    private final IrStringExprVisitor<CStringVar, Object> stringExprCompiler = new IrStringExprVisitor<CStringVar, Object>() {

        @Override
        public Object visit(IrStringVar ir, CStringVar reify) {
            CStringVar string = stringVarMap.get(ir);
            if (string == null) {
                IntVar length = compile(ir.getLengthVar());
                IntVar[] chars = compile(ir.getCharVars());
                string = new CStringVar(chars, length);
                stringVarMap.put(ir, string);
            }
            return string;
        }

        @Override
        public Object visit(IrConcat ir, CStringVar reify) {
            CStringVar left = compile(ir.getLeft());
            CStringVar right = compile(ir.getRight());
            if (reify == null) {
                CStringVar concat = numCstring("Concat", ir.getChars(), ir.getLength());
                post(Constraints.concat(
                        left.getChars(), left.getLength(),
                        right.getChars(), right.getLength(),
                        concat.getChars(), concat.getLength()));
                return concat;
            }
            return Constraints.concat(
                    left.getChars(), left.getLength(),
                    right.getChars(), right.getLength(),
                    reify.getChars(), reify.getLength());
        }

        @Override
        public Object visit(IrStringElement ir, CStringVar reify) {
            IntVar index = compile(ir.getIndex());
            CStringVar[] array = compile(ir.getArray());
            if (reify == null) {
                CStringVar element = numCstring("ElementString", ir.getChars(), ir.getLength());
                post(Constraints.element(index,
                        mapChars(array), mapLength(array),
                        element.getChars(), element.getLength()));
                return element;
            }
            return Constraints.element(index,
                    mapChars(array), mapLength(array),
                    reify.getChars(), reify.getLength());
        }
    };

    private final IrIntArrayExprVisitor<IntVar[], Object> intArrayExprCompiler = new IrIntArrayExprVisitor<IntVar[], Object>() {

        @Override
        public Object visit(IrIntArrayVar ir, IntVar[] a) {
            return compile(ir.getArray());
        }

        @Override
        public Object visit(IrSubarray ir, IntVar[] reify) {
            IntVar[] array = compile(ir.getArray());
            IntVar index = compile(ir.getIndex());
            IntVar sublength = compile(ir.getSublength());
            if (reify == null) {
                // Note that posting the substring constraint will constrain index and sublength.
                throw new UnsupportedOperationException();
            }
            return Constraints.subarray(reify, sublength, index, array);
        }
    };

    private final IrSetArrayExprVisitor<SetVar[], Object> setArrayExprCompiler = new IrSetArrayExprVisitor<SetVar[], Object>() {

        @Override
        public Object visit(IrSetArrayVar ir, SetVar[] reify) {
            return compile(ir.getArray());
        }

        @Override
        public Object visit(IrInverse ir, SetVar[] reify) {
            SetVar[] relation = compile(ir.getRelation());
            if (reify == null) {
                SetVar[] inverse = numSetVars("Inverse", ir.getEnvs(), ir.getKers(), ir.getCards());
                post(model.inverseSet(relation, inverse, 0, 0));
                return inverse;
            }
            return model.inverseSet(relation, reify, 0, 0);
        }

        @Override
        public Object visit(IrTransitiveClosure ir, SetVar[] reify) {
            SetVar[] relation = compile(ir.getRelation());
            if (reify == null) {
                SetVar[] closure = numSetVars("TransitiveClosure", ir.getEnvs(), ir.getKers(), ir.getCards());
                post(Constraints.transitiveClosure(relation, closure, ir.isReflexive()));
                return closure;
            }
            return Constraints.transitiveClosure(relation, reify, ir.isReflexive());
        }
    };

    private Constraint _implies(BoolVar antecedent, Constraint consequent) {
        return _implies(antecedent, consequent.reify());
    }

    private static Constraint _ifThenElse(BoolVar antecedent, BoolVar consequent, BoolVar alternative) {
        return Constraints.ifThenElse(antecedent, consequent, alternative);
    }

    private static Constraint _ifThenElse(BoolVar antecedent, Constraint consequent, Constraint alternative) {
        return _ifThenElse(antecedent, consequent.reify(), alternative.reify());
    }

    private Pair<Integer, IrIntExpr> getCoefficient(IrIntExpr e) {
        if (e instanceof IrMinus) {
            return new Pair<>(-1, ((IrMinus) e).getExpr());
        } else if (e instanceof IrMul) {
            IrMul mul = (IrMul) e;
            if (mul.getMultiplicand().isConstant()) {
                return new Pair<>(mul.getMultiplicand().getLowBound(), mul.getMultiplier());
            }
            if (mul.getMultiplier().isConstant()) {
                return new Pair<>(mul.getMultiplier().getLowBound(), mul.getMultiplicand());
            }
        }
        return new Pair<>(1, e);
    }

    private Pair<int[], IrIntExpr[]> getCoefficients(IrIntExpr[] es) {
        int[] coefficients = new int[es.length];
        IrIntExpr[] exprs = new IrIntExpr[es.length];
        for (int i = 0; i < es.length; i++) {
            Pair<Integer, IrIntExpr> coef = getCoefficient(es[i]);
            coefficients[i] = coef.getFst();
            exprs[i] = coef.getSnd();
        }
        return new Pair<>(coefficients, exprs);
    }

    private static boolean fitsStrictInt(long value) {
        return value > Integer.MIN_VALUE && value < Integer.MAX_VALUE;
    }

    private static List<IrIntExpr> flattenMulFactors(IrIntExpr expr) {
        if (!(expr instanceof IrMul)) {
            return null;
        }
        List<IrIntExpr> factors = new ArrayList<>();
        int[] nonConstCount = new int[]{0};
        if (!collectMulFactors(expr, factors, nonConstCount) || nonConstCount[0] < 2) {
            return null;
        }
        return factors;
    }

    private static boolean collectMulFactors(IrIntExpr expr, List<IrIntExpr> out, int[] nonConstCount) {
        if (expr instanceof IrMul mul) {
            return collectMulFactors(mul.getMultiplicand(), out, nonConstCount)
                    && collectMulFactors(mul.getMultiplier(), out, nonConstCount);
        }
        if (!canMaterializeIntVar(expr)) {
            return false;
        }
        if (!expr.isConstant()) {
            nonConstCount[0]++;
        }
        out.add(expr);
        return true;
    }

    private static boolean canMaterializeIntVar(IrIntExpr expr) {
        return Irs.hasRepresentableIntSpan(expr);
    }

    private Object compileMulCompare(List<IrIntExpr> factors, IrCompare.Op op, IrIntExpr other, boolean mulOnRight, BoolArg a) {
        IntVar rhs = compile(other);
        Constraint eqConstraint;
        Constraint constraint;
        if (factors.size() == 2) {
            IntVar m1 = compile(factors.get(0));
            IntVar m2 = compile(factors.get(1));
            if (IrCompare.Op.NotEqual.equals(op)) {
                eqConstraint = _times(m1, m2, rhs);
                if (a.hasReify()) {
                    return _arithm(a.useReify(), "!=", eqConstraint.reify());
                }
                if (Preference.BoolVar.equals(a.getPreference())) {
                    return eqConstraint.reify().not();
                }
                return eqConstraint.getOpposite();
            }
            constraint = switch (op) {
                case Equal -> _times(m1, m2, rhs);
                case LessThanEqual -> _mulCompare(m1, m2, mulOnRight
                        ? PropMulCompareLong.Op.GE : PropMulCompareLong.Op.LE, rhs);
                default -> throw new IllegalArgumentException("Unexpected op: " + op);
            };
        } else {
            IntVar[] vars = compile(factors.toArray(new IrIntExpr[0]));
            if (IrCompare.Op.NotEqual.equals(op)) {
                eqConstraint = Constraints.productLong(vars, rhs);
                if (a.hasReify()) {
                    return _arithm(a.useReify(), "!=", eqConstraint.reify());
                }
                if (Preference.BoolVar.equals(a.getPreference())) {
                    return eqConstraint.reify().not();
                }
                return eqConstraint.getOpposite();
            }
            constraint = switch (op) {
                case Equal -> Constraints.productLong(vars, rhs);
                case LessThanEqual -> Constraints.productCompareLong(vars, mulOnRight
                        ? PropMulCompareLong.Op.GE : PropMulCompareLong.Op.LE, rhs);
                default -> throw new IllegalArgumentException("Unexpected op: " + op);
            };
        }
        if (a.hasReify()) {
            return _arithm(a.useReify(), "=", constraint.reify());
        }
        if (Preference.BoolVar.equals(a.getPreference())) {
            return constraint.reify();
        }
        return constraint;
    }

    private static long[] toLongArray(int[] values) {
        long[] result = new long[values.length];
        for (int i = 0; i < values.length; i++) {
            result[i] = values[i];
        }
        return result;
    }

    private static boolean hasScaledMul(IrIntExpr expr) {
        if (expr instanceof IrMul mul) {
            return mul.getMultiplicand().isConstant() || mul.getMultiplier().isConstant();
        }
        if (expr instanceof IrMinus minus) {
            return hasScaledMul(minus.getExpr());
        }
        if (expr instanceof IrAdd add) {
            for (IrIntExpr addend : add.getAddends()) {
                if (hasScaledMul(addend)) {
                    return true;
                }
            }
        }
        return false;
    }

    private static boolean scaledSubexprCanOverflowInt32(IrIntExpr expr) {
        if (expr instanceof IrMul mul) {
            if (mul.getMultiplicand().isConstant()) {
                return scaleCanOverflowInt32(mul.getMultiplier(), mul.getMultiplicand().getLowBound());
            }
            if (mul.getMultiplier().isConstant()) {
                return scaleCanOverflowInt32(mul.getMultiplicand(), mul.getMultiplier().getLowBound());
            }
        }
        if (expr instanceof IrMinus minus) {
            return scaledSubexprCanOverflowInt32(minus.getExpr());
        }
        if (expr instanceof IrAdd add) {
            for (IrIntExpr addend : add.getAddends()) {
                if (scaledSubexprCanOverflowInt32(addend)) {
                    return true;
                }
            }
        }
        return false;
    }

    private static boolean scaleCanOverflowInt32(IrIntExpr var, int scale) {
        if (scale == Integer.MIN_VALUE) {
            return true;
        }
        long a = (long) var.getLowBound() * scale;
        long b = (long) var.getHighBound() * scale;
        long low = Math.min(a, b);
        long high = Math.max(a, b);
        return !fitsStrictInt(low) || !fitsStrictInt(high) || !fitsStrictInt(high - low);
    }

    private static boolean linearCompareCanOverflowInt32(IrIntExpr left, IrIntExpr right) {
        if (scaledSubexprCanOverflowInt32(left) || scaledSubexprCanOverflowInt32(right)) {
            return true;
        }
        Map<IrIntExpr, Long> terms = new LinkedHashMap<>();
        long[] rhs = new long[]{0L};
        try {
            collectLinearTerms(left, 1L, terms, rhs);
            collectLinearTerms(right, -1L, terms, rhs);
        } catch (IntegerRangeException e) {
            return true;
        }
        if (!fitsStrictInt(rhs[0])) {
            return true;
        }
        long absSum = Math.abs(rhs[0]);
        for (Map.Entry<IrIntExpr, Long> entry : terms.entrySet()) {
            long c = entry.getValue();
            if (!fitsStrictInt(c)) {
                return true;
            }
            IrIntExpr term = entry.getKey();
            if (!term.hasExactIntDomain()) {
                return true;
            }
            long maxAbs = Math.max(Math.abs((long) term.getLowBound()), Math.abs((long) term.getHighBound()));
            try {
                long contrib = Math.multiplyExact(Math.abs(c), maxAbs);
                if (!fitsStrictInt(contrib) || !fitsStrictInt(Math.multiplyExact(2L, contrib))) {
                    return true;
                }
                absSum = Math.addExact(absSum, contrib);
                if (!fitsStrictInt(absSum)) {
                    return true;
                }
            } catch (ArithmeticException e) {
                return true;
            }
        }
        return false;
    }

    private static void collectLinearTerms(IrIntExpr expr, long coeff, Map<IrIntExpr, Long> terms, long[] rhs) {
        if (coeff == 0) {
            return;
        }
        if (expr.isConstant()) {
            try {
                rhs[0] = Math.subtractExact(rhs[0], Math.multiplyExact(coeff, (long) expr.getLowBound()));
            } catch (ArithmeticException e) {
                throw new IntegerRangeException("linear comparison", Long.MIN_VALUE, Long.MAX_VALUE);
            }
            return;
        }
        if (expr instanceof IrMinus minus) {
            try {
                collectLinearTerms(minus.getExpr(), Math.negateExact(coeff), terms, rhs);
            } catch (ArithmeticException e) {
                throw new IntegerRangeException("linear comparison", Long.MIN_VALUE, Long.MAX_VALUE);
            }
            return;
        }
        if (expr instanceof IrMul mul) {
            if (mul.getMultiplicand().isConstant()) {
                long factor = mul.getMultiplicand().getLowBound();
                if (factor != 0 || IrUtil.isAlwaysDefined(mul.getMultiplier())) {
                    try {
                        collectLinearTerms(mul.getMultiplier(), Math.multiplyExact(coeff, factor), terms, rhs);
                    } catch (ArithmeticException e) {
                        throw new IntegerRangeException("linear comparison", Long.MIN_VALUE, Long.MAX_VALUE);
                    }
                    return;
                }
            }
            if (mul.getMultiplier().isConstant()) {
                long factor = mul.getMultiplier().getLowBound();
                if (factor != 0 || IrUtil.isAlwaysDefined(mul.getMultiplicand())) {
                    try {
                        collectLinearTerms(mul.getMultiplicand(), Math.multiplyExact(coeff, factor), terms, rhs);
                    } catch (ArithmeticException e) {
                        throw new IntegerRangeException("linear comparison", Long.MIN_VALUE, Long.MAX_VALUE);
                    }
                    return;
                }
            }
        }
        if (expr instanceof IrAdd add) {
            if (add.getOffset() != 0) {
                try {
                    rhs[0] = Math.subtractExact(rhs[0], Math.multiplyExact(coeff, (long) add.getOffset()));
                } catch (ArithmeticException e) {
                    throw new IntegerRangeException("linear comparison", Long.MIN_VALUE, Long.MAX_VALUE);
                }
            }
            for (IrIntExpr addend : add.getAddends()) {
                collectLinearTerms(addend, coeff, terms, rhs);
            }
            return;
        }
        Long existing = terms.get(expr);
        try {
            long updated = existing == null ? coeff : Math.addExact(existing, coeff);
            if (updated == 0 && IrUtil.isAlwaysDefined(expr)) {
                terms.remove(expr);
            } else {
                terms.put(expr, updated);
            }
        } catch (ArithmeticException e) {
            throw new IntegerRangeException("linear comparison", Long.MIN_VALUE, Long.MAX_VALUE);
        }
    }

    private Object compileLinearCompare(IrIntExpr left, IrCompare.Op op, IrIntExpr right, BoolArg a) {
        Map<IrIntExpr, Long> terms = new LinkedHashMap<>();
        long[] rhs = new long[]{0L};
        collectLinearTerms(left, 1L, terms, rhs);
        collectLinearTerms(right, -1L, terms, rhs);
        int nonZero = 0;
        for (Map.Entry<IrIntExpr, Long> entry : terms.entrySet()) {
            if (entry.getValue() == 0L) {
                compile(entry.getKey());
            } else {
                nonZero++;
            }
        }
        IntVar[] vars = new IntVar[nonZero];
        long[] coeffs = new long[nonZero];
        int idx = 0;
        for (Map.Entry<IrIntExpr, Long> entry : terms.entrySet()) {
            if (entry.getValue() != 0L) {
                vars[idx] = compile(entry.getKey());
                coeffs[idx] = entry.getValue();
                idx++;
            }
        }
        Constraint constraint = _scalarLong(vars, coeffs, Rel.from(op).getSyntax(), rhs[0]);
        if (a.hasReify()) {
            return _arithm(a.useReify(), "=", constraint.reify());
        }
        if (Preference.BoolVar.equals(a.getPreference())) {
            return constraint.reify();
        }
        return constraint;
    }

    private static boolean evalConstantCompare(long lhs, Operator op, long rhs) {
        return switch (op) {
            case EQ -> lhs == rhs;
            case NQ -> lhs != rhs;
            case LE -> lhs <= rhs;
            case LT -> lhs < rhs;
            case GE -> lhs >= rhs;
            case GT -> lhs > rhs;
            default -> throw new IllegalArgumentException("Unexpected operator: " + op);
        };
    }

    private boolean fitsScalarInt32(IntVar[] vars, long[] coeffs, long rhs) {
        if (vars.length > model.getSettings().getMinCardForSumDecomposition()) {
            return false;
        }
        if (!fitsStrictInt(rhs)) {
            return false;
        }
        if (hasDuplicateBaseVar(vars)) {
            return false;
        }
        // Choco-solver's 32-bit arithm/sum/scalar propagators shift rhs by +/- 1 for strict/opposite
        // comparisons, subtract individual terms from rhs, and divide with +/- (|c|-1).
        // Reject views, instantiated vars, and duplicates here so _scalarLong normalizes them
        // in exact 64-bit arithmetic before deciding between 32-bit scalar and PropScalarWithLong.
        try {
            if (!fitsStrictInt(Math.addExact(rhs, 1L)) || !fitsStrictInt(Math.subtractExact(rhs, 1L))) {
                return false;
            }
        } catch (ArithmeticException e) {
            return false;
        }
        long sumLB = 0;
        long sumUB = 0;
        long[] tLos = new long[vars.length];
        long[] tHis = new long[vars.length];
        for (int i = 0; i < vars.length; i++) {
            long c = coeffs[i];
            if (c == 0) {
                continue;
            }
            if (!fitsStrictInt(c)) {
                return false;
            }
            IntVar v = vars[i];
            if (v instanceof IntAffineView || v.isInstantiated()) {
                return false;
            }
            long lb = v.getLB();
            long ub = v.getUB();
            try {
                long t1 = Math.multiplyExact(c, lb);
                long t2 = Math.multiplyExact(c, ub);
                long tLo = Math.min(t1, t2);
                long tHi = Math.max(t1, t2);
                if (!fitsStrictInt(tLo) || !fitsStrictInt(tHi) || !fitsStrictInt(Math.subtractExact(tHi, tLo))) {
                    return false;
                }
                tLos[i] = tLo;
                tHis[i] = tHi;
                sumLB = Math.addExact(sumLB, tLo);
                sumUB = Math.addExact(sumUB, tHi);
            } catch (ArithmeticException e) {
                return false;
            }
            if (!fitsStrictInt(sumLB) || !fitsStrictInt(sumUB)) {
                return false;
            }
        }
        try {
            long slackHi = Math.subtractExact(rhs, sumLB);
            long slackLo = Math.subtractExact(sumUB, rhs);
            if (!fitsStrictInt(slackHi) || !fitsStrictInt(slackLo)
                    || !fitsStrictInt(Math.addExact(slackHi, 1L))
                    || !fitsStrictInt(Math.subtractExact(slackHi, 1L))
                    || !fitsStrictInt(Math.addExact(slackLo, 1L))
                    || !fitsStrictInt(Math.subtractExact(slackLo, 1L))) {
                return false;
            }
            for (int i = 0; i < vars.length; i++) {
                if (coeffs[i] == 0) {
                    continue;
                }
                long margin = Math.abs(coeffs[i]);
                long otherLo = Math.subtractExact(sumLB, tLos[i]);
                long otherHi = Math.subtractExact(sumUB, tHis[i]);
                long diffLo = Math.subtractExact(rhs, otherLo);
                long diffHi = Math.subtractExact(rhs, otherHi);
                if (!fitsStrictInt(diffLo) || !fitsStrictInt(diffHi)
                        || !fitsStrictInt(Math.addExact(diffLo, margin))
                        || !fitsStrictInt(Math.subtractExact(diffLo, margin))
                        || !fitsStrictInt(Math.addExact(diffHi, margin))
                        || !fitsStrictInt(Math.subtractExact(diffHi, margin))) {
                    return false;
                }
            }
            return true;
        } catch (ArithmeticException e) {
            return false;
        }
    }

    private Constraint _scalarLong(IntVar[] rawVars, long[] rawCoeffs, String op, long rawRhs) {
        // Normalize into distinct non-instantiated underlying IntVars in exact 64-bit arithmetic
        // before deciding whether Choco-solver's 32-bit sum/scalar propagators are overflow-free.
        Map<Integer, IntVar> varById = new LinkedHashMap<>();
        Map<Integer, Long> coeffById = new LinkedHashMap<>();
        long rhs = rawRhs;
        try {
            for (int i = 0; i < rawVars.length; i++) {
                IntVar var = rawVars[i];
                long coeff = rawCoeffs[i];
                while (coeff != 0 && var instanceof IntAffineView<?> affine) {
                    long a = affine.p ? affine.a : -(long) affine.a;
                    if (affine.b != 0) {
                        rhs = Math.subtractExact(rhs, Math.multiplyExact(coeff, (long) affine.b));
                    }
                    coeff = Math.multiplyExact(coeff, a);
                    var = affine.getVariable();
                }
                if (coeff == 0) {
                    continue;
                }
                if (var.isInstantiated()) {
                    rhs = Math.subtractExact(rhs, Math.multiplyExact(coeff, (long) var.getValue()));
                    continue;
                }
                int id = var.getId();
                varById.putIfAbsent(id, var);
                Long prev = coeffById.get(id);
                long next = prev == null ? coeff : Math.addExact(prev, coeff);
                if (next == 0) {
                    coeffById.remove(id);
                    varById.remove(id);
                } else {
                    coeffById.put(id, next);
                }
            }
        } catch (ArithmeticException e) {
            throw new IntegerRangeException("linear arithmetic", Long.MIN_VALUE, Long.MAX_VALUE);
        }

        Operator operator = Operator.get(op);
        if (varById.isEmpty()) {
            return evalConstantCompare(0L, operator, rhs) ? model.trueConstraint() : model.falseConstraint();
        }

        int n = varById.size();
        IntVar[] normVars = new IntVar[n];
        long[] normCoeffs = new long[n];
        int idx = 0;
        for (Map.Entry<Integer, IntVar> entry : varById.entrySet()) {
            normVars[idx] = entry.getValue();
            normCoeffs[idx] = coeffById.get(entry.getKey());
            idx++;
        }
        if (fitsScalarInt32(normVars, normCoeffs, rhs)) {
            int[] intCoeffs = new int[n];
            boolean allOnes = true;
            for (int i = 0; i < n; i++) {
                intCoeffs[i] = (int) normCoeffs[i];
                if (intCoeffs[i] != 1) {
                    allOnes = false;
                }
            }
            if (allOnes) {
                return _sumInt32(normVars, op, (int) rhs);
            }
            return model.scalar(normVars, intCoeffs, op, (int) rhs);
        }
        IntVar[] sortedVars = new IntVar[n];
        long[] sortedCoeffs = new long[n];
        int pos = 0;
        int neg = n;
        long sumLB = 0;
        long sumUB = 0;
        try {
            for (Map.Entry<Integer, IntVar> entry : varById.entrySet()) {
                IntVar v = entry.getValue();
                long c = coeffById.get(entry.getKey());
                long t1 = Math.multiplyExact(c, (long) v.getLB());
                long t2 = Math.multiplyExact(c, (long) v.getUB());
                long tLo = Math.min(t1, t2);
                long tHi = Math.max(t1, t2);
                // Ensure PropScalarWithLong's internal long intermediates cannot overflow.
                Math.subtractExact(tHi, tLo);
                sumLB = Math.addExact(sumLB, tLo);
                sumUB = Math.addExact(sumUB, tHi);
                if (c > 0) {
                    sortedVars[pos] = v;
                    sortedCoeffs[pos] = c;
                    pos++;
                } else {
                    neg--;
                    sortedVars[neg] = v;
                    sortedCoeffs[neg] = c;
                }
            }
            if (operator == Operator.GT) {
                operator = Operator.GE;
                rhs = Math.addExact(rhs, 1L);
            } else if (operator == Operator.LT) {
                operator = Operator.LE;
                rhs = Math.subtractExact(rhs, 1L);
            }
            Math.subtractExact(rhs, sumLB);
            Math.subtractExact(sumUB, rhs);
        } catch (ArithmeticException e) {
            throw new IntegerRangeException("linear arithmetic", Long.MIN_VALUE, Long.MAX_VALUE);
        }
        return new SumConstraint(new PropScalarWithLong(sortedVars, sortedCoeffs, pos, operator, rhs));
    }

    private Constraint _sumInt32(IntVar[] vars, String op, int sum) {
        for (IntVar var : vars) {
            if (!(var instanceof BoolVar)) {
                return model.sum(vars, op, sum);
            }
        }
        return model.sum(Arrays.copyOf(vars, vars.length, BoolVar[].class), op, sum);
    }

    private Constraint _sum(IntVar sum, IntVar... vars) {
        return _sum(vars, "=", sum);
    }

    private Constraint _sum(IntVar sum, BoolVar... vars) {
        return model.sum(vars, "=", sum);
    }

    private Constraint _sum(IntVar[] vars, String op, IntVar sum) {
        IntVar[] allVars = Arrays.copyOf(vars, vars.length + 1);
        allVars[vars.length] = sum;
        long[] coeffs = new long[vars.length + 1];
        Arrays.fill(coeffs, 1L);
        coeffs[vars.length] = -1L;
        if (fitsScalarInt32(allVars, coeffs, 0L)) {
            for (IntVar var : vars) {
                if (!(var instanceof BoolVar)) {
                    return model.sum(vars, op, sum);
                }
            }
            return model.sum(Arrays.copyOf(vars, vars.length, BoolVar[].class), op, sum);
        }
        return _scalarLong(allVars, coeffs, op, 0L);
    }

    private Constraint _sum(IntVar[] vars, String op, int sum) {
        long[] coeffs = new long[vars.length];
        Arrays.fill(coeffs, 1L);
        return _scalarLong(vars, coeffs, op, sum);
    }

    private Constraint _scalar(IntVar sum, int[] coefficients, IntVar[] vars) {
        return _scalar(vars, coefficients, "=", sum);
    }

    private Constraint _scalar(IntVar[] vars, int[] coefficients, String op, IntVar sum) {
        boolean allOnes = true;
        for (int coefficient : coefficients) {
            if (coefficient != 1) {
                allOnes = false;
                break;
            }
        }
        if (allOnes) {
            return _sum(vars, op, sum);
        }
        IntVar[] allVars = Arrays.copyOf(vars, vars.length + 1);
        allVars[vars.length] = sum;
        long[] allCoeffs = Arrays.copyOf(toLongArray(coefficients), coefficients.length + 1);
        allCoeffs[coefficients.length] = -1L;
        if (fitsScalarInt32(allVars, allCoeffs, 0L)) {
            return model.scalar(vars, coefficients, op, sum);
        }
        return _scalarLong(allVars, allCoeffs, op, 0L);
    }

    private Constraint _scalar(IntVar[] vars, int[] coefficients, String op, int sum) {
        return _scalarLong(vars, toLongArray(coefficients), op, sum);
    }

    private Constraint _mulCompare(IntVar multiplicand, IntVar multiplier, PropMulCompareLong.Op op, IntVar rhs) {
        if (multiplicand.isInstantiated()) {
            return _scalarLong(new IntVar[]{multiplier, rhs}, new long[]{multiplicand.getValue(), -1L}, op.syntax(), 0L);
        }
        if (multiplier.isInstantiated()) {
            return _scalarLong(new IntVar[]{multiplicand, rhs}, new long[]{multiplier.getValue(), -1L}, op.syntax(), 0L);
        }
        if (multiplicand == multiplier) {
            PropSquareCompareLong.Op sqOp = switch (op) {
                case LE -> PropSquareCompareLong.Op.LE;
                case LT -> PropSquareCompareLong.Op.LT;
                case GE -> PropSquareCompareLong.Op.GE;
                case GT -> PropSquareCompareLong.Op.GT;
                case NQ -> PropSquareCompareLong.Op.NQ;
            };
            return Constraints.squareCompareLong(multiplicand, sqOp, rhs);
        }
        return Constraints.mulCompareLong(multiplicand, multiplier, op, rhs);
    }

    private Constraint _times(IntVar multiplicand, IntVar multiplier, IntVar product) {
        if (multiplicand.isInstantiated()) {
            return _scalarLong(new IntVar[]{multiplier, product}, new long[]{multiplicand.getValue(), -1L}, "=", 0L);
        }
        if (multiplier.isInstantiated()) {
            return _scalarLong(new IntVar[]{multiplicand, product}, new long[]{multiplier.getValue(), -1L}, "=", 0L);
        }
        if (multiplicand == multiplier) {
            long maxAbs = Math.max(Math.abs((long) multiplicand.getLB()), Math.abs((long) multiplicand.getUB()));
            if (maxAbs >= 46341L) {
                return Constraints.squareLong(product, multiplicand);
            }
        }
        long l1 = multiplicand.getLB();
        long u1 = multiplicand.getUB();
        long l2 = multiplier.getLB();
        long u2 = multiplier.getUB();
        long p1 = l1 * l2;
        long p2 = l1 * u2;
        long p3 = u1 * l2;
        long p4 = u1 * u2;
        long prodMin = Math.min(Math.min(p1, p2), Math.min(p3, p4));
        long prodMax = Math.max(Math.max(p1, p2), Math.max(p3, p4));
        if (!fitsStrictInt(prodMin) || !fitsStrictInt(prodMax)) {
            return Constraints.timesLong(multiplicand, multiplier, product);
        }
        return model.times(multiplicand, multiplier, product);
    }

    private Constraint _div(IntVar dividend, IntVar divisor, IntVar quotient) {
        return Constraints.divLong(dividend, divisor, quotient);
    }

    private Constraint _mod(IntVar dividend, IntVar divisor, IntVar remainder) {
        if (!dividend.hasEnumeratedDomain() || !divisor.hasEnumeratedDomain() || !remainder.hasEnumeratedDomain()
                || divisor.getLB() <= -100_000 || divisor.getUB() >= 100_000
                || dividend.getLB() <= -100_000 || dividend.getUB() >= 100_000) {
            return Constraints.modLong(dividend, divisor, remainder);
        }
        if (divisor.contains(0)) {
            model.post(_arithm(divisor, "!=", 0));
        }
        return model.mod(dividend, divisor, remainder);
    }

    private static IntVar baseIntVar(IntVar var) {
        IntVar cur = var;
        while (cur instanceof IntAffineView<?> affine) {
            cur = affine.getVariable();
        }
        return cur;
    }

    private static boolean sameBaseVar(IntVar a, IntVar b) {
        return baseIntVar(a).getId() == baseIntVar(b).getId();
    }

    private static boolean hasDuplicateBaseVar(IntVar[] vars) {
        for (int i = 0; i < vars.length; i++) {
            int id = baseIntVar(vars[i]).getId();
            for (int j = i + 1; j < vars.length; j++) {
                if (baseIntVar(vars[j]).getId() == id) {
                    return true;
                }
            }
        }
        return false;
    }

    private Constraint _arithm(IntVar var1, String op1, IntVar var2, String op2, int cste) {
        Operator o1 = Operator.get(op1);
        Operator o2 = Operator.get(op2);
        if (cste == 0) {
            switch (o2) {
                case PL:
                case MN:
                    return _arithm(var1, op1, var2);
            }
        }
        if (o1 == Operator.PL || o1 == Operator.MN) {
            // var1 (+/-) var2 op2 cste
            long[] coeffs = new long[]{1L, o1 == Operator.PL ? 1L : -1L};
            IntVar[] vars = new IntVar[]{var1, var2};
            if (sameBaseVar(var1, var2) || !fitsScalarInt32(vars, coeffs, cste)) {
                return _scalarLong(vars, coeffs, op2, cste);
            }
        } else if (o2 == Operator.PL || o2 == Operator.MN) {
            // var1 op1 var2 (+/-) cste  <=>  var1 - var2 op1 (+/- cste)
            long rhs = o2 == Operator.PL ? (long) cste : -(long) cste;
            long[] coeffs = new long[]{1L, -1L};
            IntVar[] vars = new IntVar[]{var1, var2};
            if (sameBaseVar(var1, var2) || !fitsScalarInt32(vars, coeffs, rhs)) {
                return _scalarLong(vars, coeffs, op1, rhs);
            }
        }
        return model.arithm(var1, op1, var2, op2, cste);
    }

    private Constraint _implies(BoolVar antecedent, IntVar consequent) {
        return _arithm(antecedent, "<=", consequent);
    }

    private Constraint _arithm(IntVar var1, String op, IntVar var2) {
        if (sameBaseVar(var1, var2)) {
            return _scalarLong(new IntVar[]{var1, var2}, new long[]{1L, -1L}, op, 0L);
        }
        if (var2.isInstantiated()) {
            return _arithm(var1, op, var2.getValue());
        }
        if (var1.isInstantiated()) {
            String flipped = switch (Operator.get(op)) {
                case LT -> ">";
                case LE -> ">=";
                case GT -> "<";
                case GE -> "<=";
                default -> op;
            };
            return _arithm(var2, flipped, var1.getValue());
        }
        return model.arithm(var1, op, var2);
    }

    private Constraint _arithm(IntVar var1, String op, int c) {
        if (!fitsStrictInt((long) c + 1L) || !fitsStrictInt((long) c - 1L)) {
            return _scalarLong(new IntVar[]{var1}, new long[]{1L}, op, c);
        }
        return model.arithm(var1, op, c);
    }

    private static Constraint _element(IntVar index, IntVar[] array, IntVar value) {
        return Constraints.element(value, array, index, 0);
    }

    private static Constraint _equal(SetVar var1, SetVar var2) {
        return Constraints.equal(var1, var1.getCard(), var2, var2.getCard());
    }

    private static Constraint _not_equal(SetVar var1, SetVar var2) {
        if (var1.isInstantiated()) {
            return Constraints.notEqual(var2, var1.getLB().toArray());
        }
        if (var2.isInstantiated()) {
            return Constraints.notEqual(var1, var2.getLB().toArray());
        }
        return Constraints.notEqual(var1, var1.getCard(), var2, var2.getCard());
    }

    private Constraint _all_different(IntVar... vars) {
        return model.allDifferent(vars, "AC");
    }

    private Constraint _within(IntVar var, int low, int high) {
        return model.member(var, low, high);
    }

    private Constraint _within(IntVar var, int[] values) {
        return model.member(var, values);
    }

    private static Constraint _member(IntVar element, SetVar set) {
        return Constraints.member(element, set);
    }

    private static Constraint _not_member(IntVar element, SetVar set) {
        return Constraints.notMember(element, set);
    }

    private Constraint _lex_chain_less(IntVar[]... vars) {
        if (vars.length == 2) {
            return model.lexLess(vars[0], vars[1]);
        }
        return model.lexChainLess(vars);
    }

    private Constraint _lex_chain_less_eq(IntVar[]... vars) {
        if (vars.length == 2) {
            return model.lexLessEq(vars[0], vars[1]);
        }
        return model.lexChainLessEq(vars);
    }

    private static Constraint _lex_chain_channel(IntVar[][] strings, IntVar[] ints) {
        return Constraints.lexChainChannel(strings, ints);
    }

    private static Constraint _difference(SetVar minuend, SetVar subtrahend, SetVar difference) {
        return Constraints.difference(
                minuend, minuend.getCard(),
                subtrahend, subtrahend.getCard(),
                difference, difference.getCard());
    }

    private static Constraint _intersection(SetVar[] operands, SetVar intersection) {
        return Constraints.intersection(
                operands, mapCard(operands),
                intersection, intersection.getCard());
    }

    private static Constraint _union(SetVar[] operands, SetVar union, boolean disjoint) {
        return Constraints.union(
                operands, mapCard(operands),
                union, union.getCard(),
                disjoint);
    }

    private IntVar _offset(IntVar var, int offset) {
        if (offset == 0) {
            return var;
        }
        long low = (long) var.getLB() + offset;
        long high = (long) var.getUB() + offset;
        if (!fitsStrictInt(low) || !fitsStrictInt(high) || !fitsStrictInt(high - low)) {
            throw new IntegerRangeException("integer addition", low, high);
        }
        Pair<IntVar, Integer> pair = new Pair<>(var, offset);
        IntVar cache = cachedOffset.get(pair);
        if (cache == null) {
            cache = model.intOffsetView(var, offset);
            cachedOffset.put(pair, cache);
        }
        return cache;
    }

    private Constraint _offset(SetVar set, SetVar offseted, int offset) {
        return model.offSet(set, offseted, offset);
    }

    private IntVar _minus(IntVar var) {
        long low = -(long) var.getUB();
        long high = -(long) var.getLB();
        if (!fitsStrictInt(low) || !fitsStrictInt(high) || !fitsStrictInt(high - low)) {
            throw new IntegerRangeException("integer negation", low, high);
        }
        IntVar minus = cachedMinus.get(var);
        if (minus == null) {
            minus = model.intMinusView(var);
            cachedMinus.put(var, minus);
        }
        return minus;
    }

    private IntVar _scale(IntVar var, int scale) {
        if (scale == 0) {
            return model.intVar(0);
        }
        if (scale == 1) {
            return var;
        }
        if (scale == -1) {
            return _minus(var);
        }
        long a = (long) var.getLB() * scale;
        long b = (long) var.getUB() * scale;
        long low = Math.min(a, b);
        long high = Math.max(a, b);
        if (scale == Integer.MIN_VALUE || !fitsStrictInt(low) || !fitsStrictInt(high)
                || !fitsStrictInt(high - low)) {
            throw new IntegerRangeException("integer scaling", low, high);
        }
        if (scale < 0) {
            return _minus(_scale(var, -scale));
        }
        Pair<IntVar, Integer> pair = new Pair<>(var, scale);
        IntVar cache = cachedScale.get(pair);
        if (cache == null) {
            cache = model.intScaleView(var, scale);
            cachedScale.put(pair, cache);
        }
        return cache;
    }

    private static Constraint _mask(SetVar set, SetVar masked, int from, int to) {
        return Constraints.mask(set, set.getCard(), masked, masked.getCard(), from, to);
    }

    private static Constraint _subset_eq(SetVar sub, SetVar sup) {
        return Constraints.subsetEq(sub, sub.getCard(), sup, sup.getCard());
    }

    private static enum Rel {

        EQ("="),
        NQ("!="),
        LT("<"),
        LE("<="),
        GT(">"),
        GE(">=");
        private final String syntax;

        private Rel(String syntax) {
            this.syntax = syntax;
        }

        private String getSyntax() {
            return syntax;
        }

        private static Rel from(IrCompare.Op op) {
            switch (op) {
                case Equal:
                    return EQ;
                case NotEqual:
                    return NQ;
                case LessThanEqual:
                    return LE;
                default:
                    throw new IllegalArgumentException();
            }
        }

        private Rel reverse() {
            switch (this) {
                case LT:
                    return GT;
                case LE:
                    return GE;
                case GT:
                    return LT;
                case GE:
                    return LE;
                default:
                    return this;
            }
        }
    }

    private static enum Arithm {

        ADD("+"),
        MINUS("-");
        private final String syntax;

        private Arithm(String syntax) {
            this.syntax = syntax;
        }

        private String getSyntax() {
            return syntax;
        }

        private long compute(long a, long b) {
            switch (this) {
                case ADD:
                    return a + b;
                case MINUS:
                    return a - b;
                default:
                    throw new IllegalStateException();
            }
        }

        private Arithm negate() {
            switch (this) {
                case ADD:
                    return MINUS;
                case MINUS:
                    return ADD;
                default:
                    throw new IllegalStateException();
            }
        }
    }
    private static final BoolArg ConstraintNoReify = new BoolArg(null, Preference.Constraint);
    private static final BoolArg BoolVarNoReify = new BoolArg(null, Preference.BoolVar);

    private static class BoolArg {

        // The solution needs to be reified in this variable.
        // Set to null if no reification needed.
        private BoolVar reify;
        // The prefered type of solution.
        private final Preference preference;

        BoolArg(BoolVar reify, Preference preference) {
            this.reify = reify;
            this.preference = preference;
        }

        boolean hasReify() {
            return reify != null;
        }

        BoolVar useReify() {
            BoolVar tmp = reify;
            reify = null;
            return tmp;
        }

        Preference getPreference() {
            return preference;
        }
    }

    private static enum Preference {

        Constraint,
        BoolVar;
    }
}
