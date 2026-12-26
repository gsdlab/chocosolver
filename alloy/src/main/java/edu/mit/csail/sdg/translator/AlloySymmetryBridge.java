package edu.mit.csail.sdg.translator;

import edu.mit.csail.sdg.alloy4.A4Reporter;
import edu.mit.csail.sdg.alloy4.Err;
import edu.mit.csail.sdg.alloy4.ErrorFatal;
import edu.mit.csail.sdg.alloy4.ErrorType;
import edu.mit.csail.sdg.alloy4.Pos;
import edu.mit.csail.sdg.ast.Command;
import edu.mit.csail.sdg.ast.Expr;
import edu.mit.csail.sdg.ast.Sig;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import kodkod.ast.BinaryExpression;
import kodkod.ast.BinaryFormula;
import kodkod.ast.ComparisonFormula;
import kodkod.ast.Decl;
import kodkod.ast.Decls;
import kodkod.ast.Expression;
import kodkod.ast.Formula;
import kodkod.ast.IntConstant;
import kodkod.ast.MultiplicityFormula;
import kodkod.ast.NaryExpression;
import kodkod.ast.QuantifiedFormula;
import kodkod.ast.Relation;
import kodkod.ast.Variable;
import kodkod.ast.operator.ExprCompOperator;
import kodkod.ast.operator.ExprOperator;
import kodkod.ast.operator.FormulaOperator;
import kodkod.ast.operator.Multiplicity;
import kodkod.ast.operator.Quantifier;
import kodkod.engine.CapacityExceededException;
import kodkod.engine.fol2sat.HigherOrderDeclException;
import kodkod.instance.PardinusBounds;
import kodkod.instance.Tuple;
import kodkod.instance.TupleFactory;
import kodkod.instance.TupleSet;

/**
 * Kodkod-level symmetry breaking and canonical trace enumeration bridge for the
 * Clafer Alloy backend. Placed in {@code edu.mit.csail.sdg.translator} to use
 * {@link A4Solution}'s package-private Kodkod bounds and formula hooks without
 * adding synthetic signatures or fields to the Alloy XML output.
 */
public final class AlloySymmetryBridge {

    private AlloySymmetryBridge() {
    }

    /**
     * Containment metadata for a concrete Clafer declaration: its parent Alloy
     * signature label (e.g., {@code "this/OneHot5"}) and upper cardinality
     * ({@code -1} when unbounded).
     */
    public record ChildCard(String parentSigLabel, long cardHigh) {
    }

    /**
     * Clafer structural metadata used to apply sound Kodkod-level symmetry
     * breaking. Omitted when raw {@code [alloy| ... |]} escapes are present,
     * when constraints have been mutated for near-miss recovery, or when
     * computing unsat cores.
     */
    public record SymmetryMetadata(Map<String, ChildCard> children) {
    }

    /** A concrete Kodkod universe atom reference captured from an {@link A4Solution}. */
    public record AtomRef(Object atom, Sig.PrimSig sig) {
    }

    /** A tuple of concrete atoms captured from an {@link A4Solution}. */
    public record TupleRef(List<AtomRef> atoms) {
    }

    /** An observable relation evaluated at each state of a trace or instance. */
    public sealed interface Observable {
        record SigObs(Sig sig) implements Observable {
        }

        record FieldObs(Sig.Field field, boolean restrictToAlive) implements Observable {
        }
    }

    /**
     * Captured trace/configuration snapshot to compile directly to a Kodkod
     * formula. When {@code fullTrace} is true (trace blocking in {@code next}
     * and prefix matching in {@code fork}), both static and temporal canonical
     * signatures are atom-pinned; when {@code fullTrace} is false
     * ({@code nextConfiguration}), only static canonical signatures are pinned.
     * Setting {@code allowPinning} to false disables concrete atom pinning
     * (used when scopes or symmetry settings changed since capture).
     */
    public record TraceSpec(
            List<Observable> observables,
            List<List<List<TupleRef>>> stateTuples,
            int length,
            int loop,
            boolean withLoop,
            boolean positive,
            boolean fullTrace,
            boolean allowPinning) {

        public TraceSpec(
                List<Observable> observables,
                List<List<List<TupleRef>>> stateTuples,
                int length,
                int loop,
                boolean withLoop,
                boolean positive,
                boolean fullTrace) {
            this(observables, stateTuples, length, loop, withLoop, positive, fullTrace, true);
        }

        public TraceSpec withoutPinning() {
            return allowPinning
                    ? new TraceSpec(observables, stateTuples, length, loop, withLoop, positive, fullTrace, false)
                    : this;
        }
    }

    private static final Constructor<TranslateAlloyToKodkod> TRANSLATOR_CTOR;
    private static final Method MAKE_FACTS;
    private static final Field FRAME_FIELD;
    private static final Field BOUNDS_FIELD;
    private static final Field FORMULAS_FIELD;

    static {
        try {
            TRANSLATOR_CTOR = TranslateAlloyToKodkod.class.getDeclaredConstructor(
                    A4Reporter.class, A4Options.class, Iterable.class, Command.class);
            MAKE_FACTS = TranslateAlloyToKodkod.class.getDeclaredMethod("makeFacts", Expr.class);
            FRAME_FIELD = TranslateAlloyToKodkod.class.getDeclaredField("frame");
            BOUNDS_FIELD = A4Solution.class.getDeclaredField("bounds");
            FORMULAS_FIELD = A4Solution.class.getDeclaredField("formulas");
            TRANSLATOR_CTOR.setAccessible(true);
            MAKE_FACTS.setAccessible(true);
            FRAME_FIELD.setAccessible(true);
            BOUNDS_FIELD.setAccessible(true);
            FORMULAS_FIELD.setAccessible(true);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException("Incompatible Alloy translator API", e);
        }
    }

    /**
     * Translates and solves {@code cmd} with optional Clafer symmetry breaking
     * and Kodkod-compiled trace/configuration constraints.
     */
    public static A4Solution execute(
            A4Reporter rep,
            Iterable<Sig> sigs,
            Command cmd,
            A4Options options,
            SymmetryMetadata metadata,
            List<TraceSpec> traceSpecs) throws Err {
        if (rep == null) {
            rep = A4Reporter.NOP;
        }
        boolean hasTraces = traceSpecs != null && !traceSpecs.isEmpty();
        if (metadata == null && !hasTraces) {
            return TranslateAlloyToKodkod.execute_command(rep, sigs, cmd, options);
        }
        if (cmd.parent != null || !cmd.getGrowableSigs().isEmpty()) {
            if (hasTraces) {
                throw new ErrorFatal("Trace blocking is not supported for growable or parent commands.");
            }
            return TranslateAlloyToKodkod.execute_command(rep, sigs, cmd, options);
        }
        A4Solution frame = null;
        try {
            TranslateAlloyToKodkod translator = TRANSLATOR_CTOR.newInstance(rep, options, sigs, cmd);
            frame = (A4Solution) FRAME_FIELD.get(translator);
            SymmetryState sym = new SymmetryState(frame, sigs, cmd);
            if (metadata != null) {
                sym.applyBoundsPartitioning(metadata);
            }
            MAKE_FACTS.invoke(translator, cmd.formula);
            if (metadata != null) {
                sym.emitTemporalOrdering();
            }
            if (hasTraces) {
                sym.emitTraceSpecs(traceSpecs);
            }
            return frame.solve(rep, cmd, new Simplifier(), false);
        } catch (Throwable raw) {
            Throwable ex = raw instanceof InvocationTargetException ite && ite.getCause() != null
                    ? ite.getCause() : raw;
            if (ex instanceof Err err) {
                throw err;
            }
            if (ex instanceof UnsatisfiedLinkError ule) {
                throw new ErrorFatal("The required JNI library cannot be found: " + ule.toString().trim(), ule);
            }
            if (ex instanceof CapacityExceededException cee) {
                throw TranslateAlloyToKodkod.rethrow(cee);
            }
            if (ex instanceof HigherOrderDeclException hode) {
                Pos p = frame != null ? frame.kv2typepos(hode.decl().variable()).b : Pos.UNKNOWN;
                throw new ErrorType(p,
                        "Analysis cannot be performed since it requires higher-order quantification that could not be skolemized.");
            }
            if (ex instanceof VirtualMachineError vme) {
                throw vme;
            }
            throw new ErrorFatal("Alloy translation failed: " + ex, ex);
        }
    }

    /**
     * Per-solve symmetry state over a single {@link A4Solution}'s Kodkod
     * universe and bounds.
     */
    private static final class SymmetryState {

        private final A4Solution frame;
        private final Iterable<Sig> sigs;
        private final Command cmd;
        private final PardinusBounds bounds;
        private final TupleFactory factory;
        private final Map<String, Sig.PrimSig> primByLabel = new LinkedHashMap<>();
        private final Set<Object> sharedAtoms = new HashSet<>();
        private final Map<Sig.PrimSig, List<List<Object>>> liveBlocks = new IdentityHashMap<>();
        private final Set<Sig.PrimSig> staticCanonical = Collections.newSetFromMap(new IdentityHashMap<>());
        private final Set<Sig.PrimSig> allCanonical = Collections.newSetFromMap(new IdentityHashMap<>());
        private final List<TemporalOrderTask> temporalTasks = new ArrayList<>();
        private final Map<Object, Relation> atomConstants = new HashMap<>();
        private final Map<Sig.PrimSig, Relation> parentOrders = new IdentityHashMap<>();
        private final Map<Sig.PrimSig, Optional<Set<Object>>> sigUpperAtomCache = new IdentityHashMap<>();
        private int syntheticRelCounter;

        private record TemporalOrderTask(
                Sig.PrimSig childSig,
                Sig.PrimSig parentSig,
                Expression rExpr,
                Expression pExpr,
                List<Object> childAtoms,
                List<Object> parentAtoms) {
        }

        SymmetryState(A4Solution frame, Iterable<Sig> sigs, Command cmd) throws ReflectiveOperationException {
            this.frame = frame;
            this.sigs = sigs;
            this.cmd = cmd;
            this.bounds = (PardinusBounds) BOUNDS_FIELD.get(frame);
            this.factory = frame.getFactory();
            for (Sig sig : sigs) {
                if (sig instanceof Sig.PrimSig ps && !ps.builtin) {
                    primByLabel.put(ps.label, ps);
                }
            }
        }

        void applyBoundsPartitioning(SymmetryMetadata metadata) throws Err, ReflectiveOperationException {
            partitionDisjointSubSigs();
            // Track atoms shared across multiple concrete leaf sigs (e.g., when a user
            // tightens an abstract super-sig's scope below the sum of its sub-sig scopes).
            // Children whose upper-bound pool is shared must not be partitioned or ordered
            // independently, or sibling sub-sigs could be forced to compete for the same atoms.
            Set<Object> seenLeafAtoms = new HashSet<>();
            for (Sig.PrimSig ps : primByLabel.values()) {
                if (ps.isAbstract == null && ps.children().isEmpty()) {
                    for (Object atom : leafUpperAtoms(ps)) {
                        if (!seenLeafAtoms.add(atom)) {
                            sharedAtoms.add(atom);
                        }
                    }
                }
            }
            Map<Sig.PrimSig, List<Sig.Field>> rFieldsByTarget = new IdentityHashMap<>();
            for (Sig sig : sigs) {
                if (sig.builtin) {
                    continue;
                }
                for (Sig.Field f : sig.getFields()) {
                    if (isContainmentField(sig, f)) {
                        String targetLabel = "this/" + f.label.substring(2);
                        Sig.PrimSig target = primByLabel.get(targetLabel);
                        if (target != null) {
                            rFieldsByTarget.computeIfAbsent(target, k -> new ArrayList<>()).add(f);
                        }
                    }
                }
            }

            // Initialize base cases: root, unextended abstracts, and concrete leaf sigs of scope <= 1.
            Set<Sig.PrimSig> resolved = Collections.newSetFromMap(new IdentityHashMap<>());
            for (Sig.PrimSig ps : primByLabel.values()) {
                if (ps.isAbstract != null) {
                    if (ps.children().isEmpty()) {
                        liveBlocks.put(ps, List.of());
                        staticCanonical.add(ps);
                        allCanonical.add(ps);
                        resolved.add(ps);
                    }
                } else if (ps.children().isEmpty()) {
                    List<Object> atoms = leafUpperAtoms(ps);
                    if (atoms.size() <= 1) {
                        liveBlocks.put(ps, atoms.isEmpty() ? List.of() : List.of(atoms));
                        staticCanonical.add(ps);
                        allCanonical.add(ps);
                        resolved.add(ps);
                    } else if (!metadata.children().containsKey(ps.label)) {
                        liveBlocks.put(ps, List.of(atoms));
                        resolved.add(ps);
                    }
                }
            }

            // Fixpoint pass over containment + inheritance dependencies.
            boolean progress = true;
            while (progress) {
                progress = false;
                for (Sig.PrimSig ps : primByLabel.values()) {
                    if (resolved.contains(ps)) {
                        continue;
                    }
                    if (ps.isAbstract != null) {
                        if (tryResolveAbstract(ps, resolved)) {
                            progress = true;
                        }
                    } else if (ps.children().isEmpty()) {
                        ChildCard info = metadata.children().get(ps.label);
                        if (info == null) {
                            liveBlocks.put(ps, List.of(leafUpperAtoms(ps)));
                            resolved.add(ps);
                            progress = true;
                            continue;
                        }
                        Sig.PrimSig parentSig = primByLabel.get(info.parentSigLabel());
                        if (parentSig == null || !resolved.contains(parentSig)) {
                            continue;
                        }
                        resolveConcreteChild(ps, parentSig, info.cardHigh(), rFieldsByTarget);
                        resolved.add(ps);
                        progress = true;
                    }
                }
            }
        }

        /**
         * Partitions the shared atom pool of an {@code abstract} top-level
         * signature across its pairwise-disjoint non-exact concrete sub-sigs
         * whenever the sum of their scopes fits within the pool.
         */
        private void partitionDisjointSubSigs() throws Err, ReflectiveOperationException {
            // Skip any top-level abstract hierarchy targeted by a SubsetSig.
            Set<Sig.PrimSig> subsetTargets = Collections.newSetFromMap(new IdentityHashMap<>());
            for (Sig sig : sigs) {
                if (sig instanceof Sig.SubsetSig ss) {
                    collectTopPrimAncestors(ss, subsetTargets);
                }
            }
            // Collect concrete leaf PrimSigs grouped by their top-level abstract ancestor.
            Map<Sig.PrimSig, List<Sig.PrimSig>> byTopAbstract = new LinkedHashMap<>();
            for (Sig.PrimSig ps : primByLabel.values()) {
                if (ps.isTopLevel() || ps.isAbstract != null || !ps.children().isEmpty()) {
                    continue;
                }
                Sig.PrimSig top = ps;
                boolean allIntermediateAbstract = true;
                while (!top.isTopLevel()) {
                    top = top.parent;
                    if (top.isAbstract == null) {
                        allIntermediateAbstract = false;
                        break;
                    }
                }
                if (allIntermediateAbstract && top.isAbstract != null && top.isVariable == null
                        && !subsetTargets.contains(top)) {
                    byTopAbstract.computeIfAbsent(top, k -> new ArrayList<>()).add(ps);
                }
            }
            Map<Relation, Integer> shrunkSubSigs = new IdentityHashMap<>();
            for (var entry : byTopAbstract.entrySet()) {
                Sig.PrimSig top = entry.getKey();
                List<Sig.PrimSig> leaves = entry.getValue();
                // Verify no non-abstract intermediate sig exists under top.
                if (hasNonAbstractIntermediate(top)) {
                    continue;
                }
                // Group leaves that share the exact same upper-bound atom pool, while checking
                // every leaf under top so no ungrouped leaf can overlap a partitioned pool.
                Map<TupleSet, List<Sig.PrimSig>> byPool = new LinkedHashMap<>();
                Map<Sig.PrimSig, TupleSet> leafUpper = new IdentityHashMap<>();
                Map<Sig.PrimSig, Integer> leafScope = new IdentityHashMap<>();
                boolean eligible = true;
                for (Sig.PrimSig leaf : leaves) {
                    if (leaf.isVariable != null) {
                        eligible = false;
                        break;
                    }
                    Expression expr = frame.a2k(leaf);
                    if (expr == Expression.NONE) {
                        continue; // scope 0
                    }
                    if (!(expr instanceof Relation rel)) {
                        eligible = false;
                        break;
                    }
                    TupleSet lb = frame.query(false, rel, false);
                    TupleSet ub = frame.query(true, rel, false);
                    if (ub == null || ub.isEmpty()) {
                        continue;
                    }
                    if (lb != null && !lb.isEmpty()) {
                        // Exact or one sig: leave its pool untouched if shared.
                        leafUpper.put(leaf, ub);
                        leafScope.put(leaf, -1);
                        continue;
                    }
                    int sc = effectiveLeafScope(leaf);
                    if (sc < 0) {
                        eligible = false;
                        break;
                    }
                    leafUpper.put(leaf, ub);
                    leafScope.put(leaf, sc);
                    byPool.computeIfAbsent(ub, k -> new ArrayList<>()).add(leaf);
                }
                if (!eligible) {
                    continue;
                }
                for (var poolEntry : byPool.entrySet()) {
                    TupleSet pool = poolEntry.getKey();
                    List<Sig.PrimSig> group = poolEntry.getValue();
                    if (group.size() < 2) {
                        continue;
                    }
                    // Ensure no other leaf outside this group has an overlapping upper bound.
                    boolean overlapsExternal = false;
                    for (var other : leafUpper.entrySet()) {
                        if (!group.contains(other.getKey())) {
                            for (Tuple t : other.getValue()) {
                                if (pool.contains(t)) {
                                    overlapsExternal = true;
                                    break;
                                }
                            }
                            if (overlapsExternal) {
                                break;
                            }
                        }
                    }
                    if (overlapsExternal) {
                        continue;
                    }
                    long totalScope = 0;
                    for (Sig.PrimSig leaf : group) {
                        totalScope += leafScope.get(leaf);
                    }
                    if (totalScope > pool.size()) {
                        continue;
                    }
                    List<Tuple> poolTuples = new ArrayList<>(pool.size());
                    for (Tuple t : pool) {
                        poolTuples.add(t);
                    }
                    int cursor = 0;
                    for (Sig.PrimSig leaf : group) {
                        int sc = leafScope.get(leaf);
                        Relation rel = (Relation) frame.a2k(leaf);
                        TupleSet slice = factory.noneOf(1);
                        for (int i = 0; i < sc; i++) {
                            slice.add(poolTuples.get(cursor++));
                        }
                        TupleSet lb = frame.query(false, rel, false);
                        frame.shrink(rel, lb, slice);
                        shrunkSubSigs.put(rel, sc);
                    }
                }
            }
            if (!shrunkSubSigs.isEmpty()) {
                pruneRedundantSizeFormulas(shrunkSubSigs);
            }
        }

        private static void collectTopPrimAncestors(Sig sig, Set<Sig.PrimSig> out) {
            if (sig instanceof Sig.PrimSig ps) {
                Sig.PrimSig top = ps;
                while (!top.isTopLevel()) {
                    top = top.parent;
                }
                out.add(top);
            } else if (sig instanceof Sig.SubsetSig ss) {
                for (Sig parent : ss.parents) {
                    collectTopPrimAncestors(parent, out);
                }
            }
        }

        /**
         * Removes tautological upper-scope {@code BoundsComputer.size(leaf, sc, false)}
         * formulas for concrete sub-sigs whose upper bound was shrunk to size
         * {@code <= sc}, avoiding {@code O(sc^sc)} quantifier expansion in Kodkod.
         */
        @SuppressWarnings("unchecked")
        private void pruneRedundantSizeFormulas(Map<Relation, Integer> shrunkSubSigs)
                throws ReflectiveOperationException {
            List<Formula> formulas = (List<Formula>) FORMULAS_FIELD.get(frame);
            if (formulas == null || formulas.isEmpty()) {
                return;
            }
            formulas.removeIf(f -> isRedundantUpperSizeFormula(f, shrunkSubSigs));
        }

        private static boolean isRedundantUpperSizeFormula(Formula f, Map<Relation, Integer> shrunkSubSigs) {
            if (f instanceof MultiplicityFormula mf
                    && mf.multiplicity() == Multiplicity.LONE
                    && mf.expression() instanceof Relation rel) {
                Integer sc = shrunkSubSigs.get(rel);
                return sc != null && sc <= 1;
            }
            if (!(f instanceof BinaryFormula bf) || bf.op() != FormulaOperator.OR) {
                return false;
            }
            if (!(bf.left() instanceof MultiplicityFormula leftNo)
                    || leftNo.multiplicity() != Multiplicity.NO
                    || !(leftNo.expression() instanceof Relation rel)) {
                return false;
            }
            Integer sc = shrunkSubSigs.get(rel);
            if (sc == null || sc < 2) {
                return false;
            }
            if (!(bf.right() instanceof QuantifiedFormula qf)
                    || qf.quantifier() != Quantifier.SOME
                    || qf.decls().size() != sc) {
                return false;
            }
            Set<Variable> declared = Collections.newSetFromMap(new IdentityHashMap<>());
            for (Decl d : qf.decls()) {
                if (d.multiplicity() != Multiplicity.ONE || d.expression() != rel) {
                    return false;
                }
                declared.add(d.variable());
            }
            if (!(qf.formula() instanceof ComparisonFormula cf)
                    || cf.op() != ExprCompOperator.EQUALS
                    || cf.right() != rel) {
                return false;
            }
            Set<Variable> used = Collections.newSetFromMap(new IdentityHashMap<>());
            return collectUnionVars(cf.left(), used) && used.equals(declared);
        }

        private static boolean collectUnionVars(Expression expr, Set<Variable> out) {
            if (expr instanceof Variable v) {
                out.add(v);
                return true;
            }
            if (expr instanceof BinaryExpression be && be.op() == ExprOperator.UNION) {
                return collectUnionVars(be.left(), out) && collectUnionVars(be.right(), out);
            }
            if (expr instanceof NaryExpression ne && ne.op() == ExprOperator.UNION) {
                for (Expression child : ne) {
                    if (!collectUnionVars(child, out)) {
                        return false;
                    }
                }
                return true;
            }
            return false;
        }

        private boolean hasNonAbstractIntermediate(Sig.PrimSig sig) throws Err {
            for (Sig.PrimSig child : sig.children()) {
                if (child.isAbstract == null && !child.children().isEmpty()) {
                    return true;
                }
                if (hasNonAbstractIntermediate(child)) {
                    return true;
                }
            }
            return false;
        }

        private int effectiveLeafScope(Sig.PrimSig leaf) {
            if (leaf.isOne != null || leaf.isLone != null) {
                return 1;
            }
            // Unscoped sub-sigs inherit their parent's scope in ScopeComputer.
            // A smaller global default must not truncate their atom slices.
            for (Sig.PrimSig sig = leaf; !sig.builtin; sig = sig.parent) {
                edu.mit.csail.sdg.ast.CommandScope cs = cmd.getScope(sig);
                if (cs != null) {
                    if (cs.startingScope != cs.endingScope) {
                        return -1;
                    }
                    return cs.startingScope;
                }
            }
            return cmd.overall >= 0 ? cmd.overall : 3;
        }

        private boolean tryResolveAbstract(Sig.PrimSig absSig, Set<Sig.PrimSig> resolved) throws Err {
            for (Sig.PrimSig sub : absSig.children()) {
                if (!resolved.contains(sub)) {
                    return false;
                }
            }
            List<List<Object>> blocks = new ArrayList<>();
            Set<Object> seen = new LinkedHashSet<>();
            boolean overlap = false;
            boolean allStatic = true;
            boolean allDyn = true;
            for (Sig.PrimSig sub : absSig.children()) {
                for (List<Object> block : liveBlocks.getOrDefault(sub, List.of())) {
                    blocks.add(block);
                    for (Object atom : block) {
                        if (!seen.add(atom) || sharedAtoms.contains(atom)) {
                            overlap = true;
                        }
                    }
                }
                allStatic &= staticCanonical.contains(sub);
                allDyn &= allCanonical.contains(sub);
            }
            if (overlap) {
                liveBlocks.put(absSig, seen.isEmpty() ? List.of() : List.of(List.copyOf(seen)));
            } else {
                liveBlocks.put(absSig, blocks);
                if (allStatic) {
                    staticCanonical.add(absSig);
                }
                if (allDyn) {
                    allCanonical.add(absSig);
                }
            }
            resolved.add(absSig);
            return true;
        }

        private boolean hasExclusiveAtoms(List<Object> atoms) {
            for (Object atom : atoms) {
                if (sharedAtoms.contains(atom)) {
                    return false;
                }
            }
            return true;
        }

        private void resolveConcreteChild(
                Sig.PrimSig childSig,
                Sig.PrimSig parentSig,
                long cardHigh,
                Map<Sig.PrimSig, List<Sig.Field>> rFieldsByTarget) throws Err {
            List<Object> childAtoms = leafUpperAtoms(childSig);
            if (childAtoms.size() < 2) {
                liveBlocks.put(childSig, childAtoms.isEmpty() ? List.of() : List.of(childAtoms));
                staticCanonical.add(childSig);
                allCanonical.add(childSig);
                return;
            }
            if (!hasExclusiveAtoms(childAtoms)) {
                liveBlocks.put(childSig, List.of(childAtoms));
                return;
            }
            String shortName = stripThis(childSig.label);
            List<Sig.Field> matchingR = rFieldsByTarget.getOrDefault(childSig, List.of());
            if (matchingR.size() != 1) {
                liveBlocks.put(childSig, List.of(childAtoms));
                return;
            }
            Sig.Field rField = matchingR.get(0);
            if (rField.sig != parentSig) {
                liveBlocks.put(childSig, List.of(childAtoms));
                return;
            }
            Sig.Field pField = findField(childSig, "p_" + shortName);
            if (pField == null || pField.isVariable != null) {
                liveBlocks.put(childSig, List.of(childAtoms));
                return;
            }
            Expression rExpr = frame.a2k(rField);
            Expression pExpr = frame.a2k(pField);
            if (rExpr == null || pExpr == null) {
                liveBlocks.put(childSig, List.of(childAtoms));
                return;
            }

            List<List<Object>> parentBlocks = liveBlocks.getOrDefault(parentSig, List.of());
            if (parentBlocks.isEmpty()) {
                liveBlocks.put(childSig, List.of(childAtoms));
                return;
            }

            // Mechanism 1: Static / final containment -> parent-partitioned atom binding in Kodkod bounds.
            if (rField.isVariable == null) {
                if (cardHigh < 1 || parentBlocks.size() < 2
                        || !(rExpr instanceof Relation rRel) || !(pExpr instanceof Relation pRel)) {
                    liveBlocks.put(childSig, List.of(childAtoms));
                    return;
                }
                TupleSet oldLowerR = frame.query(false, rRel, false);
                TupleSet oldLowerP = frame.query(false, pRel, false);
                if (!oldLowerR.isEmpty() || !oldLowerP.isEmpty()) {
                    liveBlocks.put(childSig, List.of(childAtoms));
                    return;
                }
                long totalParents = 0;
                for (List<Object> b : parentBlocks) {
                    totalParents += b.size();
                }
                if (totalParents == 0 || cardHigh > childAtoms.size() / totalParents) {
                    liveBlocks.put(childSig, List.of(childAtoms));
                    return;
                }
                int h = (int) cardHigh;
                TupleSet oldUpperR = frame.query(true, rRel, false);
                TupleSet oldUpperP = frame.query(true, pRel, false);
                TupleSet newUpperR = factory.noneOf(2);
                TupleSet newUpperP = factory.noneOf(2);
                List<List<Object>> childBlocks = new ArrayList<>(parentBlocks.size());
                int cursor = 0;
                for (List<Object> pBlock : parentBlocks) {
                    int sliceSize = pBlock.size() * h;
                    List<Object> cSlice = List.copyOf(childAtoms.subList(cursor, cursor + sliceSize));
                    cursor += sliceSize;
                    childBlocks.add(cSlice);
                    for (Object pAtom : pBlock) {
                        for (Object cAtom : cSlice) {
                            Tuple rp = factory.tuple(pAtom, cAtom);
                            if (oldUpperR.contains(rp)) {
                                newUpperR.add(rp);
                            }
                            Tuple pr = factory.tuple(cAtom, pAtom);
                            if (oldUpperP.contains(pr)) {
                                newUpperP.add(pr);
                            }
                        }
                    }
                }
                shrinkRelationUpper(rRel, oldLowerR, newUpperR);
                shrinkRelationUpper(pRel, oldLowerP, newUpperP);
                liveBlocks.put(childSig, childBlocks);
                boolean allSingletons = h == 1 && allBlocksSingleton(parentBlocks);
                if (allSingletons && staticCanonical.contains(parentSig)) {
                    staticCanonical.add(childSig);
                }
                if (allSingletons && allCanonical.contains(parentSig)) {
                    allCanonical.add(childSig);
                }
                return;
            }

            // Mechanism 2: Mutable containment with card <= 1 and all-distinguished parent atoms ->
            // pure-future first-appearance sibling-slot ordering, tie-broken by parent order.
            if (cardHigh == 1 && allCanonical.contains(parentSig) && allBlocksSingleton(parentBlocks)) {
                List<Object> parentAtoms = new ArrayList<>(parentBlocks.size());
                for (List<Object> b : parentBlocks) {
                    parentAtoms.add(b.get(0));
                }
                // Narrow rRel/pRel if parentSig had unreachable excess atoms outside parentAtoms.
                if (rExpr instanceof Relation rRel && pExpr instanceof Relation pRel) {
                    TupleSet oldLowerR = frame.query(false, rRel, false);
                    TupleSet oldLowerP = frame.query(false, pRel, false);
                    TupleSet oldUpperR = frame.query(true, rRel, false);
                    if (oldLowerR.isEmpty() && oldLowerP.isEmpty()
                            && oldUpperR.size() > (long) parentAtoms.size() * childAtoms.size()) {
                        TupleSet oldUpperP = frame.query(true, pRel, false);
                        TupleSet newUpperR = factory.noneOf(2);
                        TupleSet newUpperP = factory.noneOf(2);
                        for (Object pAtom : parentAtoms) {
                            for (Object cAtom : childAtoms) {
                                Tuple rp = factory.tuple(pAtom, cAtom);
                                if (oldUpperR.contains(rp)) {
                                    newUpperR.add(rp);
                                }
                                Tuple pr = factory.tuple(cAtom, pAtom);
                                if (oldUpperP.contains(pr)) {
                                    newUpperP.add(pr);
                                }
                            }
                        }
                        shrinkRelationUpper(rRel, oldLowerR, newUpperR);
                        shrinkRelationUpper(pRel, oldLowerP, newUpperP);
                    }
                }
                // Register singleton constant relations for every child atom up front so
                // SymmetryDetector places each ordered atom in its own singleton class and
                // never generates a conflicting automatic lex-leader SBP on childSig.
                for (Object cAtom : childAtoms) {
                    atomConstant(cAtom);
                }
                if (parentAtoms.size() >= 2) {
                    parentOrder(parentSig, parentAtoms);
                }
                temporalTasks.add(new TemporalOrderTask(childSig, parentSig, rExpr, pExpr, childAtoms, parentAtoms));
                List<List<Object>> singletonChildBlocks = new ArrayList<>(childAtoms.size());
                for (Object cAtom : childAtoms) {
                    singletonChildBlocks.add(List.of(cAtom));
                }
                liveBlocks.put(childSig, singletonChildBlocks);
                allCanonical.add(childSig);
                return;
            }

            liveBlocks.put(childSig, List.of(childAtoms));
        }

        private void shrinkRelationUpper(Relation rel, TupleSet lower, TupleSet newUpper) throws Err {
            Expression upperSymb = bounds.upperSymbBound(rel);
            bounds.relations().remove(rel);
            bounds.bound(rel, lower, newUpper);
            if (upperSymb != null) {
                Formula typing = rel.in(upperSymb);
                frame.addFormula(rel.isVariable() ? typing.always() : typing, Pos.UNKNOWN);
            }
        }

        void emitTemporalOrdering() throws Err {
            for (TemporalOrderTask task : temporalTasks) {
                Relation orderRel = task.parentAtoms().size() >= 2
                        ? parentOrder(task.parentSig(), task.parentAtoms())
                        : null;
                List<Object> atoms = task.childAtoms();
                for (int i = 1; i < atoms.size(); i++) {
                    Relation prevAtom = atomConstant(atoms.get(i - 1));
                    Relation currAtom = atomConstant(atoms.get(i));
                    Formula prevAlive = task.rExpr().join(prevAtom).some();
                    Formula currAlive = task.rExpr().join(currAtom).some();
                    Formula order;
                    if (orderRel == null) {
                        // Single parent, card <= 1: prevAlive and currAlive cannot hold simultaneously.
                        // Pure-future LTL: prev must appear before curr can ever appear.
                        order = prevAlive.releases(currAlive.implies(prevAlive));
                    } else {
                        // Multiple distinguished parents, card <= 1:
                        // Either prev appears strictly before curr, or both first-appear together
                        // with parent(prev) < parent(curr), or curr never appears.
                        Formula ok = prevAtom.join(task.pExpr())
                                .product(currAtom.join(task.pExpr()))
                                .in(orderRel);
                        order = prevAlive.and(currAlive.implies(ok))
                                .releases(currAlive.implies(prevAlive.and(ok)));
                    }
                    frame.addFormula(order, Pos.UNKNOWN);
                }
            }
        }

        void emitTraceSpecs(List<TraceSpec> traceSpecs) throws Err {
            Expression aliveExpr = computeAliveExpr();
            for (TraceSpec spec : traceSpecs) {
                Formula compiled = compileTraceSpec(spec, aliveExpr);
                frame.addFormula(spec.positive() ? compiled : compiled.not(), Pos.UNKNOWN);
            }
        }

        private Expression computeAliveExpr() throws Err {
            Expression alive = null;
            for (Sig sig : sigs) {
                for (Sig.Field field : sig.getFields()) {
                    if (isContainmentField(sig, field)) {
                        Expression children = Expression.UNIV.join(frame.a2k(field));
                        alive = alive == null ? children : alive.union(children);
                    }
                }
            }
            return alive;
        }

        private record VarEntry(int id, Variable var, Sig.PrimSig sig) {
        }

        private Formula compileTraceSpec(TraceSpec spec, Expression aliveExpr) throws Err {
            int obsCount = spec.observables().size();
            int stateCount = spec.stateTuples().isEmpty() ? 0 : spec.stateTuples().get(0).size();
            if (obsCount == 0 || (stateCount == 0 && !spec.withLoop())) {
                return Formula.TRUE;
            }
            Set<Sig.PrimSig> basePinned = spec.fullTrace() ? allCanonical : staticCanonical;
            Set<Sig.PrimSig> pinnedSigs = resolvePinnedSigs(spec, basePinned);
            if (pinnedSigs == null) {
                return Formula.FALSE;
            }
            Map<Object, VarEntry> varsByAtom = new LinkedHashMap<>();
            List<VarEntry> allVars = new ArrayList<>();
            List<Formula> fieldFormulas = new ArrayList<>(obsCount);
            List<Set<Integer>> fieldVarIds = new ArrayList<>(obsCount);
            List<Formula> zeroVarConjuncts = new ArrayList<>();

            for (int f = 0; f < obsCount; f++) {
                Observable obs = spec.observables().get(f);
                Expression obsExpr = toKodkod(obs, aliveExpr);
                List<List<TupleRef>> perState = spec.stateTuples().get(f);
                Set<Integer> usedVars = new LinkedHashSet<>();

                if (stateCount > 0) {
                    Formula chain = null;
                    for (int s = stateCount - 1; s >= 0; s--) {
                        Expression valExpr = null;
                        for (TupleRef tuple : perState.get(s)) {
                            Expression tupleExpr = null;
                            for (AtomRef atom : tuple.atoms()) {
                                Expression aExpr = resolveAtomExpr(atom, pinnedSigs, varsByAtom, allVars, usedVars);
                                tupleExpr = tupleExpr == null ? aExpr : tupleExpr.product(aExpr);
                            }
                            valExpr = valExpr == null ? tupleExpr : valExpr.union(tupleExpr);
                        }
                        Formula eq = valExpr == null ? obsExpr.no() : obsExpr.eq(valExpr);
                        chain = chain == null ? eq : eq.and(chain.after());
                    }
                    if (usedVars.isEmpty()) {
                        zeroVarConjuncts.add(chain);
                    } else {
                        fieldFormulas.add(chain);
                        fieldVarIds.add(usedVars);
                    }
                }
                if (spec.withLoop()) {
                    // Periodicity has zero atom variables, so it always sits outside existential quantifiers.
                    Formula periodic = obsExpr.eq(repeatPrime(obsExpr, spec.length() - spec.loop())).always();
                    zeroVarConjuncts.add(repeatAfter(periodic, spec.loop()));
                }
            }

            if (allVars.isEmpty()) {
                return andAll(zeroVarConjuncts);
            }

            // Build distinctness-closed variable clusters (union-find over distinctness edges).
            int varCount = allVars.size();
            int[] parent = new int[varCount];
            for (int i = 0; i < varCount; i++) {
                parent[i] = i;
            }
            List<int[]> distinctPairs = new ArrayList<>();
            Map<Sig.PrimSig, List<VarEntry>> byTopSig = new IdentityHashMap<>();
            for (VarEntry v : allVars) {
                byTopSig.computeIfAbsent(topLevelSig(v.sig()), k -> new ArrayList<>()).add(v);
            }
            for (List<VarEntry> group : byTopSig.values()) {
                for (int i = 0; i < group.size(); i++) {
                    VarEntry vi = group.get(i);
                    for (int j = i + 1; j < group.size(); j++) {
                        VarEntry vj = group.get(j);
                        if (vi.sig() == vj.sig()
                                || vi.sig().isSameOrDescendentOf(vj.sig())
                                || vj.sig().isSameOrDescendentOf(vi.sig())) {
                            distinctPairs.add(new int[]{vi.id(), vj.id()});
                            union(parent, vi.id(), vj.id());
                        }
                    }
                }
            }

            Map<Integer, List<VarEntry>> clusterVars = new LinkedHashMap<>();
            for (VarEntry v : allVars) {
                clusterVars.computeIfAbsent(find(parent, v.id()), k -> new ArrayList<>()).add(v);
            }
            Map<Integer, List<Formula>> clusterDistinct = new HashMap<>();
            for (int[] pair : distinctPairs) {
                int root = find(parent, pair[0]);
                Formula neq = allVars.get(pair[0]).var().eq(allVars.get(pair[1]).var()).not();
                clusterDistinct.computeIfAbsent(root, k -> new ArrayList<>()).add(neq);
            }

            // Map each cluster to the field formulas that mention it.
            Map<Integer, Set<Integer>> clusterToFields = new LinkedHashMap<>();
            List<Set<Integer>> fieldToClusters = new ArrayList<>(fieldFormulas.size());
            for (int fi = 0; fi < fieldFormulas.size(); fi++) {
                Set<Integer> cs = new LinkedHashSet<>();
                for (int vid : fieldVarIds.get(fi)) {
                    int root = find(parent, vid);
                    cs.add(root);
                    clusterToFields.computeIfAbsent(root, k -> new LinkedHashSet<>()).add(fi);
                }
                fieldToClusters.add(cs);
            }

            // Phase 1: Push clusters used by only a single field formula inside that field formula.
            Set<Integer> pushedClusters = new HashSet<>();
            for (int fi = 0; fi < fieldFormulas.size(); fi++) {
                List<VarEntry> localVars = new ArrayList<>();
                List<Formula> localDistinct = new ArrayList<>();
                for (int cid : new ArrayList<>(fieldToClusters.get(fi))) {
                    if (clusterToFields.get(cid).size() == 1) {
                        pushedClusters.add(cid);
                        fieldToClusters.get(fi).remove(cid);
                        localVars.addAll(clusterVars.get(cid));
                        localDistinct.addAll(clusterDistinct.getOrDefault(cid, List.of()));
                    }
                }
                if (!localVars.isEmpty()) {
                    List<Formula> body = new ArrayList<>(localDistinct.size() + 1);
                    body.addAll(localDistinct);
                    body.add(fieldFormulas.get(fi));
                    fieldFormulas.set(fi, andAll(body).forSome(makeDecls(localVars)));
                }
            }

            // Phase 2: Connected components over remaining outer clusters and field formulas.
            List<Formula> topConjuncts = new ArrayList<>(zeroVarConjuncts);
            boolean[] visitedField = new boolean[fieldFormulas.size()];
            Set<Integer> visitedCluster = new HashSet<>(pushedClusters);
            for (int fi = 0; fi < fieldFormulas.size(); fi++) {
                if (visitedField[fi]) {
                    continue;
                }
                if (fieldToClusters.get(fi).isEmpty()) {
                    visitedField[fi] = true;
                    topConjuncts.add(fieldFormulas.get(fi));
                    continue;
                }
                List<Formula> compFields = new ArrayList<>();
                List<VarEntry> compVars = new ArrayList<>();
                List<Formula> compDistinct = new ArrayList<>();
                Deque<Integer> fieldQueue = new ArrayDeque<>();
                visitedField[fi] = true;
                fieldQueue.add(fi);
                while (!fieldQueue.isEmpty()) {
                    int curField = fieldQueue.removeFirst();
                    compFields.add(fieldFormulas.get(curField));
                    for (int cid : fieldToClusters.get(curField)) {
                        if (visitedCluster.add(cid)) {
                            compVars.addAll(clusterVars.get(cid));
                            compDistinct.addAll(clusterDistinct.getOrDefault(cid, List.of()));
                            for (int nextField : clusterToFields.get(cid)) {
                                if (!visitedField[nextField]) {
                                    visitedField[nextField] = true;
                                    fieldQueue.add(nextField);
                                }
                            }
                        }
                    }
                }
                List<Formula> body = new ArrayList<>(compDistinct.size() + compFields.size());
                body.addAll(compDistinct);
                body.addAll(compFields);
                topConjuncts.add(andAll(body).forSome(makeDecls(compVars)));
            }
            return andAll(topConjuncts);
        }

        private Expression toKodkod(Observable obs, Expression aliveExpr) throws Err {
            return switch (obs) {
                case Observable.SigObs s -> frame.a2k(s.sig());
                case Observable.FieldObs f -> {
                    Expression fieldExpr = frame.a2k(f.field());
                    yield f.restrictToAlive() && aliveExpr != null
                            ? aliveExpr.product(Expression.UNIV).intersection(fieldExpr)
                            : fieldExpr;
                }
            };
        }

        /**
         * Validates that every captured atom in {@code spec} can be represented in the
         * current solve and computes the subset of {@code basePinned} signatures safe
         * to pin to concrete constants. If any pinned signature references an atom
         * outside its current upper bound (for example, after shrinking a scope without
         * re-resolving), that signature hierarchy is unpinned for {@code spec} so all
         * of its atoms become existential variables with full pairwise distinctness.
         * Returns {@code null} when {@code spec} references a builtin atom or
         * zero-scope signature absent from this universe ({@link Formula#FALSE}).
         */
        private Set<Sig.PrimSig> resolvePinnedSigs(TraceSpec spec, Set<Sig.PrimSig> basePinned) throws Err {
            Set<Sig.PrimSig> pinned = Collections.newSetFromMap(new IdentityHashMap<>());
            if (spec.allowPinning()) {
                pinned.addAll(basePinned);
            }
            Set<Sig.PrimSig> unpinnedTops = Collections.newSetFromMap(new IdentityHashMap<>());
            Set<Sig.PrimSig> referencedNonBuiltin = Collections.newSetFromMap(new IdentityHashMap<>());
            for (List<List<TupleRef>> perState : spec.stateTuples()) {
                for (List<TupleRef> state : perState) {
                    for (TupleRef tuple : state) {
                        for (AtomRef atom : tuple.atoms()) {
                            Sig.PrimSig sig = atom.sig();
                            if (sig.isOne != null && sig.isVariable == null) {
                                continue;
                            }
                            if (sig == Sig.SIGINT || sig == Sig.SEQIDX) {
                                int val = Integer.parseInt(atom.atom().toString());
                                if (!bounds.ints().contains(val)) {
                                    return null;
                                }
                                continue;
                            }
                            if (sig.builtin) {
                                if (!factory.universe().contains(atom.atom())) {
                                    return null;
                                }
                                continue;
                            }
                            Optional<Set<Object>> upper = sigUpperAtoms(sig);
                            if (upper.isPresent() && upper.get().isEmpty()) {
                                return null;
                            }
                            referencedNonBuiltin.add(sig);
                            if (pinned.contains(sig)
                                    && (!factory.universe().contains(atom.atom())
                                            || upper.isEmpty() || !upper.get().contains(atom.atom()))) {
                                unpinnedTops.add(topLevelSig(sig));
                            }
                        }
                    }
                }
            }
            if (!unpinnedTops.isEmpty()) {
                pinned.removeIf(s -> unpinnedTops.contains(topLevelSig(s)));
            }
            if (!pinned.isEmpty()) {
                List<Sig.PrimSig> unpinnedRefs = new ArrayList<>();
                for (Sig.PrimSig ref : referencedNonBuiltin) {
                    if (!pinned.contains(ref)) {
                        unpinnedRefs.add(ref);
                    }
                }
                if (!unpinnedRefs.isEmpty()) {
                    pinned.removeIf(p -> {
                        for (Sig.PrimSig u : unpinnedRefs) {
                            if (p == u || p.isSameOrDescendentOf(u) || u.isSameOrDescendentOf(p)) {
                                return true;
                            }
                        }
                        return false;
                    });
                }
            }
            return pinned;
        }

        private Optional<Set<Object>> sigUpperAtoms(Sig.PrimSig sig) throws Err {
            Optional<Set<Object>> cached = sigUpperAtomCache.get(sig);
            if (cached != null) {
                return cached;
            }
            Set<Object> atoms = new HashSet<>();
            Optional<Set<Object>> result = collectRelationUpperAtoms(frame.a2k(sig), atoms)
                    ? Optional.of(atoms)
                    : Optional.empty();
            sigUpperAtomCache.put(sig, result);
            return result;
        }

        private boolean collectRelationUpperAtoms(Expression expr, Set<Object> out) throws Err {
            if (expr == null || expr == Expression.NONE) {
                return true;
            }
            if (expr instanceof Relation rel) {
                TupleSet ub = frame.query(true, rel, false);
                if (ub != null) {
                    for (Tuple t : ub) {
                        out.add(t.atom(0));
                    }
                }
                return true;
            }
            if (expr instanceof BinaryExpression be && be.op() == ExprOperator.UNION) {
                return collectRelationUpperAtoms(be.left(), out) && collectRelationUpperAtoms(be.right(), out);
            }
            if (expr instanceof NaryExpression ne && ne.op() == ExprOperator.UNION) {
                for (Expression child : ne) {
                    if (!collectRelationUpperAtoms(child, out)) {
                        return false;
                    }
                }
                return true;
            }
            return false;
        }

        private static Sig.PrimSig topLevelSig(Sig.PrimSig sig) {
            Sig.PrimSig top = sig;
            while (!top.isTopLevel()) {
                top = top.parent;
            }
            return top;
        }

        private Expression resolveAtomExpr(
                AtomRef atom,
                Set<Sig.PrimSig> pinnedSigs,
                Map<Object, VarEntry> varsByAtom,
                List<VarEntry> allVars,
                Set<Integer> usedVars) throws Err {
            Sig.PrimSig sig = atom.sig();
            if (sig.isOne != null && sig.isVariable == null) {
                return frame.a2k(sig);
            }
            if (sig == Sig.SIGINT || sig == Sig.SEQIDX) {
                return IntConstant.constant(Integer.parseInt(atom.atom().toString())).toExpression();
            }
            if (sig.builtin) {
                return atomConstant(atom.atom());
            }
            if (pinnedSigs.contains(sig)) {
                return atomConstant(atom.atom());
            }
            VarEntry entry = varsByAtom.get(atom.atom());
            if (entry == null) {
                int id = allVars.size();
                entry = new VarEntry(id, Variable.unary("atom" + id), sig);
                varsByAtom.put(atom.atom(), entry);
                allVars.add(entry);
            }
            usedVars.add(entry.id());
            return entry.var();
        }

        private Decls makeDecls(List<VarEntry> vars) throws Err {
            Decls decls = null;
            for (VarEntry v : vars) {
                Decl d = v.var().oneOf(frame.a2k(v.sig()));
                decls = decls == null ? d : decls.and(d);
            }
            return decls;
        }

        private Relation atomConstant(Object atom) throws Err {
            Relation existing = atomConstants.get(atom);
            if (existing != null) {
                return existing;
            }
            TupleSet ts = factory.setOf(factory.tuple(atom));
            Relation rel = frame.addRel("clafer_sym_a" + syntheticRelCounter++, ts, ts, false);
            atomConstants.put(atom, rel);
            return rel;
        }

        private Relation parentOrder(Sig.PrimSig parentSig, List<Object> orderedParents) throws Err {
            Relation existing = parentOrders.get(parentSig);
            if (existing != null) {
                return existing;
            }
            TupleSet ts = factory.noneOf(2);
            for (int i = 0; i < orderedParents.size(); i++) {
                Object pi = orderedParents.get(i);
                for (int j = i + 1; j < orderedParents.size(); j++) {
                    ts.add(factory.tuple(pi, orderedParents.get(j)));
                }
            }
            Relation rel = frame.addRel("clafer_sym_ord" + syntheticRelCounter++, ts, ts, false);
            parentOrders.put(parentSig, rel);
            return rel;
        }

        private List<Object> leafUpperAtoms(Sig.PrimSig sig) throws Err {
            Expression expr = frame.a2k(sig);
            if (!(expr instanceof Relation rel)) {
                return List.of();
            }
            TupleSet ub = frame.query(true, rel, false);
            if (ub == null || ub.isEmpty()) {
                return List.of();
            }
            List<Object> atoms = new ArrayList<>(ub.size());
            for (Tuple t : ub) {
                atoms.add(t.atom(0));
            }
            return atoms;
        }

        private static boolean allBlocksSingleton(List<List<Object>> blocks) {
            for (List<Object> b : blocks) {
                if (b.size() != 1) {
                    return false;
                }
            }
            return !blocks.isEmpty();
        }

        private static Sig.Field findField(Sig sig, String label) {
            for (Sig.Field f : sig.getFields()) {
                if (f.label.equals(label)) {
                    return f;
                }
            }
            return null;
        }

        private static boolean isContainmentField(Sig sig, Sig.Field field) {
            return field.label.startsWith("r_") && !field.label.equals(stripThis(sig.label) + "_ref");
        }

        private static String stripThis(String label) {
            return label.startsWith("this/") ? label.substring(5) : label;
        }

        private static Expression repeatPrime(Expression e, int n) {
            Expression cur = e;
            for (int i = 0; i < n; i++) {
                cur = cur.prime();
            }
            return cur;
        }

        private static Formula repeatAfter(Formula f, int n) {
            Formula cur = f;
            for (int i = 0; i < n; i++) {
                cur = cur.after();
            }
            return cur;
        }

        private static Formula andAll(List<Formula> formulas) {
            if (formulas.isEmpty()) {
                return Formula.TRUE;
            }
            if (formulas.size() == 1) {
                return formulas.get(0);
            }
            return Formula.and(formulas);
        }

        private static int find(int[] parent, int x) {
            while (parent[x] != x) {
                parent[x] = parent[parent[x]];
                x = parent[x];
            }
            return x;
        }

        private static void union(int[] parent, int a, int b) {
            int ra = find(parent, a);
            int rb = find(parent, b);
            if (ra != rb) {
                parent[rb] = ra;
            }
        }
    }
}
