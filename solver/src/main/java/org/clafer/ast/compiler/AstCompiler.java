package org.clafer.ast.compiler;

import gnu.trove.list.array.TIntArrayList;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.PrimitiveIterator;
import java.util.Set;
import java.util.stream.Collectors;
import org.clafer.assertion.Assertion;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstArithm;
import org.clafer.ast.AstBoolArithm;
import org.clafer.ast.AstBoolExpr;
import org.clafer.ast.AstCard;
import org.clafer.ast.AstChildRelation;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstCompare;
import org.clafer.ast.AstConcat;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstConnected;
import org.clafer.ast.AstConstant;
import org.clafer.ast.AstDecimalConstant;
import org.clafer.ast.AstConstraint;
import org.clafer.ast.AstDecl;
import org.clafer.ast.AstDifference;
import org.clafer.ast.AstDomainRestriction;
import org.clafer.ast.AstDowncast;
import org.clafer.ast.AstException;
import org.clafer.ast.AstExpr;
import org.clafer.ast.AstGlobal;
import org.clafer.ast.AstIfThenElse;
import org.clafer.ast.AstDecimalClafer;
import org.clafer.ast.AstIntClafer;
import org.clafer.ast.AstIntersection;
import org.clafer.ast.AstInverse;
import org.clafer.ast.AstJoin;
import org.clafer.ast.AstJoinParent;
import org.clafer.ast.AstJoinRef;
import org.clafer.ast.AstLength;
import org.clafer.ast.AstLocal;
import org.clafer.ast.AstMax;
import org.clafer.ast.AstMembership;
import org.clafer.ast.AstMin;
import org.clafer.ast.AstMinus;
import org.clafer.ast.AstMod;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstNot;
import org.clafer.ast.AstParentRelation;
import org.clafer.ast.AstPrefix;
import org.clafer.ast.AstProduct;
import org.clafer.ast.AstQuantify;
import org.clafer.ast.AstFilteredAggregate;
import org.clafer.ast.AstQuantify.Quantifier;
import org.clafer.ast.AstRangeRestriction;
import org.clafer.ast.AstRef;
import org.clafer.ast.AstRefRelation;
import org.clafer.ast.AstSetExpr;
import org.clafer.ast.AstSetTest;
import org.clafer.ast.AstStringClafer;
import org.clafer.ast.AstStringConstant;
import org.clafer.ast.AstSuffix;
import org.clafer.ast.AstSum;
import org.clafer.ast.AstTernary;
import org.clafer.ast.AstThis;
import org.clafer.ast.AstTransitiveClosure;
import org.clafer.ast.AstUnion;
import org.clafer.ast.AstUpcast;
import org.clafer.ast.AstUtil;
import org.clafer.ast.Card;
import org.clafer.ast.JoinSetWithStringException;
import org.clafer.ast.ProductType;
import org.clafer.ast.analysis.AbstractOffsetAnalyzer;
import org.clafer.ast.analysis.Analysis;
import org.clafer.ast.analysis.Analyzer;
import org.clafer.ast.analysis.CardAnalyzer;
import org.clafer.ast.analysis.Format;
import org.clafer.ast.analysis.FormatAnalyzer;
import org.clafer.ast.analysis.FunctionalPartition;
import org.clafer.ast.analysis.GlobalCardAnalyzer;
import org.clafer.ast.analysis.InverseAnalyzer;
import org.clafer.ast.analysis.OptimizerAnalyzer;
import org.clafer.ast.analysis.PartialIntAnalyzer;
import org.clafer.ast.analysis.PartialSolution;
import org.clafer.ast.analysis.PartialSolutionAnalyzer;
import org.clafer.ast.analysis.PartitionAnalyzer;
import org.clafer.ast.analysis.ScopeAnalyzer;
import org.clafer.ast.analysis.SymmetryAnalyzer;
import org.clafer.ast.analysis.Type;
import org.clafer.ast.analysis.TypeAnalyzer;
import org.clafer.collection.DisjointSets;
import org.clafer.collection.Either;
import org.clafer.collection.Monoid;
import org.clafer.collection.Pair;
import org.clafer.collection.Triple;
import org.clafer.common.IntegerRangeException;
import org.clafer.common.Check;
import org.clafer.common.UnsatisfiableException;
import org.clafer.common.Util;
import org.clafer.domain.Domain;
import org.clafer.domain.Domains;
import static org.clafer.domain.Domains.EmptyDomain;
import static org.clafer.domain.Domains.boundDomain;
import static org.clafer.domain.Domains.constantDomain;
import static org.clafer.domain.Domains.enumDomain;
import static org.clafer.domain.Domains.fromToDomain;
import org.clafer.graph.GraphUtil;
import org.clafer.graph.KeyGraph;
import org.clafer.graph.Vertex;
import org.clafer.ir.IrAnd;
import org.clafer.ir.IrBoolExpr;
import org.clafer.ir.IrBoolVar;
import org.clafer.ir.IrCompare;
import org.clafer.ir.IrContainsSetTernary;
import org.clafer.ir.IrDecimalArithm;
import org.clafer.ir.IrExpr;
import org.clafer.ir.IrIntArrayExpr;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrJoinFunction;
import org.clafer.ir.IrJoinRelation;
import org.clafer.ir.IrMask;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrOffset;
import org.clafer.ir.IrSetArrayExpr;
import org.clafer.ir.IrSetArrayVar;
import org.clafer.ir.IrSetDifference;
import org.clafer.ir.IrSetElement;
import org.clafer.ir.IrSetExpr;
import org.clafer.ir.IrSetIntersection;
import org.clafer.ir.IrSetTernary;
import org.clafer.ir.IrSetUnion;
import org.clafer.ir.IrSetVar;
import org.clafer.ir.IrSingleton;
import org.clafer.ir.IrStringExpr;
import org.clafer.ir.IrStringVar;
import org.clafer.ir.IrUtil;
import org.clafer.ir.IrVar;
import static org.clafer.ir.Irs.EmptySet;
import static org.clafer.ir.Irs.EmptyString;
import static org.clafer.ir.Irs.False;
import static org.clafer.ir.Irs.One;
import static org.clafer.ir.Irs.True;
import static org.clafer.ir.Irs.Zero;
import static org.clafer.ir.Irs.acyclic;
import static org.clafer.ir.Irs.add;
import static org.clafer.ir.Irs.allDifferent;
import static org.clafer.ir.Irs.and;
import static org.clafer.ir.Irs.array;
import static org.clafer.ir.Irs.binPacking;
import static org.clafer.ir.Irs.bool;
import static org.clafer.ir.Irs.boolChannel;
import static org.clafer.ir.Irs.boundInt;
import static org.clafer.ir.Irs.card;
import static org.clafer.ir.Irs.compare;
import static org.clafer.ir.Irs.concat;
import static org.clafer.ir.Irs.constant;
import static org.clafer.ir.Irs.count;
import static org.clafer.ir.Irs.countNotEqual;
import static org.clafer.ir.Irs.difference;
import static org.clafer.ir.Irs.decimalArithm;
import static org.clafer.ir.Irs.div;
import static org.clafer.ir.Irs.domainInt;
import static org.clafer.ir.Irs.domainRestriction;
import static org.clafer.ir.Irs.element;
import static org.clafer.ir.Irs.enumInt;
import static org.clafer.ir.Irs.equal;
import static org.clafer.ir.Irs.filterNotEqual;
import static org.clafer.ir.Irs.get;
import static org.clafer.ir.Irs.greaterThan;
import static org.clafer.ir.Irs.greaterThanEqual;
import static org.clafer.ir.Irs.ifOnlyIf;
import static org.clafer.ir.Irs.ifThenElse;
import static org.clafer.ir.Irs.implies;
import static org.clafer.ir.Irs.intChannel;
import static org.clafer.ir.Irs.intersection;
import static org.clafer.ir.Irs.inverse;
import static org.clafer.ir.Irs.joinFunction;
import static org.clafer.ir.Irs.joinRelation;
import static org.clafer.ir.Irs.length;
import static org.clafer.ir.Irs.lessThan;
import static org.clafer.ir.Irs.lessThanEqual;
import static org.clafer.ir.Irs.lone;
import static org.clafer.ir.Irs.mask;
import static org.clafer.ir.Irs.max;
import static org.clafer.ir.Irs.member;
import static org.clafer.ir.Irs.min;
import static org.clafer.ir.Irs.minus;
import static org.clafer.ir.Irs.mod;
import static org.clafer.ir.Irs.mul;
import static org.clafer.ir.Irs.requireExactIntDomain;
import static org.clafer.ir.Irs.not;
import static org.clafer.ir.Irs.notEqual;
import static org.clafer.ir.Irs.notMember;
import static org.clafer.ir.Irs.offset;
import static org.clafer.ir.Irs.one;
import static org.clafer.ir.Irs.or;
import static org.clafer.ir.Irs.prefix;
import static org.clafer.ir.Irs.rangeRestriction;
import static org.clafer.ir.Irs.selectN;
import static org.clafer.ir.Irs.set;
import static org.clafer.ir.Irs.singleton;
import static org.clafer.ir.Irs.snoc;
import static org.clafer.ir.Irs.sort;
import static org.clafer.ir.Irs.sortChannel;
import static org.clafer.ir.Irs.sortStrict;
import static org.clafer.ir.Irs.string;
import static org.clafer.ir.Irs.sub;
import static org.clafer.ir.Irs.subarray;
import static org.clafer.ir.Irs.subsetEq;
import static org.clafer.ir.Irs.suffix;
import static org.clafer.ir.Irs.sum;
import static org.clafer.ir.Irs.ternary;
import static org.clafer.ir.Irs.transitiveClosure;
import static org.clafer.ir.Irs.union;
import static org.clafer.ir.Irs.unionDisjoint;
import static org.clafer.ir.Irs.xor;
import org.clafer.ir.Product;
import org.clafer.ir.Sum;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;

/**
 * Compile from AST to IR.
 *
 * @author jimmy
 */
public class AstCompiler {

    public static final Analyzer[] DefaultAnalyzers = new Analyzer[]{
        new TypeAnalyzer(),
        new InverseAnalyzer(),
        new PartitionAnalyzer(),
        new GlobalCardAnalyzer(),
        new ScopeAnalyzer(),
        new CardAnalyzer(),
        new FormatAnalyzer(),
        new AbstractOffsetAnalyzer(),
        new OptimizerAnalyzer(),
        new PartialSolutionAnalyzer(),
        // Reanalyze types
        new TypeAnalyzer(),
        PartialIntAnalyzer::analyze,
        new SymmetryAnalyzer()
    };
    private final Analysis analysis;
    private final IrModule module;
    private final List<Symmetry> symmetries = new ArrayList<>();
    private final boolean fullSymmetryBreaking;

    private AstCompiler(AstModel model, Scope scope, IrModule module, Analyzer[] analyzers, boolean fullSymmetryBreaking) {
        this(model, scope, new Objective[0], module, analyzers, fullSymmetryBreaking);
    }

    private AstCompiler(AstModel model, Scope scope, Objective[] objectives, IrModule module, Analyzer[] analyzers, boolean fullSymmetryBreaking) {
        this.analysis = Analysis.analyze(model, scope, objectives, analyzers);
        this.module = Check.notNull(module);
        this.fullSymmetryBreaking = fullSymmetryBreaking;
    }

    private AstCompiler(AstModel model, Scope scope, Assertion[] assertions, IrModule module, Analyzer[] analyzers, boolean fullSymmetryBreaking) {
        this.analysis = Analysis.analyze(model, scope, assertions, analyzers);
        this.module = Check.notNull(module);
        this.fullSymmetryBreaking = fullSymmetryBreaking;
    }

    public static AstSolutionMap compile(AstModel in, Scope scope, IrModule out, boolean fullSymmetryBreaking) {
        return compile(in, scope, out, DefaultAnalyzers, fullSymmetryBreaking);
    }

    public static AstSolutionMap compile(AstModel in, Scope scope, IrModule out, Analyzer[] analyzers, boolean fullSymmetryBreaking) {
        AstCompiler compiler = new AstCompiler(in, scope, out, analyzers, fullSymmetryBreaking);
        return compiler.compile();
    }

    public static AstSolutionMap compile(AstModel in, Scope scope, Objective[] objectives, IrModule out, boolean fullSymmetryBreaking) {
        return compile(in, scope, objectives, out, DefaultAnalyzers, fullSymmetryBreaking);
    }

    public static AstSolutionMap compile(AstModel in, Scope scope, Objective[] objectives, IrModule out, Analyzer[] analyzers, boolean fullSymmetryBreaking) {
        AstCompiler compiler = new AstCompiler(in, scope, objectives,
                out, analyzers, fullSymmetryBreaking);
        return compiler.compile();
    }

    public static AstSolutionMap compile(AstModel in, Scope scope, Assertion[] assertions, IrModule out, boolean fullSymmetryBreaking) {
        return compile(in, scope, assertions, out, DefaultAnalyzers, fullSymmetryBreaking);
    }

    public static AstSolutionMap compile(AstModel in, Scope scope, Assertion[] assertions, IrModule out, Analyzer[] analyzers, boolean fullSymmetryBreaking) {
        AstCompiler compiler = new AstCompiler(in, scope, assertions,
                out, analyzers, fullSymmetryBreaking);
        return compiler.compile();
    }

    /**
     * @return the order to initialize regular variables
     */
    private List<AstClafer> initOrder() {
        List<AstAbstractClafer> abstractClafers = analysis.getAbstractClafers();
        List<AstConcreteClafer> concreteClafers = analysis.getConcreteClafers();

        KeyGraph<AstClafer> dependency = new KeyGraph<>();
        for (AstAbstractClafer abstractClafer : abstractClafers) {
            Vertex<AstClafer> node = dependency.getVertex(abstractClafer);
            abstractClafer.getSubs().stream().map(dependency::getVertex).forEach(node::addNeighbour);
        }
        for (AstConcreteClafer concreteClafer : concreteClafers) {
            Vertex<AstClafer> node = dependency.getVertex(concreteClafer);
            if (Format.ParentGroup.equals(getFormat(concreteClafer))
                    || Format.SingletonGroup.equals(getFormat(concreteClafer))) {
                /*
                 * Low group does not create the dependency because it does not
                 * require the parent to initialize first. This allows for
                 * models like the one below.
                 *
                 * abstract Path
                 *     p : Path ?
                 *
                 * If the "?" were a fixed cardinality instead, then an
                 * exception will occur, but the model would not be satisfiable
                 * anyways for any fixed cardinality greater than zero.
                 */
                node.addNeighbour(dependency.getVertex(concreteClafer.getParent()));
            }
        }
        List<Set<AstClafer>> components = GraphUtil.computeStronglyConnectedComponents(dependency);
        List<AstClafer> clafers = new ArrayList<>();
        for (Set<AstClafer> component : components) {
            if (component.size() != 1) {
                // See the above comment about low groups.
                throw new AstException("Cannot satisfy the cycle " + component);
            }
            clafers.addAll(component);
        }
        return clafers;
    }

    private AstSolutionMap compile() {
        IrSetVar rootSet = constant(new int[]{0});
        sets.put(analysis.getModel().getRoot(), rootSet);
        putSiblingSets(analysis.getModel().getRoot(), new IrSetVar[]{rootSet});
        memberships.put(analysis.getModel().getRoot(), new IrBoolVar[]{True});

        List<AstClafer> clafers = initOrder();
        for (AstClafer clafer : clafers) {
            if (clafer instanceof AstConcreteClafer && !AstUtil.isRoot((AstConcreteClafer) clafer)) {
                initConcrete((AstConcreteClafer) clafer);
            } else if (clafer instanceof AstAbstractClafer) {
                initAbstract((AstAbstractClafer) clafer);
            }
        }
        for (AstClafer clafer : clafers) {
            if (clafer instanceof AstConcreteClafer && !AstUtil.isRoot((AstConcreteClafer) clafer)) {
                constrainConcrete((AstConcreteClafer) clafer);
            } else if (clafer instanceof AstAbstractClafer) {
                constrainAbstract((AstAbstractClafer) clafer);
            }
        }

        Map<AstConstraint, IrBoolVar> softVars = new HashMap<>();
        for (AstConstraint constraint : analysis.getConstraints()) {
            AstClafer clafer = constraint.getContext();
            AstBoolExpr expr = analysis.getExpr(constraint);
            int scope = getScope(clafer);
            if (analysis.isHard(constraint)) {
                for (int j = 0; j < scope; j++) {
                    ExpressionCompiler expressionCompiler = new ExpressionCompiler(clafer, j);
                    IrBoolExpr thisConstraint = expressionCompiler.compile(expr);
                    // `this` denotes a slot even when absent; its negated tests
                    // do not replace the owning instance's membership guard.
                    IrBoolExpr conditionalConstraint =
                            simplifyConditional(memberships.get(clafer)[j], thisConstraint);
                    module.addConstraint(conditionalConstraint);
                }
            } else {
                IrBoolVar softVar = bool(constraint.toString());
                softVars.put(constraint, softVar);
                IrBoolExpr[] guardedInstances = new IrBoolExpr[scope];
                for (int j = 0; j < scope; j++) {
                    ExpressionCompiler expressionCompiler = new ExpressionCompiler(clafer, j);
                    IrBoolExpr thisConstraint = expressionCompiler.compile(expr);
                    guardedInstances[j] =
                            simplifyConditional(memberships.get(clafer)[j], thisConstraint);
                }
                // Satisfaction covers all live instances; an absent slot must
                // not force a constraint violated by another slot to be true.
                module.addConstraint(ifOnlyIf(softVar, and(guardedInstances)));
                module.addVariable(softVar);
            }
        }
        IrIntExpr softSum = add(softVars.values());
        IrIntVar sumSoftVars = domainInt("SumSoftVar", softSum.getDomain());
        module.addConstraint(equal(sumSoftVars, softSum));

        siblingSets.values().forEach(module::addVariables);
        siblingBounds.values().forEach(module::addVariables);
        for (AstConcreteClafer concrete : analysis.getConcreteClafers()) {
            if (Format.TargetGroup.equals(getFormat(concrete))) {
                module.addVariables(parentPointers.get(concrete));
            }
        }
        refPointers.values().forEach(module::addVariables);
        refStrings.values().forEach(module::addVariables);

        for (Set<AstClafer> component : analysis.getClafersInParentAndSubOrder()) {
            if (component.size() > 1) {
                /*
                 * Add additional constraints for to handle cases where a
                 * descendent inherits an ancestor.
                 *
                 * Let A be an abstract Clafer and B be a descendant of A that
                 * inherits A. Let F be a mapping every B to its ancestor A.
                 * Enforce that F is an acyclic function.
                 */
                AstAbstractClafer unionType = (AstAbstractClafer) AstUtil.getLowestCommonSupertype(component);
                int scope = getScope(unionType);
                IrIntExpr[] edges = new IrIntExpr[scope];
                IrIntExpr rootSink = constant(scope);
                IrIntExpr absent = constant(scope + 1);
                Arrays.fill(edges, absent);
                Set<AstConcreteClafer> rootCandidates = new LinkedHashSet<>();
                for (AstClafer clafer : component) {
                    if (clafer instanceof AstConcreteClafer) {
                        AstConcreteClafer concreteChild = (AstConcreteClafer) clafer;
                        IrBoolExpr[] members = memberships.get(concreteChild);
                        IrIntExpr[] parents = parentPointers.get(concreteChild);
                        int offset = getOffset(unionType, concreteChild);
                        int parentOffset = getOffset(unionType, concreteChild.getParent());
                        int parentScope = getScope(concreteChild.getParent());
                        for (int i = 0; i < members.length; i++) {
                            assert edges[i + offset] == absent;
                            IrIntExpr liveParent = add(parents[i], parentOffset);
                            IrIntExpr value = ternary(members[i], liveParent, absent);
                            // Exclude parents[i]'s unused sentinel (parentScope), which is
                            // only taken when members[i] is false and would otherwise
                            // collide with rootSink (scope) or another subtype's slot index.
                            Domain edgeDomain = value.getDomain().remove(parentOffset + parentScope);
                            if (edgeDomain.isEmpty()) {
                                module.addConstraint(False);
                                edges[i + offset] = absent;
                            } else if (edgeDomain.isConstant()) {
                                IrIntExpr constantEdge = constant(edgeDomain.getLowBound());
                                module.addConstraint(equal(constantEdge, value));
                                edges[i + offset] = constantEdge;
                            } else {
                                IrIntVar edge = domainInt(
                                        "Edge@" + concreteChild + "->" + concreteChild.getParent() + "#" + i,
                                        edgeDomain);
                                module.addConstraint(equal(edge, value));
                                edges[i + offset] = edge;
                            }
                        }
                    } else if (clafer instanceof AstAbstractClafer abstractClafer) {
                        for (AstConcreteClafer sub : AstUtil.getConcreteSubs(abstractClafer)) {
                            if (!component.contains(sub)) {
                                rootCandidates.add(sub);
                            }
                        }
                    }
                }
                for (AstConcreteClafer rootCandidate : rootCandidates) {
                    IrBoolExpr[] members = memberships.get(rootCandidate);
                    int offset = getOffset(unionType, rootCandidate);
                    for (int i = 0; i < members.length; i++) {
                        assert edges[i + offset] == absent;
                        IrIntExpr value = ternary(members[i], rootSink, absent);
                        if (value.isConstant()) {
                            edges[i + offset] = value;
                        } else {
                            IrIntVar edge = domainInt(
                                    "RootEdge@" + rootCandidate + "#" + i,
                                    value.getDomain());
                            module.addConstraint(equal(edge, value));
                            edges[i + offset] = edge;
                        }
                    }
                }
                /*
                 * Acyclicity and root reachability are required for recursive
                 * inheritance/containment hierarchies: every live recursive
                 * instance must follow parent pointers to a live non-recursive
                 * root sink (scope), while absent slots take (scope + 1) and
                 * cannot accept incoming edges (#333). Do not force lower-indexed
                 * instances above higher-indexed ones via unreachable(edges, i, j):
                 * when a recursive concrete subtype precedes another subtype of its
                 * abstract parent in abstract offsets, parent-order sorting
                 * (SortSet) legitimately assigns nested descendants lower ids
                 * than their ancestors, which would contradict unreachable and
                 * cause false UNSAT (#322).
                 */
                module.addConstraint(acyclic(edges, true));
            }
        }

        ExpressionCompiler expressionCompiler = new ExpressionCompiler(analysis.getModel().getRoot(), 0);
        Map<Objective, IrIntVar> objectiveVars = new HashMap<>();
        Map<Objective, AstSetExpr> objectives = analysis.getObjectiveExprs();
        for (Entry<Objective, AstSetExpr> objective : objectives.entrySet()) {
            IrIntExpr objectiveExpr = expressionCompiler.asInt(
                    expressionCompiler.compile(objective.getValue()));
            requireExactIntDomain(objectiveExpr, "objective expression");
            IrIntVar objectiveVar = domainInt("Objective" + objective.getKey(),
                    objectiveExpr.getDomain());
            module.addConstraint(equal(objectiveVar, objectiveExpr));
            module.addVariable(objectiveVar);
            objectiveVars.put(objective.getKey(), objectiveVar);
        }
        Map<Assertion, IrBoolVar> assertionVars = new HashMap<>();
        Map<Assertion, AstBoolExpr> assertions = analysis.getAssertionExprs();
        for (Entry<Assertion, AstBoolExpr> assertion : assertions.entrySet()) {
            ExpressionCompiler assertionCompiler = new ExpressionCompiler(analysis.getModel().getRoot(), 0, true);
            IrBoolExpr assertionExpr = assertionCompiler.compile(assertion.getValue());
            // Counterexamples negate the complete property, including definedness.
            assertionExpr = and(and(assertionCompiler.arithmeticDefinedness), assertionExpr);
            IrBoolVar assertionVar = bool("Assertion" + assertion.getKey());
            module.addConstraint(xor(assertionVar, assertionExpr));
            module.addVariable(assertionVar);
            assertionVars.put(assertion.getKey(), assertionVar);
        }

        KeyGraph<Either<IrExpr, IrBoolExpr>> dependencies = new KeyGraph<>();
        for (Symmetry symmetry : symmetries) {
            IrBoolExpr constraint = symmetry.getConstraint();
            Vertex<Either<IrExpr, IrBoolExpr>> constraintNode
                    = dependencies.getVertex(Either.<IrExpr, IrBoolExpr>right(constraint));
            for (IrExpr output : symmetry.getOutput()) {
                dependencies.getVertex(Either.<IrExpr, IrBoolExpr>left(output))
                        .addNeighbour(constraintNode);
            }
            for (IrExpr input : symmetry.getInput()) {
                constraintNode.addNeighbour(
                        dependencies.getVertex(Either.<IrExpr, IrBoolExpr>left(input)));
            }
        }
        Set<IrVar> variables = module.getVariables();
        Set<Vertex<Either<IrExpr, IrBoolExpr>>> start
                = variables.stream().map(Either::<IrExpr, IrBoolExpr>left).map(dependencies::getVertexIfPresent)
                .filter(Objects::nonNull).collect(Collectors.toSet());
        Set<Either<IrExpr, IrBoolExpr>> reachables = GraphUtil.reachable(start, dependencies);
        Either.filterRight(reachables.stream()).forEach(module::addConstraint);

        // SingletonGroup global sets are already represented per-owner via siblingSets and memberships.
        // Only channel into the global SetVar if some constraint, reference, objective, assertion,
        // symmetry, or tightened global cardinality actually references it.
        Set<IrVar> finalVars = null;
        for (AstConcreteClafer concreteClafer : analysis.getConcreteClafers()) {
            if (Format.SingletonGroup.equals(getFormat(concreteClafer))) {
                IrSetVar set = sets.get(concreteClafer);
                if (set != null) {
                    Card globalCard = getGlobalCard(concreteClafer);
                    boolean tightenedGlobalCard = globalCard.getLow() > 0
                            || (globalCard.hasHigh() && globalCard.getHigh() < getScope(concreteClafer));
                    boolean referenced = false;
                    if (!set.isConstant() && !tightenedGlobalCard) {
                        if (finalVars == null) {
                            finalVars = module.getVariables();
                        }
                        referenced = finalVars.contains(set) || finalVars.contains(set.getCardVar());
                    }
                    if (tightenedGlobalCard || referenced) {
                        module.addConstraint(boolChannel(memberships.get(concreteClafer), set));
                    }
                }
            }
        }

        return new AstSolutionMap(analysis.getModel(),
                memberships,
                siblingSets, siblingBounds, parentPointers,
                refPointers, refStrings,
                softVars, sumSoftVars,
                objectiveVars, assertionVars, analysis);
    }

    private void initConcrete(AstConcreteClafer clafer) {
        parentPointers.put(clafer, buildParentPointers(clafer));
        buildRef(clafer);
        Format format = getFormat(clafer);
        switch (format) {
            case LowGroup:
                initLowGroupConcrete(clafer);
                break;
            case ParentGroup:
                initParentGroupConcrete(clafer);
                break;
            case SingletonGroup:
                initSingletonGroupConcrete(clafer);
                break;
            case TargetGroup:
                initTargetGroupConcrete(clafer);
                break;
            default:
                throw new AstException();
        }

        IrSetVar[] siblingSet = siblingSets.get(clafer);
        switch (siblingSet.length) {
            case 0:
                sets.put(clafer, EmptySet);
                break;
            case 1:
                sets.put(clafer, siblingSet[0]);
                break;
            default:
                int lowGlobalCard = getGlobalCard(clafer).getLow();
                IrSetExpr union = union(siblingSet, true);
                IrSetVar set = set(clafer.getName(), union.getEnv(),
                        format.equals(Format.LowGroup) ? union.getKer().union(fromToDomain(0, lowGlobalCard)) : union.getKer(),
                        union.getCard().boundLow(lowGlobalCard));
                if (!Format.SingletonGroup.equals(format)) {
                    module.addConstraint(equal(set, union));
                }
                sets.put(clafer, set);
                break;
        }
        IrIntVar[] bounds = siblingBounds.get(clafer);
        if (bounds != null && bounds.length > 0) {
            module.addConstraint(equal(bounds[bounds.length - 1], card(sets.get(clafer))));
        }
        IrSetVar claferSet = sets.get(clafer);
        if (!claferSet.isConstant()) {
            setMemberChannels.putIfAbsent(claferSet, memberships.get(clafer));
        }

        if (fullSymmetryBreaking) {
            int scope = getScope(clafer);
            int parentScope = getScope(clafer.getParent());
            IrIntExpr[][] index;
            AstRef ref = AstUtil.getInheritedRef(clafer);
            if (Format.TargetGroup.equals(format)) {
                boolean parentHasSymmetry = ref != null && analysis.isBreakableRef(ref)
                        && AstUtil.getConcreteSubs(clafer.getParent()).stream()
                                .anyMatch(sub -> getScope(sub) > 1);
                index = new IrIntExpr[parentScope][];
                if (parentHasSymmetry) {
                    IrIntVar[] owners = parentPointers.get(clafer);
                    for (int i = 0; i < parentScope; i++) {
                        index[i] = new IrIntExpr[owners.length];
                        for (int j = 0; j < owners.length; j++) {
                            index[i][j] = equal(owners[j], i);
                        }
                    }
                } else {
                    for (int i = 0; i < parentScope; i++) {
                        index[i] = new IrIntExpr[]{card(siblingSet[i])};
                    }
                }
            } else if (!Format.SingletonGroup.equals(format)
                    && (analysis.hasInteritedBreakableChildren(clafer)
                            || (ref != null && analysis.isBreakableRef(ref))
                            || analysis.isInheritedBreakableTarget(clafer))) {
                index = new IrIntExpr[parentScope][getCard(clafer).getHigh()];
                for (int i = 0; i < index.length; i++) {
                    for (int j = 0; j < index[i].length; j++) {
                        index[i][j]
                                = boundInt(clafer.getName() + "@Index#" + i + "#" + j, -1, scope);
                    }
                }
            } else {
                // Optimize for nonsymmetric nodes. Don't compute the smallest indices, 
                // just use the cardinalities.
                IrSetVar[] childSet = siblingSets.get(clafer);
                index = new IrIntExpr[childSet.length][];
                for (int i = 0; i < index.length; i++) {
                    index[i] = new IrIntExpr[]{card(childSet[i])};
                }
            }
            indices.put(clafer, index);
        }
    }

    /**
     * Refine the order of unreferenced top-level objects using their single leaf
     * references. An inherited reference can be cyclic for one subtype (Star)
     * while safe for another (Fan). Keep these keys local to the parent: exporting
     * them through the shared child's weights would also order the cyclic subtype.
     *
     * No object in the swapped parent/leaf bundle can be a reference target, so
     * swapping bundles leaves all external target IDs fixed. Appending these keys
     * to the ordinary child keys only breaks ties in the existing ordering.
     */
    private List<AstConcreteClafer> localReferenceKeys(AstConcreteClafer clafer) {
        if (!fullSymmetryBreaking || !AstUtil.isTop(clafer) || getScope(clafer) < 2) {
            return Collections.emptyList();
        }
        List<AstConcreteClafer> children = new ArrayList<>();
        for (AstClafer ancestor : AstUtil.getSuperHierarchy(clafer)) {
            if (ancestor.hasAbstractChildren()) {
                return Collections.emptyList();
            }
            children.addAll(ancestor.getChildren());
        }
        List<AstConcreteClafer> keys = new ArrayList<>();
        for (AstConcreteClafer child : children) {
            AstRef childRef = AstUtil.getInheritedRef(child);
            if (getCard(child).getHigh() == 1 && childRef != null
                    && !childRef.getTargetType().isPrimitive() && !analysis.isBreakableRef(childRef)) {
                keys.add(child);
            }
        }
        if (keys.isEmpty()) {
            return keys;
        }
        List<AstConcreteClafer> bundle = new ArrayList<>(children);
        bundle.add(clafer);
        for (AstConcreteClafer child : children) {
            for (AstClafer ancestor : AstUtil.getSuperHierarchy(child)) {
                if (!ancestor.getChildren().isEmpty() || ancestor.hasAbstractChildren()) {
                    return Collections.emptyList();
                }
            }
        }
        for (AstClafer source : analysis.getClafers()) {
            if (source.hasRef()) {
                for (AstConcreteClafer member : bundle) {
                    if (AstUtil.isAssignable(member, source.getRef().getTargetType())) {
                        return Collections.emptyList();
                    }
                }
            }
        }
        return keys;
    }

    private void constrainConcrete(AstConcreteClafer clafer) {
        if (Format.SingletonGroup.equals(getFormat(clafer))) {
            constrainGroupCardinality(clafer);
            return;
        }
        if (Format.TargetGroup.equals(getFormat(clafer))) {
            constrainTargetGroupConcrete(clafer);
            return;
        }
        IrSetExpr[] siblingSet = siblingSets.get(clafer);
        IrIntExpr[] parents = parentPointers.get(clafer);
        if (!getPartialSolution(clafer).parentSolutionKnown()) {
            if (getGlobalCard(clafer).isExact()) {
                // No unused
                module.addConstraint(intChannel(parents, siblingSet));
            } else {
                IrSetVar unused = set(clafer.getName() + "@Unused", getPartialSolution(clafer).getUnknownClafers());
                module.addConstraint(intChannel(parents, Util.snoc(siblingSet, unused)));
            }
        }

        AstRef ref = AstUtil.getInheritedRef(clafer);
        int refOffset = ref == null ? 0 : getOffset(ref.getSourceType(), clafer);

        int scope = getScope(clafer);
        IrBoolExpr[] members = memberships.get(clafer);

        // Two ids a and b are in the same partition if symmetry breaking guarantees
        // that ref[a] and ref[b] are different when they are live siblings.
        DisjointSets<Integer> refPartitions = null;
        boolean fullBreakableRef = ref != null && analysis.isBreakableRef(ref);
        boolean siblingBreakableRef = ref != null && !fullBreakableRef
                && analysis.isSiblingBreakableRef(ref)
                && !(ref.getTargetType() instanceof AstStringClafer);
        List<AstConcreteClafer> localReferenceKeys = localReferenceKeys(clafer);
        boolean hasParentSymmetry = analysis.hasInteritedBreakableChildren(clafer)
                || fullBreakableRef
                || analysis.isInheritedBreakableTarget(clafer)
                || !localReferenceKeys.isEmpty();
        // If the Clafer either needs children or reference to introduce symmetry.
        // Even one child needs its indices channeled: its presence can distinguish parents.
        if (fullSymmetryBreaking && scope > 0
                && (hasParentSymmetry || (siblingBreakableRef && getCard(clafer).getHigh() > 1))) {

            IrIntExpr[] weight = new IrIntExpr[scope];
            IrIntExpr[][] index = indices.get(clafer);

            analysis.getHierarcyIds(clafer, refOffset);
            IrIntExpr[][] childIndices = new IrIntExpr[weight.length][];

            List<Pair<AstClafer, Integer>> offsets = analysis.getHierarcyOffsets(clafer);
            Collections.reverse(offsets);
            boolean[] breakableRefIds = new boolean[childIndices.length];
            boolean[] referenceOnlyIndices = new boolean[childIndices.length];
            for (int i = 0; i < childIndices.length; i++) {
                List<IrIntExpr> childIndex = new ArrayList<>();
                for (Pair<AstClafer, Integer> offset : offsets) {
                    for (AstConcreteClafer child : analysis.getBreakableChildren(offset.getFst())) {
                        childIndex.addAll(Arrays.asList(indices.get(child)[i + offset.getSnd()]));
                    }
                }
                int referenceStart = childIndex.size();
                if (fullBreakableRef) {
                    breakableRefIds[i] = analysis.isBreakableRefId(ref, i + refOffset);
                    if (ref.getTargetType() instanceof AstStringClafer) {
                        childIndex.addAll(Arrays.asList(IrUtil.pad(
                                refStrings.get(clafer)[i].getCharVars(),
                                analysis.getScope().getStringLength())));
                        if (ref.isUnique()) {
                            childIndex.add(members[i]);
                        }
                    } else {
                        // References need a positive weight, so to use their value as
                        // a weight, need to offset it so that it always positive.
                        childIndex.add(
                                breakableRefIds[i]
                                        // The id of the target is the weight.
                                        ? minus(refPointers.get(clafer)[i])
                                        // If analysis says that this id does not need breaking
                                        // then give it a constant weight. Any constant is fine.
                                        : Zero);
                    }
                }
                int referenceEnd = childIndex.size();
                if (analysis.isInheritedBreakableTarget(clafer)) {
                    for (Pair<AstClafer, Integer> hierarchy : analysis.getHierarcyIds(clafer, i)) {
                        for (AstRef sourceRef : analysis.getBreakableTarget(hierarchy.getFst())) {
                            IrIntVar[] sourceRefs = refPointers.get(sourceRef.getSourceType());

                            IrIntExpr[] array = new IrIntExpr[sourceRefs.length];
                            System.arraycopy(sourceRefs, 0, array, 0, array.length);
                            IrIntExpr count = count(hierarchy.getSnd().intValue(), array(array));
                            IrIntVar countVar = domainInt("CountVar" + countCount++, count.getDomain());
                            module.addConstraint(equal(countVar, count));
                            childIndex.add(countVar);
                        }
                    }
                }
                for (AstConcreteClafer child : localReferenceKeys) {
                    IrIntVar[] refs = refPointers.get(child);
                    IrSetExpr children = siblingSets.get(child)[i + getOffset(child.getParent(), clafer)];
                    // Live target IDs are below the uninitialized value. After negation,
                    // an empty child set must sort after every live reference, preserving
                    // the present-parent prefix even when a mandatory child contributes
                    // no earlier presence/cardinality key.
                    IrIntVar absent = constant(getUninitalizedRef(AstUtil.getInheritedRef(child).getTargetType()));
                    childIndex.add(minus(element(Util.snoc(refs, absent), min(children, refs.length))));
                }
                referenceOnlyIndices[i] = referenceStart == 0 && referenceEnd == childIndex.size();
                childIndices[i] = childIndex.toArray(new IrIntExpr[childIndex.size()]);
            }
            if (hasParentSymmetry) {
                for (int i = 0; i < weight.length; i++) {
                    weight[i]
                            = childIndices[i].length == 0 ? Zero
                                    : boundInt(clafer.getName() + "#" + i + "@Weight", 0, scope - 1);
                }
                if (getScope(clafer.getParent()) > 1) {
                    module.addConstraint(sortChannel(childIndices, weight));
                    IrIntVar[] bounds = siblingBounds.get(clafer);
                    for (int i = 0; i < siblingSet.length; i++) {
                        assert index[i].length <= weight.length;
                        IrIntExpr bound;
                        if (i == 0) {
                            bound = Zero;
                        } else if (bounds == null) {
                            Card card = getCard(clafer);
                            assert card.isExact();
                            assert getFormat(clafer).equals(Format.ParentGroup);
                            bound = mul(memberships.get(clafer.getParent())[i],
                                    card.getLow() * i, enumDomain(0, card.getLow() * i));
                        } else {
                            bound = bounds[i - 1];
                        }
                        int start = index[i].length;
                        IrIntExpr[] indexTo = Arrays.copyOf(index[i], weight.length + 1);
                        for (int j = start; j < indexTo.length; j++) {
                            indexTo[j] = constant(-1);
                        }
                        IrIntExpr[] weightTo = Arrays.copyOf(weight, weight.length + 1);
                        weightTo[weight.length] = constant(-1);
                        module.addConstraint(equal(
                                array(indexTo),
                                subarray(array(weightTo), bound, card(siblingSet[i]))));
                    }
                }
            }
            if (getCard(clafer).getHigh() > 1) {
                assert parents.length > 1;
                if (parents.length > 1) {
                    /**
                     * What is this optimization?
                     *
                     * Force the lower number atoms to choose lower number
                     * parents. For example consider the following Clafer model:
                     *
                     * <pre>
                     * Person 2
                     *     Hand 2
                     * </pre>
                     *
                     * The constraint forbids the case where Hand0 belongs to
                     * Person1 and Hand1 belongs to Person0. Otherwise, the
                     * children can swap around creating many isomorphic
                     * solutions.
                     */
                    boolean orderByRef = fullBreakableRef || siblingBreakableRef;
                    if (orderByRef && ref.isUnique()) {
                        IrIntExpr[][] parentChildIndices = new IrIntExpr[childIndices.length][];
                        int extraCols = siblingBreakableRef ? 3 : 2;
                        for (int i = 0; i < parentChildIndices.length; i++) {
                            parentChildIndices[i] = new IrIntExpr[childIndices[i].length + extraCols];
                            parentChildIndices[i][0] = parents[i];
                            for (int j = 0; j < childIndices[i].length; j++) {
                                parentChildIndices[i][j + 1] = minus(childIndices[i][j]);
                            }
                            if (siblingBreakableRef) {
                                parentChildIndices[i][childIndices[i].length + 1] = refPointers.get(clafer)[i];
                            }
                            parentChildIndices[i][parentChildIndices[i].length - 1] = mul(not(members[i]), i, enumDomain(0, i));
                        }
                        // Refs are unique and part of the sibling key. It is impossible for
                        // two live siblings under the same parent to have equal keys. Enforce a strict order.
                        module.addConstraint(sortStrict(parentChildIndices));
                        if (hasParentSymmetry && getScope(clafer.getParent()) > 1) {
                            if (fullBreakableRef) {
                                IrIntExpr[][] parentChildWeights = new IrIntExpr[parents.length][3];
                                for (int i = 0; i < parentChildWeights.length; i++) {
                                    parentChildWeights[i][0] = parents[i];
                                    parentChildWeights[i][1] = minus(weight[i]);
                                    parentChildWeights[i][2] = mul(not(members[i]), i, enumDomain(0, i));
                                }
                                module.addConstraint(sortStrict(parentChildWeights));
                            } else {
                                IrIntExpr[][] parentChildWeights = new IrIntExpr[parents.length][2];
                                for (int i = 0; i < parentChildWeights.length; i++) {
                                    parentChildWeights[i][0] = parents[i];
                                    parentChildWeights[i][1] = minus(weight[i]);
                                }
                                module.addConstraint(sort(parentChildWeights));
                            }
                        }
                    } else {
                        IrIntExpr[][] parentChildIndices = new IrIntExpr[childIndices.length][];
                        int extraCols = siblingBreakableRef ? 2 : 1;
                        for (int i = 0; i < parentChildIndices.length; i++) {
                            parentChildIndices[i] = new IrIntExpr[childIndices[i].length + extraCols];
                            parentChildIndices[i][0] = parents[i];
                            for (int j = 0; j < childIndices[i].length; j++) {
                                parentChildIndices[i][j + 1] = minus(childIndices[i][j]);
                            }
                            if (siblingBreakableRef) {
                                parentChildIndices[i][childIndices[i].length + 1] = refPointers.get(clafer)[i];
                            }
                        }
                        module.addConstraint(sort(parentChildIndices));
                        if (hasParentSymmetry && getScope(clafer.getParent()) > 1) {
                            IrIntExpr[][] parentChildWeights = new IrIntExpr[parents.length][2];
                            for (int i = 0; i < parentChildWeights.length; i++) {
                                parentChildWeights[i][0] = parents[i];
                                parentChildWeights[i][1] = minus(weight[i]);
                            }
                            module.addConstraint(sort(parentChildWeights));
                        }
                    }
                }
                for (int i = 0; i < parents.length - 1; i++) {
                    if (fullBreakableRef && ref.isUnique()) {
                        assert childIndices[i + 1].length == childIndices[i].length;
                        // Strict ordering implies distinct references only if no
                        // child shape or incoming-reference count can distinguish
                        // the rows instead. Both rows must contain their actual ref.
                        if (breakableRefIds[i] && breakableRefIds[i + 1]
                                && referenceOnlyIndices[i] && referenceOnlyIndices[i + 1]) {
                            if (refPartitions == null) {
                                refPartitions = new DisjointSets<>();
                            }
                            refPartitions.union(i, i + 1);
                        }
                    } else if (siblingBreakableRef && ref.isUnique()) {
                        if (childIndices[i].length == 0 && childIndices[i + 1].length == 0) {
                            if (refPartitions == null) {
                                refPartitions = new DisjointSets<>();
                            }
                            refPartitions.union(i, i + 1);
                        }
                    }
                }
            }
        }

        if (ref != null) {
            AstClafer tar = ref.getTargetType();
            if (tar instanceof AstStringClafer) {
                IrStringVar[] strings = refStrings.get(clafer);
                if (ref.isUnique()) {
                    if (getCard(clafer).getHigh() > 1) {
                        for (int i = 0; i < strings.length - 1; i++) {
                            for (int j = i + 1; j < strings.length; j++) {
                                if (refPartitions == null || !refPartitions.connected(i, j)) {
                                    module.addConstraint(
                                            implies(and(members[i], members[j], greaterThanEqual(parents[i], parents[j])),
                                                    notEqual(strings[i], strings[j])));
                                }
                            }
                        }
                    }
                }
                assert strings.length == members.length;
                for (int i = 0; i < members.length; i++) {
                    module.addConstraint(implies(not(members[i]), equal(strings[i], EmptyString)));
                }
            } else {
                IrIntVar[] refs = refPointers.get(clafer);
                if (ref.isUnique()) {
                    if (getCard(clafer).getHigh() > 1) {
                        if (!tar.isPrimitive() && refs.length > 2 && siblingSet.length == 1
                                && Arrays.stream(members).allMatch(member -> member.getDomain().isTrue())
                                && (refPartitions == null || !refPartitions.connected(0, refs.length - 1))) {
                            // Every head is live under the same parent: one global
                            // key constraint avoids a quadratic set of pairwise checks.
                            // Keep wide primitive domains on the guarded pairwise path.
                            module.addConstraint(allDifferent(refs));
                        } else {
                            for (int i = 0; i < refs.length - 1; i++) {
                                for (int j = i + 1; j < refs.length; j++) {
                                    if (refPartitions == null || !refPartitions.connected(i, j)) {
                                        module.addConstraint(
                                                implies(and(members[i], greaterThanEqual(parents[i], parents[j])),
                                                        notEqual(refs[i], refs[j])));
                                    }
                                }
                            }
                        }
                    }
                    long primitiveSize = ref.getTargetType() instanceof AstIntClafer
                            ? (long) analysis.getScope().getIntHigh() - (long) analysis.getScope().getIntLow() + 1
                            : ref.getTargetType() instanceof AstDecimalClafer
                                    ? (long) analysis.getScope().getDecimalHigh() - (long) analysis.getScope().getDecimalLow() + 1
                                    : -1;
                    if (primitiveSize < 0) {
                        IrIntExpr size = card(sets.get(ref.getTargetType()));
                        for (IrSetExpr sibling : siblingSet) {
                            module.addConstraint(lessThanEqual(card(sibling), size));
                        }
                    } else if (primitiveSize < Integer.MAX_VALUE) {
                        IrIntExpr size = constant((int) primitiveSize);
                        for (IrSetExpr sibling : siblingSet) {
                            module.addConstraint(lessThanEqual(card(sibling), size));
                        }
                    }
                }
                assert refs.length == members.length;
                int uninitRef = getUninitalizedRef(tar);
                IrBoolVar[] memberVars = memberships.get(clafer);
                for (int i = 0; i < members.length; i++) {
                    // The ref pointers must point to the special uninitialized value
                    // if the Clafer owning the ref pointers does not exists.
                    module.addConstraint(ifOnlyIf(not(members[i]), equal(refs[i], uninitRef)));
                    if (!memberVars[i].isConstant() && !refs[i].isConstant()) {
                        Domain live = refs[i].getDomain().remove(uninitRef);
                        if (live.isConstant()) {
                            conditionalRefConstants.put(refs[i], new Pair<>(memberVars[i], live.getLowBound()));
                        }
                    }
                }
                if (!ref.getTargetType().isPrimitive()) {
                    IrSetVar targetSet = sets.get(ref.getTargetType());
                    for (int i = 0; i < refs.length; i++) {
                        // The ref pointers must point to a target that exists.
                        if (getFormat(ref.getTargetType()).equals(Format.LowGroup)
                                && fullSymmetryBreaking) {
                            module.addConstraint(ifOnlyIf(members[i], lessThan(refs[i], card(targetSet))));
                        } else {
                            module.addConstraint(ifOnlyIf(members[i], member(refs[i], targetSet)));
                        }
                    }
                }
            }
        }

        switch (getFormat(clafer)) {
            case LowGroup:
                constrainLowGroupConcrete(clafer);
                break;
            case ParentGroup:
                constrainParentGroupConcrete(clafer);
                break;
            default:
                throw new AstException();
        }

        constrainGroupCardinality(clafer);

        AstClafer inverse = analysis.getInverse(clafer);
        if (inverse != null) {
            int uninitializedRef = getUninitalizedRef(inverse.getRef().getTargetType());
            IrIntVar[] inverseRefPointers = refPointers.get(inverse);
            module.addConstraint(equal(countNotEqual(uninitializedRef, array(inverseRefPointers)), card(sets.get(clafer))));
            for (int i = 0; i < siblingSet.length; i++) {
                module.addConstraint(equal(count(i, array(inverseRefPointers)), card(siblingSet[i])));
            }
            module.addConstraint(equal(card(sets.get(clafer)), card(sets.get(inverse))));
        }
    }

    private void constrainGroupCardinality(AstConcreteClafer clafer) {
        Card groupCard = AstUtil.getInheritedGroupCard(clafer);

        if (groupCard != null && groupCard.isBounded()) {
            int scope = getScope(clafer);
            IrBoolExpr[] members = memberships.get(clafer);
            AstClafer curClafer = clafer;
            List<IrIntExpr>[] cards = new List[scope];
            assert cards.length == members.length;
            for (int i = 0; i < cards.length; i++) {
                cards[i] = new ArrayList<>();
            }
            do {
                List<AstConcreteClafer> children = curClafer.getChildren();
                if (!children.isEmpty()) {
                    int offset = getOffset(curClafer, clafer);
                    IrSetVar[][] childrenSets = new IrSetVar[children.size()][];
                    for (int i = 0; i < childrenSets.length; i++) {
                        AstConcreteClafer child = children.get(i);
                        childrenSets[i] = siblingSets.get(child);
                    }
                    for (int i = 0; i < scope; i++) {
                        for (IrSetVar[] childrenSet : childrenSets) {
                            cards[i].add(card(childrenSet[i + offset]));
                        }
                    }
                }
            } while ((curClafer = curClafer.getSuperClafer()) != null);

            for (int i = 0; i < cards.length; i++) {
                if (!cards[i].isEmpty()) {
                    module.addConstraint(implies(members[i], constrainCard(add(cards[i]), groupCard)));
                }
            }
        }
    }

    private void initLowGroupConcrete(AstConcreteClafer clafer) {
        PartialSolution partialSolution = getPartialSolution(clafer);

        IrSetVar[] childSet = buildChildSet(clafer);
        putSiblingSets(clafer, childSet);

        IrBoolVar[] members = new IrBoolVar[getScope(clafer)];
        for (int i = 0; i < members.length; i++) {
            if (partialSolution.hasClafer(i)) {
                members[i] = True;
            } else {
                members[i] = bool(clafer.getName() + "@Membership#" + i);
                if (childSet.length == 1 && members.length == 1) {
                    module.addConstraint(equal(members[i], card(childSet[0])));
                }
            }
        }
        Check.noNulls(members);
        memberships.put(clafer, members);

        if (fullSymmetryBreaking) {
            IrIntVar[] bounds = new IrIntVar[childSet.length];
            for (int i = 0; i < bounds.length; i++) {
                bounds[i] = boundInt("bounds" + clafer.getName() + "#" + i, 0, members.length);
            }
            siblingBounds.put(clafer, bounds);
        }
    }

    private void constrainLowGroupConcrete(AstConcreteClafer clafer) {
        IrBoolExpr[] members = memberships.get(clafer);
        IrSetVar set = sets.get(clafer);

        IrBoolExpr[] parentMembership = memberships.get(clafer.getParent());
        Card card = getCard(clafer);
        IrSetVar[] childSet = siblingSets.get(clafer);

        if (fullSymmetryBreaking) {
            module.addConstraint(selectN(members, card(set)));
            IrIntExpr[] bounds = siblingBounds.get(clafer);
            if (childSet.length > 1) {
                module.addConstraint(sort(childSet, bounds));
            }
        }

        for (int i = 0; i < parentMembership.length; i++) {
            IrBoolExpr parentMember = parentMembership[i];
            if (card.isBounded()) {
                // Enforce cardinality.
                module.addConstraint(implies(parentMember, constrainCard(card(childSet[i]), card)));
            }
            module.addConstraint(implies(not(parentMember), equal(childSet[i], EmptySet)));
        }

        if (!(childSet.length == 1 && members.length == 1)) {
            module.addConstraint(boolChannel(members, set));
        }
    }

    private void initSingletonGroupConcrete(AstConcreteClafer clafer) {
        int scope = getScope(clafer);
        IrSetVar[] children = new IrSetVar[scope];
        IrBoolVar[] members = new IrBoolVar[scope];
        for (int i = 0; i < scope; i++) {
            children[i] = set(clafer.getName() + "#" + i, enumDomain(i), EmptyDomain, boundDomain(0, 1));
            members[i] = bool(clafer.getName() + "@Membership#" + i);
            module.addConstraint(equal(members[i], card(children[i])));
        }
        putSiblingSets(clafer, children);
        memberships.put(clafer, members);
    }

    private void initParentGroupConcrete(AstConcreteClafer clafer) {
        PartialSolution partialParentSolution = getPartialParentSolution(clafer);

        IrSetVar[] children = new IrSetVar[partialParentSolution.size()];
        Card card = getCard(clafer);
        assert card.getLow() == card.getHigh();
        int lowCard = card.getLow();
        for (int i = 0; i < children.length; i++) {
            if (lowCard == 0) {
                children[i] = EmptySet;
            } else if (partialParentSolution.hasClafer(i)) {
                children[i] = constant(Util.fromTo(i * lowCard, i * lowCard + lowCard));
            } else {
                children[i] = set(clafer.getName() + "#" + i,
                        boundDomain(i * lowCard, i * lowCard + lowCard - 1),
                        EmptyDomain,
                        enumDomain(0, lowCard));
            }
        }

        putSiblingSets(clafer, children);

        IrBoolVar[] members = new IrBoolVar[getScope(clafer)];
        IrBoolVar[] parentMembership = memberships.get(clafer.getParent());
        if (lowCard == 1) {
            if (members.length == parentMembership.length) {
                members = parentMembership;
            } else {
                System.arraycopy(parentMembership, 0, members, 0, parentMembership.length);
                Arrays.fill(members, parentMembership.length, members.length, False);
            }
        } else {
            for (int i = 0; i < parentMembership.length; i++) {
                for (int j = 0; j < lowCard; j++) {
                    members[i * lowCard + j] = parentMembership[i];
                }
            }
            Arrays.fill(members, parentMembership.length * lowCard, members.length, False);
        }
        Check.noNulls(members);
        memberships.put(clafer, members);
    }

    private void constrainParentGroupConcrete(AstConcreteClafer clafer) {
        PartialSolution partialParentSolution = getPartialParentSolution(clafer);

        IrSetVar[] children = siblingSets.get(clafer);
        assert getCard(clafer).getLow() == getCard(clafer).getHigh();
        int lowCard = getCard(clafer).getLow();
        for (int i = 0; i < children.length; i++) {
            if (!partialParentSolution.hasClafer(i)) {
                if (lowCard == 1) {
                    module.addConstraint(equal(memberships.get(clafer.getParent())[i],
                            card(children[i])));
                }
                module.addConstraint(implies(memberships.get(clafer.getParent())[i],
                        equal(children[i], constant(Util.fromTo(i * lowCard, i * lowCard + lowCard)))));
                module.addConstraint(implies(not(memberships.get(clafer.getParent())[i]),
                        equal(children[i], EmptySet)));

            }
        }
    }

    private void initTargetGroupConcrete(AstConcreteClafer clafer) {
        PartialSolution partialSolution = getPartialSolution(clafer);
        PartialSolution partialParentSolution = getPartialParentSolution(clafer);
        int parentScope = getScope(clafer.getParent());
        int targetScope = getScope(clafer);
        Card card = getCard(clafer);

        IrSetVar[] childSet = new IrSetVar[parentScope];
        for (int i = 0; i < parentScope; i++) {
            if (targetScope == 0 || card.getHigh() == 0) {
                childSet[i] = EmptySet;
            } else {
                Domain env = fromToDomain(0, targetScope);
                int cardLow = card.getLow();
                int cardHigh = Math.min(card.getHigh(), targetScope);
                Domain cardDomain = cardLow <= cardHigh
                        ? boundDomain(cardLow, cardHigh)
                        : EmptyDomain;
                cardDomain = partialParentSolution.hasClafer(i) ? cardDomain : cardDomain.insert(0);
                if (cardDomain.isEmpty()) {
                    throw new UnsatisfiableException();
                }
                childSet[i] = set(clafer.getName() + "#" + i, env, EmptyDomain, cardDomain);
                if (!childSet[i].isConstant()) {
                    targetGroupSiblingSets.put(childSet[i], new Pair<>(clafer, i));
                }
            }
        }
        putSiblingSets(clafer, childSet);

        IrBoolVar[] members = new IrBoolVar[targetScope];
        for (int i = 0; i < targetScope; i++) {
            if (partialSolution.hasClafer(i)) {
                members[i] = True;
            } else {
                members[i] = bool(clafer.getName() + "@Membership#" + i);
            }
        }
        Check.noNulls(members);
        memberships.put(clafer, members);
    }

    private void constrainTargetGroupConcrete(AstConcreteClafer clafer) {
        FunctionalPartition partition = analysis.getPartition(clafer);
        AstClafer parent = partition.parent();
        AstClafer target = partition.target();
        IrSetVar[] siblingSet = siblingSets.get(clafer);
        IrIntVar[] owners = parentPointers.get(clafer);
        IrBoolVar[] members = memberships.get(clafer);
        IrBoolVar[] targetMembers = memberships.get(target);
        IrBoolVar[] parentMembers = memberships.get(parent);
        IrIntVar[] refs = refPointers.get(clafer);
        int parentScope = getScope(parent);
        int uninitTarget = getUninitalizedRef(target);

        boolean allPresent = Arrays.stream(members).allMatch(m -> m.getDomain().isTrue());
        if (allPresent) {
            module.addConstraint(intChannel(owners, siblingSet));
        } else {
            IrSetVar unused = set(clafer.getName() + "@Unused", getPartialSolution(clafer).getUnknownClafers());
            module.addConstraint(intChannel(owners, Util.snoc(siblingSet, unused)));
        }

        IrSetVar parentSet = sets.get(parent);
        for (int v = 0; v < members.length; v++) {
            if (partition.total()) {
                module.addConstraint(equal(members[v], targetMembers[v]));
            } else {
                module.addConstraint(implies(members[v], targetMembers[v]));
            }
            module.addConstraint(ifOnlyIf(not(members[v]), equal(refs[v], uninitTarget)));
            module.addConstraint(ifOnlyIf(not(members[v]), equal(owners[v], parentScope)));
            if (fullSymmetryBreaking && Format.LowGroup.equals(getFormat(parent))) {
                module.addConstraint(ifOnlyIf(members[v], lessThan(owners[v], card(parentSet))));
            } else {
                module.addConstraint(ifOnlyIf(members[v], member(owners[v], parentSet)));
            }
        }

        Card card = getCard(clafer);
        for (int s = 0; s < parentMembers.length; s++) {
            IrBoolExpr parentMember = parentMembers[s];
            if (card.isBounded()) {
                module.addConstraint(implies(parentMember, constrainCard(card(siblingSet[s]), card)));
            }
            module.addConstraint(implies(not(parentMember), equal(siblingSet[s], EmptySet)));
        }

        IrSetVar set = sets.get(clafer);
        if (!set.isConstant()) {
            module.addConstraint(boolChannel(members, set));
        }
    }

    private void initAbstract(AstAbstractClafer clafer) {
        IrSetVar[] subSets = new IrSetVar[clafer.getSubs().size()];
        IrBoolVar[] members = new IrBoolVar[getScope(clafer)];
        for (int i = 0; i < subSets.length; i++) {
            AstClafer sub = clafer.getSubs().get(i);
            subSets[i] = sets.get(sub);
            IrBoolVar[] subMembers = memberships.get(sub);
            int offset = getOffset(clafer, sub);
            for (int j = 0; j < subMembers.length; j++) {
                assert members[offset + j] == null;
                members[offset + j] = Check.notNull(subMembers[j]);
            }
        }
        if (subSets.length == 1) {
            sets.put(clafer, sets.get(clafer.getSubs().get(0)));
        } else {
            TIntArrayList env = new TIntArrayList();
            TIntArrayList ker = new TIntArrayList();
            for (int i = 0; i < members.length; i++) {
                if (members[i].getDomain().isTrue()) {
                    ker.add(i);
                }
                if (!members[i].getDomain().isFalse()) {
                    env.add(i);
                }
            }
            IrSetVar unionSet = set(clafer.getName(), env.toArray(), ker.toArray());
            if (!AstUtil.isTypeRoot(clafer)) {
                module.addConstraint(boolChannel(members, unionSet));
            }
            sets.put(clafer, unionSet);
        }
        Check.noNulls(members);
        memberships.put(clafer, members);
        if (!AstUtil.isTypeRoot(clafer)) {
            IrSetVar abstractSet = sets.get(clafer);
            if (!abstractSet.isConstant()) {
                setMemberChannels.putIfAbsent(abstractSet, members);
            }
        }

        AstRef ref = AstUtil.getInheritedRef(clafer);
        if (ref != null) {
            if (ref.getTargetType() instanceof AstStringClafer) {
                IrStringVar[] refs = new IrStringVar[members.length];
                for (AstClafer sub : clafer.getSubs()) {
                    IrStringVar[] subRef = refStrings.get(sub);
                    int offset = getOffset(clafer, sub);
                    System.arraycopy(subRef, 0, refs, offset, subRef.length);
                }
                refStrings.put(clafer, refs);
            } else {
                IrIntVar[] refs = new IrIntVar[members.length];
                for (AstClafer sub : clafer.getSubs()) {
                    IrIntVar[] subRef = refPointers.get(sub);
                    // a sub clafer that refines the reference to a subtype of the target points
                    // into the subtype; this clafer's pointers point into the target
                    AstClafer subTarget = AstUtil.getInheritedRef(sub).getTargetType();
                    if (!subTarget.equals(ref.getTargetType()) && !subTarget.isPrimitive()) {
                        subRef = retargetRefPointers(subRef, subTarget, ref.getTargetType());
                    }
                    int offset = getOffset(clafer, sub);
                    System.arraycopy(subRef, 0, refs, offset, subRef.length);
                }
                refPointers.put(clafer, refs);
            }
        }

        if (!AstUtil.isTop(clafer) && !AstUtil.isTypeRoot(clafer)) {
            IrIntVar[] parentPointer = new IrIntVar[members.length];
            IrSetVar[] siblingSet = new IrSetVar[getScope(clafer.getParent())];
            List<IrSetExpr>[] unions = new List[siblingSet.length];
            for (int i = 0; i < unions.length; i++) {
                unions[i] = new ArrayList<>();
            }
            for (AstClafer sub : clafer.getSubs()) {
                int offset = getOffset(clafer, sub);
                int parentOffset = getOffset(clafer.getParent(), sub.getParent());

                IrIntVar[] subParentPointer = parentPointers.get(sub);
                for (int i = 0; i < subParentPointer.length; i++) {
                    IrIntExpr parentExpr = add(subParentPointer[i], parentOffset);
                    IrIntVar parentVar = domainInt(clafer + "@Parent#" + i, parentExpr.getDomain());
                    module.addConstraint(equal(parentVar, parentExpr));
                    assert parentPointer[i + offset] == null;
                    parentPointer[i + offset] = parentVar;
                }

                IrSetVar[] subSiblingSet = siblingSets.get(sub);
                for (int i = 0; i < subSiblingSet.length; i++) {
                    unions[i + parentOffset].add(offset(subSiblingSet[i], offset));
                }
            }
            for (int i = 0; i < siblingSet.length; i++) {
                IrSetExpr union = unionDisjoint(unions[i].toArray(new IrSetExpr[unions[i].size()]));
                siblingSet[i] = set(clafer.getName() + "#" + i,
                        union.getEnv(), union.getKer(), union.getCard());
                module.addConstraint(equal(siblingSet[i], union));
            }
            parentPointers.put(clafer, parentPointer);
            putSiblingSets(clafer, siblingSet);
        }
    }

    private void constrainAbstract(AstAbstractClafer clafer) {
        // Do nothing.
    }
    private final Map<AstClafer, IrSetVar> sets = new HashMap<>();
    private final Map<AstClafer, IrSetVar[]> siblingSets = new HashMap<>();
    private final Map<IrSetVar, Pair<AstClafer, Integer>> siblingSetOrigins = new HashMap<>();
    private final Map<AstClafer, IrIntVar[]> siblingBounds = new HashMap<>();
    private final Map<AstClafer, IrBoolVar[]> memberships = new HashMap<>();
    private final Map<AstClafer, IrIntVar[]> parentPointers = new HashMap<>();
    private final Map<AstClafer, IrIntVar[]> refPointers = new HashMap<>();
    private final Map<AstClafer, IrStringVar[]> refStrings = new HashMap<>();
    private final Map<AstClafer, IrIntExpr[][]> indices = new HashMap<>();
    private final Map<IrSetExpr, IrBoolExpr[]> setMemberChannels = new HashMap<>();
    private final Map<IrSetVar, Pair<AstConcreteClafer, Integer>> targetGroupSiblingSets = new HashMap<>();
    private final Map<Pair<AstConcreteClafer, AstClafer>, IrIntVar[]> targetGroupBinLoads = new HashMap<>();
    private final Set<Pair<IrIntExpr, IrBoolVar>> zeroWhenDead = new HashSet<>();
    private final Map<IrIntVar, Pair<IrBoolVar, Integer>> conditionalRefConstants = new HashMap<>();
    private int countCount = 0;
    private int concatRefsCount = 0;
    private int localCount = 0;

    private void putSiblingSets(AstClafer clafer, IrSetVar[] sets) {
        siblingSets.put(clafer, sets);
        for (int i = 0; i < sets.length; i++) {
            if (!sets[i].isConstant()) {
                siblingSetOrigins.put(sets[i], new Pair<>(clafer, i));
            }
        }
    }

    /**
     * If every element of {@code expr} is guaranteed to come from the sibling
     * sets of a single clafer under parents in some domain, returns that
     * {@code (clafer, parentIds)} pair; otherwise {@code null}.
     */
    private Pair<AstClafer, Domain> siblingOrigin(IrSetExpr expr) {
        if (expr instanceof IrSetVar setVar) {
            Pair<AstClafer, Integer> origin = siblingSetOrigins.get(setVar);
            return origin == null ? null : new Pair<>(origin.getFst(), constantDomain(origin.getSnd()));
        }
        if (expr instanceof IrJoinRelation join && join.isInjective()) {
            return indexedSiblingOrigin(join.getTake().getEnv(), join.getChildren());
        }
        if (expr instanceof IrSetElement element) {
            return indexedSiblingOrigin(element.getIndex().getDomain(), element.getArray());
        }
        if (expr instanceof IrContainsSetTernary ternary) {
            return siblingOrigin(ternary.getConsequent());
        }
        if (expr instanceof IrSetDifference diff) {
            return siblingOrigin(diff.getMinuend());
        }
        if (expr instanceof IrSetIntersection inter) {
            Pair<AstClafer, Domain> best = null;
            for (IrSetExpr op : inter.getOperands()) {
                Pair<AstClafer, Domain> origin = siblingOrigin(op);
                if (origin != null) {
                    if (best == null) {
                        best = origin;
                    } else if (best.getFst().equals(origin.getFst())) {
                        best = new Pair<>(best.getFst(), best.getSnd().intersection(origin.getSnd()));
                    }
                }
            }
            return best;
        }
        if (expr instanceof IrSetTernary ternary) {
            if (ternary.getConsequent().getEnv().isEmpty()) {
                return siblingOrigin(ternary.getAlternative());
            }
            if (ternary.getAlternative().getEnv().isEmpty()) {
                return siblingOrigin(ternary.getConsequent());
            }
            Pair<AstClafer, Domain> cOrigin = siblingOrigin(ternary.getConsequent());
            Pair<AstClafer, Domain> aOrigin = siblingOrigin(ternary.getAlternative());
            if (cOrigin != null && aOrigin != null && cOrigin.getFst().equals(aOrigin.getFst())) {
                return new Pair<>(cOrigin.getFst(), cOrigin.getSnd().union(aOrigin.getSnd()));
            }
            return null;
        }
        if (expr instanceof IrSetUnion union) {
            AstClafer clafer = null;
            Domain parents = EmptyDomain;
            for (IrSetExpr op : union.getOperands()) {
                if (op.getEnv().isEmpty()) {
                    continue;
                }
                Pair<AstClafer, Domain> origin = siblingOrigin(op);
                if (origin == null) {
                    return null;
                }
                if (clafer == null) {
                    clafer = origin.getFst();
                } else if (!clafer.equals(origin.getFst())) {
                    return null;
                }
                parents = parents.union(origin.getSnd());
            }
            return clafer == null ? null : new Pair<>(clafer, parents);
        }
        return null;
    }

    private Pair<AstClafer, Domain> indexedSiblingOrigin(Domain indices, IrSetArrayExpr array) {
        if (!(array instanceof IrSetArrayVar) || indices.isEmpty() || array.length() == 0) {
            return null;
        }
        Domain valid = indices.boundBetween(0, array.length() - 1);
        if (valid.isEmpty() || valid.size() > 1024) {
            return null;
        }
        AstClafer clafer = null;
        Domain parents = EmptyDomain;
        PrimitiveIterator.OfInt iter = valid.iterator();
        while (iter.hasNext()) {
            int idx = iter.nextInt();
            IrSetExpr child = get(array, idx);
            if (child.getEnv().isEmpty()) {
                continue;
            }
            Pair<AstClafer, Domain> origin = siblingOrigin(child);
            if (origin == null) {
                return null;
            }
            if (clafer == null) {
                clafer = origin.getFst();
            } else if (!clafer.equals(origin.getFst())) {
                return null;
            }
            parents = parents.union(origin.getSnd());
        }
        return clafer == null ? null : new Pair<>(clafer, parents);
    }

    private boolean areDisjointSets(IrSetExpr a, IrSetExpr b) {
        if (a.getEnv().isEmpty() || b.getEnv().isEmpty() || !a.getEnv().intersects(b.getEnv())) {
            return true;
        }
        if (a instanceof IrSetUnion ua) {
            for (IrSetExpr op : ua.getOperands()) {
                if (!areDisjointSets(op, b)) {
                    return false;
                }
            }
            return true;
        }
        if (b instanceof IrSetUnion ub) {
            for (IrSetExpr op : ub.getOperands()) {
                if (!areDisjointSets(a, op)) {
                    return false;
                }
            }
            return true;
        }
        if (a instanceof IrOffset oa && b instanceof IrOffset ob && oa.getOffset() == ob.getOffset()) {
            return areDisjointSets(oa.getSet(), ob.getSet());
        }
        if (a instanceof IrMask ma && b instanceof IrMask mb && ma.getFrom() == mb.getFrom()) {
            return areDisjointSets(ma.getSet(), mb.getSet());
        }
        if (a instanceof IrContainsSetTernary t && areDisjointSets(t.getConsequent(), b)) {
            return true;
        }
        if (b instanceof IrContainsSetTernary t && areDisjointSets(a, t.getConsequent())) {
            return true;
        }
        if (a instanceof IrSetDifference d && areDisjointSets(d.getMinuend(), b)) {
            return true;
        }
        if (b instanceof IrSetDifference d && areDisjointSets(a, d.getMinuend())) {
            return true;
        }
        if (a instanceof IrSetIntersection inter) {
            for (IrSetExpr op : inter.getOperands()) {
                if (areDisjointSets(op, b)) {
                    return true;
                }
            }
        }
        if (b instanceof IrSetIntersection inter) {
            for (IrSetExpr op : inter.getOperands()) {
                if (areDisjointSets(a, op)) {
                    return true;
                }
            }
        }
        if (a instanceof IrSetTernary t
                && areDisjointSets(t.getConsequent(), b)
                && areDisjointSets(t.getAlternative(), b)) {
            return true;
        }
        if (b instanceof IrSetTernary t
                && areDisjointSets(a, t.getConsequent())
                && areDisjointSets(a, t.getAlternative())) {
            return true;
        }
        Pair<AstClafer, Domain> oa = siblingOrigin(a);
        Pair<AstClafer, Domain> ob = siblingOrigin(b);
        return oa != null && ob != null && oa.getFst().equals(ob.getFst())
                && !oa.getSnd().intersects(ob.getSnd());
    }

    private boolean arePairwiseDisjoint(IrSetExpr[] ops) {
        if (ops.length <= 1) {
            return true;
        }
        // O(k) fast path 1: pairwise disjoint envelopes.
        Domain seenEnv = ops[0].getEnv();
        boolean envDisjoint = true;
        for (int i = 1; i < ops.length; i++) {
            Domain opEnv = ops[i].getEnv();
            if (seenEnv.intersects(opEnv)) {
                envDisjoint = false;
                break;
            }
            seenEnv = seenEnv.union(opEnv);
        }
        if (envDisjoint) {
            return true;
        }
        // O(k) fast path 2: all operands are sibling sets of the same clafer
        // (optionally with the same offset) under disjoint parent sets.
        int commonOffset = ops[0] instanceof IrOffset o ? o.getOffset() : 0;
        IrSetExpr firstBase = ops[0] instanceof IrOffset o ? o.getSet() : ops[0];
        Pair<AstClafer, Domain> firstOrigin = siblingOrigin(firstBase);
        if (firstOrigin != null) {
            AstClafer clafer = firstOrigin.getFst();
            Domain seenParents = firstOrigin.getSnd();
            boolean allSameSibling = true;
            for (int i = 1; i < ops.length; i++) {
                int off = ops[i] instanceof IrOffset o ? o.getOffset() : 0;
                if (off != commonOffset) {
                    allSameSibling = false;
                    break;
                }
                IrSetExpr base = ops[i] instanceof IrOffset o ? o.getSet() : ops[i];
                Pair<AstClafer, Domain> origin = siblingOrigin(base);
                if (origin == null || !clafer.equals(origin.getFst())
                        || seenParents.intersects(origin.getSnd())) {
                    allSameSibling = false;
                    break;
                }
                seenParents = seenParents.union(origin.getSnd());
            }
            if (allSameSibling) {
                return true;
            }
        }
        for (int i = 0; i < ops.length; i++) {
            for (int j = i + 1; j < ops.length; j++) {
                if (!areDisjointSets(ops[i], ops[j])) {
                    return false;
                }
            }
        }
        return true;
    }

    private IrBoolExpr simplifyConditional(IrBoolVar member, IrBoolExpr constraint) {
        if (member.isConstant()) {
            return implies(member, constraint);
        }
        if (constraint instanceof IrAnd and) {
            IrBoolExpr[] operands = and.getOperands();
            IrBoolExpr[] simplified = new IrBoolExpr[operands.length];
            for (int i = 0; i < operands.length; i++) {
                simplified[i] = simplifyConditional(member, operands[i]);
            }
            return and(simplified);
        }
        if (constraint instanceof IrCompare cmp) {
            IrCompare.Op op = cmp.getOp();
            if (IrCompare.Op.LessThanEqual.equals(op) || IrCompare.Op.Equal.equals(op)) {
                IrIntExpr left = cmp.getLeft();
                IrIntExpr right = cmp.getRight();
                if (zeroWhenDead.contains(new Pair<>(left, member))) {
                    if (right instanceof IrIntVar rhsVar) {
                        Pair<IrBoolVar, Integer> condConst = conditionalRefConstants.get(rhsVar);
                        if (condConst != null && member.equals(condConst.getFst())) {
                            int c = condConst.getSnd();
                            if (c != Integer.MIN_VALUE) {
                                return compare(left, op, mul(constant(c), member, enumDomain(0, c)));
                            }
                        }
                    }
                    if (right.isConstant()) {
                        int c = right.getLowBound();
                        if (c != Integer.MIN_VALUE) {
                            return compare(left, op, mul(constant(c), member, enumDomain(0, c)));
                        }
                    }
                    if (IrCompare.Op.LessThanEqual.equals(op) && right.getLowBound() >= 0) {
                        return cmp;
                    }
                } else if (zeroWhenDead.contains(new Pair<>(right, member))) {
                    if (left instanceof IrIntVar lhsVar) {
                        Pair<IrBoolVar, Integer> condConst = conditionalRefConstants.get(lhsVar);
                        if (condConst != null && member.equals(condConst.getFst())) {
                            int c = condConst.getSnd();
                            if (c != Integer.MIN_VALUE) {
                                return compare(mul(constant(c), member, enumDomain(0, c)), op, right);
                            }
                        }
                    }
                    if (left.isConstant()) {
                        int c = left.getLowBound();
                        if (c != Integer.MIN_VALUE) {
                            return compare(mul(constant(c), member, enumDomain(0, c)), op, right);
                        }
                    }
                    if (IrCompare.Op.LessThanEqual.equals(op) && left.getHighBound() <= 0) {
                        return cmp;
                    }
                }
            }
        }
        return implies(member, constraint);
    }

    private IrBoolExpr[] getSetMembers(IrSetExpr setSet, String prefix) {
        Domain env = setSet.getEnv();
        assert !env.isEmpty() && env.getLowBound() >= 0;
        int length = env.getHighBound() + 1;
        IrBoolExpr[] cached = setMemberChannels.get(setSet);
        if (cached != null) {
            if (cached.length == length) {
                return cached;
            }
            IrBoolExpr[] resized = Arrays.copyOf(cached, length);
            if (cached.length < length) {
                Arrays.fill(resized, cached.length, length, False);
            }
            return resized;
        }
        Domain ker = setSet.getKer();
        IrBoolExpr[] members = new IrBoolExpr[length];
        for (int i = 0; i < length; i++) {
            if (!env.contains(i)) {
                members[i] = False;
            } else if (ker.contains(i)) {
                members[i] = True;
            } else {
                members[i] = bool(prefix + "@" + i);
            }
        }
        if (!setSet.isConstant()) {
            module.addConstraint(boolChannel(members, setSet));
            setMemberChannels.put(setSet, members);
        }
        return members;
    }

    private IrIntVar tryGetTargetGroupBinLoad(AstConcreteClafer clafer, AstClafer setType, int parentId) {
        Pair<AstConcreteClafer, AstClafer> key = new Pair<>(clafer, setType);
        IrIntVar[] cached = targetGroupBinLoads.get(key);
        if (cached != null) {
            return cached[parentId];
        }
        IrIntVar[] owners = parentPointers.get(clafer);
        IrIntVar[] refs = refPointers.get(setType);
        if (owners == null || refs == null || refs.length < owners.length) {
            return null;
        }
        int uninitializedRef = getUninitalizedRef(setType.getRef().getTargetType());
        int[] weights = new int[owners.length];
        long totalWeight = 0;
        int positiveCount = 0;
        for (int v = 0; v < owners.length; v++) {
            Domain live = refs[v].getDomain().remove(uninitializedRef);
            if (!live.isConstant()) {
                return null;
            }
            int w = live.getLowBound();
            if (w < 0) {
                return null;
            }
            weights[v] = w;
            totalWeight += w;
            if (w > 0) {
                positiveCount++;
            }
        }
        if (totalWeight >= Integer.MAX_VALUE) {
            return null;
        }
        int parentScope = getScope(clafer.getParent());
        if (totalWeight == 0 || positiveCount == 0) {
            IrIntVar[] zeros = new IrIntVar[parentScope];
            Arrays.fill(zeros, Zero);
            targetGroupBinLoads.put(key, zeros);
            return Zero;
        }
        IrIntExpr[] itemBins = new IrIntExpr[positiveCount];
        int[] itemWeights = new int[positiveCount];
        boolean hasUnused = false;
        int idx = 0;
        for (int v = 0; v < owners.length; v++) {
            if (weights[v] > 0) {
                itemBins[idx] = owners[v];
                itemWeights[idx] = weights[v];
                if (owners[v].getHighBound() >= parentScope) {
                    hasUnused = true;
                }
                idx++;
            }
        }
        int numBins = hasUnused ? parentScope + 1 : parentScope;
        if (numBins < 2) {
            return null;
        }
        IrBoolVar[] parentMembers = memberships.get(clafer.getParent());
        IrIntVar[] loads = new IrIntVar[numBins];
        int totalInt = (int) totalWeight;
        for (int b = 0; b < parentScope; b++) {
            if (parentMembers[b].getDomain().isFalse()) {
                loads[b] = Zero;
            } else {
                loads[b] = boundInt("BinLoad@" + clafer.getName() + "." + setType.getName() + "#" + b, 0, totalInt);
                if (!parentMembers[b].getDomain().isTrue()) {
                    module.addConstraint(implies(not(parentMembers[b]), equal(loads[b], Zero)));
                    if (!loads[b].isConstant()) {
                        zeroWhenDead.add(new Pair<>(loads[b], parentMembers[b]));
                    }
                }
            }
        }
        if (hasUnused) {
            loads[parentScope] = boundInt("BinLoad@" + clafer.getName() + "." + setType.getName() + "#Unused", 0, totalInt);
        }
        module.addConstraint(binPacking(itemBins, itemWeights, loads));
        module.addConstraint(equal(add(loads), totalInt));
        targetGroupBinLoads.put(key, loads);
        return loads[parentId];
    }

    private class ExpressionCompiler {

        private final AstClafer thisType;
        private final int thisId;
        private final Map<AstLocal, IrIntExpr> locals = new HashMap<>();
        private IrBoolExpr evaluationGuard = True;
        private final boolean reifyDefinedness;
        private final List<IrBoolExpr> arithmeticDefinedness = new ArrayList<>();

        private IrBoolExpr currentGuard() {
            return and(memberships.get(thisType)[thisId], evaluationGuard);
        }

        private ExpressionCompiler(AstClafer thisType, int thisId) {
            this(thisType, thisId, false);
        }

        private ExpressionCompiler(AstClafer thisType, int thisId, boolean reifyDefinedness) {
            this.thisType = thisType;
            this.thisId = thisId;
            this.reifyDefinedness = reifyDefinedness;
        }

        private IrIntExpr guardDivisor(IrIntExpr divisor, IrIntExpr one) {
            if (!divisor.getDomain().contains(0)) {
                return divisor;
            }
            // D3 definedness survives simplification of the arithmetic result,
            // Boolean connectives and both branches of a conditional. Only an
            // absent context or quantified binding makes it vacuous.
            IrBoolExpr guard = currentGuard();
            IrBoolExpr nonzero = notEqual(divisor, Zero);
            IrBoolExpr defined = implies(guard, nonzero);
            if (reifyDefinedness) {
                arithmeticDefinedness.add(defined);
                // Keep undefined assertions evaluable so they yield counterexamples,
                // rather than restricting this or other assertions' search space.
                return ternary(and(guard, nonzero), divisor, one);
            }
            module.addConstraint(defined);
            return ternary(guard, divisor, one);
        }

        private IrExpr compile(AstExpr expr) {
            return switch (expr) {
                case AstArithm e -> visit(e);
                case AstBoolArithm e -> visit(e);
                case AstCard e -> visit(e);
                case AstChildRelation e -> visit(e);
                case AstCompare e -> visit(e);
                case AstConcat e -> visit(e);
                case AstConnected e -> visit(e);
                case AstConstant e -> visit(e);
                case AstDecimalConstant e -> visit(e);
                case AstDifference e -> visit(e);
                case AstDomainRestriction e -> visit(e);
                case AstDowncast e -> visit(e);
                case AstGlobal e -> visit(e);
                case AstIfThenElse e -> visit(e);
                case AstIntersection e -> visit(e);
                case AstInverse e -> visit(e);
                case AstJoin e -> visit(e);
                case AstJoinParent e -> visit(e);
                case AstJoinRef e -> visit(e);
                case AstLength e -> visit(e);
                case AstLocal e -> visit(e);
                case AstMax e -> visit(e);
                case AstMembership e -> visit(e);
                case AstMin e -> visit(e);
                case AstMinus e -> visit(e);
                case AstMod e -> visit(e);
                case AstNot e -> visit(e);
                case AstParentRelation e -> visit(e);
                case AstPrefix e -> visit(e);
                case AstProduct e -> visit(e);
                case AstFilteredAggregate e -> visit(e);
                case AstQuantify e -> visit(e);
                case AstRangeRestriction e -> visit(e);
                case AstRefRelation e -> visit(e);
                case AstSetTest e -> visit(e);
                case AstStringConstant e -> visit(e);
                case AstSuffix e -> visit(e);
                case AstSum e -> visit(e);
                case AstTernary e -> visit(e);
                case AstThis e -> visit(e);
                case AstTransitiveClosure e -> visit(e);
                case AstUnion e -> visit(e);
                case AstUpcast e -> visit(e);
            };
        }

        private IrExpr[] compile(AstExpr[] exprs) {
            IrExpr[] compiled = new IrExpr[exprs.length];
            for (int i = 0; i < compiled.length; i++) {
                compiled[i] = compile(exprs[i]);
            }
            return compiled;
        }

        private IrBoolExpr compile(AstBoolExpr expr) {
            return (IrBoolExpr) compile((AstExpr) expr);
        }

        private IrBoolExpr[] compile(AstBoolExpr[] exprs) {
            IrBoolExpr[] compiled = new IrBoolExpr[exprs.length];
            for (int i = 0; i < compiled.length; i++) {
                compiled[i] = compile(exprs[i]);
            }
            return compiled;
        }

        private IrIntExpr asInt(IrExpr expr) {
            if (expr instanceof IrIntExpr) {
                return (IrIntExpr) expr;
            }
            if (expr instanceof IrSetExpr) {
                return sum((IrSetExpr) expr);
            }
            // Bug.
            throw new AstException("Should not have passed type checking.");
        }

        private IrIntExpr[] asInts(IrExpr[] exprs) {
            IrIntExpr[] ints = new IrIntExpr[exprs.length];
            for (int i = 0; i < ints.length; i++) {
                ints[i] = asInt(exprs[i]);
            }
            return ints;
        }

        private IrSetExpr asSet(IrExpr expr) {
            if (expr instanceof IrIntExpr) {
                return singleton((IrIntExpr) expr);
            }
            if (expr instanceof IrSetExpr) {
                return (IrSetExpr) expr;
            }
            // Bug.
            throw new AstException("Should not have passed type checking.");
        }

        private IrSetExpr[] asSets(IrExpr[] exprs) {
            IrSetExpr[] sets = new IrSetExpr[exprs.length];
            for (int i = 0; i < sets.length; i++) {
                sets[i] = asSet(exprs[i]);
            }
            return sets;
        }

        private IrSetArrayExpr asRelation(IrExpr expr, ProductType type) {
            assert type.arity() == 2;
            if (expr instanceof IrIntArrayExpr) {
                return filterNotEqual((IrIntArrayExpr) expr, getUninitalizedRef(type.get(1)));
            } else if (expr instanceof IrSetArrayExpr) {
                return (IrSetArrayExpr) expr;
            }
            // Bug.
            throw new AstException("Should not have passed type checking.");
        }

        private IrStringExpr asString(IrExpr expr) {
            if (expr instanceof IrStringExpr) {
                return ((IrStringExpr) expr);
            }
            // Bug.
            throw new AstException("Should not have passed type checking.");
        }

        private IrStringExpr[] asString(IrExpr[] exprs) {
            IrStringExpr[] strings = new IrStringExpr[exprs.length];
            for (int i = 0; i < strings.length; i++) {
                strings[i] = asString(exprs[i]);
            }
            return strings;
        }

        private IrExpr visit(AstThis ast) {
            return constant(thisId);
        }

        private IrExpr visit(AstGlobal ast) {
            IrSetVar global = sets.get(ast.type());
            IrIntExpr single = IrUtil.asInt(global);
            if (single != null) {
                // Use an integer representation instead for a singleton set.
                return single;
            }
            return global;
        }

        private IrExpr visit(AstConstant ast) {
            int[][] value = ast.value();
            if (value.length == 1) {
                int[] set = value[0];
                return set.length == 1 ? constant(set[0]) : constant(set);
            }
            throw new UnsupportedOperationException("TODO");
        }

        private IrExpr visit(AstStringConstant ast) {
            return constant(ast.value());
        }

        private IrExpr visit(AstDecimalConstant ast) {
            throw new AstException("Decimal " + ast + " not scaled by type analysis");
        }

        private IrExpr visit(AstJoin ast) {
            IrExpr left = compile(ast.left());
            if (ast.right() instanceof AstChildRelation) {
                return doJoin(left, ((AstChildRelation) ast.right()).childType());
            }
            IrExpr right = compile(ast.right());
            if (right instanceof IrIntArrayExpr) {
                IrIntArrayExpr rightArray = (IrIntArrayExpr) right;
                if (left instanceof IrIntExpr) {
                    IrIntExpr uninitialized = constant(getUninitalizedRef(getType(ast).getClaferType()));
                    // Why uninitialized? The left expression can contain unused.
                    return element(snoc(rightArray, uninitialized), (IrIntExpr) left);
                } else if (left instanceof IrSetExpr) {
                    IrIntExpr uninitialized = constant(getUninitalizedRef(getType(ast).getClaferType()));
                    // Why uninitialized? The left expression can contain unused.
                    return joinFunction((IrSetExpr) left, snoc(rightArray, uninitialized), null);
                } else if (left instanceof IrIntArrayExpr) {
                    IrIntExpr uninitialized = constant(getUninitalizedRef(getType(ast).getCommonSupertype().get(1)));
                    // Why uninitialized? The left expression can contain unused.
                    IrIntArrayExpr leftArray = (IrIntArrayExpr) left;
                    rightArray = snoc(rightArray, uninitialized);
                    IrIntExpr[] join = new IrIntExpr[leftArray.length()];
                    for (int i = 0; i < join.length; i++) {
                        join[i] = element(rightArray, get(leftArray, i));
                    }
                    return array(join);
                } else if (left instanceof IrSetArrayExpr) {
                    IrIntExpr uninitialized = constant(getUninitalizedRef(getType(ast).getCommonSupertype().get(1)));
                    // Why uninitialized? The left expression can contain unused.
                    IrSetArrayExpr leftArray = (IrSetArrayExpr) left;
                    rightArray = snoc(rightArray, uninitialized);
                    IrSetExpr[] join = new IrSetExpr[leftArray.length()];
                    for (int i = 0; i < join.length; i++) {
                        // TODO global cardinality?
                        join[i] = joinFunction(get(leftArray, i), rightArray, null);

                    }
                    return array(join);
                }
            } else if (right instanceof IrSetArrayExpr) {
                // Why empty set? The left expression can contain unused.
                IrSetArrayExpr rightArray = snoc((IrSetArrayExpr) right, EmptySet);
                if (left instanceof IrIntExpr) {
                    // TODO which relations are injective?
                    return element(rightArray, (IrIntExpr) left);
                } else if (left instanceof IrSetExpr) {
                    // TODO which relations are injective?
                    return joinRelation((IrSetExpr) left, rightArray, false);
                } else if (left instanceof IrIntArrayExpr) {
                    IrIntArrayExpr leftArray = (IrIntArrayExpr) left;
                    IrSetExpr[] join = new IrSetExpr[leftArray.length()];
                    for (int i = 0; i < join.length; i++) {
                        // TODO which relations are injective?
                        join[i] = element(rightArray, get(leftArray, i));
                    }
                    return array(join);
                } else if (left instanceof IrSetArrayExpr) {
                    IrSetArrayExpr leftArray = ((IrSetArrayExpr) left);
                    IrSetExpr[] join = new IrSetExpr[leftArray.length()];
                    for (int i = 0; i < join.length; i++) {
                        // TODO which relations are injective?
                        join[i] = joinRelation(get(leftArray, i), rightArray, false);
                    }
                    return array(join);
                }
            }
            throw new AstException();
        }

        private IrExpr doJoin(IrExpr left, AstClafer right) {
            IrSetArrayExpr rightArray;
            if (right instanceof AstConcreteClafer) {
                // Why empty set? The "take" var can contain unused.
                rightArray = snoc(array(siblingSets.get(right)), EmptySet);
            } else {
                AstAbstractClafer abstractRight = (AstAbstractClafer) right;
                IrSetExpr[] array = new IrSetExpr[getScope(right.getParent())];
                Arrays.fill(array, EmptySet);
                for (AstClafer sub : abstractRight.getSubs()) {
                    int offset = getOffset(abstractRight, sub);
                    int parentOffset = getOffset(abstractRight.getParent(), sub.getParent());
                    IrSetVar[] subSiblingSet = siblingSets.get(sub);
                    for (int i = 0; i < subSiblingSet.length; i++) {
                        array[i + parentOffset] = unionDisjoint(array[i + parentOffset],
                                offset(subSiblingSet[i], offset));
                    }
                }
                // Why empty set? The "take" var can contain unused, as for a concrete clafer.
                rightArray = snoc(array(array), EmptySet);
            }
            if (left instanceof IrIntExpr) {
                IrIntExpr $intLeft = (IrIntExpr) left;
                if (Format.ParentGroup.equals(getFormat(right)) && right instanceof AstConcreteClafer) {
                    Card card = getCard((AstConcreteClafer) right);
                    if (card.getLow() == 1) {
                        assert card.isExact();
                        return $intLeft;
                    }
                }
                return element(rightArray, $intLeft);
            } else if (left instanceof IrSetExpr) {
                IrSetExpr $setLeft = (IrSetExpr) left;
                if ($setLeft instanceof IrSetVar setVar && targetGroupSiblingSets.containsKey(setVar)
                        && Format.ParentGroup.equals(getFormat(right))
                        && right instanceof AstConcreteClafer concreteRight
                        && getCard(concreteRight).getLow() == 1) {
                    FunctionalPartition partition = analysis.getPartition(targetGroupSiblingSets.get(setVar).getFst());
                    if (partition != null && right.getParent().equals(partition.target())) {
                        assert getCard(concreteRight).isExact();
                        return $setLeft;
                    }
                }
                return joinRelation($setLeft, rightArray, true);
            } else if (left instanceof IrIntArrayExpr) {
                IrIntArrayExpr leftArray = (IrIntArrayExpr) left;
                IrSetExpr[] join = new IrSetExpr[leftArray.length()];
                for (int i = 0; i < join.length; i++) {
                    // TODO which relations are injective?
                    join[i] = element(rightArray, get(leftArray, i));
                }
                return array(join);
            } else if (left instanceof IrSetArrayExpr) {
                IrSetArrayExpr leftArray = ((IrSetArrayExpr) left);
                IrSetExpr[] join = new IrSetExpr[leftArray.length()];
                for (int i = 0; i < join.length; i++) {
                    join[i] = joinRelation(get(leftArray, i), rightArray, true);
                }
                return array(join);
            }
            throw new AstException();
        }

        private IrExpr visit(AstJoinParent ast) {
            AstClafer childrenType = getCommonSupertype(ast.children()).getClaferType();

            IrExpr children = compile(ast.children());
            if (children instanceof IrIntExpr) {
                IrIntExpr intChildren = (IrIntExpr) children;
                switch (getFormat(childrenType)) {
                    case ParentGroup:
                        if (childrenType instanceof AstConcreteClafer) {
                            Card card = getCard((AstConcreteClafer) childrenType);
                            assert card.isExact();
                            return div(intChildren, card.getLow());
                        }
                    // fallthrough
                    case LowGroup:
                    case TargetGroup:
                    case SingletonGroup:
                        IrIntVar[] parents = parentPointers.get(childrenType);
                        if (intChildren.getHighBound() >= parents.length) {
                            // an unused child has no parent: the parent pointer of an unused child
                            parents = Util.snoc(parents, constant(getScope(childrenType.getParent())));
                        }
                        return element(parents, intChildren);
                }
            } else if (children instanceof IrSetExpr) {
                IrSetExpr setChildren = (IrSetExpr) children;
                if (setChildren.getEnv().isEmpty()) {
                    // e.g., `this` of an abstract clafer downcast to another subclafer
                    return EmptySet;
                }
                IrIntVar[] parents = parentPointers.get(childrenType);
                if (setChildren.getEnv().getHighBound() >= parents.length) {
                    // an unused child has no parent: the parent pointer of an unused child
                    parents = Util.snoc(parents, constant(getScope(childrenType.getParent())));
                }
                return joinFunction(setChildren, parents, null);
            }
            throw new AstException();
        }

        private IrExpr visit(AstJoinRef ast) {
            AstSetExpr deref = ast.deref();
            AstClafer derefType = getCommonSupertype(deref).getClaferType();

            Integer globalCardinality = null;
            IrExpr $deref = null;
            if (derefType.getRef().isUnique()) {
                if (deref instanceof AstJoin) {
                    AstJoin join = (AstJoin) deref;
                    if (join.right() instanceof AstChildRelation) {
                        IrExpr left = compile(join.left());
                        $deref = doJoin(left, ((AstChildRelation) join.right()).childType());

                        globalCardinality = left instanceof IrSetExpr
                                ? ((IrSetExpr) left).getCard().getHighBound()
                                : 1;
                        globalCardinality *= AstUtil.getConcreteSubs(derefType).size();
                    }
                }
                if ($deref == null) {
                    $deref = compile(deref);
                    globalCardinality = AstUtil.getConcreteSubs(derefType).stream()
                            .map(AstConcreteClafer::getParent)
                            .mapToInt(AstCompiler.this::getScope).sum();
                }
            } else {
                $deref = compile(deref);
            }

            AstRef ref = derefType.getRef();
            if (ref.getTargetType() instanceof AstStringClafer) {
                return derefString(ref, $deref, ast);
            }
            if (Format.TargetGroup.equals(getFormat(ref.getSourceType()))) {
                int targetScope = getScope(ref.getSourceType());
                if ($deref instanceof IrIntExpr intDeref) {
                    if (intDeref.getLowBound() >= 0 && intDeref.getHighBound() < targetScope) {
                        return intDeref;
                    }
                } else if ($deref instanceof IrSetExpr setDeref) {
                    if (setDeref.getEnv().isEmpty()
                            || (setDeref.getEnv().getLowBound() >= 0 && setDeref.getEnv().getHighBound() < targetScope)) {
                        return setDeref;
                    }
                }
            }
            if ($deref instanceof IrIntExpr) {
                // Why zero? The "take" var can contain unused.
                return element(Util.snoc(refPointers.get(ref.getSourceType()), Zero), (IrIntExpr) $deref);
            } else if ($deref instanceof IrSetExpr) {
                // Why zero? The "take" var can contain unused.
                return joinFunction((IrSetExpr) $deref, Util.snoc(refPointers.get(ref.getSourceType()), Zero), globalCardinality);
            }
            throw new AstException();
        }

        /*
         * The string of a string reference joined over at most one clafer. A set of strings is
         * only supported as an operand of a comparison (compileComparand).
         */
        private IrStringExpr derefString(AstRef ref, IrExpr $deref, AstJoinRef ast) {
            // Why empty string? The "take" var can contain unused.
            IrStringExpr[] refs = Util.snoc(refStrings.get(ref.getSourceType()), EmptyString);
            if ($deref instanceof IrIntExpr) {
                return element(refs, (IrIntExpr) $deref);
            } else if ($deref instanceof IrSetExpr) {
                IrSetExpr $setDeref = (IrSetExpr) $deref;
                if ($setDeref.getCard().getHighBound() == 1) {
                    return element(refs, max($setDeref, refs.length - 1));
                }
                throw new JoinSetWithStringException(ast, $setDeref.getCard());
            }
            throw new AstException();
        }

        private IrExpr visit(AstCard ast) {
            IrExpr set = compile(ast.set());
            if (set instanceof IrIntExpr) {
                return One;
            } else if (set instanceof IrSetExpr) {
                return card((IrSetExpr) set);
            } else if (set instanceof IrIntArrayExpr) {
                IrIntArrayExpr array = (IrIntArrayExpr) set;
                Type type = getType(ast.set());
                assert type.getCommonSupertype().arity() == 2;
                return countNotEqual(getUninitalizedRef(type.getCommonSupertype().get(1)), array);
            }
            IrSetArrayExpr array = ((IrSetArrayExpr) set);
            IrIntExpr[] cards = new IrIntExpr[array.length()];
            for (int i = 0; i < cards.length; i++) {
                cards[i] = card(get(array, i));
            }
            return add(cards);
        }

        private IrExpr visit(AstMax ast) {
            IrExpr set = compile(ast.set());
            if (set instanceof IrIntExpr) {
                return set;
            }
            IrSetExpr values = (IrSetExpr) set;
            // Selection preserves emptiness; only arithmetic coerces it to zero.
            return ternary(greaterThan(card(values), Zero), singleton(max(values, 0)), EmptySet);
        }

        private IrExpr visit(AstMin ast) {
            IrExpr set = compile(ast.set());
            if (set instanceof IrIntExpr) {
                return set;
            }
            IrSetExpr values = (IrSetExpr) set;
            // Selection preserves emptiness; only arithmetic coerces it to zero.
            return ternary(greaterThan(card(values), Zero), singleton(min(values, 0)), EmptySet);
        }

        private IrExpr visit(AstNot ast) {
            return not(compile(ast.expr()));
        }

        private IrExpr visit(AstMinus ast) {
            return minus(asInt(compile(ast.expr())));
        }

        /*
         * A set of strings, e.g. names.ref for names -> string 2: each string with whether it
         * is in the set. Choco-solver has no sets of strings, so a comparison of sets of strings is
         * compiled string by string (https://github.com/gsdlab/chocosolver/issues/49).
         */
        private record StringSet(IrBoolExpr[] members, IrStringExpr[] strings) {

            static StringSet of(IrStringExpr string) {
                return new StringSet(new IrBoolExpr[]{True}, new IrStringExpr[]{string});
            }

            StringSet union(StringSet other) {
                return new StringSet(Util.concat(new IrBoolExpr[][]{members, other.members}),
                        Util.concat(new IrStringExpr[][]{strings, other.strings}));
            }

            StringSet guard(IrBoolExpr condition) {
                IrBoolExpr[] guarded = new IrBoolExpr[members.length];
                for (int i = 0; i < guarded.length; i++) {
                    guarded[i] = and(condition, members[i]);
                }
                return new StringSet(guarded, strings);
            }

            IrStringExpr singletonOrNull() {
                IrStringExpr single = null;
                for (int i = 0; i < strings.length; i++) {
                    if (members[i].getDomain().isFalse()) {
                        continue;
                    }
                    if (!members[i].getDomain().isTrue() || single != null) {
                        return null;
                    }
                    single = strings[i];
                }
                return single;
            }

            IrBoolExpr contains(IrStringExpr string) {
                IrBoolExpr[] matches = new IrBoolExpr[strings.length];
                for (int i = 0; i < matches.length; i++) {
                    matches[i] = members[i].getDomain().isFalse()
                            ? False
                            : and(members[i], equal(string, strings[i]));
                }
                return or(matches);
            }

            StringSet difference(StringSet other) {
                IrBoolExpr[] remaining = new IrBoolExpr[members.length];
                for (int i = 0; i < remaining.length; i++) {
                    remaining[i] = members[i].getDomain().isFalse()
                            ? False
                            : and(members[i], not(other.contains(strings[i])));
                }
                return new StringSet(remaining, strings);
            }

            StringSet intersection(StringSet other) {
                IrBoolExpr[] common = new IrBoolExpr[members.length];
                for (int i = 0; i < common.length; i++) {
                    common[i] = members[i].getDomain().isFalse()
                            ? False
                            : and(members[i], other.contains(strings[i]));
                }
                return new StringSet(common, strings);
            }

            /*
             * Every string of this set is in the other set.
             */
            IrBoolExpr subsetEq(StringSet other) {
                IrBoolExpr[] subset = new IrBoolExpr[strings.length];
                for (int i = 0; i < strings.length; i++) {
                    subset[i] = members[i].getDomain().isFalse()
                            ? True
                            : implies(members[i], other.contains(strings[i]));
                }
                return and(subset);
            }

            /*
             * Symmetric set equality that emits a single string comparison for 1x1
             * string sets and shares pairwise IR comparisons across both subset
             * directions for larger sets.
             */
            IrBoolExpr equalsSet(StringSet other) {
                int activeLeft = 0;
                int lastLeft = -1;
                for (int i = 0; i < strings.length; i++) {
                    if (!members[i].getDomain().isFalse()) {
                        activeLeft++;
                        lastLeft = i;
                    }
                }
                int activeRight = 0;
                int lastRight = -1;
                for (int j = 0; j < other.strings.length; j++) {
                    if (!other.members[j].getDomain().isFalse()) {
                        activeRight++;
                        lastRight = j;
                    }
                }
                if (activeLeft == 0 && activeRight == 0) {
                    return True;
                }
                if (activeLeft == 0) {
                    IrBoolExpr[] absent = new IrBoolExpr[other.members.length];
                    for (int j = 0; j < other.members.length; j++) {
                        absent[j] = not(other.members[j]);
                    }
                    return and(absent);
                }
                if (activeRight == 0) {
                    IrBoolExpr[] absent = new IrBoolExpr[members.length];
                    for (int i = 0; i < members.length; i++) {
                        absent[i] = not(members[i]);
                    }
                    return and(absent);
                }
                if (activeLeft == 1 && activeRight == 1) {
                    IrBoolExpr m1 = members[lastLeft];
                    IrBoolExpr m2 = other.members[lastRight];
                    IrBoolExpr present = m2.getDomain().isTrue() ? m2 : m1;
                    return and(ifOnlyIf(m1, m2), implies(present, equal(strings[lastLeft], other.strings[lastRight])));
                }
                IrBoolExpr[][] eq = new IrBoolExpr[strings.length][other.strings.length];
                for (int i = 0; i < strings.length; i++) {
                    if (members[i].getDomain().isFalse()) {
                        continue;
                    }
                    for (int j = 0; j < other.strings.length; j++) {
                        if (other.members[j].getDomain().isFalse()) {
                            continue;
                        }
                        eq[i][j] = equal(strings[i], other.strings[j]);
                    }
                }
                IrBoolExpr[] leftInRight = new IrBoolExpr[strings.length];
                for (int i = 0; i < strings.length; i++) {
                    if (members[i].getDomain().isFalse()) {
                        leftInRight[i] = True;
                        continue;
                    }
                    IrBoolExpr[] in = new IrBoolExpr[other.strings.length];
                    for (int j = 0; j < other.strings.length; j++) {
                        in[j] = eq[i][j] == null ? False : and(other.members[j], eq[i][j]);
                    }
                    leftInRight[i] = implies(members[i], or(in));
                }
                IrBoolExpr[] rightInLeft = new IrBoolExpr[other.strings.length];
                for (int j = 0; j < other.strings.length; j++) {
                    if (other.members[j].getDomain().isFalse()) {
                        rightInLeft[j] = True;
                        continue;
                    }
                    IrBoolExpr[] in = new IrBoolExpr[strings.length];
                    for (int i = 0; i < strings.length; i++) {
                        in[i] = eq[i][j] == null ? False : and(members[i], eq[i][j]);
                    }
                    rightInLeft[j] = implies(other.members[j], or(in));
                }
                return and(and(leftInRight), and(rightInLeft));
            }
        }

        /*
         * Comparisons retain membership through string set operations and conditionals.
         * In particular an empty optional reference is not the singleton empty string.
         */
        private Object compileComparand(AstSetExpr ast) {
            if (!getType(ast).isString()) {
                return compile(ast);
            }
            if (ast instanceof AstUnion union) {
                return asStringSet(compileComparand(union.left()))
                        .union(asStringSet(compileComparand(union.right())));
            }
            if (ast instanceof AstDifference difference) {
                return asStringSet(compileComparand(difference.left()))
                        .difference(asStringSet(compileComparand(difference.right())));
            }
            if (ast instanceof AstIntersection intersection) {
                return asStringSet(compileComparand(intersection.left()))
                        .intersection(asStringSet(compileComparand(intersection.right())));
            }
            if (ast instanceof AstTernary ternary) {
                IrBoolExpr condition = compile(ternary.antecedent());
                StringSet consequent = asStringSet(compileComparand(ternary.consequent()));
                StringSet alternative = asStringSet(compileComparand(ternary.alternative()));
                return consequent.guard(condition).union(alternative.guard(not(condition)));
            }
            if (ast instanceof AstJoinRef joinRef) {
                AstRef ref = getCommonSupertype(joinRef.deref()).getClaferType().getRef();
                if (ref != null && ref.getTargetType() instanceof AstStringClafer) {
                    IrExpr $deref = compile(joinRef.deref());
                    if ($deref instanceof IrSetExpr $setDeref) {
                        IrStringExpr[] refs = refStrings.get(ref.getSourceType());
                        int[] env = $setDeref.getEnv().getValues();
                        IrBoolExpr[] members = new IrBoolExpr[env.length];
                        IrStringExpr[] strings = new IrStringExpr[env.length];
                        for (int i = 0; i < env.length; i++) {
                            members[i] = member(constant(env[i]), $setDeref);
                            strings[i] = refs[env[i]];
                        }
                        if (env.length == 1 && members[0].getDomain().isTrue()) {
                            return strings[0];
                        }
                        return new StringSet(members, strings);
                    }
                    return derefString(ref, $deref, joinRef);
                }
            }
            if (ast instanceof AstConstant constant && constant.value()[0].length == 0) {
                return new StringSet(new IrBoolExpr[0], new IrStringExpr[0]);
            }
            return asString(compile(ast));
        }

        private StringSet asStringSet(Object comparand) {
            return comparand instanceof StringSet stringSet
                    ? stringSet : StringSet.of((IrStringExpr) comparand);
        }

        private IrExpr visit(AstSetTest ast) {
            Object leftComparand = compileComparand(ast.left());
            Object rightComparand = compileComparand(ast.right());
            if (leftComparand instanceof StringSet || rightComparand instanceof StringSet) {
                StringSet leftSet = asStringSet(leftComparand);
                StringSet rightSet = asStringSet(rightComparand);
                IrStringExpr leftSingle = leftSet.singletonOrNull();
                IrStringExpr rightSingle = rightSet.singletonOrNull();
                if (leftSingle != null && rightSingle != null) {
                    return AstSetTest.Op.Equal.equals(ast.op())
                            ? equal(leftSingle, rightSingle)
                            : notEqual(leftSingle, rightSingle);
                }
                IrBoolExpr equal = leftSet.equalsSet(rightSet);
                return AstSetTest.Op.Equal.equals(ast.op()) ? equal : not(equal);
            }
            IrExpr left = (IrExpr) leftComparand;
            IrExpr right = (IrExpr) rightComparand;

            if (left instanceof IrIntExpr && right instanceof IrIntExpr) {
                IrIntExpr intLeft = (IrIntExpr) left;
                IrIntExpr intRight = (IrIntExpr) right;
                switch (ast.op()) {
                    case Equal:
                        return equal(intLeft, intRight);
                    case NotEqual:
                        return notEqual(intLeft, intRight);
                }
            }

            if (left instanceof IrStringExpr && right instanceof IrStringExpr) {
                IrStringExpr stringLeft = (IrStringExpr) left;
                IrStringExpr stringRight = (IrStringExpr) right;
                switch (ast.op()) {
                    case Equal:
                        return equal(stringLeft, stringRight);
                    case NotEqual:
                        return notEqual(stringLeft, stringRight);
                }
            }

            if (left instanceof IrIntArrayExpr) {
                IrIntArrayExpr leftArray = (IrIntArrayExpr) left;
                if (right instanceof IrIntArrayExpr) {
                    IrIntArrayExpr rightArray = (IrIntArrayExpr) right;
                    IrBoolExpr equal = equal(leftArray, rightArray);
                    return AstSetTest.Op.Equal.equals(ast.op()) ? equal : not(equal);
                } else if (right instanceof IrSetArrayExpr) {
                    Type type = getType(ast.left());
                    AstClafer returnType = type.getCommonSupertype().get(1);
                    IrSetArrayExpr rightArray = (IrSetArrayExpr) right;
                    // TODO use asRelation
                    IrBoolExpr equal = equal(IrUtil.asArray(filterNotEqual(leftArray, getUninitalizedRef(returnType))), IrUtil.asArray(rightArray));
                    return AstSetTest.Op.Equal.equals(ast.op()) ? equal : not(equal);
                }
            } else if (left instanceof IrSetArrayExpr) {
                IrSetArrayExpr leftArray = (IrSetArrayExpr) left;
                if (right instanceof IrIntArrayExpr) {
                    Type type = getType(ast.right());
                    AstClafer returnType = type.getCommonSupertype().get(1);
                    IrIntArrayExpr rightArray = (IrIntArrayExpr) right;
                    // TODO use asRelation
                    IrBoolExpr equal = equal(IrUtil.asArray(leftArray), IrUtil.asArray(filterNotEqual(rightArray, getUninitalizedRef(returnType))));
                    return AstSetTest.Op.Equal.equals(ast.op()) ? equal : not(equal);
                } else if (right instanceof IrSetArrayExpr) {
                    IrSetArrayExpr rightArray = (IrSetArrayExpr) right;
                    IrBoolExpr equal = equal(IrUtil.asArray(leftArray), IrUtil.asArray(rightArray));
                    return AstSetTest.Op.Equal.equals(ast.op()) ? equal : not(equal);
                }
            }

            if (left instanceof IrSetExpr setLeft && right instanceof IrIntExpr intRight && !intRight.hasExactIntDomain()) {
                IrBoolExpr eq = trySetEqualsWideInt(setLeft, intRight);
                if (eq != null) {
                    return AstSetTest.Op.Equal.equals(ast.op()) ? eq : not(eq);
                }
            }
            if (right instanceof IrSetExpr setRight && left instanceof IrIntExpr intLeft && !intLeft.hasExactIntDomain()) {
                IrBoolExpr eq = trySetEqualsWideInt(setRight, intLeft);
                if (eq != null) {
                    return AstSetTest.Op.Equal.equals(ast.op()) ? eq : not(eq);
                }
            }

            switch (ast.op()) {
                case Equal:
                    return equal(asSet(left), asSet(right));
                case NotEqual:
                    return notEqual(asSet(left), asSet(right));
                default:
                    throw new AstException();
            }
        }

        private IrBoolExpr trySetEqualsWideInt(IrSetExpr set, IrIntExpr val) {
            if (set.getCard().getHighBound() == 0 || set.getEnv().isEmpty()) {
                return False;
            }
            if (BigInteger.valueOf(set.getEnv().getHighBound()).compareTo(val.getLowBoundBig()) < 0
                    || BigInteger.valueOf(set.getEnv().getLowBound()).compareTo(val.getHighBoundBig()) > 0) {
                return False;
            }
            if (set instanceof IrJoinFunction jf && jf.getTake().getEnv().sizeLong() == 1L) {
                int idx = jf.getTake().getEnv().getLowBound();
                return and(member(constant(idx), jf.getTake()), equal(get(jf.getRefs(), idx), val));
            }
            if (set instanceof IrSetTernary tern) {
                if (tern.getConsequent() instanceof IrSingleton s && tern.getAlternative().getCard().getHighBound() == 0) {
                    return and(tern.getAntecedent(), equal(s.getValue(), val));
                }
                if (tern.getAlternative() instanceof IrSingleton s && tern.getConsequent().getCard().getHighBound() == 0) {
                    return and(not(tern.getAntecedent()), equal(s.getValue(), val));
                }
            }
            return null;
        }

        private IrExpr visit(AstCompare ast) {
            IrIntExpr left = asInt(compile(ast.left()));
            IrIntExpr right = asInt(compile(ast.right()));
            switch (ast.op()) {
                case LessThan:
                    return lessThan(left, right);
                case LessThanEqual:
                    return lessThanEqual(left, right);
                case GreaterThan:
                    return greaterThan(left, right);
                case GreaterThanEqual:
                    return greaterThanEqual(left, right);
                default:
                    throw new AstException();
            }
        }

        private IrExpr visit(AstArithm ast) {
            IrIntExpr[] operands = asInts(compile(ast.operands()));
            switch (ast.op()) {
                case Add:
                    return add(operands);
                case Sub:
                    return sub(operands);
                case Mul:
                    // A decimal times an integer is limited by the range of decimals.
                    Domain mulRange = getType(ast).isDecimal() ? getDecimalRange() : getMulRange();
                    IrIntExpr product = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        product = mul(product, operands[i], mulRange);
                    }
                    return product;
                case Div:
                    IrIntExpr quotient = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        quotient = div(quotient, guardDivisor(operands[i], One));
                    }
                    return quotient;
                case DecimalMul:
                    IrIntExpr decimalProduct = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        decimalProduct = decimalArithm(IrDecimalArithm.Op.Mul, decimalProduct, operands[i],
                                getDecimalOne(), getDecimalRange());
                    }
                    return decimalProduct;
                case DecimalDiv:
                    IrIntExpr decimalQuotient = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        decimalQuotient = decimalArithm(IrDecimalArithm.Op.Div, decimalQuotient,
                                guardDivisor(operands[i], constant(getDecimalOne())),
                                getDecimalOne(), getDecimalRange());
                    }
                    return decimalQuotient;
                default:
                    throw new AstException();
            }
        }

        private IrExpr visit(AstMod ast) {
            IrIntExpr dividend = asInt(compile(ast.dividend()));
            IrIntExpr divisor = asInt(compile(ast.divisor()));
            return mod(dividend, guardDivisor(divisor, One));
        }

        private boolean startsAtThisSetChild(AstSetExpr expr) {
            if (expr instanceof AstUpcast upcast) {
                return startsAtThisSetChild(upcast.base());
            }
            if (expr instanceof AstDowncast downcast) {
                return startsAtThisSetChild(downcast.base());
            }
            if (expr instanceof AstJoinRef joinRef) {
                return startsAtThisSetChild(joinRef.deref());
            }
            if (expr instanceof AstJoin join && join.right() instanceof AstChildRelation childRel) {
                AstSetExpr left = join.left();
                while (left instanceof AstUpcast up) {
                    left = up.base();
                }
                if (left instanceof AstThis) {
                    AstClafer child = childRel.childType();
                    if (Format.ParentGroup.equals(getFormat(child))
                            && child instanceof AstConcreteClafer concrete
                            && getCard(concrete).getLow() == 1) {
                        return false;
                    }
                    return true;
                }
                return startsAtThisSetChild(join.left());
            }
            return false;
        }

        private IrIntExpr concatRefs(AstSetExpr set, Monoid<IrIntExpr> monoid) {
            AstClafer setType = getCommonSupertype(set).getClaferType();
            assert setType.hasRef();
            IrIntVar[] refs = refPointers.get(setType);
            String name = monoid.getClass().getSimpleName();
            int count = concatRefsCount++;
            boolean isSum = monoid == Sum.Singleton;

            IrBoolExpr[] members;
            if (set instanceof AstGlobal) {
                members = memberships.get(setType);
            } else {
                IrExpr $set = compile(set);
                if ($set instanceof IrIntExpr) {
                    IrIntExpr intSet = (IrIntExpr) $set;
                    return intSet.getHighBound() >= refs.length
                            ? element(snoc(array(refs), monoid.empty()), intSet)
                            : element(refs, intSet);
                }
                IrSetExpr setSet = (IrSetExpr) $set;
                if (setSet.getEnv().isEmpty()) {
                    return monoid.empty();
                }
                assert setSet.getEnv().getLowBound() >= 0;
                if (setSet instanceof IrSetVar setVar && targetGroupSiblingSets.containsKey(setVar)) {
                    Pair<AstConcreteClafer, Integer> info = targetGroupSiblingSets.get(setVar);
                    if (isSum) {
                        IrIntVar binLoad = tryGetTargetGroupBinLoad(info.getFst(), setType, info.getSnd());
                        if (binLoad != null) {
                            return binLoad;
                        }
                    }
                    IrIntVar[] owners = parentPointers.get(info.getFst());
                    int parentId = info.getSnd();
                    members = new IrBoolExpr[owners.length];
                    for (int i = 0; i < owners.length; i++) {
                        members[i] = equal(owners[i], parentId);
                    }
                } else {
                    members = getSetMembers(setSet, name + "Member" + count);
                }
            }
            assert members.length <= refs.length;

            int uninitializedRef = getUninitalizedRef(setType.getRef().getTargetType());
            IrBoolVar[] setMembers = memberships.get(setType);
            if (isSum) {
                List<IrIntExpr> terms = new ArrayList<>(members.length);
                for (int i = 0; i < members.length; i++) {
                    if (members[i].getDomain().isFalse()) {
                        continue;
                    }
                    Domain refDomain = refs[i].getDomain();
                    Domain liveDomain = refDomain.remove(uninitializedRef);
                    if (liveDomain.isEmpty()) {
                        continue;
                    }
                    IrBoolExpr active = refDomain.contains(uninitializedRef)
                            && !members[i].equals(setMembers[i])
                            ? and(members[i], setMembers[i])
                            : members[i];
                    if (active.getDomain().isFalse()) {
                        continue;
                    }
                    if (liveDomain.isConstant() && liveDomain.getLowBound() != Integer.MIN_VALUE) {
                        int weight = liveDomain.getLowBound();
                        if (weight == 0) {
                            continue;
                        }
                        if (active.getDomain().isTrue()) {
                            terms.add(constant(weight));
                        } else if (weight == 1) {
                            terms.add(active);
                        } else if (weight == -1) {
                            terms.add(minus(active));
                        } else {
                            terms.add(mul(constant(weight), active, enumDomain(0, weight)));
                        }
                    } else if (active.getDomain().isTrue() && !refDomain.contains(uninitializedRef)) {
                        terms.add(refs[i]);
                    } else {
                        Domain domain = liveDomain.union(Domains.ZeroDomain);
                        IrIntVar score = domainInt(name + count + "@" + i, domain);
                        module.addConstraint(ifThenElse(active,
                                equal(score, refs[i]), equal(score, Zero)));
                        terms.add(score);
                    }
                }
                IrIntExpr sumExpr = terms.isEmpty() ? Zero : add(terms);
                if (!sumExpr.isConstant() && startsAtThisSetChild(set)) {
                    IrBoolVar thisMember = memberships.get(thisType)[thisId];
                    if (!thisMember.isConstant()) {
                        zeroWhenDead.add(new Pair<>(sumExpr, thisMember));
                    }
                }
                return sumExpr;
            }

            List<IrIntExpr> scores = new ArrayList<>(members.length);
            IrIntExpr identity = monoid.empty();
            for (int i = 0; i < members.length; i++) {
                if (members[i].getDomain().isFalse()) {
                    continue;
                }
                Domain refDomain = refs[i].getDomain();
                Domain liveDomain = refDomain.remove(uninitializedRef);
                if (liveDomain.isEmpty()) {
                    continue;
                }
                IrBoolExpr active = refDomain.contains(uninitializedRef)
                        && !members[i].equals(setMembers[i])
                        ? and(members[i], setMembers[i])
                        : members[i];
                active = and(currentGuard(), active);
                if (active.getDomain().isFalse()) {
                    continue;
                }
                Domain domain = liveDomain.union(identity.getDomain());
                IrIntVar score = domainInt(name + count + "@" + i, domain);
                module.addConstraint(ifThenElse(active,
                        equal(score, refs[i]), equal(score, identity)));
                scores.add(score);
            }
            return scores.isEmpty() ? identity : monoid.concat(scores.toArray(new IrIntExpr[scores.size()]));
        }

        private IrExpr visit(AstSum ast) {
            return concatRefs(ast.set(), Sum.Singleton);
        }

        private IrExpr visit(AstProduct ast) {
            return concatRefs(ast.set(), new Product(getMulRange().insert(1)));
        }

        private IrExpr visit(AstBoolArithm ast) {
            IrBoolExpr[] operands = compile(ast.operands());
            switch (ast.op()) {
                case And:
                    return and(operands);
                case IfOnlyIf:
                    IrBoolExpr ifOnlyIf = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        ifOnlyIf = ifOnlyIf(ifOnlyIf, operands[i]);
                    }
                    return ifOnlyIf;
                case Implies:
                    IrBoolExpr implies = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        implies = implies(implies, operands[i]);
                    }
                    return implies;
                case Or:
                    return or(operands);
                case Xor:
                    IrBoolExpr xor = operands[0];
                    for (int i = 1; i < operands.length; i++) {
                        xor = xor(xor, operands[i]);
                    }
                    return xor;
                default:
                    throw new AstException();
            }
        }

        private IrExpr visit(AstDifference ast) {
            ProductType supertype = getCommonSupertype(ast);
            if (supertype.arity() == 1) {
                return difference(
                        asSet(compile(ast.left())),
                        asSet(compile(ast.right())));
            }
            IrExpr left = compile(ast.left());
            IrExpr right = compile(ast.right());
            IrSetExpr[] leftArray = IrUtil.asArray(asRelation(left, getCommonSupertype(ast.left())));
            IrSetExpr[] rightArray = IrUtil.asArray(asRelation(right, getCommonSupertype(ast.right())));
            assert leftArray.length == rightArray.length;
            IrSetExpr[] diff = new IrSetExpr[leftArray.length];
            for (int i = 0; i < diff.length; i++) {
                diff[i] = difference(leftArray[i], rightArray[i]);
            }
            return array(diff);
        }

        private IrExpr visit(AstIntersection ast) {
            ProductType supertype = getCommonSupertype(ast);
            if (supertype.arity() == 1) {
                return intersection(
                        asSet(compile(ast.left())),
                        asSet(compile(ast.right())));
            }
            IrExpr left = compile(ast.left());
            IrExpr right = compile(ast.right());
            IrSetExpr[] leftArray = IrUtil.asArray(asRelation(left, getCommonSupertype(ast.left())));
            IrSetExpr[] rightArray = IrUtil.asArray(asRelation(right, getCommonSupertype(ast.right())));
            assert leftArray.length == rightArray.length;
            IrSetExpr[] inter = new IrSetExpr[leftArray.length];
            for (int i = 0; i < inter.length; i++) {
                inter[i] = intersection(leftArray[i], rightArray[i]);
            }
            return array(inter);
        }

        private void collectUnionOperands(AstSetExpr expr, ProductType supertype, List<AstSetExpr> out) {
            if (expr instanceof AstUnion union && getCommonSupertype(union).equals(supertype)) {
                collectUnionOperands(union.left(), supertype, out);
                collectUnionOperands(union.right(), supertype, out);
            } else {
                out.add(expr);
            }
        }

        private Domain addUnionOperand(IrSetExpr irOp, Set<IrSetExpr> seen, List<IrSetExpr> out, Domain constants) {
            if (irOp instanceof IrSetUnion nested && nested.isDisjoint()) {
                for (IrSetExpr sub : nested.getOperands()) {
                    constants = addUnionOperand(sub, seen, out, constants);
                }
                return constants;
            }
            if (irOp instanceof IrOffset off && off.getSet() instanceof IrSetUnion nested && nested.isDisjoint()) {
                for (IrSetExpr sub : nested.getOperands()) {
                    constants = addUnionOperand(offset(sub, off.getOffset()), seen, out, constants);
                }
                return constants;
            }
            if (irOp.isConstant()) {
                return constants.union(irOp.getKer());
            }
            if (seen.add(irOp)) {
                out.add(irOp);
            }
            return constants;
        }

        private IrExpr visit(AstUnion ast) {
            ProductType supertype = getCommonSupertype(ast);
            if (supertype.arity() == 1 && supertype.getClaferType() instanceof AstStringClafer) {
                throw new AstException("Choco-solver supports unions of strings in equality and membership comparisons; "
                        + "this operation requires a single string. Parenthesize each concatenation before forming its union.");
            }
            if (supertype.arity() == 1) {
                List<AstSetExpr> astOperands = new ArrayList<>();
                collectUnionOperands(ast, supertype, astOperands);
                List<IrSetExpr> irOperands = new ArrayList<>(astOperands.size());
                Set<IrSetExpr> seen = new HashSet<>();
                Domain constants = EmptyDomain;
                for (AstSetExpr astOp : astOperands) {
                    constants = addUnionOperand(asSet(compile(astOp)), seen, irOperands, constants);
                }
                if (!constants.isEmpty()) {
                    irOperands.add(constant(constants));
                }
                if (irOperands.isEmpty()) {
                    return EmptySet;
                }
                if (irOperands.size() == 1) {
                    return irOperands.get(0);
                }
                IrSetExpr[] ops = irOperands.toArray(new IrSetExpr[irOperands.size()]);
                return arePairwiseDisjoint(ops) ? unionDisjoint(ops) : union(ops);
            }

            IrExpr left = compile(ast.left());
            IrExpr right = compile(ast.right());
            IrSetExpr[] leftArray = IrUtil.asArray(asRelation(left, getCommonSupertype(ast.left())));
            IrSetExpr[] rightArray = IrUtil.asArray(asRelation(right, getCommonSupertype(ast.right())));
            assert leftArray.length == rightArray.length;
            IrSetExpr[] union = new IrSetExpr[leftArray.length];
            for (int i = 0; i < union.length; i++) {
                union[i] = union(leftArray[i], rightArray[i]);
            }
            return array(union);
        }

        private IrExpr visit(AstMembership ast) {
            Object memberComparand = compileComparand(ast.member());
            Object setComparand = compileComparand(ast.set());
            if (memberComparand instanceof StringSet || setComparand instanceof StringSet) {
                IrBoolExpr in = asStringSet(memberComparand).subsetEq(asStringSet(setComparand));
                return AstMembership.Op.In.equals(ast.op()) ? in : not(in);
            }
            IrExpr member = (IrExpr) memberComparand;
            IrExpr set = (IrExpr) setComparand;
            if (member instanceof IrIntExpr && set instanceof IrIntExpr) {
                return AstMembership.Op.In.equals(ast.op())
                        ? equal((IrIntExpr) member, (IrIntExpr) set)
                        : notEqual((IrIntExpr) member, (IrIntExpr) set);
            }
            if (member instanceof IrStringExpr && set instanceof IrStringExpr) {
                return AstMembership.Op.In.equals(ast.op())
                        ? equal((IrStringExpr) member, (IrStringExpr) set)
                        : notEqual((IrStringExpr) member, (IrStringExpr) set);
            }
            if (member instanceof IrIntExpr && set instanceof IrSetExpr) {
                if (set instanceof IrSetVar setVar && targetGroupSiblingSets.containsKey(setVar)) {
                    Pair<AstConcreteClafer, Integer> info = targetGroupSiblingSets.get(setVar);
                    IrIntVar[] owners = parentPointers.get(info.getFst());
                    int parentId = info.getSnd();
                    IrIntExpr intMember = (IrIntExpr) member;
                    if (intMember.isConstant()) {
                        int v = intMember.getLowBound();
                        if (v >= 0 && v < owners.length) {
                            return AstMembership.Op.In.equals(ast.op())
                                    ? equal(owners[v], parentId)
                                    : notEqual(owners[v], parentId);
                        }
                        return AstMembership.Op.In.equals(ast.op()) ? False : True;
                    }
                    if (intMember.getLowBound() >= 0 && intMember.getHighBound() < owners.length) {
                        IrIntExpr owner = element(owners, intMember);
                        return AstMembership.Op.In.equals(ast.op())
                                ? equal(owner, parentId)
                                : notEqual(owner, parentId);
                    }
                }
                return AstMembership.Op.In.equals(ast.op())
                        ? member((IrIntExpr) member, (IrSetExpr) set)
                        : notMember((IrIntExpr) member, (IrSetExpr) set);
            }
            return AstMembership.Op.In.equals(ast.op())
                    ? subsetEq(asSet(member), asSet(set))
                    : not(subsetEq(asSet(member), asSet(set)));
        }

        private IrExpr visit(AstTernary ast) {
            IrBoolExpr antecedent = compile(ast.antecedent());
            IrExpr consequent = compile(ast.consequent());
            IrExpr alternative = compile(ast.alternative());
            if (consequent instanceof IrIntExpr && alternative instanceof IrIntExpr) {
                return ternary(antecedent, (IrIntExpr) consequent, (IrIntExpr) alternative);
            }
            if (consequent instanceof IrStringExpr && alternative instanceof IrStringExpr) {
                return element(new IrStringExpr[]{(IrStringExpr) alternative, (IrStringExpr) consequent}, antecedent);
            }
            return ternary(antecedent, asSet(consequent), asSet(alternative));
        }

        private IrExpr visit(AstIfThenElse ast) {
            return ifThenElse(compile(ast.antecedent()), compile(ast.consequent()), compile(ast.alternative()));
        }

        private IrExpr visit(AstDowncast ast) {
            AstSetExpr base = ast.base();
            if (ast.target().arity() == 2) {
                ProductType baseType = getCommonSupertype(base);
                int paramOffset = getOffset(baseType.get(0), ast.target().get(0));
                int returnOffset = getOffset(baseType.get(1), ast.target().get(1));
                int paramScope = getScope(ast.target().get(0));
                int returnScope = getScope(ast.target().get(1));
                IrSetExpr[] baseRows = IrUtil.asArray(asRelation(compile(base), baseType));
                IrSetExpr[] result = new IrSetExpr[paramScope];
                for (int i = 0; i < paramScope; i++) {
                    result[i] = mask(baseRows[i + paramOffset], returnOffset, returnOffset + returnScope);
                }
                return array(result);
            }
            int offset = getOffset((AstAbstractClafer) getCommonSupertype(base).getClaferType(), ast.target().getClaferType());

            int scope = getScope(ast.target().getClaferType());
            IrExpr $base = compile(ast.base());
            if ($base instanceof IrIntExpr) {
                IrIntExpr intBase = (IrIntExpr) $base;
                Domain domain = intBase.getDomain();
                if (domain.getLowBound() >= offset && domain.getHighBound() < offset + scope) {
                    return sub(intBase, constant(offset));
                }
                // The base may be an instance of another subclafer, e.g., `this` of an abstract
                // clafer downcast to one of its subclafers: the result is a set, empty then.
                return mask(singleton(intBase), offset, offset + scope);
            }
            return mask((IrSetExpr) $base, offset, offset + scope);
        }

        private IrExpr visit(AstUpcast ast) {
            IrExpr base = compile(ast.base());
            if (base instanceof IrIntExpr) {
                int offset = getOffset((AstAbstractClafer) ast.target().getClaferType(), getCommonSupertype(ast.base()).getClaferType());
                return add((IrIntExpr) base, constant(offset));
            } else if (base instanceof IrSetExpr) {
                int offset = getOffset((AstAbstractClafer) ast.target().getClaferType(), getCommonSupertype(ast.base()).getClaferType());
                return offset((IrSetExpr) base, offset);
            } else if (base instanceof IrIntArrayExpr) {
                int paramOffset = getOffset(ast.target().get(0), getCommonSupertype(ast.base()).get(0));
                int returnOffset = getOffset(ast.target().get(1), getCommonSupertype(ast.base()).get(1));
                int scope = getScope(ast.target().get(0));
                int baseUninit = getUninitalizedRef(getCommonSupertype(ast.base()).get(1));
                int uninitializedRef = getUninitalizedRef(ast.target().get(1));
                IrIntArrayExpr baseArray = (IrIntArrayExpr) base;
                IrIntExpr[] array = new IrIntExpr[scope];
                Arrays.fill(array, constant(uninitializedRef));
                for (int i = 0; i < baseArray.length(); i++) {
                    IrIntExpr elem = get(baseArray, i);
                    if (elem.getDomain().contains(baseUninit) && baseUninit + returnOffset != uninitializedRef) {
                        array[i + paramOffset] = ternary(equal(elem, constant(baseUninit)),
                                constant(uninitializedRef), add(elem, returnOffset));
                    } else {
                        array[i + paramOffset] = add(elem, returnOffset);
                    }
                }
                return array(array);
            } else if (base instanceof IrSetArrayExpr) {
                int paramOffset = getOffset(ast.target().get(0), getCommonSupertype(ast.base()).get(0));
                int returnOffset = getOffset(ast.target().get(1), getCommonSupertype(ast.base()).get(1));
                int scope = getScope(ast.target().get(0));
                IrSetArrayExpr baseArray = (IrSetArrayExpr) base;
                IrSetExpr[] array = new IrSetExpr[scope];
                Arrays.fill(array, EmptySet);
                for (int i = 0; i < baseArray.length(); i++) {
                    array[i + paramOffset] = offset(get(baseArray, i), returnOffset);
                }
                return array(array);
            }
            throw new AstException();
        }

        private IrExpr visit(AstLocal ast) {
            return locals.get(ast);
        }

        private Triple<AstLocal, IrIntExpr, IrBoolExpr>[][] compileDecl(AstDecl decl) {
            IrExpr body = compile(decl.getBody());
            if (body instanceof IrIntExpr) {
                // A scalar is a singleton domain: multiple disjoint locals have
                // no bindings, just as they would over an undersized set.
                if (decl.isDisjoint() && decl.getLocals().length > 1) {
                    return new Triple[][]{};
                }
                IrIntExpr intBody = (IrIntExpr) body;
                @SuppressWarnings("unchecked")
                Triple<AstLocal, IrIntExpr, IrBoolExpr>[] labeledPermutation = new Triple[decl.getLocals().length];
                for (int i = 0; i < labeledPermutation.length; i++) {
                    labeledPermutation[i] = new Triple<>(
                            decl.getLocals()[i], intBody, True);
                }
                @SuppressWarnings("unchecked")
                Triple<AstLocal, IrIntExpr, IrBoolExpr>[][] labeledSequence = new Triple[][]{labeledPermutation};
                return labeledSequence;
            }
            if (body instanceof IrSetExpr) {
                IrSetExpr setBody = (IrSetExpr) body;
                Domain env = setBody.getEnv();
                if (env.isEmpty()) {
                    return new Triple[][]{};
                }
                // TODO: need a different strategy otherwise
                assert env.getLowBound() >= 0;
                IrBoolExpr[] memberBools = getSetMembers(setBody,
                        Util.intercalate("/", AstUtil.getNames(decl.getLocals())) + "#" + localCount++);
                @SuppressWarnings("unchecked")
                Pair<IrIntExpr, IrBoolExpr>[] members = new Pair[memberBools.length];
                for (int i = 0; i < memberBools.length; i++) {
                    members[i] = new Pair<>(constant(i), memberBools[i]);
                }
                if (decl.isDisjoint() && members.length < decl.getLocals().length) {
                    return new Triple[][]{};
                }
                Pair<IrIntExpr, IrBoolExpr>[][] sequence = decl.isDisjoint() ? Util.permutations(members,
                        decl.getLocals().length) : Util.sequence(members, decl.getLocals().length);

                @SuppressWarnings("unchecked")
                Triple<AstLocal, IrIntExpr, IrBoolExpr>[][] labeledSequence = new Triple[sequence.length][];
                for (int i = 0; i < labeledSequence.length; i++) {
                    Pair<IrIntExpr, IrBoolExpr>[] permutation = sequence[i];
                    @SuppressWarnings("unchecked")
                    Triple<AstLocal, IrIntExpr, IrBoolExpr>[] labeledPermutation = new Triple[permutation.length];
                    for (int j = 0; j < labeledPermutation.length; j++) {
                        labeledPermutation[j] = new Triple<>(
                                decl.getLocals()[j], permutation[j]);
                    }
                    labeledSequence[i] = labeledPermutation;
                }
                return labeledSequence;
            }
            throw new AstException();
        }

        private IrExpr visit(AstFilteredAggregate ast) {
            var bindings = compileDecl(new AstDecl(false, new AstLocal[]{ast.local()}, ast.domain()));
            List<IrIntExpr> terms = new ArrayList<>();
            IrIntExpr previous = locals.get(ast.local());
            IrBoolExpr outerGuard = evaluationGuard;
            try {
                for (var binding : bindings) {
                    var member = binding[0];
                    if (member.getThd().getDomain().isFalse()) continue;
                    locals.put(ast.local(), member.getSnd());
                    evaluationGuard = and(outerGuard, member.getThd());
                    IrBoolExpr selected = and(currentGuard(), compile(ast.filter()));
                    evaluationGuard = and(outerGuard, selected);
                    IrIntExpr value = asInt(compile(ast.body()));
                    terms.add(ternary(selected, value, ast.product() ? One : Zero));
                }
            } finally {
                evaluationGuard = outerGuard;
                if (previous == null) locals.remove(ast.local()); else locals.put(ast.local(), previous);
            }
            if (!ast.product()) return add(terms.toArray(new IrIntExpr[0]));
            IrIntExpr result = One;
            // A skipped term (and an empty prefix) contributes 1 even when the
            // model's integer/multiplication range excludes that identity.
            for (IrIntExpr term : terms) result = mul(result, term, getMulRange().insert(1));
            return result;
        }

        // TODO optimize SOME
        private IrExpr visit(AstQuantify ast) {
            FunctionalPartition matched = PartitionAnalyzer.matchPartition(ast, analysis, true).orElse(null);
            if (matched != null && Format.TargetGroup.equals(getFormat(matched.clafer()))) {
                FunctionalPartition active = analysis.getPartition(matched.clafer());
                if (active != null
                        && active.parent().equals(matched.parent())
                        && active.target().equals(matched.target())
                        && (!matched.total() || active.total())) {
                    return True;
                }
            }
            AstDecl decls[] = ast.decls();
            @SuppressWarnings("unchecked")
            Triple<AstLocal, IrIntExpr, IrBoolExpr>[][][] compiledDecls = new Triple[decls.length][][];
            for (int i = 0; i < compiledDecls.length; i++) {
                compiledDecls[i] = compileDecl(decls[i]);
            }
            compiledDecls = Util.sequence(compiledDecls);

            List<IrBoolExpr> compiled = new ArrayList<>();
            for (Triple<AstLocal, IrIntExpr, IrBoolExpr>[][] quants : compiledDecls) {
                List<IrBoolExpr> constraints = new ArrayList<>();
                for (Triple<AstLocal, IrIntExpr, IrBoolExpr>[] quantDecls : quants) {
                    for (Triple<AstLocal, IrIntExpr, IrBoolExpr> quantLocals : quantDecls) {
                        constraints.add(quantLocals.getThd());
                        locals.put(quantLocals.getFst(), quantLocals.getSnd());
                    }
                }
                IrBoolExpr binding = and(constraints);
                IrBoolExpr outerGuard = evaluationGuard;
                IrBoolExpr compiledBody;
                try {
                    evaluationGuard = and(outerGuard, binding);
                    compiledBody = compile(ast.body());
                } finally {
                    evaluationGuard = outerGuard;
                }
                if (Quantifier.All.equals(ast.quantifier())) {
                    compiled.add(implies(binding, compiledBody));
                } else {
                    constraints.add(compiledBody);
                    compiled.add(and(constraints));
                }
            }

            switch (ast.quantifier()) {
                case All:
                    return and(compiled);
                case Lone:
                    return lone(compiled);
                case None:
                    return not(or(compiled));
                case One:
                    return one(compiled);
                case Some:
                    return or(compiled);
                default:
                    throw new AstException();
            }
        }

        private IrExpr visit(AstLength ast) {
            return length(asString(compile(ast.string())));
        }

        private IrExpr visit(AstConcat ast) {
            return concat(asString(compile(ast.left())),
                    asString(compile(ast.right())));
        }

        private IrExpr visit(AstPrefix ast) {
            return prefix(asString(compile(ast.prefix())),
                    asString(compile(ast.word())));
        }

        private IrExpr visit(AstSuffix ast) {
            return suffix(asString(compile(ast.suffix())),
                    asString(compile(ast.word())));
        }

        private IrExpr visit(AstChildRelation ast) {
            return array(siblingSets.get(ast.childType()));
        }

        private IrExpr visit(AstParentRelation ast) {
            AstConcreteClafer child = ast.parentRelation();
            IrIntVar[] parents = parentPointers.get(child);
            IrBoolVar[] members = memberships.get(child);
            int uninit = getUninitalizedRef(child.getParent());
            IrIntExpr[] guarded = new IrIntExpr[parents.length];
            boolean needsGuard = false;
            for (int i = 0; i < parents.length; i++) {
                if (!members[i].getDomain().isTrue()) {
                    guarded[i] = ternary(members[i], parents[i], constant(uninit));
                    needsGuard = true;
                } else {
                    guarded[i] = parents[i];
                }
            }
            return needsGuard ? array(guarded) : array(parents);
        }

        private IrExpr visit(AstRefRelation ast) {
            return array(refPointers.get(ast.ref().getSourceType()));
        }

        private IrExpr visit(AstDomainRestriction ast) {
            IrSetExpr domain = asSet(compile(ast.domain()));
            IrExpr relation = compile(ast.relation());
            return domainRestriction(domain, asRelation(relation, getCommonSupertype(ast.relation())));
        }

        private IrExpr visit(AstRangeRestriction ast) {
            IrExpr relation = compile(ast.relation());
            IrSetExpr range = asSet(compile(ast.range()));
            return rangeRestriction(asRelation(relation, getCommonSupertype(ast.relation())), range);
        }

        private IrExpr visit(AstInverse ast) {
            Type type = getType(ast.relation());
            AstClafer returnType = type.getCommonSupertype().get(1);
            IrExpr relation = compile(ast.relation());
            if (relation instanceof IrIntArrayExpr) {
                // TODO use asRelation
                return inverse(filterNotEqual((IrIntArrayExpr) relation, getUninitalizedRef(returnType)), getScope(returnType));
            }
            if (relation instanceof IrSetArrayExpr) {
                return inverse((IrSetArrayExpr) relation, getScope(returnType));
            }
            // Bug.
            throw new AstException("Should not have passed type checking.");
        }

        private IrExpr visit(AstTransitiveClosure ast) {
            IrExpr relation = compile(ast.relation());
            IrSetArrayExpr tc;
            if (relation instanceof IrIntArrayExpr) {
                Type type = getType(ast.relation());
                AstClafer returnType = type.getCommonSupertype().get(1);
                // TODO use asRelation
                tc = transitiveClosure(filterNotEqual((IrIntArrayExpr) relation, getUninitalizedRef(returnType)), ast.reflexive());
            } else if (relation instanceof IrSetArrayExpr) {
                tc = transitiveClosure((IrSetArrayExpr) relation, ast.reflexive());
            } else {
                // Bug.
                throw new AstException("Should not have passed type checking.");
            }
            if (ast.reflexive()) {
                AstClafer domainType = getType(ast).getCommonSupertype().get(0);
                IrSetVar alive = sets.get(domainType);
                if (alive != null) {
                    return domainRestriction(alive, tc);
                }
            }
            return tc;
        }

        private IrExpr visit(AstConnected ast) {
            // TODO node instanceof IrIntExpr
            IrSetExpr nodes = (IrSetExpr) compile(ast.nodes());
            IrExpr relation = compile(ast.relation());

            IrBoolExpr[] membership = null;
            if (ast.nodes() instanceof AstGlobal) {
                membership = memberships.get(((AstGlobal) ast.nodes()).type());
            }

            IrSetArrayExpr transitiveClosure = transitiveClosure(asRelation(relation, getCommonSupertype(ast.relation())), !ast.directed());
            IrBoolExpr[] connectedClosure = new IrBoolExpr[transitiveClosure.length()];
            for (int i = 0; i < connectedClosure.length; i++) {
                connectedClosure[i] = implies(
                        membership == null ? member(constant(i), nodes) : membership[i],
                        subsetEq(nodes, get(transitiveClosure, i)));
            }

            return and(connectedClosure);
        }
    };

    /*
     ******************
     * Build functions.
     ******************
     */
    /**
     * Build the child set for the Clafer.
     *
     * @param clafer the Clafer
     * @return the variables to represent the child relation
     */
    private IrSetVar[] buildChildSet(AstConcreteClafer clafer) {
        assert Format.LowGroup.equals(getFormat(clafer));

        int parentScope = getScope(clafer.getParent());
        PartialSolution partialParentSolution = getPartialSolution(clafer.getParent());

        int claferScope = getScope(clafer);
        Card card = getCard(clafer);
        assert card.hasHigh();

        int low = 0;
        int high = card.getHigh();
        int max = claferScope - 1;

        IrSetVar[] skip = new IrSetVar[parentScope];
        for (int i = 0; i < skip.length; i++) {
            if (low <= max) {
                Domain env = boundDomain(low, Math.min(high - 1, max));
                Domain ker = EmptyDomain;
                if (partialParentSolution.hasClafer(i)) {
                    int prevHigh = high - card.getHigh();
                    int nextLow = low + card.getLow();
                    if (nextLow > prevHigh) {
                        ker = boundDomain(prevHigh, Math.min(nextLow - 1, max));
                    }
                }
                int cardLow = Math.max(card.getLow(), ker.size());
                int cardHigh = Math.min(card.getHigh(), env.size());
                Domain cardDomain = cardLow <= cardHigh
                        ? boundDomain(cardLow, cardHigh)
                        // Cannot exist
                        : EmptyDomain;
                cardDomain = partialParentSolution.hasClafer(i) ? cardDomain : cardDomain.insert(0);
                skip[i] = set(clafer.getName() + "#" + i, env, ker, cardDomain);
            } else {
                skip[i] = EmptySet;
            }
            if (partialParentSolution.hasClafer(i)) {
                low += card.getLow();
            }
            high += card.getHigh();
        }
        return skip;
    }

    /**
     * Create the parent pointers for the Clafer.
     *
     * @param clafer the Clafer
     * @return the variables to represent the parent relation
     */
    private IrIntVar[] buildParentPointers(AstConcreteClafer clafer) {
        PartialSolution solution = getPartialSolution(clafer);
        if (Format.TargetGroup.equals(getFormat(clafer))) {
            int parentScope = getScope(clafer.getParent());
            int[] allParents = Util.fromTo(0, parentScope);
            int[] allParentsWithUnused = Util.snoc(allParents, parentScope);
            IrIntVar[] pointers = new IrIntVar[solution.size()];
            for (int i = 0; i < pointers.length; i++) {
                pointers[i] = enumInt(clafer.getName() + "@Parent#" + i,
                        solution.hasClafer(i) ? allParents : allParentsWithUnused);
            }
            return pointers;
        }
        boolean known = solution.parentSolutionKnown();
        IrIntVar[] pointers = new IrIntVar[solution.size()];
        for (int i = 0; i < pointers.length; i++) {
            int[] possibleParents = solution.getPossibleParents(i);
            pointers[i] = enumInt(clafer.getName() + "@Parent#" + i,
                    solution.hasClafer(i) || known
                            ? possibleParents
                            : Util.snoc(possibleParents, getScope(clafer.getParent())));
        }
        return pointers;
    }

    private void buildRef(AstConcreteClafer clafer) {
        AstRef ref = AstUtil.getInheritedRef(clafer);
        if (ref != null) {
            if (ref.getTargetType() instanceof AstStringClafer) {
                refStrings.put(clafer, buildStrings(ref, clafer));
            } else {
                refPointers.put(clafer, buildRefPointers(ref, clafer));
            }
        }
    }

    /**
     * Create the references pointers for the Clafer.
     *
     * @param ref the reference Clafer
     * @return the variables to represent the reference relation
     */
    private IrIntVar[] buildRefPointers(AstRef ref, AstConcreteClafer context) {
        AstClafer src = ref.getSourceType();
        AstClafer tar = ref.getTargetType();

        assert !(tar instanceof AstStringClafer);
        assert ref == AstUtil.getInheritedRef(context);

        PartialSolution partialSolution = getPartialSolution(context);
        Domain[] partialInts = getPartialInts(context);
        if (Format.TargetGroup.equals(getFormat(context))) {
            int uninit = getUninitalizedRef(tar);
            IrIntVar[] ivs = new IrIntVar[getScope(context)];
            for (int i = 0; i < ivs.length; i++) {
                boolean allowed = partialInts[i] == null || partialInts[i].contains(i);
                if (partialSolution.hasClafer(i)) {
                    if (!allowed) {
                        throw new UnsatisfiableException();
                    }
                    ivs[i] = constant(i);
                } else if (allowed) {
                    ivs[i] = enumInt(src.getName() + "@Ref" + i, new int[]{i, uninit});
                } else {
                    ivs[i] = constant(uninit);
                }
            }
            return ivs;
        }
        Domain refRange = getRefRange(ref);
        IrIntVar[] ivs = new IrIntVar[getScope(context)];

        for (int i = 0; i < ivs.length; i++) {
            Domain domain = partialInts[i];
            if (domain == null) {
                domain = refRange;
            } else if (tar instanceof AstIntClafer) {
                domain = clampExplicitIntBounds(domain);
            }
            if (partialSolution.hasClafer(i)) {
                if (domain.isEmpty()) {
                    // the constraints leave no value for a reference that must exist
                    throw new UnsatisfiableException();
                }
                ivs[i] = domainInt(src.getName() + "@Ref" + i, domain);
            } else {
                ivs[i] = domainInt(src.getName() + "@Ref" + i, domain.insert(getUninitalizedRef(tar)));
            }
        }

        return ivs;
    }

    /**
     * The pointers of a reference to a subtype of the target as pointers to the target: an
     * instance of the subtype is at its offset in the target, and an uninitialized pointer is
     * the target's uninitialized pointer.
     *
     * @param pointers the pointers into the subtype
     * @param subtype the subtype
     * @param target the target
     * @return the pointers into the target
     */
    private IrIntVar[] retargetRefPointers(IrIntVar[] pointers, AstClafer subtype, AstClafer target) {
        int offset = getOffset(target, subtype);
        int uninitialized = getUninitalizedRef(subtype);
        int targetUninitialized = getUninitalizedRef(target);
        IrIntExpr[] table = new IrIntExpr[uninitialized + 1];
        for (int i = 0; i < uninitialized; i++) {
            table[i] = constant(i + offset);
        }
        table[uninitialized] = constant(targetUninitialized);
        IrIntVar[] retargeted = new IrIntVar[pointers.length];
        for (int i = 0; i < pointers.length; i++) {
            Domain domain = enumDomain(pointers[i].getDomain().stream()
                    .map(value -> value == uninitialized ? targetUninitialized : value + offset));
            retargeted[i] = domainInt(pointers[i].getName() + "@" + target.getName(), domain);
            module.addConstraint(equal(retargeted[i], element(table, pointers[i])));
        }
        return retargeted;
    }

    private IrStringVar[] buildStrings(AstRef ref, AstConcreteClafer context) {
        AstClafer src = ref.getSourceType();
        AstClafer tar = ref.getTargetType();

        assert tar instanceof AstStringClafer;
        assert ref == AstUtil.getInheritedRef(context);

        int stringLength = analysis.getScope().getStringLength();
        char charLow = analysis.getScope().getCharLow();
        char charHigh = analysis.getScope().getCharHigh();
        Domain charDomain = boundDomain(charLow, charHigh).insert(0);
        IrStringVar[] svs = new IrStringVar[getScope(context)];

        for (int i = 0; i < svs.length; i++) {
            IrIntVar[] chars = new IrIntVar[stringLength];
            for (int j = 0; j < chars.length; j++) {
                chars[j] = domainInt(src.getName() + "@String" + i + "[" + j + "]", charDomain);
            }
            svs[i] = string(src.getName(), chars,
                    boundInt(src.getName() + "@Length" + i, 0, stringLength));
        }

        return svs;
    }

    /**
     * Enforce the size of a set to be within the cardinality.
     *
     * @param setCard the set to constrain
     * @param card the cardinality
     * @return card.low &le; |setCard| &le; card.high
     */
    private IrBoolExpr constrainCard(IrIntExpr setCard, Card card) {
        if (card.isExact()) {
            return equal(setCard, card.getLow());
        }
        if (card.hasLow() && card.hasHigh()) {
            return member(setCard, constant(boundDomain(card.getLow(), card.getHigh())));
        }
        if (card.hasLow()) {
            return greaterThanEqual(setCard, card.getLow());
        }
        if (card.hasHigh()) {
            return lessThanEqual(setCard, card.getHigh());
        }
        return True;
    }

    /*
     ************************
     * Convenience functions.
     ************************
     */
    /**
     * Some references use an extra value for uninitialized. For example:
     *
     * <pre>
     * A 2
     * B -> A *
     * </pre>
     *
     * The references of B are encoded using integers with domain {0,1,2}, where
     * the values 0 and 1 correspond to A$0 and A$1. The value 2 is used for Bs
     * that are absent. Consider the following instance:
     *
     * <pre>
     * A$0
     * A$1
     * B$0 -> A$1
     * B$1 -> A$0
     * </pre>
     *
     * If the {@code scope(B) = 3}, then the references of B are represented as
     * the following:
     *
     * <pre>
     * B$0ref = 1
     * B$1ref = 0
     * B$2ref = 2
     * </pre>
     *
     * @param clafer to Clafer referred to
     * @return the integer value for uninitialized.
     */
    private int getUninitalizedRef(AstClafer clafer) {
        if (clafer instanceof AstDecimalClafer) {
            long uninit = (long) analysis.getScope().getDecimalHigh() + 1;
            if (uninit >= Integer.MAX_VALUE) {
                throw new IntegerRangeException("decimal scope", analysis.getScope().getDecimalLow(), uninit);
            }
            return (int) uninit;
        }
        if (clafer instanceof AstIntClafer) {
            long uninit = (long) analysis.getScope().getIntHigh() + 1;
            if (uninit >= Integer.MAX_VALUE) {
                throw new IntegerRangeException("integer scope", analysis.getScope().getIntLow(), uninit);
            }
            return (int) uninit;
        }
        return getScope(clafer);
    }

    private int getScope(AstClafer clafer) {
        return analysis.getScope().getScope(clafer);
    }

    private Domain clampExplicitIntBounds(Domain domain) {
        Scope scope = analysis.getScope();
        if (scope.isIntLowExplicit()) {
            domain = domain.boundLow(scope.getIntLow());
        }
        if (scope.isIntHighExplicit()) {
            domain = domain.boundHigh(scope.getIntHigh());
        }
        return domain;
    }

    private Domain getIntRange() {
        Scope scope = analysis.getScope();
        return Domains.boundDomain(scope.getIntLow(), scope.getIntHigh());
    }

    private Domain getMulRange() {
        Scope scope = analysis.getScope();
        return Domains.boundDomain(scope.getMulLow(), scope.getMulHigh());
    }

    private Domain getDecimalRange() {
        Scope scope = analysis.getScope();
        return Domains.boundDomain(scope.getDecimalLow(), scope.getDecimalHigh());
    }

    private int getDecimalOne() {
        return analysis.getScope().getDecimalOne();
    }

    private Domain getRefRange(AstRef ref) {
        AstClafer target = ref.getTargetType();
        if (target instanceof AstIntClafer) {
            return getIntRange();
        }
        if (target instanceof AstDecimalClafer) {
            return getDecimalRange();
        }
        return fromToDomain(0, getScope(target));
    }

    private Format getFormat(AstClafer clafer) {
        return analysis.getFormat(clafer);
    }

    private PartialSolution getPartialSolution(AstClafer clafer) {
        return analysis.getPartialSolution(clafer);
    }

    private PartialSolution getPartialParentSolution(AstConcreteClafer clafer) {
        return getPartialSolution(clafer.getParent());
    }

    private Domain[] getPartialInts(AstConcreteClafer clafer) {
        return analysis.getPartialInts(clafer);
    }

    private int getOffset(AstClafer sup, AstClafer sub) {
        return analysis.getOffset(sup, sub);
    }

    private int getOffset(AstAbstractClafer sup, AstClafer sub) {
        return analysis.getOffset(sup, sub);
    }

    private Card getCard(AstConcreteClafer clafer) {
        return analysis.getCard(clafer);
    }

    private Card getGlobalCard(AstClafer clafer) {
        return analysis.getGlobalCard(clafer);
    }

    private Type getType(AstExpr expr) {
        return analysis.getType(expr);
    }

    private Set<ProductType> getUnionType(AstExpr expr) {
        return analysis.getType(expr).getUnionType();
    }

    private ProductType getCommonSupertype(AstExpr expr) {
        return analysis.getCommonSupertype(expr);
    }

    private static interface Symmetry {

        IrExpr[] getInput();

        IrExpr[] getOutput();

        IrBoolExpr getConstraint();
    }

    private static class LexChainChannel implements Symmetry {

        private final IrIntExpr[][] strings;
        private final IrIntExpr[] ints;

        LexChainChannel(IrIntExpr[][] strings, IrIntExpr[] ints) {
            this.strings = strings;
            this.ints = ints;
        }

        @Override
        public IrExpr[] getInput() {
            return Util.concat(strings);
        }

        @Override
        public IrExpr[] getOutput() {
            return ints;
        }

        @Override
        public IrBoolExpr getConstraint() {
            return sortChannel(strings, ints);
        }
    }
}
