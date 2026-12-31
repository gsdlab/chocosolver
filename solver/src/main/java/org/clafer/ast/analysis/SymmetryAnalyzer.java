package org.clafer.ast.analysis;

import gnu.trove.list.array.TIntArrayList;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstRef;
import org.clafer.ast.AstUtil;
import org.clafer.ast.Card;
import org.clafer.collection.ChainedComparator;
import org.clafer.collection.Pair;
import org.clafer.common.Util;
import org.clafer.graph.GraphUtil;
import org.clafer.graph.KeyGraph;
import org.clafer.graph.Vertex;

/**
 * This analyzer determines where symmetry is and is not possible.
 *
 * @author jimmy
 */
public class SymmetryAnalyzer implements Analyzer {

    @Override
    public Analysis analyze(Analysis analysis) {
        return breakableChildren(breakableRefs(analysis));
    }

    /**
     * Find which children need breaking.
     *
     * @param analysis the analysis
     * @return the analysis
     */
    private Analysis breakableChildren(Analysis analysis) {
        Map<AstClafer, AstConcreteClafer[]> breakableChildren = new HashMap<>();
        Set<AstClafer> breakable = new HashSet<>();
        boolean changed;
        do {
            changed = false;
            for (AstClafer clafer : analysis.getClafers()) {
                if (breakable.contains(clafer)) {
                    continue;
                }
                if (clafer instanceof AstConcreteClafer concrete && analysis.getScope(concrete) == 0) {
                    continue;
                }
                AstRef ref = AstUtil.getInheritedRef(clafer);
                boolean isBreakable = (clafer instanceof AstConcreteClafer concrete
                        && !analysis.getCard(concrete).isExact())
                        || (ref != null && analysis.isBreakableRef(ref))
                        || analysis.isInheritedBreakableTarget(clafer);
                if (!isBreakable) {
                    for (AstClafer ancestor : AstUtil.getSuperHierarchy(clafer)) {
                        for (AstConcreteClafer child : ancestor.getChildren()) {
                            if (breakable.contains(child)) {
                                isBreakable = true;
                                break;
                            }
                        }
                        if (isBreakable) {
                            break;
                        }
                    }
                }
                if (isBreakable) {
                    breakable.add(clafer);
                    changed = true;
                }
            }
        } while (changed);
        for (AstClafer clafer : analysis.getClafers()) {
            List<AstConcreteClafer> breakables = new ArrayList<>();
            for (AstConcreteClafer child : clafer.getChildren()) {
                if (breakable.contains(child)) {
                    breakables.add(child);
                }
            }
            breakableChildren.put(clafer, breakables.toArray(new AstConcreteClafer[breakables.size()]));
        }
        return analysis.setBreakableChildrenMap(breakableChildren);
    }

    /**
     * Find which references need breaking.
     *
     * Does not need breaking.
     * <pre>
     * A
     *     B -> integer
     * </pre>
     *
     * Does need breaking.
     * <pre>
     * A
     *     B -> integer 2
     * </pre>
     *
     * Cannot be broken.
     * <pre>
     * A 2
     *    B -> A
     * </pre>
     *
     * @param analysis the analysis
     * @return the analysis
     */
    private enum Port {
        ID,
        WEIGHT
    }

    private record SymmetryNode(AstConcreteClafer clafer, Port port) {
    }

    private static SymmetryNode idNode(AstConcreteClafer clafer) {
        return new SymmetryNode(clafer, Port.ID);
    }

    private static SymmetryNode weightNode(AstConcreteClafer clafer) {
        return new SymmetryNode(clafer, Port.WEIGHT);
    }

    private Analysis breakableRefs(final Analysis analysis) {
        // Use a two-port dependency graph over concrete clafers with scope > 1 to
        // detect when breaking a reference would introduce a symmetry cycle:
        //   - ID(C) -> WEIGHT(C): C's canonical ID order depends on its symmetry key.
        //   - ID(C) -> ID(P_sub): C's ID order depends on the IDs of every concrete
        //     subtype P_sub of C's parent.
        //   - WEIGHT(C) -> WEIGHT(K): C's symmetry key includes the indices of every
        //     concrete child K declared in C or any of C's supertypes.
        //   - WEIGHT(S_sub) -> ID(T_sub): breaking ref (S -> T) makes the symmetry key
        //     of every concrete subtype S_sub of S depend on the IDs of every concrete
        //     subtype T_sub of T.
        // Separating ID and WEIGHT ports tracks inheritance accurately across
        // multi-level abstract hierarchies without creating false cycles between
        // disjoint subtypes of a shared abstract supertype.
        KeyGraph<SymmetryNode> graph = new KeyGraph<>();
        List<AstRef> refs = new ArrayList<>();
        for (AstClafer clafer : analysis.getClafers()) {
            if (clafer instanceof AstConcreteClafer concreteClafer) {
                addDependency(graph, idNode(concreteClafer), weightNode(concreteClafer), analysis);
                if (concreteClafer.hasParent()) {
                    for (AstConcreteClafer parentSub : symmetricConcreteSubs(concreteClafer.getParent(), analysis)) {
                        addDependency(graph, idNode(concreteClafer), idNode(parentSub), analysis);
                    }
                }
                for (AstClafer ancestor : AstUtil.getSuperHierarchy(concreteClafer)) {
                    for (AstConcreteClafer child : ancestor.getChildren()) {
                        addDependency(graph, weightNode(concreteClafer), weightNode(child), analysis);
                    }
                }
            }
            if (clafer.hasRef()) {
                refs.add(clafer.getRef());
            }
        }
        Function<AstConcreteClafer, Card> getCard = analysis::getCard;
        Function<AstRef, AstClafer> getSourceType = AstRef::getSourceType;
        Function<AstRef, AstClafer> getTargetType = AstRef::getTargetType;
        Collections.sort(refs, Collections.reverseOrder(new ChainedComparator<>(
                Comparator.comparing(getSourceType.andThen(AstUtil::getConcreteSubs)
                        .andThen(map(getCard.andThen(Card::getHigh))).andThen(SymmetryAnalyzer::maxOrZero)),
                Comparator.comparing(getSourceType.andThen(AstUtil::getConcreteSubs)
                        .andThen(map(getCard.andThen(Card::getLow))).andThen(SymmetryAnalyzer::maxOrZero)),
                Comparator.comparing(getSourceType.andThen(analysis::getScope)),
                Comparator.comparing(getTargetType.andThen(analysis::getScope))
        )));
        boolean cyclicReferenceSymmetry = false;
        boolean multiSourceSymmetricTarget = false;
        Map<AstRef, int[]> breakableRefsMap = new HashMap<>();
        Set<AstRef> siblingBreakableRefs = new HashSet<>();
        Map<AstClafer, AstRef[]> breakableTargetsMap = new HashMap<>();
        for (AstRef ref : refs) {
            List<AstConcreteClafer> sourceSubs = symmetricConcreteSubs(ref.getSourceType(), analysis);
            List<AstConcreteClafer> targetSubs = symmetricConcreteSubs(ref.getTargetType(), analysis);
            boolean cyclic = hasCyclicDependency(graph, targetSubs, sourceSubs, Port.WEIGHT);
            cyclicReferenceSymmetry |= cyclic && !ref.getTargetType().isPrimitive();
            if (!cyclic) {
                int scope = analysis.getScope(ref.getSourceType());
                TIntArrayList breakableIds = new TIntArrayList();
                for (int i = 0; i < scope; i++) {
                    Pair<AstConcreteClafer, Integer> concreteId = analysis.getConcreteId(ref.getSourceType(), i);
                    AstConcreteClafer concreteClafer = concreteId.getFst();
                    int id = concreteId.getSnd();

                    if (analysis.getCard(concreteClafer).getHigh() == 1) {
                        /*
                         * It is possible this ref id does not need to be broken.
                         * 
                         * For example:
                         *     abstract Feature
                         *         footprint -> integer
                         *     A : Feature
                         *     B : Feature 2
                         * 
                         * Then the footprints under A do not have symmetry, since
                         * there is only one A. However, the footprints under B
                         * do need to be broken.
                         */
                        int[] possibleParents
                                = analysis.getPartialSolution(concreteClafer).getPossibleParents(id);

                        if (!singleParentScope(concreteClafer.getParent(), possibleParents, analysis)) {
                            breakableIds.add(i);
                        }
                    } else {
                        breakableIds.add(i);
                    }
                }
                if (!breakableIds.isEmpty()) {
                    breakableRefsMap.put(ref, breakableIds.toArray());
                    for (AstConcreteClafer sourceSub : sourceSubs) {
                        for (AstConcreteClafer targetSub : targetSubs) {
                            addDependency(graph, weightNode(sourceSub), idNode(targetSub), analysis);
                        }
                    }
                }
            } else if (!ref.getTargetType().isPrimitive()
                    && hasMultiSiblingSource(ref.getSourceType(), analysis)
                    && !hasCyclicDependency(graph, targetSubs, sourceSubs, Port.ID)) {
                // Exporting ref targets into the parent's symmetry key would create a cycle,
                // but ordering multiple sibling ref instances within the same parent only
                // adds ID(sourceSub) -> ID(targetSub) and stays acyclic whenever ID(targetSub)
                // cannot reach ID(sourceSub).
                siblingBreakableRefs.add(ref);
                for (AstConcreteClafer sourceSub : sourceSubs) {
                    for (AstConcreteClafer targetSub : targetSubs) {
                        addDependency(graph, idNode(sourceSub), idNode(targetSub), analysis);
                    }
                }
            }
            if (!ref.getTargetType().isPrimitive()
                    && analysis.getScope(ref.getSourceType()) > 0
                    && !targetSubs.isEmpty()) {
                multiSourceSymmetricTarget |= analysis.getScope(ref.getSourceType()) > 1;
                AstRef[] breakableTarget = breakableTargetsMap.get(ref.getTargetType());
                if (breakableTarget == null) {
                    breakableTarget = new AstRef[]{ref};
                } else {
                    breakableTarget = Util.cons(ref, breakableTarget);
                }
                breakableTargetsMap.put(ref.getTargetType(), breakableTarget);
            }
        }
        return analysis.setCyclicReferenceSymmetry(cyclicReferenceSymmetry)
                .setResidualReferenceSymmetry(cyclicReferenceSymmetry || multiSourceSymmetricTarget)
                .setBreakableRefsMap(breakableRefsMap)
                .setSiblingBreakableRefs(siblingBreakableRefs)
                .setBreakableTargetsMap(breakableTargetsMap);
    }

    private static boolean hasMultiSiblingSource(AstClafer sourceType, Analysis analysis) {
        if (sourceType.isPrimitive()) {
            return false;
        }
        for (AstConcreteClafer sub : AstUtil.getConcreteSubs(sourceType)) {
            if (analysis.getScope(sub) > 1 && analysis.getCard(sub).getHigh() > 1) {
                return true;
            }
        }
        return false;
    }

    private static List<AstConcreteClafer> symmetricConcreteSubs(AstClafer clafer, Analysis analysis) {
        if (clafer.isPrimitive()) {
            return Collections.emptyList();
        }
        List<AstConcreteClafer> subs = new ArrayList<>();
        for (AstConcreteClafer sub : AstUtil.getConcreteSubs(clafer)) {
            if (analysis.getScope(sub) > 1) {
                subs.add(sub);
            }
        }
        return subs;
    }

    private static boolean hasCyclicDependency(
            KeyGraph<SymmetryNode> graph,
            List<AstConcreteClafer> targetSubs,
            List<AstConcreteClafer> sourceSubs,
            Port sourcePort) {
        if (targetSubs.isEmpty() || sourceSubs.isEmpty()) {
            return false;
        }
        Set<Vertex<SymmetryNode>> start = new HashSet<>(targetSubs.size());
        for (AstConcreteClafer targetSub : targetSubs) {
            start.add(graph.getVertex(idNode(targetSub)));
        }
        Set<SymmetryNode> reachable = GraphUtil.reachable(start, graph);
        for (AstConcreteClafer sourceSub : sourceSubs) {
            if (reachable.contains(new SymmetryNode(sourceSub, sourcePort))) {
                return true;
            }
        }
        return false;
    }

    private void addDependency(KeyGraph<SymmetryNode> graph, SymmetryNode from, SymmetryNode to, Analysis analysis) {
        if (analysis.getScope(from.clafer()) > 1 && analysis.getScope(to.clafer()) > 1) {
            graph.getVertex(from).addNeighbour(graph.getVertex(to));
        }
    }

    private boolean singleParentScope(AstClafer parentType, int[] possibleIds, Analysis analysis) {
        for (int id : possibleIds) {
            Pair<AstConcreteClafer, Integer> concreteId = analysis.getConcreteId(parentType, id);
            if (analysis.getScope(concreteId.getFst()) > 1) {
                return false;
            }
        }
        return true;
    }

    private static int maxOrZero(List<Integer> integers) {
        return integers.isEmpty() ? 0 : Collections.max(integers);
    }

    private static <T, R> Function<List<T>, List<R>> map(Function<T, R> func) {
        return l -> l.stream().map(func).collect(Collectors.toList());
    }
}
