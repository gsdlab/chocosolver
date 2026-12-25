package org.clafer.ast.analysis;

import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import org.clafer.ast.AstBoolArithm;
import org.clafer.ast.AstBoolExpr;
import org.clafer.ast.AstChildRelation;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstConstant;
import org.clafer.ast.AstConstraint;
import org.clafer.ast.AstDecl;
import org.clafer.ast.AstExpr;
import org.clafer.ast.AstGlobal;
import org.clafer.ast.AstJoin;
import org.clafer.ast.AstJoinRef;
import org.clafer.ast.AstLocal;
import org.clafer.ast.AstMembership;
import org.clafer.ast.AstQuantify;
import org.clafer.ast.AstQuantify.Quantifier;
import org.clafer.ast.AstSetExpr;
import org.clafer.ast.AstUpcast;
import org.clafer.ast.AstUtil;

/**
 * Detects functional-partition constraints of the form
 * {@code all v : T | one s : P | v in s.r.dref} or
 * {@code all v : T | lone s : P | v in s.r.dref} where {@code r} is a concrete
 * unique-reference child of {@code P} targeting {@code T}.
 */
public class PartitionAnalyzer implements Analyzer {

    @Override
    public Analysis analyze(Analysis analysis) {
        Set<AstClafer> referencedTargets = new HashSet<>();
        for (AstClafer clafer : analysis.getClafers()) {
            if (clafer.hasRef()) {
                referencedTargets.add(clafer.getRef().getTargetType());
            }
        }

        Map<AstConcreteClafer, FunctionalPartition> partitions = new HashMap<>();
        for (AstConstraint constraint : analysis.getConstraints()) {
            if (!analysis.isHard(constraint) || !AstUtil.isRoot(constraint.getContext())) {
                continue;
            }
            collectPartitions(analysis.getExpr(constraint), analysis, referencedTargets, partitions);
        }
        return analysis.setPartitionMap(partitions);
    }

    private static void collectPartitions(
            AstBoolExpr expr,
            Analysis analysis,
            Set<AstClafer> referencedTargets,
            Map<AstConcreteClafer, FunctionalPartition> partitions) {
        if (expr instanceof AstBoolArithm boolArithm && boolArithm.op() == AstBoolArithm.Op.And) {
            for (AstBoolExpr operand : boolArithm.operands()) {
                collectPartitions(operand, analysis, referencedTargets, partitions);
            }
            return;
        }
        if (expr instanceof AstQuantify quantify) {
            matchPartition(quantify, analysis, false).ifPresent(p -> {
                if (isEligible(p, analysis, referencedTargets)) {
                    partitions.merge(p.clafer(), p, (existing, next) ->
                            new FunctionalPartition(p.clafer(), p.parent(), p.target(),
                                    existing.total() || next.total()));
                }
            });
        }
    }

    private static boolean isEligible(
            FunctionalPartition partition,
            Analysis analysis,
            Set<AstClafer> referencedTargets) {
        AstConcreteClafer clafer = partition.clafer();
        if (!clafer.hasParent() || !clafer.getParent().equals(partition.parent())) {
            return false;
        }
        if (clafer.hasSuperClafer() && !AstUtil.isTypeRoot(clafer.getSuperClafer())) {
            return false;
        }
        if (!clafer.getChildren().isEmpty() || !clafer.getAbstractChildren().isEmpty()) {
            return false;
        }
        if (!clafer.hasRef() || !clafer.getRef().isUnique()) {
            return false;
        }
        AstClafer target = clafer.getRef().getTargetType();
        if (target.isPrimitive() || !target.equals(partition.target())) {
            return false;
        }
        if (analysis.getInverse(clafer) != null) {
            return false;
        }
        return !referencedTargets.contains(clafer);
    }

    /**
     * Matches {@code all v : T | (one|lone) s : P | v in s.r.dref}.
     *
     * @param quantify the outer quantifier
     * @param analysis the analysis
     * @param allowOptimizedConstants whether to also accept full-scope {@link AstConstant}
     *        quantifier domains rewritten by {@link OptimizerAnalyzer}
     * @return the matched functional partition, if any
     */
    public static Optional<FunctionalPartition> matchPartition(
            AstQuantify quantify,
            Analysis analysis,
            boolean allowOptimizedConstants) {
        if (quantify.quantifier() != Quantifier.All || quantify.decls().length != 1) {
            return Optional.empty();
        }
        AstDecl outerDecl = quantify.decls()[0];
        if (outerDecl.isDisjoint() || outerDecl.getLocals().length != 1) {
            return Optional.empty();
        }
        AstClafer targetType = matchFullClaferSet(outerDecl.getBody(), analysis, allowOptimizedConstants);
        if (targetType == null) {
            return Optional.empty();
        }
        AstLocal v = outerDecl.getLocals()[0];

        if (!(quantify.body() instanceof AstQuantify inner)) {
            return Optional.empty();
        }
        if ((inner.quantifier() != Quantifier.One && inner.quantifier() != Quantifier.Lone)
                || inner.decls().length != 1) {
            return Optional.empty();
        }
        AstDecl innerDecl = inner.decls()[0];
        if (innerDecl.isDisjoint() || innerDecl.getLocals().length != 1) {
            return Optional.empty();
        }
        AstClafer parentType = matchFullClaferSet(innerDecl.getBody(), analysis, allowOptimizedConstants);
        if (parentType == null) {
            return Optional.empty();
        }
        AstLocal s = innerDecl.getLocals()[0];

        if (!(inner.body() instanceof AstMembership membership) || membership.op() != AstMembership.Op.In) {
            return Optional.empty();
        }
        if (!unwrapUpcast(membership.member()).equals(v)) {
            return Optional.empty();
        }
        AstSetExpr set = unwrapUpcast(membership.set());
        if (!(set instanceof AstJoinRef joinRef)) {
            return Optional.empty();
        }
        AstSetExpr deref = unwrapUpcast(joinRef.deref());
        if (!(deref instanceof AstJoin join) || !(join.right() instanceof AstChildRelation childRel)) {
            return Optional.empty();
        }
        if (!unwrapUpcast(join.left()).equals(s)) {
            return Optional.empty();
        }
        if (!(childRel.childType() instanceof AstConcreteClafer child)) {
            return Optional.empty();
        }
        return Optional.of(new FunctionalPartition(
                child, parentType, targetType, inner.quantifier() == Quantifier.One));
    }

    private static AstClafer matchFullClaferSet(
            AstSetExpr expr,
            Analysis analysis,
            boolean allowOptimizedConstants) {
        AstSetExpr base = unwrapUpcast(expr);
        if (base instanceof AstGlobal global) {
            return global.type();
        }
        if (allowOptimizedConstants && base instanceof AstConstant constant && constant.type().isClaferType()) {
            AstClafer type = constant.type().getClaferType();
            int[][] value = constant.value();
            if (value.length == 1 && value[0].length == analysis.getScope(type)) {
                for (int i = 0; i < value[0].length; i++) {
                    if (value[0][i] != i) {
                        return null;
                    }
                }
                return type;
            }
        }
        return null;
    }

    private static AstSetExpr unwrapUpcast(AstSetExpr expr) {
        AstSetExpr cur = expr;
        while (cur instanceof AstUpcast upcast) {
            cur = upcast.base();
        }
        return cur;
    }
}
