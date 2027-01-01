package org.clafer.compiler;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import org.chocosolver.solver.Solver;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConstant;
import org.clafer.ast.AstExpr;
import org.clafer.ast.AstExprRewriter;
import org.clafer.ast.analysis.Analysis;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.InstanceIsomorphism;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;

/**
 * Completes reference symmetry breaking at the enumeration boundary when static
 * ID ordering cannot eliminate every isomorphism (cyclic references or
 * multi-source references targeting interchangeable objects whose incoming
 * counts can tie). Comparing already-satisfying complete graphs cannot
 * introduce conflicting ID orders or remove an isomorphism class. Search still
 * explores its ordinary assignments; this filter retains one graph per emitted
 * class for the lifetime of a search.
 */
final class ReferenceInstanceFilter {
    private final Map<AstClafer, String> types = new IdentityHashMap<>();
    private final InstanceIsomorphism instances;
    private final Runnable checkCancelled;

    static ReferenceInstanceFilter create(ClaferSolutionMap solution, ClaferOption options, Solver solver) {
        // Random search samples with replacement. A seen set would eventually
        // wait forever for a new class after the finite set had been exhausted.
        if (!options.isFullSymmetryBreaking() || options.getStrategy() == ClaferSearchStrategy.Random
                || !solution.getAstSolution().getAnalysis().hasResidualReferenceSymmetry()) {
            return null;
        }
        return new ReferenceInstanceFilter(solution.getAstSolution().getAnalysis(), solver);
    }

    private ReferenceInstanceFilter(Analysis analysis, Solver solver) {
        checkCancelled = () -> {
            if (solver.isStopCriterionMet() || Thread.currentThread().isInterrupted()) {
                throw new ReachedLimitException();
            }
        };
        boolean[] fixedIdentities = {false};
        AstExprRewriter<Void> constants = new AstExprRewriter<>() {
            @Override public AstExpr visit(AstConstant constant, Void unused) {
                for (int i = 0; i < constant.type().arity(); i++) {
                    if (!constant.type().get(i).isPrimitive() && constant.value()[i].length > 0) {
                        fixedIdentities[0] = true;
                    }
                }
                return constant;
            }
        };
        // Inspect original expressions: optimization can fold an object table
        // away after its fixed identities have already affected the encoding.
        analysis.getConstraints().forEach(c -> constants.rewrite(c.getExpr(), null));
        for (var objective : analysis.getObjectives()) constants.rewrite(objective.getExpr(), null);
        for (var assertion : analysis.getAssertions()) constants.rewrite(assertion.getExpr(), null);
        for (AstClafer type : analysis.getClafers()) types.put(type, "t" + types.size());
        instances = new InstanceIsomorphism(fixedIdentities[0], checkCancelled);
    }

    boolean add(InstanceModel instance) {
        List<ClaferModel.Clafer> roots = new ArrayList<>();
        for (var root : instance.getTopClafers()) roots.add(convert(root));
        return instances.add(new ClaferModel(roots));
    }

    void clear() { instances.clear(); }

    private ClaferModel.Id id(InstanceClafer node) {
        return new ClaferModel.Id(Objects.requireNonNull(types.get(node.getType())), node.getId());
    }

    private ClaferModel.Clafer convert(InstanceClafer node) {
        checkCancelled.run();
        ClaferModel.Value value = switch (node.getRef()) {
            case null -> null;
            case InstanceClafer target -> new ClaferModel.AliasValue(id(target));
            case Integer number -> new ClaferModel.IntValue(number);
            case BigDecimal decimal -> new ClaferModel.DecimalValue(decimal);
            case String string -> new ClaferModel.StringValue(string);
            default -> throw new IllegalArgumentException("Unsupported Choco-solver reference value: " + node.getRef().getClass());
        };
        List<ClaferModel.Clafer> children = new ArrayList<>();
        for (var child : node.getChildren()) children.add(convert(child));
        return new ClaferModel.Clafer(id(node), types.get(node.getType()), value, children);
    }
}
