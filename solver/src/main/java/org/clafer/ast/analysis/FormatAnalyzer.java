package org.clafer.ast.analysis;

import java.util.HashMap;
import java.util.Map;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstUtil;
import org.clafer.ast.AstConstant;
import org.clafer.ast.AstExpr;
import org.clafer.ast.AstExprRewriter;

/**
 *
 * @author jimmy
 */
public class FormatAnalyzer implements Analyzer {

    @Override
    public Analysis analyze(Analysis analysis) {
        boolean[] fixedIdentities = {false};
        AstExprRewriter<Void> constants = new AstExprRewriter<>() {
            @Override public AstExpr visit(AstConstant constant, Void unused) {
                if (!constant.type().isPrimitive() && constant.value()[0].length > 0) fixedIdentities[0] = true;
                return constant;
            }
        };
        analysis.getConstraints().forEach(c -> constants.rewrite(analysis.getExpr(c), null));
        for (var objective : analysis.getObjectives()) constants.rewrite(analysis.getExpr(objective), null);
        for (var assertion : analysis.getAssertions()) constants.rewrite(analysis.getExpr(assertion), null);
        Map<AstClafer, Format> formatMap = new HashMap<>();
        formatMap.put(analysis.getModel().getRoot(), Format.LowGroup);
        for (AstAbstractClafer abstractClafer : analysis.getAbstractClafers()) {
            analyze(abstractClafer, analysis, formatMap, fixedIdentities[0]);
        }
        for (AstConcreteClafer child : analysis.getModel().getChildren()) {
            analyze(child, analysis, formatMap, fixedIdentities[0]);
        }
        return analysis.setFormatMap(formatMap);
    }

    private static void analyze(AstAbstractClafer clafer, Analysis analysis, Map<AstClafer, Format> formatMap, boolean fixedIdentities) {
        formatMap.put(clafer, Format.ParentGroup);
        for (AstConcreteClafer child : clafer.getChildren()) {
            analyze(child, analysis, formatMap, fixedIdentities);
        }
    }

    private static void analyze(AstConcreteClafer clafer, Analysis analysis, Map<AstClafer, Format> formatMap, boolean fixedIdentities) {
        FunctionalPartition partition = analysis.getPartition(clafer);
        boolean parentGroup = analysis.getCard(clafer).isExact()
                && analysis.getScope(clafer) >= analysis.getCard(clafer).getHigh() * analysis.getScope(clafer.getParent());
        if (partition != null
                && analysis.getScope(clafer) == analysis.getScope(partition.target())
                && analysis.getScope(partition.target()) > 0
                && analysis.getScope(partition.parent()) > 0
                && !(parentGroup && analysis.getCard(clafer).getHigh() == 1)) {
            formatMap.put(clafer, Format.TargetGroup);
        } else if (!fixedIdentities && singletonBooleanOwners(clafer, analysis)) {
            formatMap.put(clafer, Format.SingletonGroup);
        } else {
            formatMap.put(clafer, parentGroup ? Format.ParentGroup : Format.LowGroup);
        }
        // An exact cardinality may need the low group if the scope is too small for
        // it, e.g. in a recursive structure.
        assert !formatMap.get(clafer).equals(Format.ParentGroup) || analysis.getCard(clafer).isExact();
        for (AstConcreteClafer child : clafer.getChildren()) {
            analyze(child, analysis, formatMap, fixedIdentities);
        }
    }

    private static boolean singletonBooleanOwners(AstConcreteClafer clafer, Analysis analysis) {
        // Restrict the representation to non-inheriting leaves and named,
        // mandatory singleton owners. No owner or child permutations remain.
        return analysis.getCard(clafer).getLow() == 0 && analysis.getCard(clafer).getHigh() == 1
                && clafer.getChildren().isEmpty() && clafer.getAbstractChildren().isEmpty()
                && clafer.getSuperClafer() == analysis.getModel().getTypeRoot()
                && AstUtil.getInheritedRef(clafer) == null
                && analysis.getScope(clafer.getParent()) > 1
                && analysis.getScope(clafer) == analysis.getScope(clafer.getParent())
                && AstUtil.getConcreteSubs(clafer.getParent()).stream().allMatch(parent ->
                        analysis.getScope(parent) == 1 && analysis.getGlobalCard(parent).isExact()
                                && analysis.getGlobalCard(parent).getLow() == 1);
    }
}
