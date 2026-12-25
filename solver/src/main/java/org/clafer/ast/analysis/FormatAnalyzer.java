package org.clafer.ast.analysis;

import java.util.HashMap;
import java.util.Map;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;

/**
 *
 * @author jimmy
 */
public class FormatAnalyzer implements Analyzer {

    @Override
    public Analysis analyze(Analysis analysis) {
        Map<AstClafer, Format> formatMap = new HashMap<>();
        formatMap.put(analysis.getModel().getRoot(), Format.LowGroup);
        for (AstAbstractClafer abstractClafer : analysis.getAbstractClafers()) {
            analyze(abstractClafer, analysis, formatMap);
        }
        for (AstConcreteClafer child : analysis.getModel().getChildren()) {
            analyze(child, analysis, formatMap);
        }
        return analysis.setFormatMap(formatMap);
    }

    private static void analyze(AstAbstractClafer clafer, Analysis analysis, Map<AstClafer, Format> formatMap) {
        formatMap.put(clafer, Format.ParentGroup);
        for (AstConcreteClafer child : clafer.getChildren()) {
            analyze(child, analysis, formatMap);
        }
    }

    private static void analyze(AstConcreteClafer clafer, Analysis analysis, Map<AstClafer, Format> formatMap) {
        FunctionalPartition partition = analysis.getPartition(clafer);
        boolean parentGroup = analysis.getCard(clafer).isExact()
                && analysis.getScope(clafer) >= analysis.getCard(clafer).getHigh() * analysis.getScope(clafer.getParent());
        if (partition != null
                && analysis.getScope(clafer) == analysis.getScope(partition.target())
                && analysis.getScope(partition.target()) > 0
                && analysis.getScope(partition.parent()) > 0
                && !(parentGroup && analysis.getCard(clafer).getHigh() == 1)) {
            formatMap.put(clafer, Format.TargetGroup);
        } else {
            formatMap.put(clafer, parentGroup ? Format.ParentGroup : Format.LowGroup);
        }
        // An exact cardinality may need the low group if the scope is too small for
        // it, e.g. in a recursive structure.
        assert !formatMap.get(clafer).equals(Format.ParentGroup) || analysis.getCard(clafer).isExact();
        for (AstConcreteClafer child : clafer.getChildren()) {
            analyze(child, analysis, formatMap);
        }
    }
}
