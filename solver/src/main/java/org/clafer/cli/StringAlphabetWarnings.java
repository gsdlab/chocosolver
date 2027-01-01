package org.clafer.cli;

import java.io.PrintStream;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.*;
import org.clafer.javascript.JavascriptFile;
import org.clafer.scope.Scope;

/** CLI advice about literal values, without changing their meaning or the scope. */
final class StringAlphabetWarnings {
    private StringAlphabetWarnings() {}

    static void report(JavascriptFile file, Scope scope, PrintStream warnings) {
        var pending = new ArrayDeque<AstExpr>();
        for (var clafer : AstUtil.getClafers(file.getModel())) {
            clafer.getConstraints().forEach(c -> pending.addLast(c.getExpr()));
        }
        for (var objective : file.getObjectives()) pending.addLast(objective.getExpr());
        for (var assertion : file.getAssertions()) pending.addLast(assertion.getExpr());
        Set<AstExpr> visited = Collections.newSetFromMap(new IdentityHashMap<>());
        Set<String> reported = new LinkedHashSet<>();
        while (!pending.isEmpty()) {
            AstExpr expression = pending.removeFirst();
            if (!visited.add(expression)) continue;
            if (expression instanceof AstStringConstant literal
                    // Choco-solver's alphabet is a range of Java char values (UTF-16 units).
                    && literal.value().chars().anyMatch(c -> c < scope.getCharLow() || c > scope.getCharHigh())
                    && reported.add(literal.value())) {
                warnings.println("Warning: Choco-solver string literal " + AstPrinter.print(literal)
                        + " contains characters outside chars [" + (int) scope.getCharLow() + ", "
                        + (int) scope.getCharHigh() + "]; string references cannot take this value. "
                        + "Adjust the \"chars\" entry in the scope file if needed.");
            }
            pending.addAll(children(expression));
        }
    }

    // Read-only and exhaustive: do not rewrite or simplify expressions just to
    // inspect them. An iterative walk also handles deep expressions and shared DAGs.
    private static List<? extends AstExpr> children(AstExpr expression) {
        return switch (expression) {
            case AstArithm e -> Arrays.asList(e.operands());
            case AstBoolArithm e -> Arrays.asList(e.operands());
            case AstCard e -> List.of(e.set());
            case AstCompare e -> List.of(e.left(), e.right());
            case AstConcat e -> List.of(e.left(), e.right());
            case AstConnected e -> List.of(e.nodes(), e.relation());
            case AstDifference e -> List.of(e.left(), e.right());
            case AstDomainRestriction e -> List.of(e.domain(), e.relation());
            case AstDowncast e -> List.of(e.base());
            case AstIfThenElse e -> List.of(e.antecedent(), e.consequent(), e.alternative());
            case AstIntersection e -> List.of(e.left(), e.right());
            case AstInverse e -> List.of(e.relation());
            case AstJoin e -> List.of(e.left(), e.right());
            case AstJoinParent e -> List.of(e.children());
            case AstJoinRef e -> List.of(e.deref());
            case AstLength e -> List.of(e.string());
            case AstMax e -> List.of(e.set());
            case AstMembership e -> List.of(e.member(), e.set());
            case AstMin e -> List.of(e.set());
            case AstMinus e -> List.of(e.expr());
            case AstMod e -> List.of(e.dividend(), e.divisor());
            case AstNot e -> List.of(e.expr());
            case AstPrefix e -> List.of(e.prefix(), e.word());
            case AstProduct e -> List.of(e.set());
            case AstFilteredAggregate e -> List.of(e.domain(), e.filter(), e.body());
            case AstQuantify e -> {
                List<AstExpr> expressions = new ArrayList<>();
                for (var decl : e.decls()) expressions.add(decl.getBody());
                expressions.add(e.body());
                yield expressions;
            }
            case AstRangeRestriction e -> List.of(e.relation(), e.range());
            case AstSetTest e -> List.of(e.left(), e.right());
            case AstSuffix e -> List.of(e.suffix(), e.word());
            case AstSum e -> List.of(e.set());
            case AstTernary e -> List.of(e.antecedent(), e.consequent(), e.alternative());
            case AstTransitiveClosure e -> List.of(e.relation());
            case AstUnion e -> List.of(e.left(), e.right());
            case AstUpcast e -> List.of(e.base());
            case AstChildRelation e -> List.of();
            case AstConstant e -> List.of();
            case AstDecimalConstant e -> List.of();
            case AstGlobal e -> List.of();
            case AstLocal e -> List.of();
            case AstParentRelation e -> List.of();
            case AstRefRelation e -> List.of();
            case AstStringConstant e -> List.of();
            case AstThis e -> List.of();
        };
    }
}
