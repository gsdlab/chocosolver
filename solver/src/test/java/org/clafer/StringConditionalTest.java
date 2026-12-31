package org.clafer;

import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.ToAst;
import static org.clafer.ast.Asts.*;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.frontend.ToIr;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

public class StringConditionalTest {
    @Test(timeout = 10000) public void literalBranchesRetainTheConditionAndEmptyString() {
        var model = newModel();
        var choose = model.addChild("choose").withCard(0, 1);
        var word = model.addChild("word").refTo(StringType).withCard(1, 1);
        model.addConstraint(equal(joinRef(word),
                ifThenElse(some(global(choose)), constant("abc"), constant(""))));
        var solver = ClaferCompiler.compile(model,
                Scope.defaultScope(1).stringLength(3).charLow('a').charHigh('c'));
        Set<Boolean> seen = new HashSet<>();
        while (solver.find()) {
            boolean selected = solver.instance().getTopClafers(choose).length == 1;
            assertTrue(seen.add(selected));
            assertEquals(selected ? "abc" : "", solver.instance().getTopClafers(word)[0].getRef());
        }
        assertEquals(Set.of(false, true), seen);
    }

    @Test(timeout = 10000) public void referenceBranchesKeepTheirVariableValues() {
        var model = newModel();
        var choose = model.addChild("choose").withCard(0, 1);
        var left = model.addChild("left").refTo(StringType).withCard(1, 1);
        var right = model.addChild("right").refTo(StringType).withCard(1, 1);
        var word = model.addChild("word").refTo(StringType).withCard(1, 1);
        model.addConstraint(or(equal(joinRef(left), constant("a")), equal(joinRef(left), constant("b"))));
        model.addConstraint(or(equal(joinRef(right), constant("x")), equal(joinRef(right), constant("yz"))));
        model.addConstraint(equal(joinRef(word),
                ifThenElse(some(global(choose)), joinRef(left), joinRef(right))));
        var solver = ClaferCompiler.compile(model,
                Scope.defaultScope(1).stringLength(2).charLow('a').charHigh('z'));
        Set<List<Object>> seen = new HashSet<>();
        while (solver.find()) {
            boolean selected = solver.instance().getTopClafers(choose).length == 1;
            Object l = solver.instance().getTopClafers(left)[0].getRef();
            Object r = solver.instance().getTopClafers(right)[0].getRef();
            assertTrue(seen.add(List.of(selected, l, r)));
            assertEquals(selected ? l : r, solver.instance().getTopClafers(word)[0].getRef());
        }
        assertEquals(8, seen.size());
    }

    @Test(timeout = 10000) public void nestedSourceConditionalsComposeWithConcatenation() {
        String source = """
                word -> string = "pre" + (if first then "a" else if second then "bc" else "") + "z"
                first ?
                second ?
                [ first => no second ]
                """;
        for (String condition : List.of("", "[ first ]\n", "[ no first && second ]\n", "[ no first && no second ]\n")) {
            var input = ToIr.toIr(source + condition);
            assertEquals(List.of(), input.messages());
            var built = ToAst.toAst(input.model());
            assertEquals(List.of(), built.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "conditional.cfr-scope")
                    .applyTo(Scope.defaultScope(1).toScope(), built.model());
            var solver = ClaferCompiler.compile(built.model(), scope);
            Set<String> actual = new HashSet<>();
            while (solver.find()) {
                assertTrue(actual.add((String) solver.instance().getTopClafers()[0].getRef()));
                assertTrue(actual.size() <= 3);
            }
            Set<String> expected = condition.isEmpty() ? Set.of("preaz", "prebcz", "prez")
                    : condition.contains("no second") ? Set.of("prez")
                    : condition.contains("no first") ? Set.of("prebcz") : Set.of("preaz");
            assertEquals(condition, expected, actual);
        }
    }
}
