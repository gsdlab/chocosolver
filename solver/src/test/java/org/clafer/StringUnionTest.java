package org.clafer;

import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.AstException;
import org.clafer.ast.ToAst;
import static org.clafer.ast.Asts.*;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.frontend.ToIr;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

public class StringUnionTest {
    @Test(timeout = 10000) public void computedUnionsKeepSetSemanticsAndEveryValue() {
        var model = newModel();
        var names = model.addChild("names").refToUnique(StringType).withCard(2, 2);
        var ax = concat(constant("a"), constant("x"));
        var bx = concat(constant("b"), constant("x"));
        model.addConstraint(equal(joinRef(names), union(ax, union(bx, ax))));
        model.addConstraint(in(ax, union(joinRef(names), constant("c"))));
        model.addConstraint(notIn(constant("c"), union(ax, bx)));
        model.addConstraint(notEqual(union(ax, bx), union(ax, constant("c"))));
        var solver = ClaferCompiler.compile(model, Scope.defaultScope(2).stringLength(2).charLow('a').charHigh('x'));
        assertTrue(solver.find());
        assertEquals(Set.of("ax", "bx"), new HashSet<>(Arrays.stream(solver.instance().getTopClafers(names))
                .map(c -> c.getRef().toString()).toList()));
        assertFalse(solver.find());
    }

    @Test(timeout = 10000) public void unionsRetainVariableStrings() {
        var model = newModel();
        var prefix = model.addChild("prefix").refTo(StringType).withCard(1, 1);
        var names = model.addChild("names").refToUnique(StringType).withCard(2, 2);
        model.addConstraint(or(equal(joinRef(prefix), constant("a")), equal(joinRef(prefix), constant("b"))));
        model.addConstraint(equal(joinRef(names), union(concat(joinRef(prefix), constant("x")), constant("cx"))));
        var solver = ClaferCompiler.compile(model, Scope.defaultScope(2).stringLength(2).charLow('a').charHigh('x'));
        Set<String> seen = new HashSet<>();
        while (solver.find()) {
            String value = solver.instance().getTopClafers(prefix)[0].getRef().toString();
            assertTrue(seen.add(value));
            assertEquals(Set.of(value + "x", "cx"), new HashSet<>(Arrays.stream(solver.instance().getTopClafers(names))
                    .map(c -> c.getRef().toString()).toList()));
        }
        assertEquals(Set.of("a", "b"), seen);
    }

    @Test(timeout = 10000) public void absentOptionalReferencesDoNotInsertAnEmptyString() {
        var model = newModel();
        var absent = model.addChild("absent").refTo(StringType).withCard(0, 1);
        var name = model.addChild("name").refTo(StringType).withCard(1, 1);
        model.addConstraint(none(global(absent)));
        model.addConstraint(equal(joinRef(name), union(joinRef(absent), concat(constant("a"), constant("x")))));
        var solver = ClaferCompiler.compile(model, Scope.defaultScope(1).stringLength(2).charLow('a').charHigh('x'));
        assertTrue(solver.find());
        assertEquals("ax", solver.instance().getTopClafers(name)[0].getRef());
        assertFalse(solver.find());
    }

    @Test(timeout = 10000) public void sourceCommaAndUnionBothAcceptComputedStrings() {
        for (String union : List.of(",", "++")) {
            var input = ToIr.toIr("A 2\n  s -> string\n[ A.s = (\"a\"+\"x\") " + union + " (\"b\"+\"x\") ]\n");
            assertEquals(input.messages().toString(), List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(ast.diagnostics().toString(), List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "strings.cfr-scope")
                    .applyTo(Scope.builder().toScope(), ast.model());
            var solver = ClaferCompiler.compile(ast.model(), scope);
            assertTrue(union, solver.find());
            Set<String> values = new HashSet<>();
            for (var parent : solver.instance().getTopClafers()) {
                values.add((String) parent.getChildren()[0].getRef());
            }
            assertEquals(Set.of("ax", "bx"), values);
            assertFalse(union, solver.find());
        }
    }

    @Test public void scalarUseOfAStringUnionHasAnActionableDiagnostic() {
        var model = newModel();
        var name = model.addChild("name").refTo(StringType).withCard(1, 1);
        model.addConstraint(equal(joinRef(name), concat(union(constant("a"), constant("b")), constant("x"))));
        var error = assertThrows(AstException.class, () -> ClaferCompiler.compile(model,
                Scope.defaultScope(1).stringLength(2).charLow('a').charHigh('x')));
        assertTrue(error.getMessage(), error.getMessage().contains("requires a single string"));
    }
}
