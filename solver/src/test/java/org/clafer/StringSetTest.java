package org.clafer;

import java.util.List;
import org.clafer.ast.ToAst;
import static org.clafer.ast.Asts.*;
import org.clafer.ast.compiler.AstCompiler;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.frontend.ToIr;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrStringCompare;
import org.clafer.ir.IrTraverser;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

public class StringSetTest {

    private static void assertInstances(int expected, String source) {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        var built = ToAst.toAst(input.model());
        assertEquals(built.diagnostics().toString(), List.of(), built.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "strings.cfr-scope")
                .applyTo(Scope.defaultScope(2).toScope(), built.model());
        var solver = ClaferCompiler.compile(built.model(), scope);
        int actual = 0;
        while (solver.find()) {
            assertTrue(source, ++actual <= expected);
        }
        assertEquals(source, expected, actual);
    }

    @Test(timeout = 10000) public void emptyDifferenceIsASubsetOfAMandatoryString() {
        assertInstances(1, """
                s -> string = "hi"
                [ ("" -- "") in s.dref ]
                """);
    }

    @Test(timeout = 10000) public void absentConditionalBranchIsNotTheEmptyString() {
        assertInstances(0, """
                Opt ?
                  s -> string
                [ no Opt ]
                [ (if (1 = 1) then Opt.s.dref else "y") = "" ]
                """);
    }

    @Test(timeout = 10000) public void emptySetsAndTheEmptyStringHaveDifferentMembership() {
        for (String empty : List.of("(\"\" -- \"\")", "(\"a\" ** \"b\")", "absent.dref")) {
            String declarations = "s -> string = \"hi\"\nabsent -> string ?\n[ no absent ]\n";
            assertInstances(1, declarations + "[ " + empty + " in s.dref ]\n");
            assertInstances(0, declarations + "[ " + empty + " not in s.dref ]\n");
            assertInstances(0, declarations + "[ s.dref in " + empty + " ]\n");
            assertInstances(1, declarations + "[ s.dref not in " + empty + " ]\n");
            assertInstances(1, declarations + "[ " + empty + " = absent.dref ]\n");
            assertInstances(1, declarations + "[ " + empty + " != \"\" ]\n");
            assertInstances(0, declarations + "[ \"\" in " + empty + " ]\n");
        }
        assertInstances(1, "s -> string = \"\"\n[ \"\" in s.dref && s.dref in \"\" ]\n");
        assertInstances(1, "s -> string = \"hi\"\nt -> string = \"hi\"\n[ s.dref in t.dref ]\n");
    }

    @Test(timeout = 10000) public void conditionalsRetainPresenceInEitherBranch() {
        String declarations = """
                choose ?
                Opt ?
                  s -> string = ""
                """;
        for (String expression : List.of("(if choose then Opt.s.dref else \"y\")",
                "(if choose then \"y\" else Opt.s.dref)")) {
            // Exactly one choice selects the present reference with value "".
            assertInstances(1, declarations + "[ " + expression + " = \"\" ]\n");
            // The other branch is usable whether or not Opt exists.
            assertInstances(2, declarations + "[ " + expression + " = \"y\" ]\n");
            assertInstances(3, declarations + "[ " + expression + " != \"\" ]\n");
            // The absent selected reference is the empty set, hence a subset of {""}.
            assertInstances(2, declarations + "[ " + expression + " in \"\" ]\n");
            assertInstances(1, declarations + "[ \"\" in " + expression + " ]\n");
        }
    }

    @Test(timeout = 10000) public void nestedConditionalsComposeWithStringSets() {
        String declarations = """
                choose ?
                absent -> string ?
                [ no absent ]
                """;
        String expression = "(if choose then absent.dref else (if choose then \"z\" else (\"a\", \"b\", \"a\")))";
        assertInstances(1, declarations + "[ (" + expression + " -- \"a\") = \"b\" ]\n");
        assertInstances(1, declarations + "[ (" + expression + " ** (\"a\", \"c\")) = \"a\" ]\n");
        assertInstances(1, declarations + "[ (" + expression + " ++ \"c\") = \"c\" ]\n");
        assertInstances(2, declarations + "[ " + expression + " in (\"a\", \"b\") ]\n");
    }

    @Test(timeout = 10000) public void differenceAndIntersectionCompareVariableValues() {
        String declarations = """
                a -> string
                b -> string
                absent -> string ?
                [ no absent ]
                [ a = "" || a = "x" ]
                [ b = "" || b = "x" ]
                """;
        assertInstances(2, declarations + "[ (a.dref -- b.dref) = absent.dref ]\n");
        assertInstances(2, declarations + "[ (a.dref ** b.dref) = absent.dref ]\n");
        assertInstances(1, declarations + "[ ((a.dref, a.dref, b.dref) -- \"\") = \"x\" && a != b ]\n[ a = \"\" ]\n");
        assertInstances(1, declarations + "[ ((a.dref, a.dref, b.dref) ** \"\") = \"\" && a != b ]\n[ a = \"x\" ]\n");
    }

    @Test(timeout = 10000) public void setOperationsOnlyMatchPresentReferences() {
        String declarations = """
                abstract Text -> string
                s : Text = ""
                Opt ?
                  t : Text = ""
                """;
        assertInstances(1, declarations + "[ (s.dref -- Opt.t.dref) = s.dref ]\n");
        assertInstances(1, declarations + "[ (s.dref ** Opt.t.dref) = s.dref ]\n");
        assertInstances(1, declarations + "[ (if Opt then Opt.t.dref else (s.dref -- s.dref)) = \"\" ]\n");
    }

    private static int countStringCompares(String source) {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        var built = ToAst.toAst(input.model());
        assertEquals(built.diagnostics().toString(), List.of(), built.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "strings.cfr-scope")
                .applyTo(Scope.defaultScope(2).toScope(), built.model());
        IrModule module = new IrModule();
        AstCompiler.compile(built.model(), scope, module, true);
        int[] count = {0};
        IrTraverser<Void> counter = new IrTraverser<>() {
            @Override
            public Void visit(IrStringCompare ir, Void a) {
                count[0]++;
                return super.visit(ir, a);
            }
        };
        counter.traverse(module, null);
        return count[0];
    }

    @Test(timeout = 10000) public void typedEmptyStringConstantUsesSetSemantics() {
        var model = newModel();
        var empty = constant(StringType);
        model.addConstraint(in(empty, constant("")));
        model.addConstraint(notIn(constant(""), empty));
        model.addConstraint(equal(empty, diff(constant(""), constant(""))));
        var solver = ClaferCompiler.compile(model, Scope.defaultScope(1));
        assertTrue(solver.find());
        assertFalse(solver.find());
    }

    @Test(timeout = 10000) public void mandatorySingletonStringComparisonsDoNotDuplicateConstraints() {
        // Regression test for #352: mandatory singleton string equality/inequality/membership
        // must emit a single IrStringCompare per comparison, not two subset directions.
        String disjunction = """
                s -> string
                [ s = "aa" || s = "bb" || s = "cc" ]
                [ s != "bb" ]
                """;
        assertEquals(4, countStringCompares(disjunction));
        assertInstances(2, disjunction);

        String concat = """
                a -> string
                b -> string
                w -> string
                [ a = "x" || a = "y" ]
                [ b = "z" ]
                [ w = "xz" || w = "yz" ]
                [ a.dref + b.dref = w.dref ]
                """;
        assertEquals(6, countStringCompares(concat));
        assertInstances(2, concat);

        String membership = """
                s -> string
                t -> string
                [ s = "a" || s = "b" ]
                [ t = "a" || t = "b" ]
                [ s.dref in t.dref ]
                """;
        assertEquals(5, countStringCompares(membership));
        assertInstances(2, membership);
        assertInstances(2, membership.replace("s.dref in t.dref", "s.dref not in t.dref"));
    }

    @Test(timeout = 10000) public void optionalSingletonStringEqualitySharesSingleComparison() {
        String optionalEq = """
                a -> string ?
                b -> string ?
                [ a = "" || a = "x" || no a ]
                [ b = "" || b = "x" || no b ]
                [ a.dref = b.dref ]
                """;
        // 2 absent-ref structural equalities + 2 comparisons for a + 2 for b + 1 (not 2) for a.dref = b.dref.
        assertEquals(7, countStringCompares(optionalEq));
        // Valid pairs: (absent, absent), ("", ""), ("x", "x").
        assertInstances(3, optionalEq);
        String optionalNeq = optionalEq.replace("a.dref = b.dref", "a.dref != b.dref");
        assertEquals(7, countStringCompares(optionalNeq));
        // Valid non-equal pairs: 3*3 - 3 = 6.
        assertInstances(6, optionalNeq);

        // Conditional whose guard folds to true collapses via singletonOrNull() to 1 comparison.
        String constTernary = """
                s -> string
                [ s = "a" || s = "b" ]
                [ (if 1 = 1 then "a" else "b") = s.dref ]
                """;
        assertEquals(3, countStringCompares(constTernary));
        assertInstances(1, constTernary);
    }

    @Test(timeout = 10000) public void multiElementAndEmptyStringSetEqualityPreservesSemantics() {
        String multi = """
                a -> string ?
                b -> string ?
                [ a = "x" || a = "y" || no a ]
                [ b = "x" || b = "y" || no b ]
                [ (a.dref, b.dref) = ("x", "y") ]
                """;
        // Only (x, y) and (y, x) produce the set {"x", "y"}.
        assertInstances(2, multi);
        // Complement of the 2 equal pairs out of 3*3 = 9 combinations.
        assertInstances(7, multi.replace("= (\"x\", \"y\")", "!= (\"x\", \"y\")"));

        String emptySide = """
                a -> string ?
                absent -> string ?
                [ no absent ]
                [ a = "" || a = "x" || no a ]
                [ a.dref = absent.dref ]
                """;
        assertInstances(1, emptySide);
        assertInstances(2, emptySide.replace("a.dref = absent.dref", "a.dref != absent.dref"));
    }
}
