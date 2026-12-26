package org.clafer;

import java.util.List;
import org.clafer.ast.ToAst;
import static org.clafer.ast.Asts.*;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.frontend.ToIr;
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
}
