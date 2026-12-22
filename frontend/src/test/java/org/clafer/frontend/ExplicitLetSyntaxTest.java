package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class ExplicitLetSyntaxTest {
    private static String canonical(String source) {
        var parsed = ExplicitParser.parse(source);
        assertEquals(source, List.of(), parsed.diagnostics());
        return ExplicitPrinter.print(parsed.model(), false);
    }

    @Test public void bothSpellingsKeepBindingScopeAndCanonicalizeToSurfaceSyntax() {
        String[][] expressions = {
            {"let x = 1 in x = 1", "let(x, 1, x = 1)"},
            {"let x = (a.dref + b.dref) in x > 2", "let(x, a.dref + b.dref, x > 2)"},
            {"let x = a in let x = b in some x", "let(x, a, let(x, b, some x))"},
            {"let x = (let y = 1 in y) in x = 1", "let(x, let(y, 1, y), x = 1)"},
            {"let old = a in all a : b | old = a", "let(old, a, all a : b | old = a)"},
            {"let yes = (a in b) in yes", "let(yes, a in b, yes)"},
            {"let old = v.dref in X (old = 1)", "let(old, v.dref, X (old = 1))"},
            {"let old = a in (a --> old)", "let(old, a, a --> old)"}
        };
        for (String[] pair : expressions) {
            String expected = "//# OPTIONS --explicit\n[" + pair[0] + "]\n";
            assertEquals(expected, canonical("[" + pair[0] + "]"));
            assertEquals(expected, canonical("[" + pair[1] + "]"));
            assertEquals(expected, canonical(expected));
        }
    }

    @Test public void aggregatesOfBoundValuesTakeNoDref() {
        String explicit = "//# OPTIONS --explicit\n0..* v ->> int 2..2 {}\n"
                + "[let old = v.dref in (sum old) = 2]\n[let refs = v in (sum refs.dref) = 2]\n"
                + "[let old = v.dref in (product old) = 1]\n";
        assertEquals(explicit, canonical(explicit));
        // as the Haskell compiler prints the source
        var source = ToIr.toIr("v ->> integer 2\n[ let old = v.dref in sum old = 2 ]\n[ let refs = v in sum refs = 2 ]\n"
                + "[ let old = v.dref in product old = 1 ]\n");
        assertEquals(List.of(), source.messages());
        assertEquals(explicit, ExplicitPrinter.print(source.model(), false));
    }

    @Test public void compoundBindingsStayParenthesizedInEveryOperandPosition() {
        for (String source : List.of(
                "[((let(x, 1, x)) + 2) = 3]",
                "[(let(x, A, x)).dref = 1]",
                "[concat(let(x, \"a\", x), \"b\") = \"ab\"]",
                "[all x : (let(y, A, y)) | some x]",
                "[if (let(x, 1, x = 1)) then (let(y, 2, y = 2)) else (let(z, 3, z = 3))]",
                "[initially (let(x, A, X (some x)))]",
                "<< min let(x, 1, x) >>",
                "assert [let(x, 1, x = 1)]")) {
            String printed = canonical(source);
            assertFalse(printed, printed.contains("let("));
            assertEquals(printed, canonical(printed));
        }
        String printed = canonical("[(let(x, A, x)).dref = 1]");
        assertTrue(printed, printed.contains("(let x = A in x).dref"));
    }

    @Test public void incompleteBindingsAreDiagnosedAndLetCanStillBeAName() {
        for (String source : List.of("[let x 1 in x]", "[let x = 1 x]", "[let x = 1 in]",
                "[let x = in x]", "[let(1, 2, 3)]", "[let(x, 1)]")) {
            assertFalse(source, ExplicitParser.parse(source).diagnostics().isEmpty());
        }
        assertEquals("//# OPTIONS --explicit\n[let = 1]\n", canonical("[let = 1]"));
        assertEquals("//# OPTIONS --explicit\n[let in A]\n", canonical("[let in A]"));
    }
}
