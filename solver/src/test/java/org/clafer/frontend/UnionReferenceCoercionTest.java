package org.clafer.frontend;

import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.ast.analysis.TypeException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Explicit reference navigation retains object-union heads and takes a set image.
 * The adopted contracts are typed set union and relational image in
 * <a href="https://github.com/gsdlab/clafer-semantics/blob/eb574e0285acff177ce0e30e5ec17bf24f3ded45/Clafer/Constraints/Denotation.lean">Denotation.lean</a>.
 */
public class UnionReferenceCoercionTest {
    @Test(timeout = 60000)
    public void quantifiedUnionsAreIndependentOfAssociationAndEqualValues() throws Exception {
        for (String union : List.of("a ++ b", "a ++ b ++ c", "(a ++ b) ++ c", "a ++ (b ++ c)",
                "c ++ b ++ a")) {
            String source = "a -> integer = 1\nb -> integer = 1\nc -> integer = 1\n";
            agrees(source + "[ all x : (" + union + ") | x.dref = 1 ]\n", 1);
            agrees(source + "[ all x : (" + union + ") | x.dref = 2 ]\n", 0);
            agrees("a -> integer = 1\nb -> integer = 2\nc -> integer = 1\n"
                    + "[ all x : (" + union + ") | x.dref = 1 ]\n", 0);
        }
    }

    @Test(timeout = 60000)
    public void bitVectorReferenceUnionsRetainEveryHead() throws Exception {
        for (String union : List.of("(a ++ b) ++ c", "a ++ (b ++ c)", "c ++ b ++ a")) {
            for (int bValue : List.of(1, 2)) {
                String source = "a -> bv8 = 1\nb -> bv8 = " + bValue + "\nc -> bv8 = 1\n"
                        + "[ all x : (" + union + ") | x.dref = 1 ]\n";
                var input = ToIr.toIr(source);
                assertEquals(source, List.of(), input.messages());
                String explicit = ExplicitPrinter.print(input.model(), false);
                String domain = explicit.substring(explicit.indexOf("[all x"), explicit.indexOf(" |"));
                assertFalse(explicit, domain.contains(".dref"));
                try (var z3 = new Z3Backend(input)) {
                    assertEquals(source, bValue == 1, z3.nextInstance() != null);
                    assertNull(source, z3.nextInstance());
                }
            }
        }
    }

    @Test(timeout = 60000)
    public void valueImagesAndAggregateOccurrencesRetainSupportedCoercions() throws Exception {
        agrees("a -> integer = 1\nb -> integer = 1\nc -> integer = 1\n"
                + "[ #(a.dref ++ b.dref ++ c.dref) = 1 ]\n"
                + "[ sum (a ++ b ++ c) = 3 ]\n[ product (a ++ b ++ c) = 1 ]\n"
                + "[ let s = a ++ b ++ c in sum s = 3 ]\n"
                + "[ let s = a ++ b ++ c in product s = 1 ]\n", 1);
        agrees("a -> integer = 2\nb -> integer = 2\nc -> integer = 2\n"
                + "[ let s = a ++ b ++ c in sum s = 6 ]\n"
                + "[ let s = a ++ b ++ c in product s = 8 ]\n", 1);
        agrees("a -> integer ? = 1\nb -> integer ? = 1\nc -> integer ? = 1\n"
                + "[ all x : (a ++ b ++ c) | x.dref = 1 ]\n", 8);
    }

    @Test(timeout = 60000)
    public void inheritedOwnersAndNumericPromotionKeepTheirReferenceImages() throws Exception {
        agrees("abstract Left -> integer\nabstract Right -> integer\na : Left = 1\nb : Left = 1\nc : Right = 1\nd : Left = 2\n"
                + "[ all x : (a ++ b ++ c) | x.dref = 1 ]\n", 1);
        agrees("a -> integer = 1\nb -> decimal = 1.0\nc -> integer = 1\n"
                + "[ 1.0 in (a ++ b ++ c) ]\n", 1);
        agrees("a -> decimal = 1.0\nb -> decimal = 1.0\nc -> decimal = 1.0\n"
                + "[ all x : (a ++ b ++ c) | x.dref = 1.0 ]\n", 1);
        agrees("enum Person = p | q\na -> Person\nb -> Person\n"
                + "[ all x : (a ++ b) | x.dref in Person ]\n", 4);
    }

    @Test(timeout = 60000)
    public void stringReferenceImagesRetainEmptyBranchAndValueSemantics() throws Exception {
        agrees("a -> string = \"v\"\nb -> string = \"v\"\nc -> string = \"v\"\n"
                + "[ all x : (a ++ b ++ c) | x.dref = \"v\" ]\n", 1);
        agrees("a -> string = \"v\"\nb -> string = \"w\"\nc -> string = \"v\"\n"
                + "[ all x : (a ++ (b ++ c)) | x.dref = \"v\" ]\n", 0);
    }

    @Test(timeout = 60000)
    public void setAndBagReferencesTakeDeduplicatedTargetImages() throws Exception {
        agrees("enum Person = p | q | r\na -> Person *\nb -> Person *\n[a.dref = p ++ q]\n[b.dref = q ++ r]\n[let vals = (a ++ b).dref in #vals = 3]\n[all x : a ++ b | x.dref in Person]\n", 1);
        agrees("enum Person = p | q | r\na -> Person *\nb -> Person *\n[a.dref = p ++ q]\n[no b]\n[let vals = (a ++ b).dref in #vals = 2]\n", 1);
        agrees("enum Person = p | q\na ->> Person 2\nb ->> Person 2\n[a.dref = p]\n[b.dref = p]\n[#((a ++ b).dref) = 1]\n", 1);
    }

    @Test(timeout = 60000)
    public void mixedPrimitiveReferenceImagesRemainExplicitlyUnsupportedByChoco() throws Exception {
        for (String union : List.of("a ++ b ++ c", "c ++ b ++ a", "b ++ (a ++ c)")) {
            String source = "a -> integer = 1\nb -> decimal = 1.0\nc -> integer = 1\n"
                    + "[ all x : (" + union + ") | x.dref = 1.0 ]\n";
            var input = ToIr.toIr(source);
            assertEquals(source, List.of(), input.messages());
            try (var z3 = new Z3Backend(input)) {
                assertNotNull(source, z3.nextInstance());
                assertNull(source, z3.nextInstance());
            }
            var ast = ToAst.toAst(input.model());
            assertEquals(source, List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "union.cfr-scope")
                    .applyTo(Scope.defaultScope(1).toScope(), ast.model());
            TypeException error = assertThrows(TypeException.class, () -> ClaferCompiler.compile(ast.model(), scope));
            assertTrue(error.getMessage(), error.getMessage().contains("mixed primitive target types"));
        }
    }

    private static void agrees(String source, int expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        try (var z3 = new Z3Backend(input)) {
            int count = 0;
            while (z3.nextInstance() != null) assertTrue(source, ++count <= expected);
            assertEquals("Z3: " + source, expected, count);
        }
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "union.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        var choco = ClaferCompiler.compile(ast.model(), scope);
        int count = 0;
        while (choco.find()) assertTrue(source, ++count <= expected);
        assertEquals("Choco-solver: " + source, expected, count);
    }
}
