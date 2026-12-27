package org.clafer.frontend;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.List;
import java.util.stream.IntStream;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assume.assumeTrue;
import org.junit.Test;

/**
 * The errors of the name and type resolution, each the compiler's message at
 * its position: on clafer's negative models with such an error, and on small
 * models.
 */
public class ResolverTest {

    @Test(timeout = 5000)
    public void longSetUnionDoesNotEnumeratePresenceAlternatives() {
        List<String> vertices = IntStream.range(0, 32).mapToObj(i -> "v" + i).toList();
        String source = "enum Vertex = " + String.join(" | ", vertices) + "\n"
                + "chosen -> Vertex *\n"
                + "[ chosen.dref in (" + String.join(" ++ ", vertices) + ") ]\n";
        assertEquals(List.of(), errors(source));
    }

    @Test(timeout = 5000)
    public void longConditionalSumsAndChainsResolveLinearly() {
        // Issue #313 reproducers: 12 and 40 conditional terms over optional integer clafers.
        for (int terms : List.of(12, 40)) {
            String cardSum = "a -> integer ?\nb -> integer\n[ "
                    + String.join(" + ", java.util.Collections.nCopies(terms, "(if some a then #a else 0)"))
                    + " = 0 ]\n";
            for (ToIr.LetMode mode : ToIr.LetMode.values()) {
                var result = ToIr.toIr(cardSum, mode);
                assertEquals("terms=" + terms + " mode=" + mode, List.of(), result.messages());
                String explicit = ExplicitPrinter.print(result.model(), false);
                assertFalse(explicit, explicit.contains("a.dref"));
                assertTrue(explicit, explicit.contains("some a"));
                assertTrue(explicit, explicit.contains("#a"));
            }

            String implSum = "a -> integer ?\nb -> integer\n[ "
                    + String.join(" + ", java.util.Collections.nCopies(terms,
                            "(if (some a && a = b.dref) => some a then 1 else 0)"))
                    + " = 0 ]\n";
            for (ToIr.LetMode mode : ToIr.LetMode.values()) {
                var result = ToIr.toIr(implSum, mode);
                assertEquals("impl terms=" + terms + " mode=" + mode, List.of(), result.messages());
                String explicit = ExplicitPrinter.print(result.model(), false);
                assertTrue(explicit, explicit.contains("a.dref = b.dref"));
                assertFalse(explicit, explicit.contains("some a.dref"));
            }

            String addSum = "a -> integer ?\n[ "
                    + String.join(" + ", java.util.Collections.nCopies(terms, "(if some a then a + 0 else 0)"))
                    + " = 0 ]\n";
            assertEquals(List.of(), errors(addSum));
        }

        // Right-associated sum of reference clafers and conditional terms (exercises binary RHS hoisting).
        String rightSum = "a -> integer ?\n[ " + rightFold(" + ", 40, "(if some a then #a else 0)") + " = 0 ]\n";
        assertEquals(List.of(), errors(rightSum));
        String rightRefSum = "a -> integer\n[ " + rightFold(" + ", 40, "a") + " = 0 ]\n";
        assertEquals(List.of(), errors(rightRefSum));

        // Long conjunction of reference equalities, long cardinality sum, and deeply nested conditionals.
        String eqConj = "abstract Item -> integer\na : Item ?\nb : Item ?\n[ "
                + String.join(" && ", java.util.Collections.nCopies(40, "(some a && a = b)"))
                + " ]\n";
        var eqResult = ToIr.toIr(eqConj);
        assertEquals(List.of(), eqResult.messages());
        assertTrue(ExplicitPrinter.print(eqResult.model(), false).contains("a.dref = b.dref"));

        String cardOnly = "a -> integer ?\n[ "
                + String.join(" + ", java.util.Collections.nCopies(40, "#a")) + " = 0 ]\n";
        assertEquals(List.of(), errors(cardOnly));

        StringBuilder nestedIf = new StringBuilder("a -> integer ?\n[ ");
        for (int i = 0; i < 40; i++) {
            nestedIf.append("(if some a then #a else ");
        }
        nestedIf.append("0").append(")".repeat(40)).append(" = 0 ]\n");
        assertEquals(List.of(), errors(nestedIf.toString()));

        // Chained references: a -> b -> c -> integer.
        String chained = "c -> integer\nb -> c\na -> b ?\n[ "
                + String.join(" + ", java.util.Collections.nCopies(24, "(if some a then #a else 0)"))
                + " = 0 ]\n";
        assertEquals(List.of(), errors(chained));

        // Deeply nested quantifiers over a reference clafer.
        StringBuilder nestedQuant = new StringBuilder("a -> integer *\n[ ");
        for (int i = 0; i < 20; i++) {
            nestedQuant.append("all x").append(i).append(" : a | ");
        }
        nestedQuant.append(IntStream.range(0, 20).mapToObj(i -> "x" + i + " = 1")
                .collect(java.util.stream.Collectors.joining(" && "))).append(" ]\n");
        assertEquals(List.of(), errors(nestedQuant.toString()));

        // Wide bvconcat over reference clafers.
        StringBuilder bvConcat = new StringBuilder();
        for (int i = 0; i < 16; i++) {
            bvConcat.append("b").append(i).append(" -> bv8\n");
        }
        bvConcat.append("[ bvconcat(")
                .append(IntStream.range(0, 16).mapToObj(i -> "b" + i)
                        .collect(java.util.stream.Collectors.joining(", ")))
                .append(") = 0 ]\n");
        assertEquals(List.of(), errors(bvConcat.toString()));
    }

    @Test(timeout = 5000)
    public void conditionalSumsPreserveErrorsAmbiguitiesAndBitVectorCoercion() {
        String typeErr = "a -> integer ?\n[ "
                + String.join(" + ", java.util.Collections.nCopies(20, "(if some a then #a else 0)"))
                + " + \"bad\" = 0 ]\n";
        List<String> typeDiagnostics = errors(typeErr);
        assertEquals(1, typeDiagnostics.size());
        assertTrue(typeDiagnostics.getFirst(), typeDiagnostics.getFirst().contains("Function '+' cannot be performed"));

        String ambig = "A\n  dup -> integer ?\nB\n  dup -> integer ?\n[ "
                + String.join(" + ", java.util.Collections.nCopies(20, "(if some dup then #dup else 0)"))
                + " = 0 ]\n";
        List<String> ambigDiagnostics = errors(ambig);
        assertEquals(1, ambigDiagnostics.size());
        assertTrue(ambigDiagnostics.getFirst(), ambigDiagnostics.getFirst().contains("is not unique"));

        String bvOk = "a -> integer ?\nx -> bv8\n[ x = "
                + String.join(" + ", java.util.Collections.nCopies(12, "(if some a then bv8(1) else 0)"))
                + " ]\n[ x = (if some a then 1 else 0) ]\n";
        assertEquals(List.of(), errors(bvOk));

        String bvOverflow = "a -> integer ?\nx -> bv8\n[ x = (if some a then 256 else 0) ]\n";
        List<String> bvDiagnostics = errors(bvOverflow);
        assertEquals(1, bvDiagnostics.size());
        assertTrue(bvDiagnostics.getFirst(), bvDiagnostics.getFirst().contains("does not fit in bv8"));
    }

    @Test
    public void alternativeDeduplicationPreservesReferenceTargetsAndRanking() {
        // `Sub -- b` has both a dereferenced alternative (`Sub -- b.dref`, sorted first)
        // and an object alternative (`Sub -- b`, sorted second) with the exact same
        // TClafer(["Sub"]) type. Reference targets must retain the object alternative
        // (even inside enclosing set operations) while constraints prefer `Sub -- b.dref`.
        String decls = "abstract Base\nabstract Sub : Base -> Base\nb : Sub\n";
        for (String target : List.of("Base -- b", "Sub -- b", "(Sub -- b) ++ b")) {
            var targetResult = ToIr.toIr(decls + "r -> " + target + " ?\n");
            assertEquals(target, List.of(), targetResult.messages());
            String targetExplicit = ExplicitPrinter.print(targetResult.model(), false);
            assertTrue(targetExplicit, targetExplicit.contains("this.dref in"));
            assertFalse(targetExplicit, targetExplicit.contains("b.dref"));
            assertFalse(targetExplicit, targetExplicit.contains("Sub.dref"));
        }

        var constraintResult = ToIr.toIr(decls + "[ some (Sub -- b) ]\n");
        assertEquals(List.of(), constraintResult.messages());
        String constraintExplicit = ExplicitPrinter.print(constraintResult.model(), false);
        assertTrue(constraintExplicit, constraintExplicit.contains("Sub -- b.dref"));
    }

    private static String rightFold(String op, int count, String term) {
        String acc = term;
        for (int i = 1; i < count; i++) {
            acc = term + op + "(" + acc + ")";
        }
        return acc;
    }

    @Test
    public void setUnionRetainsReferenceAndNumericAlternatives() {
        assertEquals(List.of(), errors("a -> integer\nb -> integer\n[ 1 in (a ++ b) ]\n"));
        assertEquals(List.of(), errors("a -> integer\nb -> decimal\n[ 1.0 in (a ++ b) ]\n"));
        assertEquals(List.of(), errors("a ?\nb ?\n[ a ++ b ]\n"));
    }

    @Test
    public void nestedReferenceUnionsPreserveObjectDomains() {
        for (String union : List.of("a ++ b ++ c", "(a ++ b) ++ c", "a ++ (b ++ c)",
                "c ++ b ++ a")) {
            var result = ToIr.toIr("a -> integer = 1\nb -> integer = 1\nc -> integer = 1\n"
                    + "[ all x : (" + union + ") | x.dref = 1 ]\n");
            assertEquals(union, List.of(), result.messages());
            String explicit = ExplicitPrinter.print(result.model(), false);
            String domain = explicit.substring(explicit.indexOf("[all x"), explicit.indexOf(" |"));
            assertTrue(explicit, !domain.contains(".dref"));
        }
    }

    @Test
    public void unionRejectsIncompatibleValuesButRetainsNumericAndObjectCoercions() {
        for (String source : List.of("a\n[ some (a ++ 1) ]\n", "[ some (1 ++ \"x\") ]\n")) {
            List<String> messages = errors(source);
            assertTrue(source, !messages.isEmpty());
            assertTrue(messages.toString(), messages.getFirst().contains("compatible"));
        }
        for (String source : List.of(
                "a -> integer\nb -> integer\nc -> integer\n[ 1 in (a ++ b ++ c) ]\n",
                "a -> integer\nb -> decimal\nc -> integer\n[ 1.0 in (a ++ b ++ c) ]\n",
                "abstract Person\np : Person\nr -> Person\n[ r ++ p in Person ]\n",
                "a -> integer\nb -> integer\n[ #(a.dref ++ b.dref) = 1 ]\n")) {
            assertEquals(source, List.of(), errors(source));
        }
    }

    @Test
    public void bitVectorUnionsPreserveContextualCoercionsAndSpecificErrors() {
        for (String source : List.of(
                "[ bv8(2) in bv8(1) ++ (2 ++ 3) ]\n",
                "[ bv8(2) in (1 ++ 2) ++ bv8(3) ]\n",
                "[ bv8(2) in bv8(1) ++ bv8(2) ]\n")) {
            assertEquals(source, List.of(), errors(source));
        }
        for (String expression : List.of("bv8(1) ++ bv16(2)", "bv16(2) ++ bv8(1)")) {
            List<String> messages = errors("[ some (" + expression + ") ]\n");
            assertFalse(messages.isEmpty());
            assertTrue(messages.toString(), messages.getFirst().contains("width mismatch"));
        }
        List<String> overflow = errors("[ some (bv8(1) ++ 256) ]\n");
        assertFalse(overflow.isEmpty());
        assertTrue(overflow.toString(), overflow.getFirst().contains("does not fit in bv8"));
        List<String> symbolic = errors("n -> integer\n[ some (bv8(1) ++ n) ]\n");
        assertFalse(symbolic.isEmpty());
        assertTrue(symbolic.toString(), symbolic.getFirst().contains("Cannot mix bitvector bv8 with integer"));
    }

    @Test
    public void explicitBooleansCannotBeUnionOperands() {
        List<String> diagnostics = errors("a ?\nb ?\n[ (some a) ++ (some b) ]\n");
        assertEquals(1, diagnostics.size());
        assertTrue(diagnostics.getFirst(), diagnostics.getFirst().contains("Set union requires non-Boolean operands"));
    }

    @Test
    public void doubleReferenceWithDecimalLiteralExplainsScientificNotation() {
        for (String source : List.of(
                "val -> double\n[ val = 10.0 ]\n",
                "val -> double\n[ 10.0 = val ]\n",
                "val -> double\n[ val != 10.0 ]\n",
                "val -> double = 10.0\n",
                "val -> double := 10.0\n")) {
            List<String> diagnostics = errors(source);
            assertEquals(source, 1, diagnostics.size());
            String msg = diagnostics.getFirst();
            assertTrue(msg, msg.contains("TDouble"));
            assertTrue(msg, msg.contains("TDecimal"));
            assertTrue(msg, msg.contains("scientific notation"));
            assertTrue(msg, msg.contains("'10.0e0'"));
        }

        List<String> neg = errors("val -> double\n[ val = -10.0 ]\n");
        assertEquals(1, neg.size());
        assertTrue(neg.getFirst(), neg.getFirst().contains("'-10.0e0'"));

        List<String> inSet = errors("val -> double\n[ val in (1.0, 2.0) ]\n");
        assertEquals(1, inSet.size());
        assertTrue(inSet.getFirst(), inSet.getFirst().contains("'1.0e0'"));

        List<String> mixedArith = errors("a -> double\nb -> double\n[ a = b + 1.0 ]\n");
        assertEquals(1, mixedArith.size());
        assertTrue(mixedArith.getFirst(), mixedArith.getFirst().contains("yields 'real'"));
        assertTrue(mixedArith.getFirst(), mixedArith.getFirst().contains("'1.0e0'"));

        assertEquals(List.of(), errors("val -> double\n[ val = 10.0e0 ]\n"));
        assertEquals(List.of(), errors("a -> double\nb -> double\n[ a = b + 1.0e0 ]\n"));
    }

    @Test
    public void decimalReferenceWithDoubleLiteralExplainsFixedPointNotation() {
        for (String source : List.of(
                "val -> decimal\n[ val = 1.0e1 ]\n",
                "val -> decimal\n[ 1.0e1 = val ]\n",
                "val -> decimal = 1.0e1\n",
                "val -> decimal\n[ val in (1.0e1, 2.0e1) ]\n")) {
            List<String> diagnostics = errors(source);
            assertEquals(source, 1, diagnostics.size());
            String msg = diagnostics.getFirst();
            assertTrue(msg, msg.contains("TDecimal"));
            assertTrue(msg, msg.contains("TDouble"));
            assertTrue(msg, msg.contains("scientific-notation"));
            assertTrue(msg, msg.contains("'10.0'"));
        }

        List<String> neg = errors("val -> decimal\n[ val = -1.0e1 ]\n");
        assertEquals(1, neg.size());
        assertTrue(neg.getFirst(), neg.getFirst().contains("'-10.0'"));

        List<String> mixedArith = errors("a -> decimal\nb -> decimal\n[ a = b + 1.0e0 ]\n");
        assertEquals(1, mixedArith.size());
        assertTrue(mixedArith.getFirst(), mixedArith.getFirst().contains("yields 'real'"));
        assertTrue(mixedArith.getFirst(), mixedArith.getFirst().contains("'1.0'"));

        assertEquals(List.of(), errors("val -> decimal\n[ val = 10.0 ]\n"));
    }

    @Test
    public void realOperandDoesNotEmitSpuriousDecimalLiteralHint() {
        for (String source : List.of(
                "a -> double\nr -> real\n[ a = r + 1.0 ]\n",
                "a -> double\nr -> real\n[ let x = r + 1.0 in a = x ]\n",
                "a -> double\nb -> double\nr -> real\n[ a = (let x = b + 1.0 in let x = r.dref in x) ]\n",
                "a -> double\nb -> double\nr -> real\n[ let x = b + 1.0 in all x : r | a = x.dref ]\n",
                "a -> integer\n[ a = 10.0 ]\n",
                "a -> integer\n[ a = 1.0e1 ]\n")) {
            List<String> diagnostics = errors(source);
            assertEquals(source, 1, diagnostics.size());
            assertTrue(source + " -> " + diagnostics.getFirst(), !diagnostics.getFirst().contains("Hint:"));
        }
    }

    @Test
    public void letBindingsCardinalityAndDifferenceKeepAccurateLiteralHints() {
        for (String source : List.of(
                "a -> double\nb -> double\n[ a = (let x = b + 1.0 in x) ]\n",
                "a -> double\nb -> double\n[ let x = b + 1.0 in a = x ]\n",
                "a -> double\nb -> double\n[ let x = 1.0 in a = b + x ]\n",
                "a -> double\nb -> double\n[ let x = 1.0 in let ok = (a = b + x) in ok ]\n",
                "a -> double\nb -> double\nr -> real\n[ a = (let ok = (r > 0) in b + 1.0) ]\n",
                "a -> double\nb -> double\nr -> real\n[ a = (let x = r.dref in b + 1.0) ]\n",
                "a -> double\nb -> double\nr -> real\n[ a = (let x = r in let x = b + 1.0 in x) ]\n",
                "a -> double\nb -> double\nr -> real\n[ a = b + 1.0 + #(r.dref) ]\n",
                "a -> double\nb -> double\nr -> real\n[ a = (b + 1.0) -- r.dref ]\n",
                "a -> double\nb -> double\n[ a = (let unused = 9.9 in b + 1.0) ]\n",
                "a -> double\nb -> double\n[ a = #(9.9) + b + 1.0 ]\n",
                "a -> double\nb -> double\n[ a = (b.dref -- 9.9) + 1.0 ]\n",
                "a -> double\nb -> double\n[ G (a = (let x = b + 1.0 in x)) ]\n")) {
            List<String> diagnostics = errors(source);
            assertEquals(source, 1, diagnostics.size());
            String msg = diagnostics.getFirst();
            assertTrue(source + " -> " + msg, msg.contains("TDouble"));
            assertTrue(source + " -> " + msg, msg.contains("yields 'real'"));
            assertTrue(source + " -> " + msg, msg.contains("'1.0e0'"));
            assertTrue(source + " -> " + msg, !msg.contains("'9.9"));
        }

        List<String> outerLetDec = errors("a -> double\n[ let x = 2.5 in a = x ]\n");
        assertEquals(1, outerLetDec.size());
        assertTrue(outerLetDec.getFirst(), outerLetDec.getFirst().contains("'2.5e0'"));

        List<String> outerLetDbl = errors("a -> decimal\n[ let x = 2.5e1 in a = x ]\n");
        assertEquals(1, outerLetDbl.size());
        assertTrue(outerLetDbl.getFirst(), outerLetDbl.getFirst().contains("'25.0'"));

        List<String> letDecReal = errors("a -> decimal\nb -> decimal\n[ a = (let x = b + 1.0e0 in x) ]\n");
        assertEquals(1, letDecReal.size());
        assertTrue(letDecReal.getFirst(), letDecReal.getFirst().contains("TDecimal"));
        assertTrue(letDecReal.getFirst(), letDecReal.getFirst().contains("'1.0'"));

        List<String> cardDouble = errors("a -> decimal\nb -> decimal\n[ a = #(9.9e0) + b + 1.0e0 ]\n");
        assertEquals(1, cardDouble.size());
        assertTrue(cardDouble.getFirst(), cardDouble.getFirst().contains("'1.0'"));
        assertTrue(cardDouble.getFirst(), !cardDouble.getFirst().contains("'9.9'"));

        for (String source : List.of(
                "a -> double\nd -> decimal\n[ a = (let ok = (1.0 < 2.0) in d.dref) ]\n",
                "a -> double\nd -> decimal\n[ a = #(9.9) + d ]\n",
                "a -> double\nd -> decimal\n[ a = d.dref -- 9.9 ]\n",
                "a -> double\nd -> decimal\n[ let x = 9.9 in all x : d | a = x.dref ]\n")) {
            List<String> diagnostics = errors(source);
            assertEquals(source, 1, diagnostics.size());
            String msg = diagnostics.getFirst();
            assertTrue(source + " -> " + msg, msg.contains("'decimal' and 'double' are distinct types"));
            assertTrue(source + " -> " + msg, !msg.contains("'9.9"));
            assertTrue(source + " -> " + msg, !msg.contains("'1.0e0'"));
        }

        List<String> mixedNonLitDbl = errors("a -> double\nb -> double\nc -> 1.0\n[ a = b + c ]\n");
        assertEquals(1, mixedNonLitDbl.size());
        assertTrue(mixedNonLitDbl.getFirst(), mixedNonLitDbl.getFirst().contains("TDouble"));
        assertTrue(mixedNonLitDbl.getFirst(), mixedNonLitDbl.getFirst().contains("combining 'decimal' and 'double' yields 'real'"));

        List<String> mixedNonLitDec = errors("a -> decimal\nb -> decimal\nc -> 1.0e1\n[ a = b + c ]\n");
        assertEquals(1, mixedNonLitDec.size());
        assertTrue(mixedNonLitDec.getFirst(), mixedNonLitDec.getFirst().contains("TDecimal"));
        assertTrue(mixedNonLitDec.getFirst(), mixedNonLitDec.getFirst().contains("combining 'double' and 'decimal' yields 'real'"));

        List<String> overflowDbl = errors("val -> decimal\n[ val = 1.0e309 ]\n");
        assertEquals(1, overflowDbl.size());
        assertTrue(overflowDbl.getFirst(), overflowDbl.getFirst().contains("'10.0'"));

        List<String> tinyDbl = errors("val -> decimal\n[ val = 1.0e-20 ]\n");
        assertEquals(1, tinyDbl.size());
        assertTrue(tinyDbl.getFirst(), tinyDbl.getFirst().contains("'10.0'"));
    }

    private static List<String> errors(String source) {
        return ToIr.toIr(source).diagnostics().stream().map(Diagnostic::toString).toList();
    }

    private static void assertNegative(String model, String error) throws IOException {
        File file = new File(ClaferParserConformanceTest.clafer(), "test/negative/" + model + ".cfr");
        assumeTrue(file.isFile());
        assertEquals(model, List.of(error), errors(Files.readString(file.toPath(), StandardCharsets.UTF_8)));
    }

    /**
     * The negative models whose error is the resolvers', with the compiler's
     * messages ({@code clafer -m clafer}).
     */
    @Test
    public void testNegativeModels() throws IOException {
        assertNegative("ambiguous_name", "8:8: clafer \"claferB\" is not unique. Available paths:\n"
                + "claferA.claferA__claferB\nclaferA.claferA__claferB.claferB__claferB\n");
        assertNegative("compare_root_with_clafer", "4:3: Function '=' cannot be performed on\n"
                + "TClafer {_hi = [\"root\"]}\n=\nTClafer {_hi = [\"a\"]}");
        assertNegative("equality_of_plain_clafers", "7:3: Function '=' cannot be performed on\n"
                + "TClafer {_hi = [\"a\"]}\n=\nTClafer {_hi = [\"b\"]}");
        assertNegative("parent_of_mixed_abstract_variable", "7:23: The parent of an instance of Feat is the root for"
                + " its top-level subclafers (f1) and an instance for the others: take the parent of `this` in a"
                + " constraint of Feat");
        assertNegative("parent_of_optional_top_level", "5:3: The parent of extra is the root when an instance"
                + " exists, and nothing otherwise: it can be navigated from, quantified or counted, e.g.,"
                + " `extra.parent.a`, `some extra.parent` or `#extra.parent`");
        assertNegative("quantifier_over_boolean", "6:3: The type of body of a quantified expression without local"
                + " declarations must not be 'TBoolean'");
        assertNegative("root_as_child", "3:8: The root is not a child of any clafer");
        assertNegative("root_in_union", "5:9: The root has no instance: `root` can be navigated from, e.g.,"
                + " `root.a`, counted (`#root` is 1) and quantified (`some root` holds), but not used in '++'");
        assertNegative("undefined_name_in_constraint", "3:2: Name resolver: 'A' not found within paths:\n"
                + "in context of '\"none\"'");
        assertNegative("variable_over_root", "4:3: A variable cannot range over the root, which has no instance");
    }
}
