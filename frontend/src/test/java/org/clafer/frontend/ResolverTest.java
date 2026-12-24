package org.clafer.frontend;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.List;
import java.util.stream.IntStream;
import static org.junit.Assert.assertEquals;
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

    @Test
    public void setUnionRetainsReferenceAndNumericAlternatives() {
        assertEquals(List.of(), errors("a -> integer\nb -> integer\n[ 1 in (a ++ b) ]\n"));
        assertEquals(List.of(), errors("a -> integer\nb -> decimal\n[ 1.0 in (a ++ b) ]\n"));
        assertEquals(List.of(), errors("a ?\nb ?\n[ a ++ b ]\n"));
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
        List<String> diagnostics = errors("a -> double\nr -> real\n[ a = r + 1.0 ]\n");
        assertEquals(1, diagnostics.size());
        assertTrue(diagnostics.getFirst(), !diagnostics.getFirst().contains("Hint:"));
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
