package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.instance.InstanceClafer;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/** Static substitution must leave ordinary arithmetic to the selected backend. */
public class StaticArithmeticSemanticsTest {

    private static final List<String> STYLES = List.of("direct", "loop", "template", "fold");
    private static final List<String> EXPRESSIONS = List.of(
            "(i * 20) / 20", "(i * 20) % 7", "(i * 20 + 20) / 20",
            "(-i * 20) / 20", "(-i * 20) % 7");
    private static final Repl.Io QUIET = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    @Test
    public void alloyUsesTheConfiguredArithmeticAfterStaticExpansion() throws Exception {
        for (int bits : new int[]{6, 8}) {
            int product = wrap(4 * 20, bits);
            int negative = wrap(-4 * 20, bits);
            int[] expected = {product / 20, product % 7, wrap(product + 20, bits) / 20,
                negative / 20, negative % 7};
            for (String style : STYLES) {
                for (int i = 0; i < EXPRESSIONS.size(); i++) {
                    String source = model(style, EXPRESSIONS.get(i), false);
                    assertEquals(source + " at bitwidth " + bits, Set.of(expected[i]), alloyValues(source, bits));
                }
            }
        }
    }

    @Test
    public void overflowCannotTurnAnAssertionCounterexampleIntoAPass() throws Exception {
        for (String style : STYLES) {
            String source = model(style, "(i * 20) / 20", true);
            for (int bits : new int[]{6, 8}) {
                var input = input(source);
                var backend = new AlloyBackend(() -> input, "arithmetic.cfr",
                        new AlloyBackend.Options(bits, true, false));
                try {
                    backend.prepare();
                    assertNotNull("The model must be satisfiable", backend.next(QUIET));
                    var witnesses = new ArrayList<Solution>();
                    int status = backend.checkStatus(QUIET, null, shown -> witnesses.add(shown.solution()));
                    assertEquals(source + " at bitwidth " + bits, bits == 6 ? 2 : 0, status);
                    assertEquals(bits == 6 ? 1 : 0, witnesses.size());
                    for (Solution witness : witnesses) {
                        assertEquals(List.of(0), values(witness.models().get(0)));
                    }
                } finally {
                    backend.quit();
                }
            }
        }
    }

    @Test
    public void substitutionDoesNotChangeAutomaticAlloyIntegerScope() throws Exception {
        String direct = "x -> integer\n[ x < 4 * 5 - 23 ]\n";
        String loop = "x -> integer\nfor i in 4..4\n  [ x < i * 5 - 23 ]\n";
        Set<Integer> expected = new TreeSet<>();
        for (int value = -32; value < -3; value++) expected.add(value);
        assertEquals(expected, alloyValues(direct, 4));
        assertEquals(expected, alloyValues(loop, 4));
    }

    @Test
    public void mathematicalIntegerBackendsKeepTheirResults() throws Exception {
        int[] expected = {4, 3, 5, -4, -3};
        for (String style : STYLES) {
            for (int i = 0; i < EXPRESSIONS.size(); i++) {
                var input = input(model(style, EXPRESSIONS.get(i), false));
                try (var z3 = new Z3Backend(input)) {
                    var instance = z3.nextInstance();
                    assertNotNull(instance);
                    assertEquals(List.of(expected[i]), values(instance.model()));
                    assertNull(z3.nextInstance());
                }
                var ast = ToAst.toAst(input.model());
                assertEquals(List.of(), ast.diagnostics());
                var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "arithmetic.cfr-scope")
                        .applyTo(Scope.defaultScope(1).intLow(-32).intHigh(31).toScope(), ast.model());
                var solver = ClaferCompiler.compile(ast.model(), scope);
                assertTrue(solver.find());
                var values = new ArrayList<Integer>();
                for (InstanceClafer root : solver.instance().getTopClafers()) collectValues(root, values);
                assertEquals(List.of(expected[i]), values);
                assertFalse(solver.find());
            }
        }
    }

    private static int wrap(int value, int bits) {
        int half = 1 << (bits - 1);
        return Math.floorMod(value + half, 1 << bits) - half;
    }

    private static String model(String style, String expression, boolean assertion) {
        String operation = assertion ? "assert [ x != " : "[ x = ";
        if (style.equals("template")) {
            return "abstract Box<N>\n  x -> integer\n" + (assertion ? "  [ x = 0 ]\n" : "")
                    + "  " + operation + expression.replace("i", "N") + " ]\nbox : Box<4>\n";
        }
        String declarations = "x -> integer\n" + (assertion ? "[ x = 0 ]\n" : "");
        return declarations + switch (style) {
            case "direct" -> operation + expression.replace("i", "4") + " ]\n";
            case "loop" -> "for i in 4..4\n  " + operation + expression + " ]\n";
            case "fold" -> operation + "(sum i in 4..4 | " + expression + ") ]\n";
            default -> throw new IllegalArgumentException(style);
        };
    }

    private static ToIr.Result input(String source) {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        return input;
    }

    private static Set<Integer> alloyValues(String source, int bits) throws Exception {
        var input = input(source);
        var backend = new AlloyBackend(() -> input, "arithmetic.cfr", new AlloyBackend.Options(bits, true, false));
        try {
            backend.prepare();
            Set<Integer> result = new TreeSet<>();
            for (var shown = backend.next(QUIET); shown != null; shown = backend.next(QUIET)) {
                var values = values(shown.solution().models().get(0));
                assertEquals(1, values.size());
                assertTrue("Duplicate value in an otherwise fixed model", result.add(values.get(0)));
                assertTrue("Enumeration must finish within the integer scope", result.size() <= 256);
            }
            return result;
        } finally {
            backend.quit();
        }
    }

    private static List<Integer> values(ClaferModel model) {
        var values = new ArrayList<Integer>();
        for (var clafer : model.traverse()) {
            if (clafer.value() instanceof ClaferModel.IntValue i) values.add(i.value());
            else if (clafer.value() instanceof ClaferModel.BigIntValue i) values.add(i.value().intValueExact());
        }
        return values;
    }

    private static void collectValues(InstanceClafer clafer, List<Integer> values) {
        if (clafer.getRef() instanceof Integer value) values.add(value);
        for (var child : clafer.getChildren()) collectValues(child, values);
    }
}
