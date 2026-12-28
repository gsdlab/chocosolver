package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstUtil;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.ig.Repl;
import org.clafer.scope.Scope;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #322: Choco must not report false UNSAT when a subclafer
 * extends the abstract clafer it is nested in (or in mutually recursive hierarchies).
 */
public class SelfNestedSupertypeTest {

    private static String shortName(String uid) {
        int idx = uid.indexOf('_');
        return idx >= 0 ? uid.substring(idx + 1) : uid;
    }

    private static Scope buildScope(AstModel ast, Map<String, Integer> overrides) {
        var builder = Scope.defaultScope(1);
        for (AstClafer clafer : AstUtil.getClafers(ast)) {
            Integer scope = overrides.get(shortName(clafer.getName()));
            if (scope != null) {
                builder.setScope(clafer, scope);
            }
        }
        return builder.toScope();
    }

    private static void collectZ3Scopes(List<Ir.Element> elements, Map<String, Integer> overrides,
            Map<String, Long> out) {
        for (Ir.Element element : elements) {
            if (element instanceof Ir.ClaferDecl decl) {
                String uid = decl.name().text();
                Integer scope = overrides.get(shortName(uid));
                if (scope != null) {
                    out.put(uid, scope.longValue());
                }
                collectZ3Scopes(decl.elements(), overrides, out);
            }
        }
    }

    private static int countChoco(String source, Map<String, Integer> scopes, ClaferOption option) {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        Scope scope = buildScope(ast.model(), scopes);
        ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope, option);
        int count = 0;
        while (solver.find()) {
            count++;
        }
        return count;
    }

    private static int countZ3(String source, Map<String, Integer> scopes) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        Map<String, Long> z3Scopes = new HashMap<>();
        collectZ3Scopes(input.model().elements(), scopes, z3Scopes);
        var options = new Z3Options(
                z3Scopes,
                BigInteger.valueOf(-16),
                BigInteger.valueOf(15),
                0,
                0,
                10000,
                false,
                false,
                256,
                1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, options)) {
            int count = 0;
            while (z3.next(quiet) != null) {
                count++;
            }
            return count;
        }
    }

    @Test
    public void issue322SelfNestedAbstractSupertypeMatchesZ3() throws Exception {
        String constrained = """
                abstract P
                    D : P ?

                B : P *

                [ some B.D.D ]
                """;
        String unconstrained = """
                abstract P
                    D : P ?

                B : P *
                """;

        // Exact issue #322 reproducer: previously false UNSAT (0 instead of 2) with B=2, D=2, P=4.
        Map<String, Integer> b2d2 = Map.of("B", 2, "D", 2, "P", 4);
        assertEquals(2, countChoco(constrained, b2d2, ClaferOption.Default));
        assertEquals(2, countZ3(constrained, b2d2));
        assertTrue(countChoco(constrained, b2d2, ClaferOption.Basic) >= 2);

        // Unconstrained B=2, D=2, P=4: previously 6 instead of 8 (missing the 2 deep chains).
        assertEquals(8, countChoco(unconstrained, b2d2, ClaferOption.Default));
        assertEquals(8, countZ3(unconstrained, b2d2));

        // Larger recursive scopes (D=3, P=5).
        Map<String, Integer> b2d3 = Map.of("B", 2, "D", 3, "P", 5);
        assertEquals(countZ3(constrained, b2d3), countChoco(constrained, b2d3, ClaferOption.Default));
        assertEquals(countZ3(unconstrained, b2d3), countChoco(unconstrained, b2d3, ClaferOption.Default));
    }

    @Test
    public void recursiveSubtypesWithMixedOffsetsBranchingAndMutualRecursionMatchZ3() throws Exception {
        // Multi-child recursive trees (D : P *).
        String branching = """
                abstract P
                    D : P *

                B : P *
                """;
        Map<String, Integer> starScope = Map.of("B", 2, "D", 3, "P", 5);
        assertEquals(countZ3(branching, starScope), countChoco(branching, starScope, ClaferOption.Default));

        // Mixed abstract offsets: A (exact card 1) precedes D while B (*) follows D.
        String mixedOffsets = """
                abstract P
                    D : P ?

                A : P 1
                B : P *

                [ some A.D.D ]
                [ some B.D.D ]
                """;
        Map<String, Integer> mixedScope = Map.of("A", 1, "B", 2, "D", 4, "P", 7);
        int mixedZ3 = countZ3(mixedOffsets, mixedScope);
        assertEquals(2, mixedZ3);
        assertEquals(mixedZ3, countChoco(mixedOffsets, mixedScope, ClaferOption.Default));

        String mixedUnconstrained = """
                abstract P
                    D : P ?

                A : P 1
                B : P *
                """;
        Map<String, Integer> mixedAllScope = Map.of("A", 1, "B", 2, "D", 3, "P", 6);
        assertEquals(countZ3(mixedUnconstrained, mixedAllScope),
                countChoco(mixedUnconstrained, mixedAllScope, ClaferOption.Default));

        // Mutual recursion across two abstract clafers.
        String mutual = """
                abstract P
                    D : Q ?

                abstract Q
                    E : P ?

                B : P *
                """;
        Map<String, Integer> mutualScope = Map.of("B", 2, "D", 2, "E", 2, "P", 4, "Q", 2);
        assertEquals(countZ3(mutual, mutualScope), countChoco(mutual, mutualScope, ClaferOption.Default));

        String mutualDeep = """
                abstract P
                    D : Q ?

                abstract Q
                    E : P ?

                B : P *
                [ some B.D.E.D ]
                """;
        int mutualDeepZ3 = countZ3(mutualDeep, mutualScope);
        assertTrue(mutualDeepZ3 > 0);
        assertEquals(mutualDeepZ3, countChoco(mutualDeep, mutualScope, ClaferOption.Default));

        // Recursive containment through an intermediate wrapper clafer.
        String wrapped = """
                abstract P
                    Wrap
                        D : P ?

                B : P *
                [ some B.Wrap.D.Wrap.D ]
                """;
        Map<String, Integer> wrappedScope = Map.of("B", 2, "D", 2, "P", 4, "Wrap", 4);
        assertEquals(2, countChoco(wrapped, wrappedScope, ClaferOption.Default));
        assertEquals(2, countZ3(wrapped, wrappedScope));

        // Acyclicity must still be enforced (no cycles possible when no top-level concrete subtype exists).
        String cycleOnly = """
                abstract P
                    D : P ?

                [ some P.D ]
                """;
        Map<String, Integer> cycleScope = Map.of("D", 2, "P", 2);
        assertEquals(0, countChoco(cycleOnly, cycleScope, ClaferOption.Default));
        assertEquals(0, countZ3(cycleOnly, cycleScope));
    }
}
