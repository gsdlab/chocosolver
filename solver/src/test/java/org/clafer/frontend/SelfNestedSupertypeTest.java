package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstUtil;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #322: Choco-solver must not report false UNSAT when a subclafer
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

    private static int dChainDepth(InstanceClafer node) {
        int maxChild = 0;
        for (InstanceClafer child : node.getChildren()) {
            if ("D".equals(shortName(child.getType().getName()))) {
                maxChild = Math.max(maxChild, 1 + dChainDepth(child));
            }
        }
        return maxChild;
    }

    /**
     * Enumerates all Choco-solver instances and returns the sorted list of {@code D}-chain depths
     * under each top-level {@code B} (preserving duplicate instances if any were produced).
     */
    private static List<List<Integer>> chocoChainShapes(String source, Map<String, Integer> scopes,
            ClaferOption option) {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        Scope scope = buildScope(ast.model(), scopes);
        ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope, option);
        List<List<Integer>> shapes = new ArrayList<>();
        while (solver.find()) {
            InstanceModel inst = solver.instance();
            List<Integer> depths = new ArrayList<>();
            for (InstanceClafer top : inst.getTopClafers()) {
                if ("B".equals(shortName(top.getType().getName()))) {
                    depths.add(dChainDepth(top));
                }
            }
            Collections.sort(depths);
            shapes.add(depths);
        }
        return shapes;
    }

    @Test
    public void issue322SelfNestedAbstractSupertypeMatchesZ3() throws Exception {
        String constrained = """
                abstract P
                    D : P ?

                B : P *

                [ some B.D.D ]
                """;
        String quantifiedConstrained = """
                abstract P
                    D : P ?

                B : P *

                [ some b : B | some b.D.D ]
                """;
        String unconstrained = """
                abstract P
                    D : P ?

                B : P *
                """;

        // Exact issue #322 reproducer: previously false UNSAT (0 instead of 2) with B=2, D=2, P=4.
        // Verify exact structural shapes ([2] and [0, 2]), no duplicates, and that every instance
        // satisfies the existential constraint under both Default and Default.basicOptimizations().
        Map<String, Integer> b2d2 = Map.of("B", 2, "D", 2, "P", 4);
        Set<List<Integer>> expectedConstrained = Set.of(List.of(2), List.of(0, 2));
        for (String model : List.of(constrained, quantifiedConstrained)) {
            assertEquals(2, countZ3(model, b2d2));
            for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Default.basicOptimizations())) {
                List<List<Integer>> shapes = chocoChainShapes(model, b2d2, option);
                assertEquals("Duplicate or missing constrained instances for " + option + ": " + shapes,
                        expectedConstrained.size(), shapes.size());
                assertEquals(expectedConstrained, new HashSet<>(shapes));
                for (List<Integer> shape : shapes) {
                    assertTrue("Instance must satisfy some B.D.D: " + shape,
                            shape.stream().anyMatch(depth -> depth >= 2));
                }
            }
        }

        // Unconstrained B=2, D=2, P=4: previously 6 instead of 8 (missing [2] and [0, 2]).
        Set<List<Integer>> expectedUnconstrained = Set.of(
                List.of(),
                List.of(0),
                List.of(1),
                List.of(2),
                List.of(0, 0),
                List.of(0, 1),
                List.of(0, 2),
                List.of(1, 1));
        assertEquals(8, countZ3(unconstrained, b2d2));
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Default.basicOptimizations())) {
            List<List<Integer>> shapes = chocoChainShapes(unconstrained, b2d2, option);
            assertEquals("Duplicate or missing unconstrained instances for " + option + ": " + shapes,
                    expectedUnconstrained.size(), shapes.size());
            assertEquals(expectedUnconstrained, new HashSet<>(shapes));
        }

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

        // Acyclicity must still be enforced (no cycles possible with or without a top-level subtype).
        String cycleOnly = """
                abstract P
                    D : P ?

                [ some P.D ]
                """;
        Map<String, Integer> cycleScope = Map.of("D", 2, "P", 2);
        assertEquals(0, countChoco(cycleOnly, cycleScope, ClaferOption.Default));
        assertEquals(0, countZ3(cycleOnly, cycleScope));

        String floatingCycleWithB = """
                abstract P
                    D : P ?

                B : P *
                [ no B && some P.D ]
                """;
        Map<String, Integer> b2d2 = Map.of("B", 2, "D", 2, "P", 4);
        assertEquals(0, countChoco(floatingCycleWithB, b2d2, ClaferOption.Default));
        assertEquals(0, countZ3(floatingCycleWithB, b2d2));

        String singleBThreeDs = """
                abstract P
                    D : P ?

                B : P *
                [ #B = 1 && #P.D = 3 ]
                """;
        Map<String, Integer> b2d3 = Map.of("B", 2, "D", 3, "P", 5);
        assertEquals(1, countZ3(singleBThreeDs, b2d3));
        assertEquals(List.of(List.of(3)), chocoChainShapes(singleBThreeDs, b2d3, ClaferOption.Default));

        // Optional root subtype nested inside an optional container.
        String nestedOptionalRoot = """
                abstract P
                    child : P ?
                Outer ?
                    Root : P ?
                """;
        Map<String, Integer> nestedScope = Map.of("Outer", 1, "Root", 1, "child", 2, "P", 3);
        assertEquals(countZ3(nestedOptionalRoot, nestedScope),
                countChoco(nestedOptionalRoot, nestedScope, ClaferOption.Default));

        // Multi-level abstract inheritance above a concrete root subtype.
        String multiLevel = """
                abstract A
                    x : A ?
                abstract B : A
                C : B *
                """;
        Map<String, Integer> multiLevelScope = Map.of("C", 2, "x", 2, "B", 2, "A", 4);
        assertEquals(countZ3(multiLevel, multiLevelScope),
                countChoco(multiLevel, multiLevelScope, ClaferOption.Default));
    }

    private static int treeSize(InstanceClafer node) {
        int size = 1;
        for (InstanceClafer child : node.getChildren()) {
            size += treeSize(child);
        }
        return size;
    }

    @Test(timeout = 15000)
    public void issue333DetachedRecursiveForestUnsatAndEnumerationCompletionAreFast() throws Exception {
        // Model 1 from #333: no root Assembly forces all recursive Parts absent => UNSAT.
        String unsatForest = """
                abstract Part
                    left : Part ?
                    right : Part ?
                Assembly : Part *
                [ no Assembly ]
                [ some Part ]
                """;
        Map<String, Integer> n8Scope = Map.of("Assembly", 2, "left", 8, "right", 8, "Part", 18);
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Default.basicOptimizations())) {
            assertEquals("Expected UNSAT for detached recursive forest (" + option + ")",
                    0, countChoco(unsatForest, n8Scope, option));
        }

        // Model 2 from #333: exactly two valid trees (root alone, or root + one left leaf).
        String boundedTree = """
                abstract Part
                    left : Part ?
                    right : Part ?
                Assembly : Part
                [ no Assembly.left.left ]
                [ no Assembly.left.right ]
                [ no Assembly.right ]
                """;
        Map<String, Integer> n7Scope = Map.of("Assembly", 1, "left", 7, "right", 7, "Part", 16);
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Default.basicOptimizations())) {
            var input = ToIr.toIr(boundedTree);
            assertEquals(List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(List.of(), ast.diagnostics());
            Scope scope = buildScope(ast.model(), n7Scope);
            ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope, option);
            List<Integer> sizes = new ArrayList<>();
            while (solver.find()) {
                InstanceModel inst = solver.instance();
                assertEquals(1, inst.getTopClafers().length);
                InstanceClafer root = inst.getTopClafers()[0];
                int size = treeSize(root);
                if (size == 2) {
                    assertEquals(1, root.getChildren().length);
                    assertEquals("left", shortName(root.getChildren()[0].getType().getName()));
                }
                sizes.add(size);
            }
            Collections.sort(sizes);
            assertEquals("Expected exact two tree sizes [1, 2] for " + option, List.of(1, 2), sizes);
        }
    }
}
