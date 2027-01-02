package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.ArrayList;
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
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

/**
 * Completeness oracle for #347: recursive reference to {@code P} under a subclafer of {@code P}
 * nested in {@code P} compiles with scope analysis enabled and preserves all distinct valid
 * structural witnesses (including self-references and reference cycles) on both Choco-solver and Z3.
 */
public class ScopeAnalysisCycleOracleTest {

    private static final String ISSUE_347_MODEL = """
            abstract P
              D : P ?
                r -> P ?
            B : P ?
            """;

    /**
     * Canonical structural signature for a chain of {@code length} instances of {@code P}:
     * depth 0 is {@code B}, depth {@code k} ({@code 1 <= k < length}) is {@code D_k}, and
     * {@code targetDepths.get(k - 1)} is the depth in {@code 0..length-1} referenced by
     * {@code D_k.r}, or {@code -1} when {@code D_k.r} is absent.
     */
    private record ChainSignature(int length, List<Integer> targetDepths) {
        ChainSignature {
            targetDepths = List.copyOf(targetDepths);
        }
    }

    private static String shortName(String uid) {
        int idx = uid.indexOf('_');
        return idx >= 0 ? uid.substring(idx + 1) : uid;
    }

    private static long scopeOf(Map<String, Long> scopes, String name) {
        return scopes.entrySet().stream()
                .filter(e -> e.getKey().equals(name) || e.getKey().endsWith("_" + name))
                .map(Map.Entry::getValue)
                .findFirst()
                .orElse(1L);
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

    private static Set<ChainSignature> expectedSignatures(int maxLength) {
        Set<ChainSignature> expected = new HashSet<>();
        expected.add(new ChainSignature(0, List.of()));
        for (int m = 1; m <= maxLength; m++) {
            addTargetTuples(m, new ArrayList<>(), expected);
        }
        return expected;
    }

    private static void addTargetTuples(int m, List<Integer> current, Set<ChainSignature> out) {
        if (current.size() == m - 1) {
            out.add(new ChainSignature(m, current));
            return;
        }
        for (int target = -1; target < m; target++) {
            current.add(target);
            addTargetTuples(m, current, out);
            current.remove(current.size() - 1);
        }
    }

    private static String chocoNodeKey(InstanceClafer c) {
        return shortName(c.getType().getName()) + "#" + c.getId();
    }

    private static ChainSignature chocoSignature(InstanceModel instance) {
        InstanceClafer[] tops = instance.getTopClafers();
        if (tops.length == 0) {
            return new ChainSignature(0, List.of());
        }
        assertEquals("Expected single top-level B", 1, tops.length);
        InstanceClafer cur = tops[0];
        assertEquals("B", shortName(cur.getType().getName()));

        Map<String, Integer> depthByKey = new HashMap<>();
        List<InstanceClafer> dNodes = new ArrayList<>();
        int depth = 0;
        while (cur != null) {
            assertNull("Duplicate node identity in chain", depthByKey.put(chocoNodeKey(cur), depth));
            InstanceClafer nextD = null;
            InstanceClafer refChild = null;
            for (InstanceClafer child : cur.getChildren()) {
                String name = shortName(child.getType().getName());
                if (name.equals("D")) {
                    assertNull("Expected at most one D child at depth " + depth, nextD);
                    nextD = child;
                } else if (name.equals("r")) {
                    assertTrue("B must not have child r", depth > 0);
                    assertNull("Expected at most one r child at depth " + depth, refChild);
                    refChild = child;
                } else {
                    throw new AssertionError("Unexpected child clafer: " + name);
                }
            }
            if (depth > 0) {
                dNodes.add(cur);
            }
            cur = nextD;
            depth++;
        }

        int m = depth;
        List<Integer> targets = new ArrayList<>(dNodes.size());
        for (InstanceClafer dNode : dNodes) {
            InstanceClafer rChild = null;
            for (InstanceClafer child : dNode.getChildren()) {
                if (shortName(child.getType().getName()).equals("r")) {
                    rChild = child;
                }
            }
            if (rChild == null) {
                targets.add(-1);
            } else {
                assertTrue("Expected reference target on r", rChild.hasRef());
                InstanceClafer target = (InstanceClafer) rChild.getRef();
                Integer targetDepth = depthByKey.get(chocoNodeKey(target));
                assertNotNull("Reference target not in chain: " + chocoNodeKey(target), targetDepth);
                assertTrue(targetDepth >= 0 && targetDepth < m);
                targets.add(targetDepth);
            }
        }
        return new ChainSignature(m, targets);
    }

    private static ChainSignature z3Signature(ClaferModel model) {
        List<ClaferModel.Clafer> tops = model.topLevel();
        if (tops.isEmpty()) {
            return new ChainSignature(0, List.of());
        }
        assertEquals("Expected single top-level B", 1, tops.size());
        ClaferModel.Clafer cur = tops.getFirst();
        assertEquals("B", shortName(cur.uid()));

        Map<ClaferModel.Id, Integer> depthById = new HashMap<>();
        List<ClaferModel.Clafer> dNodes = new ArrayList<>();
        int depth = 0;
        while (cur != null) {
            assertNull("Duplicate node identity in chain", depthById.put(cur.id(), depth));
            ClaferModel.Clafer nextD = null;
            ClaferModel.Clafer refChild = null;
            for (ClaferModel.Clafer child : cur.children()) {
                String name = shortName(child.uid());
                if (name.equals("D")) {
                    assertNull("Expected at most one D child at depth " + depth, nextD);
                    nextD = child;
                } else if (name.equals("r")) {
                    assertTrue("B must not have child r", depth > 0);
                    assertNull("Expected at most one r child at depth " + depth, refChild);
                    refChild = child;
                } else {
                    throw new AssertionError("Unexpected child clafer: " + name);
                }
            }
            if (depth > 0) {
                dNodes.add(cur);
            }
            cur = nextD;
            depth++;
        }

        int m = depth;
        List<Integer> targets = new ArrayList<>(dNodes.size());
        for (ClaferModel.Clafer dNode : dNodes) {
            ClaferModel.Clafer rChild = null;
            for (ClaferModel.Clafer child : dNode.children()) {
                if (shortName(child.uid()).equals("r")) {
                    rChild = child;
                }
            }
            if (rChild == null) {
                targets.add(-1);
            } else {
                assertTrue("Expected alias reference target on r", rChild.value() instanceof ClaferModel.AliasValue);
                ClaferModel.Id targetId = ((ClaferModel.AliasValue) rChild.value()).alias();
                Integer targetDepth = depthById.get(targetId);
                assertNotNull("Reference target not in chain: " + targetId, targetDepth);
                assertTrue(targetDepth >= 0 && targetDepth < m);
                targets.add(targetDepth);
            }
        }
        return new ChainSignature(m, targets);
    }

    private static Set<ChainSignature> solveChoco(ToIr.Result input, Map<String, Integer> bounds) {
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        ClaferSolver choco = ClaferCompiler.compile(ast.model(), buildScope(ast.model(), bounds), ClaferOption.Default);
        Set<ChainSignature> signatures = new HashSet<>();
        while (choco.find()) {
            ChainSignature sig = chocoSignature(choco.instance());
            assertTrue("Duplicate Choco-solver witness: " + sig, signatures.add(sig));
        }
        return signatures;
    }

    private static Set<ChainSignature> solveZ3(ToIr.Result input, Map<String, Integer> bounds) throws Exception {
        Map<String, Long> z3Scopes = new HashMap<>();
        collectZ3Scopes(input.model().elements(), bounds, z3Scopes);
        var options = new Z3Options(z3Scopes, BigInteger.valueOf(-16), BigInteger.valueOf(15),
                0, 0, 10000, false, false, 256, 1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        Set<ChainSignature> signatures = new HashSet<>();
        try (var z3 = new Z3Backend(input, options)) {
            while (true) {
                var shown = z3.next(quiet);
                if (shown == null) {
                    break;
                }
                assertEquals(1, shown.solution().models().size());
                ChainSignature sig = z3Signature(shown.solution().models().getFirst());
                assertTrue("Duplicate Z3 witness: " + sig, signatures.add(sig));
            }
        }
        return signatures;
    }

    @Test(timeout = 60000)
    public void issue347RecursiveReferenceMatches146InstanceOracleOnChocoAndZ3() throws Exception {
        var input = ToIr.toIr(ISSUE_347_MODEL);
        assertEquals(List.of(), input.messages());

        // Exact oracle: chains of m = 0..4 instances of P; each of the m-1 D nodes has an optional
        // reference to any of the m P nodes (m + 1 choices), giving 1 + 1 + 3 + 16 + 125 = 146.
        Map<String, Integer> bounds = Map.of("P", 4, "D", 3, "B", 1, "r", 3);
        Set<ChainSignature> expected146 = expectedSignatures(4);
        assertEquals(146, expected146.size());

        Set<ChainSignature> choco146 = solveChoco(input, bounds);
        Set<ChainSignature> z3146 = solveZ3(input, bounds);
        assertEquals(expected146, choco146);
        assertEquals(expected146, z3146);

        // Explicitly confirm self-reference (D_1.r -> D_1) and mutual 2-cycle (D_1.r -> D_2, D_2.r -> D_1).
        assertTrue(choco146.contains(new ChainSignature(2, List.of(1))));
        assertTrue(choco146.contains(new ChainSignature(3, List.of(2, 1))));
    }

    @Test(timeout = 60000)
    public void issue347ComputedScopeAnalysisScopesMatch5InstanceOracleOnChocoAndZ3() throws Exception {
        var input = ToIr.toIr(ISSUE_347_MODEL);
        assertEquals(List.of(), input.messages());
        Map<String, Long> computed = input.scopes().orElseThrow().clafers();

        Map<String, Integer> analyzedBounds = Map.of(
                "P", Math.toIntExact(scopeOf(computed, "P")),
                "D", Math.toIntExact(scopeOf(computed, "D")),
                "B", Math.toIntExact(scopeOf(computed, "B")),
                "r", Math.toIntExact(scopeOf(computed, "r")));
        assertEquals(Map.of("P", 2, "D", 1, "B", 1, "r", 1), analyzedBounds);

        // With P=2, D=1, B=1, r=1, chains have m = 0..2: 1 + 1 + 3 = 5 distinct valid instances.
        Set<ChainSignature> expected5 = expectedSignatures(2);
        assertEquals(5, expected5.size());

        assertEquals(expected5, solveChoco(input, analyzedBounds));
        assertEquals(expected5, solveZ3(input, analyzedBounds));
    }
}
