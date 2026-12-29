package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.frontend.Scopes;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #349: Alloy must enforce rooted, acyclic containment on
 * recursive containment topologies (forbidding disconnected self-loops and longer
 * cycles) while preserving completeness of valid finite recursive trees and
 * references, in both static and temporal models.
 */
public class AlloyRecursiveContainmentTest {

    private record ChainSignature(int length, List<Integer> targetDepths) {
        ChainSignature {
            targetDepths = List.copyOf(targetDepths);
        }
    }

    private static ToIr.Result withScopeOverrides(ToIr.Result ir, Map<String, Integer> overrides) {
        if (overrides.isEmpty()) {
            return ir;
        }
        Scopes base = ir.scopes().orElseThrow();
        Map<String, Long> clafers = new HashMap<>(base.clafers());
        for (var e : base.clafers().entrySet()) {
            Integer v = overrides.get(shortName(e.getKey()));
            if (v != null) {
                clafers.put(e.getKey(), v.longValue());
            }
        }
        for (var e : overrides.entrySet()) {
            clafers.putIfAbsent(e.getKey(), e.getValue().longValue());
        }
        Scopes updated = new Scopes(clafers, base.intLow(), base.intHigh(),
                base.stringLength(), base.decimalDigits());
        return new ToIr.Result(ir.model(), ir.diagnostics(), ir.errors(),
                java.util.Optional.of(updated), ir.files(), ir.names(), ir.warnings());
    }

    private static List<Solution> enumerate(String source, Map<String, Integer> scopeOverrides,
            Integer globalScope, Integer traceLength) throws Exception {
        var ir = withScopeOverrides(ToIr.toIr(source), scopeOverrides);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
        var opts = new AlloyBackend.Options(4, false, false, traceLength);
        var backend = new AlloyBackend(() -> ir, "rec.cfr", opts);
        List<Solution> solutions = new ArrayList<>();
        try {
            if (globalScope != null) {
                backend.setInitialGlobalScope(globalScope);
            }
            backend.prepare();
            while (true) {
                var shown = backend.next(io);
                if (shown == null) break;
                solutions.add(shown.solution());
            }
            return solutions;
        } finally {
            backend.quit();
        }
    }

    private static int checkAssertions(String source, Integer globalScope, Integer traceLength) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
        var opts = new AlloyBackend.Options(4, false, false, traceLength);
        var backend = new AlloyBackend(() -> ir, "rec.cfr", opts);
        try {
            if (globalScope != null) {
                backend.setInitialGlobalScope(globalScope);
            }
            backend.prepare();
            return backend.checkStatus(io, null, shown -> {
            });
        } finally {
            backend.quit();
        }
    }

    private static String shortName(String uid) {
        int idx = uid.indexOf('_');
        return idx >= 0 ? uid.substring(idx + 1) : uid;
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

    private static ChainSignature chainSignature(ClaferModel model) {
        List<ClaferModel.Clafer> tops = model.topLevel();
        if (tops.isEmpty()) {
            return new ChainSignature(0, List.of());
        }
        assertEquals(1, tops.size());
        ClaferModel.Clafer cur = tops.getFirst();
        assertEquals("B", shortName(cur.uid()));
        Map<ClaferModel.Id, Integer> depthById = new HashMap<>();
        List<ClaferModel.Clafer> dNodes = new ArrayList<>();
        int depth = 0;
        while (cur != null) {
            assertNull(depthById.put(cur.id(), depth));
            ClaferModel.Clafer nextD = null;
            for (ClaferModel.Clafer child : cur.children()) {
                String name = shortName(child.uid());
                if (name.equals("D")) {
                    assertNull(nextD);
                    nextD = child;
                } else if (!name.equals("r")) {
                    throw new AssertionError("Unexpected child: " + name);
                }
            }
            if (depth > 0) dNodes.add(cur);
            cur = nextD;
            depth++;
        }
        List<Integer> targets = new ArrayList<>(dNodes.size());
        for (ClaferModel.Clafer dNode : dNodes) {
            ClaferModel.Clafer rChild = dNode.children().stream()
                    .filter(c -> shortName(c.uid()).equals("r"))
                    .findFirst().orElse(null);
            if (rChild == null) {
                targets.add(-1);
            } else {
                ClaferModel.Id targetId = ((ClaferModel.AliasValue) rChild.value()).alias();
                Integer targetDepth = depthById.get(targetId);
                assertNotNull("Reference target missing from rooted tree: " + targetId, targetDepth);
                targets.add(targetDepth);
            }
        }
        return new ChainSignature(depth, targets);
    }

    @Test(timeout = 60000)
    public void issue349HardContradictionAndValidAssertionRejectDisconnectedCycles() throws Exception {
        // Exact #349 hard contradiction: with no B, no rooted P can exist.
        String hardContradiction = """
                //# OPTIONS --ss=none
                abstract P
                  D : P ?
                B : P ?
                [ no B ]
                [ some P ]
                """;
        assertEquals(List.of(), enumerate(hardContradiction, Map.of(), 3, null));

        // Exact #349 assertion: with no B, no P holds with zero counterexamples.
        String validAssertion = """
                //# OPTIONS --ss=none
                abstract P
                  D : P ?
                B : P ?
                [ no B ]
                assert [ no P ]
                """;
        assertEquals(0, checkAssertions(validAssertion, 3, null));

        // Disconnected 2-cycle / 3-cycle with #D >= 2 and no self-loops (all d : P.D | d not in d.D).
        // First confirm non-vacuity: without [ no B ], scope 3 genuinely admits rooted chains with #P.D >= 2.
        String longerCycleBase = """
                //# OPTIONS --ss=none
                abstract P
                  D : P ?
                B : P ?
                [ #P.D >= 2 ]
                [ all d : P.D | d not in d.D ]
                """;
        assertFalse("Scope 3 must admit valid rooted chains with #P.D >= 2",
                enumerate(longerCycleBase, Map.of(), 3, null).isEmpty());
        String longerCycle = longerCycleBase + "[ no B ]\n";
        assertEquals(List.of(), enumerate(longerCycle, Map.of(), 3, null));

        // Multi-hop inheritance recursion: A contains x : C, B extends A, C extends B.
        String multiHopInheritance = """
                //# OPTIONS --ss=none
                abstract A
                  x : C ?
                abstract B : A
                abstract C : B
                Root : C ?
                [ no Root ]
                [ some A ]
                """;
        assertEquals(List.of(), enumerate(multiHopInheritance, Map.of(), 3, null));

        // Nested abstract recursion: abstract N inside P contains D : P; concrete M extends N.
        String nestedAbstract = """
                //# OPTIONS --ss=none
                abstract P
                  abstract N
                    D : P ?
                  M : N ?
                B : P ?
                [ no B ]
                [ some P ]
                """;
        assertEquals(List.of(), enumerate(nestedAbstract, Map.of(), 3, null));

        // Mutual / multi-level recursion: P contains M, M contains D : P.
        String mutualCycle = """
                //# OPTIONS --ss=none
                abstract P
                  M ?
                    D : P ?
                B : P ?
                [ no B ]
                [ some P ]
                """;
        assertEquals(List.of(), enumerate(mutualCycle, Map.of(), 3, null));

        // Two mutually recursive abstract clafers P and Q.
        String mutualAbstract = """
                //# OPTIONS --ss=none
                abstract P
                  D : Q ?
                abstract Q
                  E : P ?
                B : P ?
                [ no B ]
                [ some P || some Q ]
                """;
        assertEquals(List.of(), enumerate(mutualAbstract, Map.of(), 3, null));
    }

    @Test(timeout = 60000)
    public void issue347And349RecursiveTreeWithReferencesMatchesExact146Witnesses() throws Exception {
        // Exact #347/#349 reference model: must neither crash on disconnected D$1 targets
        // nor drop any of the 146 valid finite rooted trees (including self-refs and ref cycles).
        String withRefs = """
                //# OPTIONS --ss=none
                abstract P
                  D : P ?
                    r -> P ?
                B : P ?
                """;
        Map<String, Integer> bounds = Map.of("P", 4, "D", 3, "B", 1, "r", 3);
        List<Solution> solutions = enumerate(withRefs, bounds, null, null);
        // Every enumerated witness must decode cleanly into a valid rooted chain without
        // missing reference targets, and the canonical witness set must match all 146 trees
        // (note: AlloySymmetryBridge skips cyclic containment sigs, so Kodkod may emit
        // isomorphic labelings of D$0..D$2).
        Set<ChainSignature> actual = new HashSet<>();
        for (Solution sol : solutions) {
            actual.add(chainSignature(sol.models().getFirst()));
        }
        Set<ChainSignature> expected = expectedSignatures(4);
        assertEquals(146, expected.size());
        assertEquals(expected, actual);
        assertTrue(actual.contains(new ChainSignature(2, List.of(1))));
        assertTrue(actual.contains(new ChainSignature(3, List.of(2, 1))));
    }

    @Test(timeout = 60000)
    public void temporalRecursiveContainmentAlsoForbidsDisconnectedCycles() throws Exception {
        String temporalContradiction = """
                //# OPTIONS --ss=none
                abstract P
                  D : P ?
                B : P ?
                [ G (no B) ]
                [ F (some P) ]
                """;
        assertEquals(List.of(), enumerate(temporalContradiction, Map.of(), 3, 2));

        String temporalValidBase = """
                //# OPTIONS --ss=none
                abstract P
                  D : P ?
                B : P ?
                [ initially (some B.D) ]
                [ X (G (no B)) ]
                """;
        assertFalse("Temporal model must have at least one valid trace",
                enumerate(temporalValidBase, Map.of(), 3, 2).isEmpty());
        String temporalValid = temporalValidBase + "assert [ G (no B => no P) ]\n";
        assertEquals(0, checkAssertions(temporalValid, 3, 2));
    }
}
