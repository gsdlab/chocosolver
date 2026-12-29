package org.clafer.compiler;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstUtil;
import org.clafer.ast.ToAst;
import org.clafer.frontend.ToIr;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #331: basic symmetry breaking ({@link ClaferOption#Basic}
 * and {@code ClaferOption.Default.basicSymmetryBreaking()}) must not allocate
 * unconstrained {@code siblingBounds} on {@code LowGroup} clafers or leave
 * {@code LowGroup} memberships/parents uninstantiated during search.
 */
public class BasicSymmetryLowGroupTest {

    private static final List<ClaferOption> ALL_MODES = List.of(
            ClaferOption.Basic,
            ClaferOption.Default.basicSymmetryBreaking(),
            ClaferOption.Default.basicOptimizations(),
            ClaferOption.Default);

    private static String shortName(String uid) {
        int idx = uid.indexOf('_');
        return idx >= 0 ? uid.substring(idx + 1) : uid;
    }

    private static Scope buildScope(AstModel model, int defScope, Map<String, Integer> overrides) {
        var builder = Scope.defaultScope(defScope);
        for (AstClafer c : AstUtil.getClafers(model)) {
            Integer s = overrides.get(shortName(c.getName()));
            if (s != null) {
                builder.setScope(c, s);
            }
        }
        return builder.toScope();
    }

    private static AstModel compileAst(String source) {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        return ToAst.toAst(ir.model()).model();
    }

    /** Canonical isomorphism-invariant representation of an instance containment forest. */
    private static String canonicalTree(InstanceClafer c) {
        List<String> kids = new ArrayList<>();
        for (InstanceClafer child : c.getChildren()) {
            kids.add(canonicalTree(child));
        }
        Collections.sort(kids);
        String name = shortName(c.getType().getName());
        return kids.isEmpty() ? name : name + kids;
    }

    private static String canonicalForest(InstanceModel model) {
        List<String> tops = new ArrayList<>();
        for (InstanceClafer top : model.getTopClafers()) {
            tops.add(canonicalTree(top));
        }
        Collections.sort(tops);
        return tops.toString();
    }

    private static Set<String> enumerateCanonicalForests(AstModel model, Scope scope, ClaferOption option,
            java.util.function.Consumer<InstanceModel> perInstanceCheck) {
        ClaferSolver solver = ClaferCompiler.compile(model, scope, option);
        Set<String> forests = new TreeSet<>();
        int count = 0;
        while (solver.find()) {
            InstanceModel inst = solver.instance();
            if (perInstanceCheck != null) {
                perInstanceCheck.accept(inst);
            }
            forests.add(canonicalForest(inst));
            count++;
        }
        if (option.isFullSymmetryBreaking()) {
            assertEquals("Full symmetry breaking should not emit duplicate canonical trees", forests.size(), count);
        }
        return forests;
    }

    @Test(timeout = 60000)
    public void topLevelLowGroupUnconstrainedAndConstrainedMatchCanonicalSetsAcrossAllModes() {
        // Unconstrained A * with scope A = 2: canonical cardinality set must be {0, 1, 2} (not {0, 0, 2}).
        AstModel unconstrained = compileAst("A *\n");
        Scope sUnconstrained = buildScope(unconstrained, 1, Map.of("A", 2));
        Set<String> expectedUnconstrained = Set.of("[]", "[A]", "[A, A]");
        for (ClaferOption mode : ALL_MODES) {
            Set<Integer> sizes = new HashSet<>();
            Set<String> trees = enumerateCanonicalForests(unconstrained, sUnconstrained, mode,
                    inst -> sizes.add(inst.getTopClafers().length));
            assertEquals("Mode " + mode, Set.of(0, 1, 2), sizes);
            assertEquals("Mode " + mode, expectedUnconstrained, trees);
        }

        // Constrained A *; [ some A ] with scope A = 2: canonical cardinality set must be {1, 2}, zero empty instances.
        AstModel constrained = compileAst("A *\n[ some A ]\n");
        Scope sConstrained = buildScope(constrained, 1, Map.of("A", 2));
        Set<String> expectedConstrained = Set.of("[A]", "[A, A]");
        for (ClaferOption mode : ALL_MODES) {
            Set<Integer> sizes = new HashSet<>();
            Set<String> trees = enumerateCanonicalForests(constrained, sConstrained, mode, inst -> {
                assertTrue("Empty instance violates [ some A ]: " + inst, inst.getTopClafers().length >= 1);
                sizes.add(inst.getTopClafers().length);
            });
            assertEquals("Mode " + mode, Set.of(1, 2), sizes);
            assertEquals("Mode " + mode, expectedConstrained, trees);
        }
    }

    @Test(timeout = 60000)
    public void nestedLowGroupPerParentCardinalitiesAndInheritedGrandchildrenMatchDefault() {
        // P 0..2 { C 1..2 } with P=2, C=4: every live P must have 1..2 C children, exact canonical trees.
        AstModel nested = compileAst("P 0..2\n  C 1..2\n");
        Scope sNested = buildScope(nested, 1, Map.of("P", 2, "C", 4));
        Set<String> expectedNested = Set.of(
                "[]",
                "[P[C]]",
                "[P[C, C]]",
                "[P[C], P[C]]",
                "[P[C, C], P[C]]",
                "[P[C, C], P[C, C]]");
        for (ClaferOption mode : ALL_MODES) {
            Set<String> trees = enumerateCanonicalForests(nested, sNested, mode, inst -> {
                assertTrue(inst.getTopClafers().length <= 2);
                for (InstanceClafer p : inst.getTopClafers()) {
                    int n = p.getChildren().length;
                    assertTrue("Per-parent C cardinality violated in " + inst, n >= 1 && n <= 2);
                }
            });
            assertEquals("Mode " + mode, expectedNested, trees);
        }

        // Inherited LowGroup children + optional grandchildren under optional abstract parents.
        AstModel inherited = compileAst("""
                abstract Base
                  C 1..2
                    Grand ?
                P1 : Base ?
                P2 : Base 0..1
                """);
        Scope sInherited = buildScope(inherited, 1, Map.of("Base", 2, "P1", 1, "P2", 1, "C", 4, "Grand", 4));
        Set<String> expectedInherited = enumerateCanonicalForests(inherited, sInherited, ClaferOption.Default, null);
        assertFalse(expectedInherited.isEmpty());
        for (ClaferOption mode : ALL_MODES) {
            Set<String> trees = enumerateCanonicalForests(inherited, sInherited, mode, inst -> {
                for (InstanceClafer p : inst.getTopClafers()) {
                    int cCount = p.getChildren().length;
                    assertTrue("Per-parent C 1..2 violated in " + inst, cCount >= 1 && cCount <= 2);
                    for (InstanceClafer c : p.getChildren()) {
                        assertTrue("Grand ? violated in " + inst, c.getChildren().length <= 1);
                    }
                }
            });
            assertEquals("Mode " + mode, expectedInherited, trees);
        }
    }

    @Test(timeout = 60000)
    public void recursiveLowGroupMatchesExactCanonicalWitnessSetAcrossAllModes() {
        // Recursive #331/#322 reproducer: abstract P { D : P ? }; B : P *; [ some B.D.D ] with B=2, D=2, P=4.
        AstModel recursive = compileAst("abstract P\n  D : P ?\nB : P *\n[ some B.D.D ]\n");
        Scope sRecursive = buildScope(recursive, 1, Map.of("B", 2, "D", 2, "P", 4));
        Set<String> expected = Set.of("[B[D[D]]]", "[B, B[D[D]]]");
        for (ClaferOption mode : ALL_MODES) {
            Set<String> trees = enumerateCanonicalForests(recursive, sRecursive, mode, null);
            assertEquals("Mode " + mode, expected, trees);
        }
    }
}
