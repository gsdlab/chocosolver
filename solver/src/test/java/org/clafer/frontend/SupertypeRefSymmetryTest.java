package org.clafer.frontend;

import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.Asts;
import org.clafer.ast.ToAst;
import org.clafer.ast.analysis.Analysis;
import org.clafer.ast.compiler.AstCompiler;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regressions for full symmetry breaking when references interact with
 * inheritance hierarchies (#283).
 */
public class SupertypeRefSymmetryTest {

    private static int countChoco(String source, Scope scopeOverride, ClaferOption option) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        Scope scope = scopeOverride != null
                ? scopeOverride
                : ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "sym.cfr-scope")
                        .applyTo(Scope.defaultScope(4).toScope(), ast.model());
        var solver = ClaferCompiler.compile(ast.model(), scope, option);
        int count = 0;
        while (solver.find()) {
            count++;
        }
        return count;
    }

    private static int countZ3(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        try (var z3 = new Z3Backend(input)) {
            int count = 0;
            while (z3.nextInstance() != null) {
                count++;
            }
            return count;
        }
    }

    private static void checkExactMatchWithZ3(String source, int expectedCount) throws Exception {
        int z3Count = countZ3(source);
        assertEquals("Z3 count for:\n" + source, expectedCount, z3Count);
        int chocoFull = countChoco(source, null, ClaferOption.Default);
        assertEquals("Choco-solver full symmetry count for:\n" + source, expectedCount, chocoFull);
        assertTrue("Choco-solver basic symmetry should find at least all canonical instances for:\n" + source,
                countChoco(source, null, ClaferOption.Default.basicSymmetryBreaking()) >= expectedCount);
    }

    @Test(timeout = 60000)
    public void minimalSubclaferRefToAbstractSupertypeFindsTwoCycle() throws Exception {
        String source = """
                abstract P
                B : P 2
                  r -> P
                [ all b : B | b.r.ref != b ]
                """;
        checkExactMatchWithZ3(source, 1);
    }

    @Test(timeout = 60000)
    public void unconstrainedSubclaferRefToAbstractSupertypeKeepsAllThreeInstances() throws Exception {
        String source = """
                abstract P
                B : P 2
                  r -> P
                """;
        checkExactMatchWithZ3(source, 3);
    }

    @Test(timeout = 60000)
    public void largerAbstractSupertypeCaseMatchesZ3OrbitCount() throws Exception {
        String source = """
                abstract P
                A : P 0..2
                B : P 0..2
                  r -> P ?
                """;
        assertEquals(38, countZ3(source));
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        Scope scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "sym.cfr-scope")
                .applyTo(Scope.defaultScope(4).toScope(), ast.model());
        var solver = ClaferCompiler.compile(ast.model(), scope, ClaferOption.Default);
        Set<String> orbits = new HashSet<>();
        int rawCount = 0;
        while (solver.find()) {
            rawCount++;
            orbits.add(canonicalOrbitAB(solver.instance()));
        }
        assertEquals("Choco-solver must cover all 38 isomorphism classes (no missing 2-cycles)", 38, orbits.size());
        assertTrue("Choco-solver should not drop instances", rawCount >= 38);
    }

    /** Canonical signature up to permuting A instances and permuting B instances. */
    private static String canonicalOrbitAB(InstanceModel instance) {
        List<InstanceClafer> as = Arrays.stream(instance.getTopClafers())
                .filter(c -> c.getType().getName().endsWith("A"))
                .toList();
        List<InstanceClafer> bs = Arrays.stream(instance.getTopClafers())
                .filter(c -> c.getType().getName().endsWith("B"))
                .toList();
        int[][] permsA = permutations(as.size());
        int[][] permsB = permutations(bs.size());
        String best = null;
        for (int[] pa : permsA) {
            for (int[] pb : permsB) {
                Map<InstanceClafer, String> label = new HashMap<>();
                for (int i = 0; i < as.size(); i++) {
                    label.put(as.get(i), "A" + pa[i]);
                }
                for (int i = 0; i < bs.size(); i++) {
                    label.put(bs.get(i), "B" + pb[i]);
                }
                String[] edges = new String[bs.size()];
                for (int i = 0; i < bs.size(); i++) {
                    InstanceClafer b = bs.get(i);
                    InstanceClafer[] rs = b.getChildren();
                    String target = rs.length == 0 ? "-" : label.get((InstanceClafer) rs[0].getRef());
                    edges[pb[i]] = "B" + pb[i] + "->" + target;
                }
                String sig = as.size() + ":" + bs.size() + ":" + String.join(",", edges);
                if (best == null || sig.compareTo(best) < 0) {
                    best = sig;
                }
            }
        }
        return best;
    }

    private static int[][] permutations(int n) {
        return switch (n) {
            case 0 -> new int[][]{new int[0]};
            case 1 -> new int[][]{{0}};
            case 2 -> new int[][]{{0, 1}, {1, 0}};
            default -> throw new IllegalArgumentException("Unexpected size " + n);
        };
    }

    @Test(timeout = 60000)
    public void multiLevelAbstractInheritanceTargetsGrandSupertype() throws Exception {
        String subRef = """
                abstract GP
                abstract P : GP
                B : P 2
                  r -> GP
                [ all b : B | b.r.ref != b ]
                """;
        checkExactMatchWithZ3(subRef, 1);

        String intermediateRef = """
                abstract GP
                abstract P : GP
                  r -> GP
                B : P 2
                [ all b : B | b.r.ref != b ]
                """;
        checkExactMatchWithZ3(intermediateRef, 1);

        String grandSuperRefToConcreteSub = """
                abstract GP
                  r -> B
                abstract P : GP
                B : P 2
                [ all b : B | b.r.ref != b ]
                """;
        checkExactMatchWithZ3(grandSuperRefToConcreteSub, 1);
    }

    @Test(timeout = 60000)
    public void directRefOnAbstractClaferTargetingSupertypeFindsTwoCycle() {
        AstModel model = Asts.newModel();
        AstAbstractClafer gp = model.addAbstract("GP");
        AstAbstractClafer p = model.addAbstract("P").extending(gp);
        p.refTo(gp);
        AstConcreteClafer b = model.addChild("B").extending(p).withCard(2, 2);
        b.addConstraint(Asts.notEqual(Asts.joinRef(Asts.$this()), Asts.$this()));

        var full = ClaferCompiler.compile(model, Scope.defaultScope(4), ClaferOption.Default);
        assertEquals(1, full.allInstances().length);
        var basic = ClaferCompiler.compile(model, Scope.defaultScope(4), ClaferOption.Default.basicSymmetryBreaking());
        assertTrue(basic.allInstances().length >= 1);
    }

    @Test(timeout = 60000)
    public void inheritedChildReferenceCycleFindsTwoCycle() throws Exception {
        String source = """
                abstract P
                  c
                Node : P 2
                  r -> c
                [ all n : Node | n.r.ref != n.c ]
                """;
        checkExactMatchWithZ3(source, 1);
    }

    @Test(timeout = 60000)
    public void multiCardinalitySupertypeRefKeepsSiblingOrderingWithoutDroppingCycles() throws Exception {
        // B : P 2 with r -> P 1..2 cannot export r targets into B's parent weight,
        // so the 2-cycle survives, while sibling ordering still eliminates duplicate
        // permutations of two r targets under the same B.
        String twoCycle = """
                abstract P
                B : P 2
                  r -> P 1..2
                [ all b : B | b not in b.r.ref ]
                """;
        checkExactMatchWithZ3(twoCycle, 1);

        String twoPerB = """
                abstract P
                B : P 2
                  r -> P 2
                """;
        checkExactMatchWithZ3(twoPerB, 1);

        // Sibling-breakable ref whose source also owns a child D?: child weight still
        // orders B and ties break on r.ref without losing any non-isomorphic instance.
        String withChild = """
                abstract P
                B : P 2
                  r -> P 1..2
                    D ?
                [ all b : B | b not in b.r.ref ]
                """;
        // For the unique 2-cycle (B0 -> B1, B1 -> B0), each of the two r's has D present or absent:
        // unordered pair of booleans has 3 non-isomorphic cases ({F,F}, {F,T}, {T,T}).
        checkExactMatchWithZ3(withChild, 3);
    }

    @Test(timeout = 60000)
    public void disjointSubtypesUnderCommonAbstractSupertypeKeepReferenceSymmetryBreaking() throws Exception {
        // Disjoint subtypes A and B extending P where B.r targets A must NOT create
        // a false cycle through P (even when P declares its own children).
        AstModel model = Asts.newModel();
        AstAbstractClafer component = model.addAbstract("Component");
        component.addChild("opt").withCard(Asts.Optional);
        AstConcreteClafer ecu = model.addChild("ECU").extending(component).withCard(3, 3);
        AstConcreteClafer task = model.addChild("Task").extending(component).withCard(3, 3);
        AstConcreteClafer deployedTo = task.addChild("deployedTo").refTo(ecu).withCard(Asts.Mandatory);

        Scope scope = Scope.defaultScope(6).toScope();
        Analysis analysis = Analysis.analyze(model, scope, AstCompiler.DefaultAnalyzers);
        assertTrue("Reference between disjoint subtypes of a common abstract supertype should stay breakable",
                analysis.isBreakableRef(deployedTo.getRef()));

        String withSupertype = """
                abstract Component
                ECU : Component 3
                Task : Component 3
                  deployedTo -> ECU
                """;
        String withoutSupertype = """
                ECU 3
                Task 3
                  deployedTo -> ECU
                """;
        int countWithSupertype = countChoco(withSupertype, null, ClaferOption.Default);
        int countWithoutSupertype = countChoco(withoutSupertype, null, ClaferOption.Default);
        assertEquals("Common abstract supertype must not weaken symmetry breaking between disjoint subtypes",
                countWithoutSupertype, countWithSupertype);
        assertEquals(countZ3(withSupertype), countWithSupertype);
    }
}
