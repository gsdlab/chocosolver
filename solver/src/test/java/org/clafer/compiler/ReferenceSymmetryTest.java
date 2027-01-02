package org.clafer.compiler;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstLocal;
import org.clafer.ast.AstModel;
import org.clafer.ast.Card;
import org.clafer.ast.ToAst;
import org.clafer.ast.analysis.Analysis;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.InstanceIsomorphism;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.clafer.ast.Asts.*;
import static org.junit.Assert.*;

/** Regressions for Choco-solver reference-target symmetry breaking (#379). */
public class ReferenceSymmetryTest {

    private static final List<ClaferOption> MODES = List.of(
            ClaferOption.Default,
            ClaferOption.Default.basicOptimizations(),
            ClaferOption.Basic,
            ClaferOption.Default.basicSymmetryBreaking());

    @Test(timeout = 60000)
    public void singleObjectReferringToInterchangeableTargetsHasFourInstances() {
        AstModel model = newModel();
        AstConcreteClafer fn = model.addChild("Fn").withCard(1, 2);
        AstConcreteClafer t = model.addChild("T").withCard(Mandatory);
        AstConcreteClafer w = t.addChild("w").refToUnique(fn).withCard(Optional);
        Scope scope = Scope.defaultScope(2).setScope(fn, 2).setScope(t, 1).setScope(w, 1).toScope();

        int distinct = checkModesAgreeAndFullIsUnique(model, scope, false);
        assertEquals(4, distinct);

        // Single-source target ordering is handled directly in the CSP without post-hoc filtering.
        ClaferSolver solver = ClaferCompiler.compile(model, scope);
        assertFalse(solver.getSolutionMap().getAstSolution().getAnalysis().hasResidualReferenceSymmetry());
        int count = 0;
        while (solver.find()) count++;
        assertEquals(4, count);
        assertEquals(4, solver.getInternalSolver().getSolutionCount());
    }

    @Test(timeout = 60000)
    public void issue379ClaferSourceMatchesZ3AndPrunesSymmetricTargetsInCsp() throws Exception {
        for (int maxFn : new int[]{2, 5}) {
            String source = "Fn 1.." + maxFn + "\nT\n  w -> Fn ?\n";
            var ir = ToIr.toIr(source);
            assertEquals(List.of(), ir.messages());
            var ast = ToAst.toAst(ir.model());
            assertEquals(List.of(), ast.diagnostics());
            Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "issue379.cfr-scope")
                    .applyTo(Scope.builder().toScope(), ast.model());

            ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope);
            Analysis analysis = solver.getSolutionMap().getAstSolution().getAnalysis();
            assertFalse(analysis.hasResidualReferenceSymmetry());
            int chocoCount = 0;
            while (solver.find()) chocoCount++;
            int expected = 2 * maxFn;
            assertEquals(expected, chocoCount);
            assertEquals(expected, solver.getInternalSolver().getSolutionCount());

            int z3Count = 0;
            try (var z3 = new Z3Backend(ir)) {
                while (z3.nextInstance() != null) z3Count++;
            }
            assertEquals(z3Count, chocoCount);
        }
    }

    @Test(timeout = 60000)
    public void exactCardinalityTargetChildOrdersItsParents() {
        // A 2 { B 1..2 { C } }; w -> C ?
        AstModel model = newModel();
        AstConcreteClafer a = model.addChild("A").withCard(2, 2);
        AstConcreteClafer b = a.addChild("B").withCard(1, 2);
        AstConcreteClafer c = b.addChild("C").withCard(Mandatory);
        model.addChild("w").refToUnique(c).withCard(Optional);
        Scope scope = Scope.defaultScope(4).setScope(a, 2).setScope(b, 3).setScope(c, 3).toScope();

        // Sizes of (B in A0, B in A1):
        //   (1,1): no w, or w -> A0.B0.C -> 2
        //   (2,1): no w, w -> A0.B0.C, or w -> A1.B2.C -> 3
        assertEquals(5, checkModesAgreeAndFullIsUnique(model, scope, false));
    }

    @Test(timeout = 60000)
    public void parentGroupExactCardTwoUnderAbstractUsesParentMembership() {
        // abstract P { B 2 }; C1 : P 0..2; C2 : P 0..2; w -> B ?
        AstModel model = newModel();
        AstAbstractClafer p = model.addAbstract("P");
        AstConcreteClafer b = p.addChild("B").withCard(2, 2);
        model.addChild("C1").extending(p).withCard(0, 2);
        model.addChild("C2").extending(p).withCard(0, 2);
        model.addChild("w").refToUnique(b).withCard(Optional);
        Scope scope = Scope.defaultScope(8).setScope(p, 4).setScope(b, 8).toScope();

        assertEquals(21, checkModesAgreeAndFullIsUnique(model, scope, false));
    }

    @Test(timeout = 60000)
    public void inheritedBreakableChildUnderExactCardinalityChildOrdersParents() {
        // abstract P { X ? }; A 2 { B : P }
        AstModel model = newModel();
        AstAbstractClafer p = model.addAbstract("P");
        p.addChild("X").withCard(Optional);
        AstConcreteClafer a = model.addChild("A").withCard(2, 2);
        a.addChild("B").extending(p).withCard(Mandatory);
        Scope scope = Scope.defaultScope(2).toScope();

        // 0, 1, or 2 X's across the two interchangeable A's.
        assertEquals(3, checkModesAgreeAndFullIsUnique(model, scope, false));
    }

    @Test(timeout = 60000)
    public void multipleIndependentSingleSourceRefsAndRecursiveTargets() {
        // Three independent single-source references targeting interchangeable Fn 1..3
        AstModel three = newModel();
        AstConcreteClafer fn = three.addChild("Fn").withCard(1, 3);
        three.addChild("w1").refToUnique(fn).withCard(Optional);
        three.addChild("w2").refToUnique(fn).withCard(Optional);
        three.addChild("w3").refToUnique(fn).withCard(Optional);
        assertEquals(37, checkModesAgreeAndFullIsUnique(three, Scope.defaultScope(3).toScope(), false));

        // Recursive containment with a single-source reference
        AstModel rec = newModel();
        AstAbstractClafer node = rec.addAbstract("Node");
        AstConcreteClafer child = node.addChild("child").extending(node).withCard(Optional);
        AstConcreteClafer root = rec.addChild("Root").extending(node).withCard(1, 2);
        AstConcreteClafer w = rec.addChild("w").refToUnique(node).withCard(Optional);
        Scope recScope = Scope.defaultScope(2)
                .setScope(node, 4).setScope(root, 2).setScope(child, 2).setScope(w, 1).toScope();
        assertEquals(23, checkModesAgreeAndFullIsUnique(rec, recScope, false));

        // Abstract target with mixed scope concrete subtypes (scope 1 and scope 2)
        AstModel abs = newModel();
        AstAbstractClafer a = abs.addAbstract("A");
        a.addChild("x").withCard(Optional);
        abs.addChild("T1").extending(a).withCard(Mandatory);
        abs.addChild("T2").extending(a).withCard(1, 2);
        abs.addChild("w").refToUnique(a).withCard(Optional);
        assertEquals(32, checkModesAgreeAndFullIsUnique(abs, Scope.defaultScope(3).setScope(a, 3).toScope(), false));
    }

    @Test(timeout = 60000)
    public void nonCyclicMultiSourceReferencesWithTiedInDegreesAreUnique() {
        // Distinguished concrete sources pointing to interchangeable targets with equal in-degree
        AstModel dist = newModel();
        AstConcreteClafer c0 = dist.addChild("C0").withCard(1, 2);
        AstConcreteClafer c1 = dist.addChild("C1").withCard(1, 2);
        c0.addChild("f0").refToUnique(IntType).withCard(0, 2);
        c0.addChild("f1").refToUnique(c1).withCard(Optional);
        assertEquals(73, checkModesAgreeAndFullIsUnique(dist, Scope.defaultScope(2).intLow(0).intHigh(1).toScope(), true));

        // Inherited reference under distinct concrete parents B and C
        AstModel namedParents = newModel();
        AstConcreteClafer t = namedParents.addChild("T").withCard(2, 2);
        AstAbstractClafer a = namedParents.addAbstract("A");
        a.addChild("r").refToUnique(t).withCard(Mandatory);
        namedParents.addChild("B").extending(a).withCard(Mandatory);
        namedParents.addChild("C").extending(a).withCard(Mandatory);
        // Either B.r == C.r or B.r != C.r
        assertEquals(2, checkModesAgreeAndFullIsUnique(namedParents, Scope.defaultScope(2).toScope(), true));

        // Bipartite graph with equal target degrees: T 3, P 2 { r -> T 1..2 }
        AstModel bipartite = newModel();
        AstConcreteClafer bt = bipartite.addChild("T").withCard(3, 3);
        AstConcreteClafer bp = bipartite.addChild("P").withCard(2, 2);
        bp.addChild("r").refToUnique(bt).withCard(1, 2);
        assertEquals(6, checkModesAgreeAndFullIsUnique(bipartite,
                Scope.defaultScope(4).setScope(bt, 3).setScope(bp, 2).toScope(), true));
    }

    @Test(timeout = 60000)
    public void targetGroupPartitionWithInterchangeableTargetsIsUnique() {
        for (boolean total : new boolean[]{true, false}) {
            AstModel model = newModel();
            AstConcreteClafer vm = model.addChild("VM").withCard(1, 2);
            AstConcreteClafer srv = model.addChild("Server").withCard(1, 2);
            srv.addChild("flag").withCard(Optional);
            AstConcreteClafer h = srv.addChild("h").refToUnique(vm).withCard(0, 2);
            AstLocal v = local("v"), s = local("s");
            model.addConstraint(all(decl(v, global(vm)),
                    total ? one(decl(s, global(srv)), in(v, joinRef(join(s, h))))
                          : lone(decl(s, global(srv)), in(v, joinRef(join(s, h))))));
            checkModesAgreeAndFullIsUnique(model, Scope.defaultScope(2).toScope(), true);
        }
    }

    @Test(timeout = 60000)
    public void optimizationBasicRandomAndFixedIdentitySemanticsForNonCyclicRefs() {
        // Non-cyclic multi-source model where S0 (with flag) and S1 (without flag) point to T0, T1
        AstModel model = newModel();
        AstConcreteClafer t = model.addChild("T").withCard(2, 2);
        AstConcreteClafer s = model.addChild("S").withCard(2, 2);
        AstConcreteClafer flag = s.addChild("flag").withCard(Optional);
        s.addChild("r").refToUnique(t).withCard(Mandatory);
        model.addConstraint(equal(card(global(flag)), constant(1)));
        Scope scope = Scope.defaultScope(2).toScope();

        // Equivalent optimal solutions deduplicated: (S0->T0, S1->T0) and (S0->T0, S1->T1)
        ClaferOptimizer opt = ClaferCompiler.compile(model, scope, Objective.maximize(card(global(flag))));
        int optCount = 0;
        while (opt.find()) {
            assertArrayEquals(new int[]{1}, opt.optimalValues());
            optCount++;
        }
        assertEquals(2, optCount);

        // Basic symmetry retains raw enumeration (includes isomorphic duplicates)
        ClaferSolver basic = ClaferCompiler.compile(model, scope, ClaferOption.Basic);
        int basicCount = 0;
        while (basic.find()) basicCount++;
        assertTrue(basicCount > 2);

        // Random sampling retains sampling with replacement
        ClaferSolver random = ClaferCompiler.compile(model, scope,
                ClaferOption.Default.setStrategy(ClaferSearchStrategy.Random));
        for (int i = 0; i < 10; i++) assertTrue(random.find());
        assertEquals(10, random.instanceCount());

        // Explicit object constant pins target identities rather than collapsing T0 and T1
        AstModel pinned = newModel();
        AstConcreteClafer pt = pinned.addChild("T").withCard(2, 2);
        AstConcreteClafer ps = pinned.addChild("S").withCard(2, 2);
        AstConcreteClafer pflag = ps.addChild("flag").withCard(Optional);
        ps.addChild("r").refToUnique(pt).withCard(Mandatory);
        pinned.addConstraint(equal(card(global(pflag)), constant(1)));
        pinned.addConstraint(equal(card(constant(pt, 0)), constant(1)));
        ClaferSolver pinnedSolver = ClaferCompiler.compile(pinned, scope);
        int pinnedCount = 0;
        while (pinnedSolver.find()) pinnedCount++;
        // (S0->T0,S1->T0), (S0->T0,S1->T1), (S0->T1,S1->T0) — T0 and T1 remain distinct identities.
        assertEquals(3, pinnedCount);
    }

    @Test(timeout = 120000)
    public void randomSmallReferenceModelsMatchBasicWithoutDuplicates() {
        Random rng = new Random(379);
        Card[] cards = {Optional, Mandatory, new Card(0, 2), new Card(1, 2), new Card(2, 2)};
        int tested = 0;
        for (int trial = 0; trial < 120 && tested < 80; trial++) {
            AstModel model = newModel();
            List<AstClafer> allTypes = new ArrayList<>();
            List<AstAbstractClafer> abstracts = new ArrayList<>();
            int nAbs = rng.nextInt(3);
            for (int i = 0; i < nAbs; i++) {
                AstAbstractClafer a = model.addAbstract("A" + i);
                if (i > 0 && rng.nextInt(3) == 0) a.extending(abstracts.get(0));
                abstracts.add(a);
                allTypes.add(a);
            }
            int nTop = 2 + rng.nextInt(2);
            for (int i = 0; i < nTop; i++) {
                AstConcreteClafer cl = model.addChild("C" + i).withCard(cards[rng.nextInt(cards.length)]);
                if (!abstracts.isEmpty() && rng.nextInt(2) == 0) {
                    cl.extending(abstracts.get(rng.nextInt(abstracts.size())));
                }
                allTypes.add(cl);
            }
            int nChild = 1 + rng.nextInt(3);
            for (int i = 0; i < nChild; i++) {
                AstClafer parent = allTypes.get(rng.nextInt(allTypes.size()));
                AstConcreteClafer ch = parent.addChild("f" + i).withCard(cards[rng.nextInt(3)]);
                allTypes.add(ch);
                if (rng.nextInt(10) < 7) {
                    if (rng.nextInt(5) == 0) {
                        ch.refTo(IntType);
                    } else {
                        AstClafer target = allTypes.get(rng.nextInt(allTypes.size()));
                        if (rng.nextBoolean()) ch.refToUnique(target); else ch.refTo(target);
                    }
                }
            }
            if (rng.nextBoolean()) {
                AstClafer target = allTypes.get(rng.nextInt(allTypes.size()));
                AstConcreteClafer r = model.addChild("R").withCard(cards[rng.nextInt(3)]);
                if (rng.nextBoolean()) r.refToUnique(target); else r.refTo(target);
            }

            Scope scope = Scope.defaultScope(2).intLow(0).intHigh(1).toScope();
            try {
                ClaferSolver bas = ClaferCompiler.compile(model, scope, ClaferOption.Basic);
                ClaferSolver def = ClaferCompiler.compile(model, scope, ClaferOption.Default);
                if (bas.getSolutionMap() == null) {
                    if (def.getSolutionMap() != null) {
                        assertFalse("Trial " + trial + " basic UNSAT but default SAT", def.find());
                    }
                    continue;
                }
                Analysis a = bas.getSolutionMap().getAstSolution().getAnalysis();
                Map<AstClafer, String> types = typeLabels(a);
                InstanceIsomorphism basIso = new InstanceIsomorphism(false);
                int basTotal = 0, basUnique = 0;
                while (bas.find()) {
                    basTotal++;
                    if (basIso.add(toClaferModel(bas.instance(), types))) basUnique++;
                    if (basTotal > 1500) break;
                }
                if (basTotal > 1500) continue;

                InstanceIsomorphism defIso = new InstanceIsomorphism(false);
                int defTotal = 0, defUnique = 0;
                if (def.getSolutionMap() != null) {
                    while (def.find()) {
                        defTotal++;
                        ClaferModel g = toClaferModel(def.instance(), types);
                        assertFalse("Trial " + trial + " default emitted graph absent from basic", basIso.add(g));
                        if (defIso.add(g)) defUnique++;
                        if (defTotal > 300) break;
                    }
                }
                if (defTotal > 300) continue;

                tested++;
                assertEquals("Trial " + trial + " full symmetry emitted duplicates", defUnique, defTotal);
                assertEquals("Trial " + trial + " full symmetry lost instances vs basic", basUnique, defUnique);
            } catch (RuntimeException ignored) {
                // Skip structurally infeasible random combinations (e.g. insufficient scope).
            }
        }
        assertTrue("Expected at least 50 feasible random reference models, got " + tested, tested >= 50);
    }

    private static int checkModesAgreeAndFullIsUnique(AstModel model, Scope scope, boolean expectResidual) {
        int expectedDistinct = -1;
        for (ClaferOption mode : MODES) {
            ClaferSolver solver = ClaferCompiler.compile(model, scope, mode);
            Analysis analysis = solver.getSolutionMap().getAstSolution().getAnalysis();
            if (mode == ClaferOption.Default) {
                assertEquals(expectResidual, analysis.hasResidualReferenceSymmetry());
            }
            Map<AstClafer, String> types = typeLabels(analysis);
            InstanceIsomorphism iso = new InstanceIsomorphism(false);
            int total = 0, unique = 0;
            while (solver.find()) {
                total++;
                if (iso.add(toClaferModel(solver.instance(), types))) unique++;
            }
            if (mode.isFullSymmetryBreaking()) {
                assertEquals(mode + " emitted duplicate instances", unique, total);
            }
            if (expectedDistinct < 0) {
                expectedDistinct = unique;
            } else {
                assertEquals(mode + " distinct instance count mismatch", expectedDistinct, unique);
            }
        }
        return expectedDistinct;
    }

    private static Map<AstClafer, String> typeLabels(Analysis analysis) {
        Map<AstClafer, String> types = new IdentityHashMap<>();
        for (AstClafer clafer : analysis.getClafers()) {
            types.put(clafer, "t" + types.size());
        }
        return types;
    }

    private static ClaferModel toClaferModel(InstanceModel inst, Map<AstClafer, String> types) {
        List<ClaferModel.Clafer> roots = new ArrayList<>();
        for (InstanceClafer root : inst.getTopClafers()) {
            roots.add(convert(root, types));
        }
        return new ClaferModel(roots);
    }

    private static ClaferModel.Id id(InstanceClafer node, Map<AstClafer, String> types) {
        return new ClaferModel.Id(types.get(node.getType()), node.getId());
    }

    private static ClaferModel.Clafer convert(InstanceClafer node, Map<AstClafer, String> types) {
        ClaferModel.Value value = switch (node.getRef()) {
            case null -> null;
            case InstanceClafer target -> new ClaferModel.AliasValue(id(target, types));
            case Integer i -> new ClaferModel.IntValue(i);
            case BigDecimal d -> new ClaferModel.DecimalValue(d);
            case String s -> new ClaferModel.StringValue(s);
            default -> throw new IllegalArgumentException("Unsupported ref: " + node.getRef());
        };
        List<ClaferModel.Clafer> children = new ArrayList<>();
        for (InstanceClafer child : node.getChildren()) {
            children.add(convert(child, types));
        }
        return new ClaferModel.Clafer(id(node, types), types.get(node.getType()), value, children);
    }
}
