package org.clafer.frontend;

import java.util.List;
import java.util.Set;
import org.chocosolver.solver.search.strategy.strategy.StrategiesSequencer;
import org.clafer.ast.*;
import org.clafer.ast.analysis.Format;
import org.clafer.compiler.ClaferAsserter;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOptimizer;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.compiler.ClaferUnsat;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.clafer.ast.Asts.*;

public class SingletonOwnerGridTest {
    private static ClaferSolver compile(String source) {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(4).intLow(-10).intHigh(10).toScope(), ast.model());
        return ClaferCompiler.compile(ast.model(), scope);
    }
    @Test public void optionalLeavesHaveOneCandidatePerNamedOwner() {
        var solver = compile("abstract Row\n  c[2] ?\nr[2] : Row\n");
        var analysis = solver.getSolutionMap().getAstSolution().getAnalysis();
        for (var c : analysis.getConcreteClafers()) {
            if (c.getName().endsWith("c_0") || c.getName().endsWith("c_1"))
                assertEquals(Format.SingletonGroup, analysis.getFormat(c));
        }
        int count = 0;
        while (solver.find() && count <= 16) count++;
        assertEquals(16, count);
    }

    private static int count(ClaferSolver solver) {
        int count = 0;
        while (solver.find() && count < 1000) count++;
        return count;
    }

    @Test public void sharedAndInlineSlicesHaveTheSameSolutions() {
        for (String constraints : List.of("", "[ #r[0..1].c[0..1] = 2 ]\n",
                "[ #r[0].c[0..1] = 1 && #r[1].c[0..1] = 1 ]\n",
                "[ r[0].c[0] <=> r[1].c[1] ]\n")) {
            assertEquals(count(compile("r[2]\n  c[2] ?\n" + constraints)),
                    count(compile("abstract Row\n  c[2] ?\nr[2] : Row\n" + constraints)));
        }
    }

    private record Fixture(AstModel model, AstAbstractClafer row, AstConcreteClafer cell,
            AstConcreteClafer a, AstConcreteClafer b) {
        Scope scope() { return Scope.defaultScope(2).setScope(a, 1).setScope(b, 1).toScope(); }
        ClaferSolver solver() { return ClaferCompiler.compile(model, scope()); }
    }

    private static Fixture fixture() {
        var model = newModel();
        var row = model.addAbstract("Row");
        var cell = row.addChild("cell").withCard(0, 1);
        var a = model.addChild("a").extending(row).withCard(1, 1);
        var b = model.addChild("b").extending(row).withCard(1, 1);
        return new Fixture(model, row, cell, a, b);
    }

    private static Format format(ClaferSolver solver, AstConcreteClafer cell) {
        return solver.getSolutionMap().getAstSolution().getAnalysis().getFormat(cell);
    }

    @Test public void referencesAndParentNavigationPreserveOwnerIdentity() {
        var f = fixture();
        var choice = f.model.addChild("choice").withCard(1, 1).refTo(f.cell);
        var solver = f.solver();
        assertEquals(Format.SingletonGroup, format(solver, f.cell));
        assertEquals(4, count(solver));
        f.model.addConstraint(equal(joinParent(joinRef(global(choice))), global(f.b)));
        assertEquals(2, count(f.solver()));
    }

    @Test public void optionalOwnersKeepTheGeneralRepresentation() {
        var f = fixture();
        f.b.withCard(0, 1);
        var solver = f.solver();
        assertEquals(Format.LowGroup, format(solver, f.cell));
        assertEquals(6, count(solver));
    }

    @Test public void repeatedOwnersKeepTheGeneralRepresentation() {
        var f = fixture();
        f.a.withCard(2, 2);
        var solver = ClaferCompiler.compile(f.model, Scope.defaultScope(3)
                .setScope(f.a, 2).setScope(f.b, 1));
        assertEquals(Format.LowGroup, format(solver, f.cell));
    }

    @Test public void referencesAndNestedChildrenKeepTheGeneralRepresentation() {
        var ref = fixture();
        ref.cell.refTo(IntType);
        assertEquals(Format.LowGroup, format(ref.solver(), ref.cell));
        var nested = fixture();
        nested.cell.addChild("child").withCard(0, 1);
        assertEquals(Format.LowGroup, format(nested.solver(), nested.cell));
    }

    @Test public void explicitObjectIdentitiesKeepTheGeneralRepresentation() {
        var f = fixture();
        f.model.addConstraint(in(constant(f.cell, 0), global(f.cell)));
        assertEquals(Format.LowGroup, format(f.solver(), f.cell));
    }

    @Test public void insufficientScopeDoesNotReserveAnAtomForEveryOwner() {
        var f = fixture();
        var solver = ClaferCompiler.compile(f.model, Scope.defaultScope(2)
                .setScope(f.a, 1).setScope(f.b, 1).setScope(f.cell, 1));
        assertEquals(Format.LowGroup, format(solver, f.cell));
        assertEquals(3, count(solver));
    }

    @Test public void inheritedGroupCardinalitiesStillConstrainEachOwner() {
        var f = fixture();
        f.row.withGroupCard(1, 1);
        f.row.addChild("other").withCard(0, 1);
        assertEquals(4, count(f.solver()));
    }

    @Test public void inverseParentRelationExcludesAbsentSlots() {
        var somePresent = fixture();
        somePresent.row.addConstraint(some(join($this(), inverse(parent(somePresent.cell)))));
        var someSolver = somePresent.solver();
        assertEquals(Format.SingletonGroup, format(someSolver, somePresent.cell));
        assertEquals(1, count(someSolver));

        var nonePresent = fixture();
        nonePresent.row.addConstraint(none(join($this(), inverse(parent(nonePresent.cell)))));
        var noneSolver = nonePresent.solver();
        assertEquals(Format.SingletonGroup, format(noneSolver, nonePresent.cell));
        assertEquals(1, count(noneSolver));

        var absentOwner = fixture();
        absentOwner.model.addConstraint(equal(card(join(global(absentOwner.a), inverse(parent(absentOwner.cell)))), constant(0)));
        var absentSolver = absentOwner.solver();
        assertEquals(Format.SingletonGroup, format(absentSolver, absentOwner.cell));
        assertEquals(2, count(absentSolver));
    }

    @Test(timeout = 30000) public void balancedGrayCodeWithAbstractRowSolvesQuicklyAndMatchesInlineConstraints() {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Row
                  b[4] ?
                  ch[4] ?
                  [ one ch ]
                r[16] : Row
                for i in 0..14
                  for j in (i + 1)..15
                    [ some bit in 0..3 | (r[i].b[bit] && no r[j].b[bit]) || (no r[i].b[bit] && r[j].b[bit]) ]
                for row in 0..15
                  for bit in 0..3
                    [ r[row].ch[bit] <=> ((r[row].b[bit] && no r[(row + 1) % 16].b[bit]) || (no r[row].b[bit] && r[(row + 1) % 16].b[bit])) ]
                for bit in 0..3
                  [ #r[*].ch[bit] <= 4 ]
                """;
        var solver = compile(source);
        var model = solver.getInternalSolver().getModel();
        for (var c : model.getCstrs()) {
            assertNotEquals("Unused SingletonGroup union constraint should not be emitted", "union", c.getName());
            assertNotEquals("Unused SingletonGroup boolChannel constraint should not be emitted",
                    "SETBOOLCHANNELING", c.getName());
        }
        assertTrue("Balanced 4-bit Gray code with abstract Row must solve quickly", solver.find());
        var inst = solver.instance();
        int[] bits = new int[16];
        int[] flipCounts = new int[4];
        java.util.Set<Integer> seen = new java.util.HashSet<>();
        for (var top : inst.getTopClafers()) {
            String name = top.getType().getName();
            if (!name.startsWith("r_")) continue;
            int row = Integer.parseInt(name.substring(2));
            int bMask = 0;
            int chCount = 0;
            for (var child : top.getChildren()) {
                String cn = child.getType().getName();
                int idx = cn.lastIndexOf('_');
                int bit = Integer.parseInt(cn.substring(idx + 1));
                if (cn.contains("b_")) bMask |= (1 << bit);
                else if (cn.contains("ch_")) { chCount++; flipCounts[bit]++; }
            }
            assertEquals("Each row must flip exactly one bit", 1, chCount);
            bits[row] = bMask;
            assertTrue("Duplicate Gray-code row " + bMask, seen.add(bMask));
        }
        assertEquals(16, seen.size());
        for (int row = 0; row < 16; row++) {
            int diff = bits[row] ^ bits[(row + 1) % 16];
            assertEquals("Adjacent rows must differ in exactly 1 bit", 1, Integer.bitCount(diff));
        }
        for (int bit = 0; bit < 4; bit++) {
            assertEquals("Balanced 4-bit Gray code flips each bit 4 times", 4, flipCounts[bit]);
        }
    }

    @Test public void globalSetReferencesAndBranchingPrioritiesRemainSoundOnSingletonGroup() {
        // Explicit global set references (union, cardinality, existential) still channel the global SetVar.
        String globalRef = """
                abstract Row
                  a ?
                  b ?
                r[2] : Row
                [ some a ]
                [ #(a ++ b) = 2 ]
                """;
        String globalInline = """
                r[2]
                  a ?
                  b ?
                [ some (r[0].a ++ r[1].a) ]
                [ #(r[0].a ++ r[1].a ++ r[0].b ++ r[1].b) = 2 ]
                """;
        assertEquals(count(compile(globalInline)), count(compile(globalRef)));

        // Negated global set / cardinality constraints (IrNot) must still channel the global SetVar.
        assertEquals(2, count(compile("abstract Row\n  a ?\nr[2] : Row\n[ a not in r[0].a ]\n")));
        assertEquals(0, count(compile("abstract Row\n  a ?\nr[2] : Row\n[ r[0].a not in a ]\n")));
        assertEquals(3, count(compile("abstract Row\n  a ?\nr[2] : Row\n[ (a in r[0].a) => no r[0].a ]\n")));
        assertEquals(12, count(compile(
                "abstract Row\n  a ?\n  b ?\nr[2] : Row\n[ (a not in r[0].a) || (b not in r[1].b) ]\n")));

        // Assertions (compiled via IrNot / xor) over SingletonGroup global sets and cardinalities must hold.
        for (String assertSource : List.of(
                "abstract Row\n  a ?\nr[2] : Row\nassert [ r[0].a in a ]\n",
                "abstract Row\n  a ?\nr[2] : Row\n[ no r[1].a ]\nassert [ a in r[0].a ]\n",
                "abstract Row\n  a ?\n  k -> integer\nr[3] : Row\n[ r[0].k = 1 ]\n[ r[1].k = 2 ]\n[ r[2].k = 3 ]\n[ r[0].a ]\n[ no r[1].a ]\n[ no r[2].a ]\nassert [ one row : Row | row.k = #a ]\n")) {
            var input = ToIr.toIr(assertSource);
            assertEquals(List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                    .applyTo(Scope.defaultScope(4).intLow(-10).intHigh(10).toScope(), ast.model());
            ClaferAsserter asserter = ClaferCompiler.compile(ast.model(), scope, ast.assertions());
            assertFalse("Assertion must hold without counterexample:\n" + assertSource, asserter.find());
        }

        // Unsat core over negated SingletonGroup global set membership must not be empty.
        var unsatFixture = fixture();
        AstConstraint bad = unsatFixture.model.addConstraint(
                not(in(join(global(unsatFixture.a), unsatFixture.cell), global(unsatFixture.cell))));
        ClaferUnsat unsat = ClaferCompiler.compileUnsat(unsatFixture.model, unsatFixture.scope());
        assertEquals(Set.of(bad), unsat.unsatCore());
        ClaferUnsat minUnsat = ClaferCompiler.compileUnsat(unsatFixture.model, unsatFixture.scope());
        assertEquals(Set.of(bad), minUnsat.minUnsat().getFst());

        // Custom branchingPriority separating two SingletonGroup children stays respected in distinct buckets.
        var f = fixture();
        var other = f.row.addChild("other").withCard(0, 1);
        var opt = ClaferOption.Default.setBranchingPriority(Set.of(f.cell), Set.of(other));
        var solver = ClaferCompiler.compile(f.model, f.scope(), opt);
        assertEquals(Format.SingletonGroup, format(solver, f.cell));
        assertEquals(Format.SingletonGroup, format(solver, other));
        var search = solver.getInternalSolver().getSearch();
        assertTrue("Expected StrategiesSequencer for split branching priorities",
                search instanceof StrategiesSequencer);
        var buckets = ((StrategiesSequencer) search).getStrategies();
        assertEquals(2, buckets.length);
        for (var v : buckets[0].getVariables()) {
            assertTrue("First priority bucket must contain only cell vars: " + v, v.getName().contains("cell"));
        }
        for (var v : buckets[1].getVariables()) {
            assertTrue("Second priority bucket must contain only other vars: " + v, v.getName().contains("other"));
        }
        assertEquals(16, count(solver));

        // Custom branchingPriority placing a SingletonGroup leaf ahead of a sibling reference stays respected.
        var refFixture = fixture();
        var num = refFixture.row.addChild("num").withCard(1, 1).refTo(IntType);
        var refOpt = ClaferOption.Default.setBranchingPriority(Set.of(refFixture.cell), Set.of(num));
        var refScope = Scope.defaultScope(2).setScope(refFixture.a, 1).setScope(refFixture.b, 1)
                .intLow(0).intHigh(1).toScope();
        var refSolver = ClaferCompiler.compile(refFixture.model, refScope, refOpt);
        assertEquals(Format.SingletonGroup, format(refSolver, refFixture.cell));
        var refSearch = refSolver.getInternalSolver().getSearch();
        assertTrue(refSearch instanceof StrategiesSequencer);
        var refBuckets = ((StrategiesSequencer) refSearch).getStrategies();
        assertEquals(2, refBuckets.length);
        for (var v : refBuckets[0].getVariables()) {
            assertTrue("First priority bucket must contain only cell vars: " + v, v.getName().contains("cell"));
        }
        for (var v : refBuckets[1].getVariables()) {
            assertTrue("Second priority bucket must contain only num vars: " + v, v.getName().contains("num"));
        }
        assertEquals(16, count(refSolver));
    }

    private static void verifyDeBruijn64(String source) {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(4).intLow(0).intHigh(127).toScope(), ast.model());
        ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope);
        var analysis = solver.getSolutionMap().getAstSolution().getAnalysis();
        for (var c : analysis.getConcreteClafers()) {
            if (c.getName().endsWith("bit")) {
                assertEquals(Format.SingletonGroup, analysis.getFormat(c));
            }
        }
        assertTrue("64-bit de Bruijn model must solve quickly", solver.find());
        var inst = solver.instance();
        int[] bits = new int[64];
        int[] windows = new int[64];
        java.util.Arrays.fill(windows, -1);
        for (var top : inst.getTopClafers()) {
            String name = top.getType().getName();
            if (!name.startsWith("p_")) continue;
            int idx = Integer.parseInt(name.substring(2));
            for (var child : top.getChildren()) {
                String cn = child.getType().getName();
                if (cn.endsWith("bit")) bits[idx] = 1;
                else if (cn.endsWith("window")) windows[idx] = (Integer) child.getRef();
            }
        }
        assertEquals("Sign bit p[63].bit must be 0", 0, bits[63]);
        java.util.Set<Integer> seen = new java.util.HashSet<>();
        for (int i = 0; i < 64; i++) {
            int expected = 0;
            for (int k = 0; k < 6 && i + k < 64; k++) {
                expected |= (bits[i + k] << k);
            }
            assertEquals("Window mismatch at position " + i, expected, windows[i]);
            assertTrue("Duplicate window value " + windows[i], seen.add(windows[i]));
        }
        assertEquals(64, seen.size());
    }

    @Test(timeout = 15000) public void deBruijnWeightedAndRecursiveSolveQuickly() {
        // Regression test for #350: 1D SingletonGroup chain must not be scrambled by boundary degree drops.
        String weighted = """
                //# OPTIONS --minint=0 --maxint=127
                abstract Position
                  bit ?
                  window -> integer
                  [ 0 <= window && window <= 63 ]
                  successor -> Position ?
                p[64] : Position
                for i in 0..62
                  [ p[i].successor = p[i + 1] ]
                [ no p[63].successor ]
                [ all p : Position | p.window.dref = (
                    1 * #(p.bit)
                  + 2 * #(p.successor.bit)
                  + 4 * #(p.successor.successor.bit)
                  + 8 * #(p.successor.successor.successor.bit)
                  + 16 * #(p.successor.successor.successor.successor.bit)
                  + 32 * #(p.successor.successor.successor.successor.successor.bit)) ]
                [ no p[63].bit ]
                [ #Position.window.dref = 64 ]
                """;
        verifyDeBruijn64(weighted);

        // Regression test for #351: sibling integer references reduced to domain size 2 win FRBA ties ahead of Boolean leaves.
        String recursive = """
                //# OPTIONS --minint=0 --maxint=127
                abstract Position
                  bit ?
                  window -> integer
                  [ 0 <= window && window <= 63 ]
                  successor -> Position ?
                p[64] : Position
                for i in 0..62
                  [ p[i].successor = p[i + 1] ]
                [ no p[63].successor ]
                [ all p : Position | (some p.successor => p.window.dref = (#p.bit + 2 * (p.successor.window.dref % 32))) ]
                [ all p : Position | (no p.successor => p.window.dref = #p.bit) ]
                [ no p[63].bit ]
                [ #Position.window.dref = 64 ]
                """;
        verifyDeBruijn64(recursive);
    }

    @Test(timeout = 15000) public void transposedBalancedGrayAndGrayOptimizeSolveQuickly() {
        // Regression test for #334: transposed balanced 4-bit Gray code (8 owners x 16 fields).
        String transposed = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Row
                  c[16] ?
                r[8] : Row
                for i in 0..14
                  for j in (i + 1)..15
                    [ some bit in 0..3 | (r[bit].c[i] && no r[bit].c[j]) || (no r[bit].c[i] && r[bit].c[j]) ]
                for word in 0..15
                  [ one (r[4].c[word] ++ r[5].c[word] ++ r[6].c[word] ++ r[7].c[word]) ]
                  for bit in 0..3
                    [ r[bit + 4].c[word] <=> ((r[bit].c[word] && no r[bit].c[(word + 1) % 16]) || (no r[bit].c[word] && r[bit].c[(word + 1) % 16])) ]
                for bit in 0..3
                  [ #r[bit + 4].c[*] <= 4 ]
                """;
        var tSolver = compile(transposed);
        assertTrue("Transposed balanced 4-bit Gray code must solve quickly", tSolver.find());
        var tInst = tSolver.instance();
        int[] tBits = new int[16];
        int[] tFlips = new int[4];
        for (var top : tInst.getTopClafers()) {
            String name = top.getType().getName();
            if (!name.startsWith("r_")) continue;
            int row = Integer.parseInt(name.substring(2));
            for (var child : top.getChildren()) {
                String cn = child.getType().getName();
                int word = Integer.parseInt(cn.substring(cn.lastIndexOf('_') + 1));
                if (row < 4) tBits[word] |= (1 << row);
                else tFlips[row - 4]++;
            }
        }
        java.util.Set<Integer> tSeen = new java.util.HashSet<>();
        for (int w = 0; w < 16; w++) {
            assertTrue("Duplicate word " + tBits[w], tSeen.add(tBits[w]));
            assertEquals("Adjacent words must differ in 1 bit", 1, Integer.bitCount(tBits[w] ^ tBits[(w + 1) % 16]));
        }
        assertEquals(16, tSeen.size());
        for (int b = 0; b < 4; b++) {
            assertEquals("Each bit must flip 4 times", 4, tFlips[b]);
        }

        // Regression test for #334: gray-4-optimize must find optimum 4 and all 384 balanced cycles quickly.
        String optimize = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Row
                  val -> integer
                  b[4] ?
                  ch[4] ?
                  [ val = (#b[0]) + 2 * (#b[1]) + 4 * (#b[2]) + 8 * (#b[3]) ]
                  [ one ch ]
                r[16] : Row
                [ all disj a; b : Row | a.val != b.val ]
                [ r[0].val = 0 ]
                for row in 0..15
                  for bit in 0..3
                    [ r[row].ch[bit] <=> ((r[row].b[bit] && no r[(row + 1) % 16].b[bit]) || (no r[row].b[bit] && r[(row + 1) % 16].b[bit])) ]
                maxChanges -> integer
                  [ this >= 0 && this <= 16 ]
                for bit in 0..3
                  [ #r[*].ch[bit] <= maxChanges ]
                << minimize maxChanges >>
                """;
        var optInput = ToIr.toIr(optimize);
        assertEquals(List.of(), optInput.messages());
        var optAst = ToAst.toAst(optInput.model());
        assertEquals(List.of(), optAst.diagnostics());
        var optScope = ScopeFile.parse(optInput.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(4).intLow(0).intHigh(20).toScope(), optAst.model());
        ClaferOptimizer optimizer = ClaferCompiler.compile(optAst.model(), optScope, optAst.objectives());
        assertTrue("gray-4-optimize must find optimum", optimizer.find());
        assertEquals(4, optimizer.optimalValues()[0]);
        int optCount = 1;
        while (optimizer.find()) {
            assertEquals(4, optimizer.optimalValues()[0]);
            optCount++;
        }
        assertEquals(384, optCount);
    }

    @Test(timeout = 15000) public void uncoupledGridKeepsNaturalOrderAndFailureRateSelectorBreaksTiesAndSurvivesReset() {
        // Uncoupled 2D SingletonGroup grid (e.g. Wires inputs/outputs with only binary/ternary gate links)
        // must keep natural declaration order without degree-sorting outputs ahead of inputs.
        String wires = """
                abstract Wires
                  x[4] ?
                inputs : Wires
                outputs : Wires
                [ outputs.x[0] <=> (inputs.x[0] && inputs.x[1]) ]
                [ outputs.x[1] <=> (inputs.x[0] || inputs.x[1]) ]
                [ outputs.x[2] <=> (inputs.x[2] && inputs.x[3]) ]
                [ outputs.x[3] <=> (inputs.x[2] || inputs.x[3]) ]
                [ (outputs.x[0] && !outputs.x[1]) || (outputs.x[1] && !outputs.x[2]) || (outputs.x[2] && !outputs.x[3]) ]
                """;
        var wSolver = compile(wires);
        var wMap = wSolver.getSolutionMap();
        var wAnalysis = wMap.getAstSolution().getAnalysis();
        org.chocosolver.solver.variables.IntVar inputX0 = null;
        org.chocosolver.solver.variables.IntVar outputX0 = null;
        for (var c : wAnalysis.getConcreteClafers()) {
            if (c.getName().endsWith("x_0")) {
                assertEquals(Format.SingletonGroup, wAnalysis.getFormat(c));
                var mvs = wMap.getAstSolution().getMemberVars(c);
                inputX0 = wMap.getIrSolution().getVar(mvs[0]).getRight();
                outputX0 = wMap.getIrSolution().getVar(mvs[1]).getRight();
            }
        }
        assertNotNull("Expected inputs.x[0] and outputs.x[0] decision vars", inputX0);
        assertNotNull("Expected inputs.x[0] and outputs.x[0] decision vars", outputX0);
        var vars = wSolver.getInternalSolver().getSearch().getVariables();
        int inputIdx = java.util.Arrays.asList(vars).indexOf(inputX0);
        int outputIdx = java.util.Arrays.asList(vars).indexOf(outputX0);
        assertTrue("Expected inputs and outputs in decision vars", inputIdx >= 0 && outputIdx >= 0);
        assertTrue("Uncoupled grid must keep inputs ahead of outputs without degree scrambling",
                inputIdx < outputIdx);
        assertEquals(9, count(wSolver));

        // Direct check on ClaferCompiler's FRBA search strategy:
        // On equal initial FRBA score (both domain size 2), a non-Boolean IntVar beats a BoolVar
        // even when the BoolVar appears earlier in the decision variable array (#351), and
        // the contradiction monitor survives solver.hardReset() + setSearch(strat) cleanly.
        var tieSolver = compile("a ?\nb -> integer\n[ b >= 1 && b <= 2 ]\n");
        var internal = tieSolver.getInternalSolver();
        var strat = internal.getSearch();
        assertTrue("Expected BoolVar a ahead of IntVar b in decision variables",
                strat.getVariables()[0] instanceof org.chocosolver.solver.variables.BoolVar);
        var firstDecision = strat.getDecision();
        assertNotNull(firstDecision);
        assertFalse("Non-Boolean IntVar must win equal-score FRBA tie over BoolVar",
                firstDecision.getDecisionVariable() instanceof org.chocosolver.solver.variables.BoolVar);
        assertEquals(4, count(tieSolver));
        internal.hardReset();
        internal.setSearch(strat);
        int secondPass = 0;
        while (internal.solve()) secondPass++;
        assertEquals(4, secondPass);
    }

    @Test(timeout = 15000) public void nonSingletonSiblingOfOwnerCoupledGridRemainsInDecisionVars() {
        // An owner-coupled 2D SingletonGroup grid (ch[3] ? with [ one ch ]) under the same parent
        // as an unconstrained non-SingletonGroup child (x -> integer) must keep x's decision vars
        // in the search strategy so every solution instantiates x and enumerates all 3^2 * 2^2 = 36 instances.
        String source = """
                //# OPTIONS --minint=0 --maxint=1
                abstract Row
                  x -> integer
                  [ x >= 0 && x <= 1 ]
                  ch[3] ?
                  [ one ch ]
                r[2] : Row
                """;
        var solver = compile(source);
        var map = solver.getSolutionMap();
        var analysis = map.getAstSolution().getAnalysis();
        java.util.List<org.chocosolver.solver.variables.IntVar> xVars = new java.util.ArrayList<>();
        for (var c : analysis.getConcreteClafers()) {
            if (c.getName().endsWith("x") && c.hasRef()) {
                for (var rv : map.getAstSolution().getRefVars(c.getRef().getSourceType())) {
                    var ev = map.getIrSolution().getVar(rv);
                    if (ev.isRight()) xVars.add(ev.getRight());
                }
            }
        }
        assertEquals(2, xVars.size());
        var searchVars = java.util.Arrays.asList(solver.getInternalSolver().getSearch().getVariables());
        for (var xv : xVars) {
            assertTrue("Non-SingletonGroup sibling var must remain in search variables: " + xv,
                    searchVars.contains(xv));
        }
        int total = 0;
        while (solver.find()) {
            assertNotNull("solver.instance() must decode instantiated x values", solver.instance());
            total++;
        }
        assertEquals(36, total);
    }
}
