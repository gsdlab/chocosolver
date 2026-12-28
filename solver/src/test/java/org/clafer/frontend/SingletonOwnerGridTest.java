package org.clafer.frontend;

import java.util.List;
import java.util.Set;
import org.chocosolver.solver.search.strategy.strategy.StrategiesSequencer;
import org.clafer.assertion.Assertion;
import org.clafer.ast.*;
import org.clafer.ast.analysis.Format;
import org.clafer.compiler.ClaferAsserter;
import org.clafer.compiler.ClaferCompiler;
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
                "abstract Row\n  a ?\n  k -> integer\nr[2] : Row\n[ r[0].k = 1 ]\n[ r[1].k = 2 ]\n[ r[0].a ]\n[ no r[1].a ]\nassert [ one row : Row | row.k = #a ]\n")) {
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
    }
}
