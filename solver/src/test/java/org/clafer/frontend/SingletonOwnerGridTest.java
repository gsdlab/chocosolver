package org.clafer.frontend;

import java.util.List;
import org.clafer.ast.*;
import org.clafer.ast.analysis.Format;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferSolver;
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
}
