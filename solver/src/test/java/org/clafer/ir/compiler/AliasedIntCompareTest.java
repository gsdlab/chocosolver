package org.clafer.ir.compiler;

import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.variables.IntVar;
import org.clafer.ast.ToAst;
import org.clafer.common.UnsatisfiableException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.frontend.ToIr;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrIntVar;
import org.clafer.ir.IrModule;
import org.clafer.ir.Irs;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #342: aliased integer comparisons (such as {@code e < e}
 * and {@code (r.dref.x + 1) <= r.dref.x}) must report clean UNSAT instead of
 * throwing {@code InvalidSolutionException}, while preserving partial-operand
 * definedness on tautological/negated comparisons ({@code not(lessThan(e, e))},
 * {@code not(notEqual(e, e))}).
 */
public class AliasedIntCompareTest {

    @Test(timeout = 60000)
    public void issue342SourceModelContradictionReportsUnsat() {
        String source = """
                //# OPTIONS --minint=-8 --maxint=8
                a 3
                  x -> integer
                  [ x >= 0 && x <= 2 ]
                r -> a
                [ (r.dref.x + 1) <= r.dref.x ]
                """;
        var ir = ToIr.toIr(source);
        assertEquals(List.of(), ir.messages());
        var ast = ToAst.toAst(ir.model());
        assertEquals(List.of(), ast.diagnostics());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "m.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());

        ClaferSolver defaultSolver = ClaferCompiler.compile(ast.model(), scope, ClaferOption.Default);
        assertFalse("Expected UNSAT for (r.dref.x + 1) <= r.dref.x", defaultSolver.find());

        // Control: (r.dref.x + 0) <= r.dref.x is satisfiable.
        String satSource = source.replace("+ 1", "+ 0");
        var satIr = ToIr.toIr(satSource);
        var satAst = ToAst.toAst(satIr.model());
        Scope satScope = ScopeFile.parse(satIr.scopes().orElseThrow().scopeFile(), "m.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), satAst.model());
        assertTrue(ClaferCompiler.compile(satAst.model(), satScope, ClaferOption.Default).find());
    }

    private static Set<Integer> solveDirectIr(boolean coalesce,
            java.util.function.Function<IrIntExpr, org.clafer.ir.IrBoolExpr> constraintFactory) {
        IrIntVar v = Irs.boundInt("v", 0, 5);
        IrIntExpr e = Irs.element(new IrIntExpr[]{
            Irs.constant(0), Irs.constant(3), Irs.constant(-2)
        }, v);
        IrModule module = new IrModule()
                .addVariable(v)
                .addConstraint(constraintFactory.apply(e));
        Model model = new Model();
        IrSolutionMap map;
        try {
            map = IrCompiler.compile(module, model, coalesce);
        } catch (UnsatisfiableException ex) {
            return Set.of();
        }
        Set<Integer> values = new HashSet<>();
        while (model.getSolver().solve()) {
            var varOrVal = map.getVar(v);
            int val = varOrVal.isLeft() ? varOrVal.getLeft() : ((IntVar) varOrVal.getRight()).getValue();
            values.add(val);
        }
        return values;
    }

    @Test(timeout = 60000)
    public void issue342DirectIrAliasedComparisonsAndNegatedControlsPreservePartialValidity() {
        for (boolean coalesce : new boolean[]{false, true}) {
            // Contradictory aliased comparisons must report UNSAT without InvalidSolutionException.
            assertEquals("lessThan(e,e) coalesce=" + coalesce,
                    Set.of(), solveDirectIr(coalesce, e -> Irs.lessThan(e, e)));
            assertEquals("greaterThan(e,e) coalesce=" + coalesce,
                    Set.of(), solveDirectIr(coalesce, e -> Irs.greaterThan(e, e)));
            assertEquals("notEqual(e,e) coalesce=" + coalesce,
                    Set.of(), solveDirectIr(coalesce, e -> Irs.notEqual(e, e)));
            assertEquals("not(lessThanEqual(e,e)) coalesce=" + coalesce,
                    Set.of(), solveDirectIr(coalesce, e -> Irs.not(Irs.lessThanEqual(e, e))));
            assertEquals("not(equal(e,e)) coalesce=" + coalesce,
                    Set.of(), solveDirectIr(coalesce, e -> Irs.not(Irs.equal(e, e))));
            assertEquals("add(e,1) <= e coalesce=" + coalesce,
                    Set.of(), solveDirectIr(coalesce, e -> Irs.lessThanEqual(Irs.add(e, Irs.constant(1)), e)));

            // Tautological / negated aliased comparisons must preserve partial element validity (v in {0, 1, 2}, NOT {3, 4, 5}).
            assertEquals("not(lessThan(e,e)) coalesce=" + coalesce,
                    Set.of(0, 1, 2), solveDirectIr(coalesce, e -> Irs.not(Irs.lessThan(e, e))));
            assertEquals("not(notEqual(e,e)) coalesce=" + coalesce,
                    Set.of(0, 1, 2), solveDirectIr(coalesce, e -> Irs.not(Irs.notEqual(e, e))));
            assertEquals("lessThanEqual(e,e) coalesce=" + coalesce,
                    Set.of(0, 1, 2), solveDirectIr(coalesce, e -> Irs.lessThanEqual(e, e)));
            assertEquals("equal(e,e) coalesce=" + coalesce,
                    Set.of(0, 1, 2), solveDirectIr(coalesce, e -> Irs.equal(e, e)));
            assertEquals("e <= add(e,1) coalesce=" + coalesce,
                    Set.of(0, 1, 2), solveDirectIr(coalesce, e -> Irs.lessThanEqual(e, Irs.add(e, Irs.constant(1)))));
        }
    }
}
