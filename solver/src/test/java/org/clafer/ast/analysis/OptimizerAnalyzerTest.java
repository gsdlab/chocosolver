package org.clafer.ast.analysis;

import org.clafer.ast.AstBoolExpr;
import org.clafer.ast.AstConstraint;
import org.clafer.ast.AstJoin;
import org.clafer.ast.ToAst;
import org.clafer.ast.compiler.AstCompiler;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferSolver;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.ToIr;
import org.clafer.ir.IrBoolExpr;
import org.clafer.ir.IrModule;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 * Tests navigation-path elimination and soundness guards in {@link OptimizerAnalyzer}.
 */
public class OptimizerAnalyzerTest {

    private static ToIr.Result parse(String source) {
        ToIr.Result ir = ToIr.toIr(ModelFiles.of("test.cfr", source), ToIr.LetMode.CAPTURE);
        assertTrue("Unexpected parse errors: " + ir.messages(), ir.messages().isEmpty());
        return ir;
    }

    private static Analysis runOptimizer(String source) {
        ToIr.Result ir = parse(source);
        var ast = ToAst.toAst(ir.model());
        assertTrue("Unexpected AST diagnostics: " + ast.diagnostics(), ast.diagnostics().isEmpty());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "test")
                .applyTo(Scope.builder().toScope(), ast.model());
        return Analysis.analyze(ast.model(), scope,
                new TypeAnalyzer(),
                new InverseAnalyzer(),
                new GlobalCardAnalyzer(),
                new ScopeAnalyzer(),
                new CardAnalyzer(),
                new FormatAnalyzer(),
                new AbstractOffsetAnalyzer(),
                new OptimizerAnalyzer());
    }

    private static int countIrJoins(String source) {
        ToIr.Result ir = parse(source);
        var ast = ToAst.toAst(ir.model());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "test")
                .applyTo(Scope.builder().toScope(), ast.model());
        IrModule module = new IrModule();
        AstCompiler.compile(ast.model(), scope, module, false);
        int joins = 0;
        for (IrBoolExpr c : module.getConstraints()) {
            String s = c.toString();
            int idx = 0;
            while ((idx = s.indexOf(" where injective", idx)) >= 0) {
                joins++;
                idx += 16;
            }
        }
        return joins;
    }

    private static int countSolutions(String source, boolean withOptimizer) {
        ToIr.Result ir = parse(source);
        var ast = ToAst.toAst(ir.model());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "test")
                .applyTo(Scope.builder().toScope(), ast.model());
        if (withOptimizer) {
            ClaferSolver solver = ClaferCompiler.compile(ast.model(), scope);
            int count = 0;
            while (solver.find()) {
                count++;
            }
            return count;
        }
        // Baseline without OptimizerAnalyzer: count distinct Clafer instances
        Analyzer[] noOpt = java.util.Arrays.stream(AstCompiler.DefaultAnalyzers)
                .filter(a -> !(a instanceof OptimizerAnalyzer))
                .toArray(Analyzer[]::new);
        IrModule module = new IrModule();
        org.chocosolver.solver.Model choco = new org.chocosolver.solver.Model();
        try {
            var astSol = AstCompiler.compile(ast.model(), scope, module, noOpt, false);
            var irSol = org.clafer.ir.compiler.IrCompiler.compile(module, choco, true);
            java.util.Set<String> seen = new java.util.HashSet<>();
            while (choco.getSolver().solve()) {
                StringBuilder sig = new StringBuilder();
                for (var c : org.clafer.ast.AstUtil.getConcreteClafers(ast.model())) {
                    var sets = astSol.getSiblingVars(c);
                    sig.append(c.getName()).append('=');
                    for (var sv : sets) {
                        sig.append(java.util.Arrays.toString(irSol.getValue(sv))).append(',');
                    }
                    if (c.hasRef()) {
                        for (var rv : astSol.getRefVars(c)) {
                            sig.append(irSol.getValue(rv)).append(',');
                        }
                    }
                    sig.append(';');
                }
                seen.add(sig.toString());
            }
            return seen.size();
        } catch (org.clafer.common.UnsatisfiableException e) {
            return 0;
        }
    }

    @Test
    public void testIssue75GlobalPathUnderExactRootCollapses() {
        String source = """
                a
                  xor b ?
                    c
                    d
                      e
                [ a.b.d.e ]
                """;
        Analysis a = runOptimizer(source);
        for (AstConstraint c : a.getConstraints()) {
            AstBoolExpr expr = a.getExpr(c);
            assertFalse("Expected a.b.d.e join to collapse: " + expr, expr.toString().contains(" . "));
        }
        assertEquals(0, countIrJoins(source));
        assertEquals(1, countSolutions(source, true));
        assertEquals(countSolutions(source, false), countSolutions(source, true));
    }

    @Test
    public void testThisRootedOptionalChainCollapses() {
        String source = """
                a
                  b ?
                    d ?
                      e ?
                  [ some b.d.e ]
                """;
        assertEquals(0, countIrJoins(source));
        assertEquals(1, countSolutions(source, true));
        assertEquals(countSolutions(source, false), countSolutions(source, true));
    }

    @Test
    public void testParentSiblingChainCollapses() {
        String source = """
                a
                  b ?
                    e ?
                  c ?
                    [ some parent.b.e ]
                """;
        assertEquals(0, countIrJoins(source));
        assertEquals(countSolutions(source, false), countSolutions(source, true));
    }

    @Test
    public void testInheritedChildOnSubtypeDoesNotCollapse() {
        String source = """
                abstract Base
                  e ?
                A : Base
                B : Base
                [ some A.e ]
                [ no B.e ]
                """;
        assertEquals(1, countSolutions(source, true));
        assertEquals(countSolutions(source, false), countSolutions(source, true));
    }

    @Test
    public void testOptionalReferencePrefixDoesNotCollapse() {
        String source = """
                a
                  b ?
                    e ?
                x -> a ?
                [ some a.b.e ]
                [ no x ]
                [ some x.dref.b.e ]
                """;
        // Must be UNSAT because x is absent even though a.b.e exists
        assertEquals(0, countSolutions(source, true));
        assertEquals(0, countSolutions(source, false));
    }

    @Test
    public void testEmptySetDifferencePrefixDoesNotCollapse() {
        String source = """
                a
                  b ?
                    e ?
                [ some a.b.e ]
                [ some (a -- a).b.e ]
                """;
        // Must be UNSAT because (a -- a) is empty even though e exists
        assertEquals(0, countSolutions(source, true));
        assertEquals(0, countSolutions(source, false));
    }

    @Test
    public void testMultiInstanceParentThisDoesNotCollapse() {
        String source = """
                A 2
                  b ?
                  [ some b ]
                """;
        assertEquals(1, countSolutions(source, true));
        assertEquals(countSolutions(source, false), countSolutions(source, true));
    }

    @Test
    public void testParentGroupOneHopThisNotRewrittenToGlobal() {
        // Rewriting 1-hop ParentGroup `this.b` under optional `a ?` to `global(b)`
        // regresses variable count because `AstCompiler.doJoin` folds `this.b` to constant(0).
        String source = """
                a ?
                  b
                    v -> integer
                  [ b.v.dref = 1 ]
                """;
        Analysis a = runOptimizer(source);
        boolean keptJoin = false;
        for (AstConstraint c : a.getConstraints()) {
            if (a.getExpr(c).toString().contains("this . b")) {
                keptJoin = true;
            }
        }
        assertTrue("Expected 1-hop ParentGroup this.b to stay as join", keptJoin);
        assertEquals(countSolutions(source, false), countSolutions(source, true));
    }
}
