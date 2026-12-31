package org.clafer.frontend;

import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

public class CountComprehensionConformanceTest {
    @Test public void countPredicateIsPortable() throws Exception {
        var input = ToIr.toIr("abstract Item\n  active ?\na[3] : Item\n[ (count x : Item where x.active) = 2 ]\n");
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(3).intLow(-8).intHigh(8).toScope(), ast.model());
        var choco = ClaferCompiler.compile(ast.model(), scope);
        int n = 0;
        while (choco.find() && n <= 3) n++;
        assertEquals(3, n);
        try (var z3 = new Z3Backend(input)) {
            n = 0;
            while (z3.nextInstance() != null && n <= 3) n++;
            assertEquals(3, n);
        }
        var alloy = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 3);
        var session = Z3TemporalConformanceTest.alloy(alloy.code(), 6, 3);
        n = 0;
        while (session.next().isPresent() && n <= 3) n++;
        assertEquals(3, n);
    }

    @Test public void unsupportedBackendsKeepTheoryDiagnostics() {
        for (String type : List.of("real", "bv8")) {
            var input = ToIr.toIr("A\n  n -> " + type + "\ntotal -> " + type
                    + " = (sum x : A where some x | x.n)\n");
            assertEquals(List.of(), input.messages());
            assertFalse(ToAst.toAst(input.model()).diagnostics().isEmpty());
            assertThrows(AlloyGenerator.UnsupportedModel.class, () ->
                    AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2));
        }
    }
}
