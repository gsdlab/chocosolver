package org.clafer.frontend;

import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/** Empty disjoint binding domains still obey the individual quantifier's identity. */
public class DisjointQuantifierConformanceTest {
    private static final List<String> QUANTIFIERS = List.of("all", "no", "lone", "one", "some");

    @Test(timeout = 60000) public void boundedDomainsAgreeWithIndependentBindingCounts() throws Exception {
        for (int size = 0; size <= 3; size++) {
            for (int locals = 1; locals <= 3; locals++) {
                for (boolean disjoint : List.of(false, true)) {
                    int bindings = 1;
                    for (int i = 0; i < locals; i++) bindings *= disjoint ? Math.max(0, size - i) : size;
                    for (boolean body : List.of(false, true)) {
                        for (String quantifier : QUANTIFIERS) {
                            String names = String.join("; ", List.of("x", "y", "z").subList(0, locals));
                            String source = "A " + size + "\n[ " + quantifier + (disjoint ? " disj " : " ")
                                    + names + " : A | x " + (body ? "=" : "!=") + " x ]\n";
                            agrees(source, truth(quantifier, bindings, body), false);
                        }
                    }
                }
            }
        }
    }

    @Test(timeout = 60000) public void scalarAndOptionalDomainsRespectVacuityAcrossBackends() throws Exception {
        for (String quantifier : QUANTIFIERS) {
            boolean empty = truth(quantifier, 0, false);
            // 'this' compiles as a scalar; A and optional A exercise set domains.
            agrees("A\n  [ " + quantifier + " disj x; y : this | x != y ]\n", empty, true);
            agrees("A\n  [ " + quantifier + " disj x; y : this | x = y ]\n", empty, true);
            agrees("A\n  [ " + quantifier + " x; y : this | x = y ]\n", truth(quantifier, 1, true), true);
            agrees("A ?\n[ " + quantifier + " disj x; y : A | x != y ]\n", empty, true);
            agrees("A\n  [ " + quantifier + " x : this | x = x ]\n", truth(quantifier, 1, true), true);
        }
        // Reduced from eShopTaxRulesDead: the uniqueness condition is vacuous
        // when only one EnumerationLiteral can exist, including through inheritance.
        agrees("abstract Literal\n  name -> string\nL : Literal\n[ L.name = \"City\" ]\n"
                + "[ all disj x; y : Literal | x.name != y.name ]\n", true, true);
        agrees("A 2\n  name -> string\n[ A.name = \"City\" ]\n"
                + "[ all disj x; y : A | x.name != y.name ]\n", false, true);
    }

    @Test(timeout = 60000) public void variableDomainsEnumerateExactlyTheAllowedCardinalities() throws Exception {
        for (String quantifier : QUANTIFIERS) {
            for (boolean body : List.of(false, true)) {
                String source = "A 0..3\n[ " + quantifier + " disj x; y : A | x "
                        + (body ? "=" : "!=") + " x ]\n";
                Set<Integer> expected = new HashSet<>();
                for (int size = 0; size <= 3; size++) {
                    if (truth(quantifier, size * (size - 1), body)) expected.add(size);
                }
                var input = ToIr.toIr(source);
                assertEquals(source, List.of(), input.messages());
                var ast = ToAst.toAst(input.model());
                assertEquals(source, List.of(), ast.diagnostics());
                var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "quantifiers.cfr-scope")
                        .applyTo(Scope.defaultScope(1).toScope(), ast.model());
                var choco = ClaferCompiler.compile(ast.model(), scope);
                Set<Integer> actual = new HashSet<>();
                while (choco.find()) assertTrue(source, actual.add(choco.instance().getTopClafers().length));
                assertEquals(source, expected, actual);
                try (var z3 = new Z3Backend(input)) {
                    actual.clear();
                    org.clafer.ig.Solution.Instance instance;
                    while ((instance = z3.nextInstance()) != null) {
                        assertTrue(source, actual.add(instance.model().traverse().size()));
                    }
                    assertEquals(source, expected, actual);
                }
            }
        }
    }

    private static boolean truth(String quantifier, int bindings, boolean body) {
        int satisfying = body ? bindings : 0;
        return switch (quantifier) {
            case "all" -> satisfying == bindings;
            case "no" -> satisfying == 0;
            case "lone" -> satisfying <= 1;
            case "one" -> satisfying == 1;
            case "some" -> satisfying > 0;
            default -> throw new AssertionError(quantifier);
        };
    }

    private static void agrees(String source, boolean expected, boolean alloy) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        for (var option : List.of(ClaferOption.Default, ClaferOption.Default.basicOptimizations(),
                ClaferOption.Default.basicSymmetryBreaking(), ClaferOption.Basic)) {
            var ast = ToAst.toAst(input.model());
            assertEquals(source, List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "quantifiers.cfr-scope")
                    .applyTo(Scope.defaultScope(1).toScope(), ast.model());
            assertEquals(source + "\n" + option, expected, ClaferCompiler.compile(ast.model(), scope, option).find());
        }
        try (var z3 = new Z3Backend(input)) {
            assertEquals(source, expected, z3.nextInstance() != null);
        }
        if (alloy) {
            // Two-state stuttering avoids Pardinus's existing trivial-UNSAT
            // one-state-bound failure; these source models are static.
            var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
            assertEquals(source, expected, Z3TemporalConformanceTest.alloy(translation.code(), 4, 2).next().isPresent());
        }
    }
}
