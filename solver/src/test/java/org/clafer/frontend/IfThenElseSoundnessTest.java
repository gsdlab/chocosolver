package org.clafer.frontend;

import java.util.List;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regressions for boolean if/then/else constraints over equality and inequality
 * tests (#284).
 */
public class IfThenElseSoundnessTest {

    private static int countChoco(String source, ClaferOption option) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "ite.cfr-scope")
                .applyTo(Scope.defaultScope(2).intLow(0).intHigh(2).toScope(), ast.model());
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

    private static void assertMatchesZ3(String source, int expectedCount) throws Exception {
        int z3Count = countZ3(source);
        assertEquals("Z3 count for:\n" + source, expectedCount, z3Count);
        for (ClaferOption option : List.of(
                ClaferOption.Default,
                ClaferOption.Default.basicOptimizations(),
                ClaferOption.Basic)) {
            int chocoCount = countChoco(source, option);
            assertEquals("Choco-solver (" + option + ") count for:\n" + source, expectedCount, chocoCount);
        }
    }

    @Test(timeout = 60000)
    public void issue284MinimalContradictionIsUnsat() throws Exception {
        String source = """
                Opt
                  x
                  [ if this = this then this != this else this = this ]
                """;
        assertMatchesZ3(source, 0);
    }

    @Test(timeout = 60000)
    public void iteContradictionAndTautologyOverSelfEquality() throws Exception {
        assertMatchesZ3("""
                Opt
                  x
                  [ if this != this then this = this else this != this ]
                """, 0);
        assertMatchesZ3("""
                Opt
                  x
                  [ if this = this then this = this else this != this ]
                """, 1);
        assertMatchesZ3("""
                Opt
                  x
                  [ if this != this then this != this else this = this ]
                """, 1);
    }

    @Test(timeout = 60000)
    public void iteOverNonConstantSetEqualityAndInequality() throws Exception {
        assertMatchesZ3("""
                abstract T
                T1 : T
                T2 : T
                a -> T ?
                b -> T ?
                [ if a.ref = b.ref then a.ref != b.ref else a.ref = b.ref ]
                """, 0);
        // 3 choices for a ({}, T1, T2) x 3 choices for b ({}, T1, T2) = 9 instances
        assertMatchesZ3("""
                abstract T
                T1 : T
                T2 : T
                a -> T ?
                b -> T ?
                [ if a.ref = b.ref then a.ref = b.ref else a.ref != b.ref ]
                """, 9);
        assertMatchesZ3("""
                abstract T
                T1 : T
                T2 : T
                a -> T ?
                b -> T ?
                [ if a.ref != b.ref then a.ref = b.ref else a.ref != b.ref ]
                """, 0);
        assertMatchesZ3("""
                abstract T
                T1 : T
                T2 : T
                a -> T ?
                b -> T ?
                [ if a.ref != b.ref then a.ref != b.ref else a.ref = b.ref ]
                """, 9);
    }

    @Test(timeout = 60000)
    public void iteOverStringsAndNestedIfThenElse() throws Exception {
        assertMatchesZ3("""
                flag ?
                s -> string ?
                [ s.ref = "a" || s.ref = "b" || no s ]
                [ if some flag then s.ref = "a" else no s ]
                """, 2);
        assertMatchesZ3("""
                flag ?
                Opt
                  x
                  [ if some flag then (if this = this then this != this else this = this) else this = this ]
                """, 1);
    }

    @Test(timeout = 60000)
    public void iteOverMixedAndDoubleInequalitySetTests() throws Exception {
        // Mixed: if flag then x != 1 else x = 2
        // flag present (x in {0, 2}): 2 instances; flag absent (x = 2): 1 instance -> 3 total.
        assertMatchesZ3("""
                flag ?
                x -> integer
                [ x >= 0 && x <= 2 ]
                [ if some flag then x != 1 else x = 2 ]
                """, 3);

        // Mixed: if flag then x = 1 else x != 2
        // flag present (x = 1): 1 instance; flag absent (x in {0, 1}): 2 instances -> 3 total.
        assertMatchesZ3("""
                flag ?
                x -> integer
                [ x >= 0 && x <= 2 ]
                [ if some flag then x = 1 else x != 2 ]
                """, 3);

        // Both NotEqual: if flag then x != 1 else x != 2
        // flag present (x in {0, 2}): 2 instances; flag absent (x in {0, 1}): 2 instances -> 4 total.
        assertMatchesZ3("""
                flag ?
                x -> integer
                [ x >= 0 && x <= 2 ]
                [ if some flag then x != 1 else x != 2 ]
                """, 4);

        // Both Equal (still eligible for AST rewrite): if flag then x = 1 else x = 2
        assertMatchesZ3("""
                flag ?
                x -> integer
                [ x >= 0 && x <= 2 ]
                [ if some flag then x = 1 else x = 2 ]
                """, 2);
    }

    @Test(timeout = 60000)
    public void iteOverRefEqualityAndCardinalityTests() throws Exception {
        // Valid rewrite case: if flag then x.ref = 1 else no x
        // flag present: x=1 (1); flag absent: no x (1) -> 2 total.
        assertMatchesZ3("""
                flag ?
                x -> integer ?
                [ x.ref >= 0 && x.ref <= 2 ]
                [ if some flag then x.ref = 1 else no x ]
                """, 2);

        // Invalid rewrite case (else is #x != 0): if flag then x.ref = 1 else some x
        // flag present: x=1 (1); flag absent: x in {0,1,2} (3) -> 4 total.
        assertMatchesZ3("""
                flag ?
                x -> integer ?
                [ x.ref >= 0 && x.ref <= 2 ]
                [ if some flag then x.ref = 1 else some x ]
                """, 4);

        // Invalid rewrite case (then is !=): if flag then x.ref != 1 else no x
        // flag present: no x or x in {0,2} (3); flag absent: no x (1) -> 4 total.
        assertMatchesZ3("""
                flag ?
                x -> integer ?
                [ x.ref >= 0 && x.ref <= 2 ]
                [ if some flag then x.ref != 1 else no x ]
                """, 4);
    }

    @Test(timeout = 60000)
    public void iteOverComparisonPresenceMembershipAndNegatedContext() throws Exception {
        assertMatchesZ3("""
                n -> integer
                [ n >= 0 && n <= 2 ]
                [ if n < 2 then n >= 2 else n < 2 ]
                """, 0);
        assertMatchesZ3("""
                n -> integer
                [ n >= 0 && n <= 2 ]
                [ if n < 2 then n < 2 else n >= 2 ]
                """, 3);
        assertMatchesZ3("""
                x ?
                [ if some x then no x else some x ]
                """, 0);
        assertMatchesZ3("""
                x ?
                [ if some x then some x else no x ]
                """, 2);
        assertMatchesZ3("""
                A 2
                s -> A ?
                [ if s.ref in A then s.ref not in A else s.ref in A ]
                """, 0);
        assertMatchesZ3("""
                flag ?
                Opt
                  x
                  [ some flag <=> (if this = this then this != this else this = this) ]
                """, 1);
        assertMatchesZ3("""
                Opt ?
                  x
                  [ if this = this then this != this else this = this ]
                """, 1);
    }
}
