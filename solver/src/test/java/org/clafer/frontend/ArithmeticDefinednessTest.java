package org.clafer.frontend;

import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

/** D3 requires defined arithmetic for every actual quantified member. */
public class ArithmeticDefinednessTest {
    private static void check(String source, int expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "arithmetic.cfr-scope")
                .applyTo(Scope.defaultScope(2).toScope(), ast.model()).toBuilder()
                .intLow(-2).intHigh(2);
        for (var option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            int count = 0;
            while (solver.find()) {
                assertTrue(source + "\n" + option, ++count <= expected);
            }
            assertEquals(source + "\n" + option, expected, count);
        }
    }

    @Test(timeout = 60000) public void emptyQuantifiersDoNotRequireDefinedBodies() throws Exception {
        for (String op : List.of("/", "%")) {
            for (String quantifier : List.of("all", "no", "lone", "some", "one")) {
                check("x -> integer = 0\ny -> integer ?\n[ no y ]\n[ " + quantifier
                        + " a : y | a.dref = 1 " + op + " x ]\n",
                        quantifier.equals("some") || quantifier.equals("one") ? 0 : 1);
            }
        }
    }

    @Test(timeout = 60000) public void zeroNumeratorsStillRequireNonzeroDivisors() throws Exception {
        for (String op : List.of("/", "%")) {
            check("[ 0 " + op + " 0 = 0 ]\n", 0);
            check("a -> integer ?\n[ no a ]\n[ a " + op + " 0 = 0 ]\n", 0);
            check("x -> integer\n[ 0 " + op + " x = 0 ]\n", 4);
            check("x -> integer = 0\n[ 0 " + op + " x = 0 ]\n", 0);
            check("x -> integer = 0\ny ?\n  [ 0 " + op + " x = 0 ]\n[ no y ]\n", 1);
        }
    }

    @Test(timeout = 60000) public void everyPresentMemberMustHaveADefinedBody() throws Exception {
        for (String op : List.of("/", "%")) {
            for (String quantifier : List.of("all", "no", "lone", "some", "one")) {
                check("x -> integer = 0\ny -> integer = 0\n[ " + quantifier
                        + " a : y | a.dref = 0 " + op + " x ]\n", 0);
            }
            // A defined existential witness does not excuse an undefined member.
            check("y -> integer 2\n[ y = 0, 1 ]\n[ some a : y | 0 " + op + " a = 0 ]\n", 0);
        }
    }

    @Test(timeout = 60000) public void nestedAndDisjointQuantifiersRespectMembership() throws Exception {
        for (String op : List.of("/", "%")) {
            String prefix = "x -> integer = 0\ny ?\nz\n[ no y ]\n";
            check(prefix + "[ all a : y | all b : z | 1 " + op + " x = 0 ]\n", 1);
            check(prefix + "[ all a : z | all b : y | 1 " + op + " x = 0 ]\n", 1);
            check(prefix + "[ all a; b : y | 1 " + op + " x = 0 ]\n", 1);
            check("x -> integer = 0\ny\n[ all disj a; b : y | 1 " + op + " x = 0 ]\n", 1);
            // Leaving an empty quantifier must restore the enclosing guard.
            check(prefix + "[ (all a : y | 1 " + op + " x = 0) && 0 " + op + " x = 0 ]\n", 0);
        }
    }

    @Test(timeout = 60000) public void quantifiedMembersKeepDefinedSignedResults() throws Exception {
        for (String op : List.of("/", "%")) {
            for (int numerator : new int[]{-2, 0, 2}) {
                check("x -> integer\ny -> integer ?\n[ all a : y | a = " + numerator
                        + " " + op + " x ]\n", 9);
                for (int divisor : new int[]{-2, -1, 1, 2}) {
                    int result = op.equals("/") ? numerator / divisor : numerator % divisor;
                    check("x -> integer = " + divisor + "\ny -> integer\n[ all a : y | a = "
                            + numerator + " " + op + " x ]\n[ y = " + result + " ]\n", 1);
                }
            }
        }
    }

    @Test(timeout = 60000) public void booleanOperatorsAndConditionalsRemainStrict() throws Exception {
        for (String op : List.of("/", "%")) {
            String undefined = "0 " + op + " x = 0";
            for (String formula : List.of("!(" + undefined + ")", "(some y) || " + undefined,
                    "(no y) => " + undefined, "if some y then 1 = 1 else " + undefined,
                    "(if some y then 0 else 0 " + op + " x) = 0", "0 * (1 " + op + " x) = 0")) {
                check("x -> integer = 0\ny\n[ " + formula + " ]\n", 0);
            }
        }
    }

    @Test(timeout = 60000) public void decimalDivisionUsesTheSameQuantifierGuard() throws Exception {
        check("x -> decimal = 0.0\ny ?\n[ no y ]\n[ all a : y | 1.0 / x = 0.0 ]\n", 1);
        check("x -> decimal = 0.0\ny\n[ all a : y | 0.0 / x = 0.0 ]\n", 0);
    }

    private static void checkAssertions(String source, Set<Integer> expectedFailures) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "assertions.cfr-scope")
                .applyTo(Scope.defaultScope(2).toScope(), ast.model()).toBuilder()
                .intLow(-2).intHigh(2);
        var assertions = List.of(ast.assertions());
        for (var option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, ast.assertions(), option);
            Set<Integer> failures = new HashSet<>();
            while (solver.find()) {
                for (var assertion : solver.failedAssertions()) {
                    failures.add(assertions.indexOf(assertion));
                }
                assertTrue(source, solver.instanceCount() <= assertions.size());
            }
            assertEquals(source + "\n" + option, expectedFailures, failures);
        }
    }

    @Test(timeout = 60000) public void undefinedAssertionsProduceCounterexamples() throws Exception {
        for (String op : List.of("/", "%")) {
            checkAssertions("assert [ 0 " + op + " 0 = 0 ]\n", Set.of(0));
            checkAssertions("x -> integer = 0\nassert [ 0 " + op + " x = 0 ]\n", Set.of(0));
            checkAssertions("x -> integer = 1\nassert [ 0 " + op + " x = 0 ]\n", Set.of());
            checkAssertions("x -> integer = 0\nassert [ 0 " + op + " x = 1 ]\n"
                    + "assert [ x = 1 ]\nassert [ x = 0 ]\n", Set.of(0, 1));
            checkAssertions("a -> integer ?\n[ no a ]\nassert [ a " + op + " 0 = 0 ]\n", Set.of(0));
        }
        checkAssertions("x -> decimal = 0.0\nassert [ 0.0 / x = 0.0 ]\n", Set.of(0));
    }

    @Test(timeout = 60000) public void assertionsPreserveVacuityAndStrictConditionals() throws Exception {
        for (String op : List.of("/", "%")) {
            checkAssertions("x -> integer = 0\ny ?\n[ no y ]\n"
                    + "assert [ all a : y | 1 " + op + " x = 0 ]\n", Set.of());
            checkAssertions("x -> integer = 0\ny\nassert [ all a : y | 0 " + op + " x = 0 ]\n", Set.of(0));
            checkAssertions("x -> integer = 0\ny\nassert [ if some y then 1 = 1 else 0 "
                    + op + " x = 0 ]\n", Set.of(0));
        }
    }
}
