package org.clafer.frontend;

import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

/** A partial arithmetic expression only constrains instances of its context. */
public class RemainderContextTest {
    private static Set<String> instances(String source, ClaferOption option) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "remainder.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                .intLow(-5).intHigh(5);
        var solver = ClaferCompiler.compile(ast.model(), scope, option);
        Set<String> result = new HashSet<>();
        while (solver.find()) {
            assertTrue("Unexpected extra solutions", solver.instanceCount() < 100);
            result.add(Arrays.stream(solver.instance().getTopClafers())
                    .map(c -> c.getType().getName() + "=" + c.getRef())
                    .sorted().collect(Collectors.joining(",")));
        }
        return result;
    }

    private static void check(String source, Set<String> expected) throws Exception {
        for (var option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertEquals(source + "\n" + option, expected, instances(source, option));
        }
    }

    @Test(timeout = 60000) public void absentReferenceDoesNotRequireANonzeroDivisor() throws Exception {
        check("x -> integer = 0\ny -> integer ?\n  [ this = 1 % x ]\n[ no y ]\n", Set.of("x=0"));
    }

    @Test(timeout = 60000) public void absentParentAndInheritedContextRemainPossible() throws Exception {
        check("x -> integer = 0\nowner ?\n  y -> integer\n    [ this = 1 % x ]\n[ no owner ]\n",
                Set.of("x=0"));
        check("x -> integer = 0\nabstract Result\n  y -> integer\n    [ this = 1 % x ]\n"
                + "owner : Result ?\n[ no owner ]\n", Set.of("x=0"));
    }

    @Test(timeout = 60000) public void presenceRetainsExactlyTheDefinedSignedRemainders() throws Exception {
        for (int numerator : new int[]{-5, 5}) {
            String source = "x -> integer\n  [ this >= -2 && this <= 2 ]\ny -> integer ?\n"
                    + "  [ this = " + numerator + " % x ]\n[ (some y) <=> x != 0 ]\n";
            Set<String> expected = new HashSet<>();
            for (int divisor = -2; divisor <= 2; divisor++) {
                expected.add("x=" + divisor + (divisor == 0 ? "" : ",y=" + (numerator % divisor)));
            }
            check(source, expected);
        }
    }

    @Test(timeout = 60000) public void presentContextStillRejectsZeroDivisors() throws Exception {
        check("x -> integer = 0\ny -> integer\n  [ this = 1 % x ]\n", Set.of());
        check("x -> integer = 0\ny -> integer ?\n  [ this = 1 % x ]\n[ y ]\n", Set.of());
    }
}
