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
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/** Nested constraints apply only to live instances of their owner (#239). */
public class NestedConstraintGuardTest {
    private static final List<String> CONTRADICTIONS = List.of("this != this", "this not in this");

    private static void check(String source, Set<String> expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "guard.cfr-scope")
                .applyTo(Scope.defaultScope(2).toScope(), ast.model());
        for (var option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            Set<String> actual = new HashSet<>();
            while (solver.find()) {
                assertTrue(source, solver.instanceCount() <= expected.size());
                actual.add(Arrays.stream(solver.instance().getTopClafers())
                        .map(c -> c.getType().getName()).sorted().collect(Collectors.joining(",")));
            }
            assertEquals(source + "\n" + option, expected, actual);
        }
        try (var z3 = new Z3Backend(input)) {
            int count = 0;
            while (z3.nextInstance() != null) assertTrue(source, ++count <= expected.size());
            assertEquals("Z3: " + source, expected.size(), count);
        }
    }

    @Test(timeout = 60000)
    public void contradictoryOptionalConstraintsPreserveTheAbsentInstance() throws Exception {
        for (String body : CONTRADICTIONS) {
            check("Opt ?\n  [ " + body + " ]\n", Set.of(""));
            check("Opt 0..2\n  [ " + body + " ]\n", Set.of(""));
            check("Opt ?\n  [ " + body + " ]\n[ no Opt ]\n", Set.of(""));
        }
    }

    @Test(timeout = 60000)
    public void contradictoryPresentConstraintsStillRejectInstances() throws Exception {
        for (String body : CONTRADICTIONS) {
            check("Opt\n  [ " + body + " ]\n", Set.of());
            check("Opt ?\n  [ " + body + " ]\n[ some Opt ]\n", Set.of());
        }
    }

    @Test(timeout = 60000)
    public void absentParentsGuardTheirMandatoryChildren() throws Exception {
        for (String body : List.of("this != parent.a", "parent.a != this", "this not in parent.a")) {
            String source = "P ?\n  a\n    [ " + body + " ]\n";
            check(source, Set.of(""));
            check(source + "[ some P ]\n", Set.of());
        }
    }

    @Test(timeout = 60000)
    public void inheritedAndUpcastContextsKeepTheirGuards() throws Exception {
        for (String body : CONTRADICTIONS) {
            check("abstract A\n  [ " + body + " ]\nOpt : A ?\n", Set.of(""));
        }
        for (String body : List.of("this != A", "A != this", "this not in A")) {
            String source = "abstract A\nOpt : A ?\n  [ " + body + " ]\n";
            check(source, Set.of(""));
            check(source + "[ some Opt ]\n", Set.of());
        }
    }

    @Test(timeout = 60000)
    public void satisfiedConstraintsAllowBothPresenceAndAbsence() throws Exception {
        for (String body : List.of("this = this", "this in this")) {
            check("Opt ?\n  [ " + body + " ]\n", Set.of("", "Opt"));
        }
        for (String body : List.of("this != (Opt -- this)", "(Opt -- this) != this",
                "this not in (Opt -- this)")) {
            check("Opt ?\n  [ " + body + " ]\n", Set.of("", "Opt"));
        }
    }

    @Test(timeout = 60000)
    public void unsatAnalysisTreatsAbsentOwnersAsSatisfyingTheirConstraints() throws Exception {
        for (String body : CONTRADICTIONS) {
            var input = ToIr.toIr("Opt ?\n  [ " + body + " ]\n");
            assertEquals(List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(List.of(), ast.diagnostics());
            var scope = Scope.defaultScope(1);
            var result = ClaferCompiler.compileUnsat(ast.model(), scope).minUnsat();
            assertNotNull(result);
            assertEquals(Set.of(), result.getFst());
            assertEquals(0, result.getSnd().getTopClafers().length);
            assertEquals(Set.of(), ClaferCompiler.compileUnsat(ast.model(), scope).unsatCore());
        }
    }
}
