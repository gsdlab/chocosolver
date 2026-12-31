package org.clafer;

import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.frontend.ToIr;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import static org.junit.Assert.*;

public class StringReferenceConcatenationTest {
    private static Set<String> words(String source) {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var built = ToAst.toAst(input.model());
        assertEquals(List.of(), built.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "strings.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), built.model());
        var word = built.model().getChildren().stream().filter(c -> c.getName().equals("word")).findFirst().orElseThrow();
        var solver = ClaferCompiler.compile(built.model(), scope);
        Set<String> actual = new HashSet<>();
        while (solver.find()) {
            assertTrue(actual.add((String) solver.instance().getTopClafers(word)[0].getRef()));
            assertTrue(actual.size() <= 4);
        }
        return actual;
    }

    @Test(timeout = 15000) public void directAndInheritedReferencesKeepAllConcatenations() {
        for (String declarations : List.of("a -> string\nb -> string\n",
                "abstract Letter -> string\na : Letter\nb : Letter\n")) {
            String source = declarations + """
                    word -> string
                    [ a = "" || a = "a" ]
                    [ b = "b" || b = "cc" ]
                    [ word = a + b ]
                    """;
            assertEquals(Set.of("b", "cc", "ab", "acc"), words(source));
            assertEquals(Set.of(), words(source + "[ word = \"zz\" ]\n"));
        }
    }

    @Test(timeout = 10000) public void chainedReferencesAndLiteralsPreserveOrder() {
        assertEquals(Set.of("abx"), words("""
                a -> string = "a"
                b -> string = "b"
                word -> string
                [ word = a + b + "x" ]
                """));
    }
}
