package org.clafer.frontend;

import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.AstPrinter;
import org.clafer.ast.Asts;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.ig.ClaferModel.StringValue;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

public class StringLiteralValueTest {
    @Test public void richLiteralsDecodeExactlyOnceAndAgreeWithZ3() throws Exception {
        for (String value : List.of("", "ax", "\"quoted\"", "a\"b", "a\\b", "a\nb", "a\tb", "\\n")) {
            String literal = "\"" + value.replace("\\", "\\\\").replace("\"", "\\\"")
                    .replace("\n", "\\n").replace("\t", "\\t") + "\"";
            assertValues("s -> string = " + literal + "\n", Set.of(value));
        }
    }

    @Test public void concatenationAndEmptyStringUseCharacterValues() throws Exception {
        assertValues("s -> string = \"a\" + \"x\"\n[ s = \"ax\" ]\n", Set.of("ax"));
        assertValues("s -> string = \"\" + \"x\"\n[ s = \"x\" ]\n", Set.of("x"));
        assertValues("s -> string = \"a\\n\" + \"b\"\n", Set.of("a\nb"));
        assertValues("s -> string\n[ s = \"ax\", \"bx\" ]\n", Set.of());
    }

    @Test public void explicitStringsAndPrintedApiValuesRoundTrip() throws Exception {
        for (String value : List.of("", "ax", "\"quoted\"", "a\\b", "a\nb", "é")) {
            var model = Asts.newModel();
            var s = model.addChild("s").refTo(Asts.StringType).withCard(1, 1);
            s.addConstraint(Asts.equal(Asts.joinRef(Asts.$this()), Asts.constant(value)));
            String printed = AstPrinter.print(model);
            var parsed = ToAst.parse(printed);
            assertEquals(printed, List.of(), parsed.diagnostics());
            assertEquals(printed, AstPrinter.print(parsed.model()));
            var solver = ClaferCompiler.compile(parsed.model(), Scope.defaultScope(1)
                    .stringLength(16).charLow('\u0001').charHigh('\u00ff'));
            assertTrue(printed, solver.find());
            assertEquals(value, solver.instance().getTopClafers()[0].getRef());
            assertFalse(solver.find());
        }
    }

    private static void assertValues(String source, Set<String> expected) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var built = ToAst.toAst(input.model());
        assertEquals(source, List.of(), built.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "strings.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), built.model()).toBuilder()
                .charLow('\u0001').charHigh('\u00ff').toScope();
        var solver = ClaferCompiler.compile(built.model(), scope);
        Set<String> choco = new HashSet<>();
        while (solver.find()) {
            assertTrue(source, choco.add((String) solver.instance().getTopClafers()[0].getRef()));
            assertTrue(source, choco.size() <= expected.size());
        }
        assertEquals(source, expected, choco);
        Set<String> z3 = new HashSet<>();
        try (var backend = new Z3Backend(input)) {
            for (var instance = backend.nextInstance(); instance != null; instance = backend.nextInstance()) {
                assertTrue(source, z3.add(((StringValue) instance.model().topLevel().getFirst().value()).value()));
                assertTrue(source, z3.size() <= expected.size());
            }
        }
        assertEquals(source, expected, z3);
    }
}
