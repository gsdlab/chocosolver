package org.clafer.frontend;

import java.util.List;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Test;
import static org.junit.Assert.*;

public class LetCaptureTest {
    static String golden(String extension) throws java.io.IOException {
        try (var in = LetCaptureTest.class.getResourceAsStream("/let-capture/let_binding" + extension)) {
            assertNotNull("let capture golden " + extension, in);
            return new String(in.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8);
        }
    }

    @Test public void booleanBindingsCannotBeNavigated() {
        var read = ToIr.toIr("A\n[ let yes = (some A) in some yes.parent ]\n", ToIr.LetMode.CAPTURE);
        assertTrue(read.messages().toString(), read.messages().stream()
                .anyMatch(m -> m.contains("Cannot navigate from a Boolean expression")));
    }

    @Test public void captureIsTheDefaultAndPreservesScopeHints() {
        String source = "A *\n[ let old = A in #old = 2 ]\n[ let unused = 1 / 0 in 1 = 1 ]\n";
        var legacy = ToIr.toIr(source);
        var substitute = ToIr.toIr(source, ToIr.LetMode.SUBSTITUTE);
        var capture = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), legacy.messages());
        assertEquals(List.of(), capture.messages());
        assertEquals(legacy.model(), capture.model());
        assertEquals(legacy.scopes(), substitute.scopes());
        assertEquals(legacy.scopes(), capture.scopes());
        assertFalse(ExplicitPrinter.print(substitute.model()).contains("let "));
        String printed = ExplicitPrinter.print(capture.model());
        assertTrue(printed, printed.contains("let old = A in"));
        assertTrue(printed, printed.contains("1 / 0"));
    }

    @Test public void capturedBindingsRoundTripThroughExplicitAndCoreForms() {
        var read = ToIr.toIr("P\n  x -> integer = let this_ = this in #this_\n"
                + "  assert [ let old = this in some old ]\n", ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), read.messages());
        for (var model : List.of(read.model(), ToCore.toCore(read.model(), "model.cfr"))) {
            String printed = ExplicitPrinter.print(model, false);
            var parsed = ExplicitParser.parse(printed);
            assertEquals(printed, List.of(), parsed.diagnostics());
            assertEquals(printed, ExplicitPrinter.print(parsed.model(), false));
        }
    }

    @Test public void explicitSomeStillRejectsABooleanAndUnusedBindingsAreResolved() {
        assertFalse(ToIr.toIr("[ let yes = (1 = 1) in some yes ]\n", ToIr.LetMode.CAPTURE).messages().isEmpty());
        assertFalse(ToIr.toIr("[ let bad = unknown in 1 = 1 ]\n", ToIr.LetMode.CAPTURE).messages().isEmpty());
        assertFalse(ToIr.toIr("[ let bad = unknown in 1 = 1 ]\n").messages().isEmpty());
    }

    @Test public void alloyEncodesRetainedBindings() throws Exception {
        var read = ToIr.toIr("A\n[ initially (let old = A in X some old) ]\n");
        assertEquals(List.of(), read.messages());
        String code = AlloyGenerator.generate(read.model(), Map.of("A", 1L), 2, true, false);
        assertTrue(code, code.contains("capture_"));
    }
    @Test public void scopeHintsOnlyExpandBindingsInTheSameState() {
        for (String source : List.of("A *\n[ let old = A in #old = 3 ]\n",
                "A *\n[ initially (let old = A in X #old = 3) ]\n",
                "A *\n[ all a : A | let old = a in #old = 1 ]\n",
                "A *\n[ let old = A in let old = noclafer in no old ]\n")) {
            var capture = ToIr.toIr(source);
            var substitute = ToIr.toIr(source, ToIr.LetMode.SUBSTITUTE);
            assertEquals(source, List.of(), capture.messages());
            assertEquals(source, capture.scopes(), substitute.scopes());
        }
        var temporal = ToIr.toIr("A *\n[ initially (let old = A in X #old = 3) ]\n");
        assertEquals(Long.valueOf(1), temporal.scopes().orElseThrow().clafers().get("A"));
    }

}
