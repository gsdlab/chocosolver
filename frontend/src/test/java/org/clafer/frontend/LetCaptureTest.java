package org.clafer.frontend;

import java.util.List;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Test;
import static org.junit.Assert.*;

public class LetCaptureTest {
    @Test public void booleanBindingsCannotBeNavigated() {
        var read = ToIr.toIr("A\n[ let yes = (some A) in some yes.parent ]\n", ToIr.LetMode.CAPTURE);
        assertTrue(read.messages().toString(), read.messages().stream()
                .anyMatch(m -> m.contains("Cannot navigate from a Boolean expression")));
    }

    @Test public void captureIsOptInAndPreservesScopeHints() {
        String source = "A *\n[ let old = A in #old = 2 ]\n[ let unused = 1 / 0 in 1 = 1 ]\n";
        var legacy = ToIr.toIr(source);
        var substitute = ToIr.toIr(source, ToIr.LetMode.SUBSTITUTE);
        var capture = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), legacy.messages());
        assertEquals(List.of(), capture.messages());
        assertEquals(legacy.model(), substitute.model());
        assertEquals(legacy.scopes(), substitute.scopes());
        assertEquals(legacy.scopes(), capture.scopes());
        assertFalse(ExplicitPrinter.print(legacy.model()).contains("let("));
        String printed = ExplicitPrinter.print(capture.model());
        assertTrue(printed, printed.contains("let(old, A,"));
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
        assertEquals(List.of(), ToIr.toIr("[ let bad = unknown in 1 = 1 ]\n").messages());
    }

    @Test public void alloyRejectsRetainedBindingsInsteadOfSubstituting() throws Exception {
        var read = ToIr.toIr("A\n[ initially (let old = A in X some old) ]\n", ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), read.messages());
        var error = assertThrows(AlloyGenerator.UnsupportedModel.class,
                () -> AlloyGenerator.generate(read.model(), Map.of("A", 1L), 2, true, false));
        assertTrue(error.getMessage(), error.getMessage().contains("let"));
    }
}
