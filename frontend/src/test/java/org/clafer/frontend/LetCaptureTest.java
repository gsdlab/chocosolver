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

    private static String alloy(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        return AlloyGenerator.generate(input.model(), input.scopes().orElseThrow().clafers(), 3, true, false);
    }

    @Test public void singletonCapturesNeedNoPaddingOrEqualityGuard() throws Exception {
        for (String source : List.of(
                "v -> integer\n[ let old = v.dref in X (old = 1) ]\n",
                "P 2\n  v -> integer\n  [ let old = v.dref in X (old = 1) ]\n",
                "v -> integer ?\n[ let old = v + 1 in X (old = 1) ]\n",
                "a -> integer\nb -> integer\n[ let old = (if some a then a.dref else b.dref) in X (old = 1) ]\n",
                "P\n  C\n  [ let old = C.parent in X (some old) ]\n")) {
            String code = alloy(source);
            assertTrue(code, code.contains("some  capture_"));
            assertFalse(code, code.contains(" + root") || code.contains(" - root") || code.contains(" & Int"));
        }
    }

    @Test public void optionalAndMultivaluedCapturesKeepPadding() throws Exception {
        for (String source : List.of(
                "v -> integer ?\n[ let old = v.dref in X no old ]\n",
                "v -> integer 2\n[ let old = v.dref in X (#old = 2) ]\n",
                "P ?\n  v -> integer\n[ let old = P.v.dref in X no old ]\n")) {
            String code = alloy(source);
            assertTrue(code, code.contains(" + root") && code.contains(" - root"));
        }
    }

    @Test public void nativeAliasesShareArithmeticAndRetainMutableDependencies() throws Exception {
        String code = alloy("v -> integer\n[ let old = v.dref in X "
                + "(let adjusted = old + 1 in (if adjusted > 2 then adjusted = 3 else adjusted = 2)) ]\n");
        assertTrue(code, code.contains("(let capture_"));
        assertEquals(code, 1, code.split("\\.plus\\[", -1).length - 1);
        String sameState = alloy("v -> integer ?\n[ let old = v.dref in no old || X some v ]\n");
        assertTrue(sameState, sameState.contains("(let capture_"));
        assertFalse(sameState, sameState.contains(" + root"));
        String nested = alloy("v -> integer\n[ let a = v.dref in let b = a in X (b = 1) ]\n");
        assertTrue(nested, nested.contains("(let capture_") && nested.contains("some  capture_"));
    }

}
