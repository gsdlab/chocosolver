package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloySourceCaptureTest {
    private static ToIr.Result read(String source) { return ToIr.toIr(ModelFiles.of("model.cfr", source)); }

    @Test public void modelsWithoutBindingsKeepTheLegacyIr() {
        for (String source : List.of("A ?\nB ?\n[ some A => no B ]\n",
                "// let in a comment\nA ?\nB ?\n[ some A => no B ]\n",
                "s -> string = \"let\"\nA ?\nB ?\n[ some A => no B ]\n")) {
            var legacy = ToIr.toIr(source, ToIr.LetMode.SUBSTITUTE);
            var checked = read(source);
            assertEquals(List.of(), checked.messages());
            assertEquals(legacy.model(), checked.model());
            assertEquals(legacy.scopes(), checked.scopes());
        }
    }

    @Test public void sourceEntryPointKeepsCapturedValuesForTheEncoder() throws Exception {
        for (String source : List.of("v -> integer\n[ let old = v.dref in X (old = 1) ]\n",
                "A *\n[ let old = A in #old = 2 ]\n",
                "[ let old = noclafer in X no old ]\n")) {
            var result = read(source);
            assertEquals(source, List.of(), result.messages());
            assertEquals(ToIr.toIr(source).model(), result.model());
            assertTrue(ExplicitPrinter.print(result.model()).contains("let "));
        }
    }
}
