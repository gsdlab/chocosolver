package org.clafer.z3;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.util.List;
import java.util.Map;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3BoundedValidationTest {
    @Test public void inconclusiveFeasibilityCannotReportAVacuousPass() throws Exception {
        var input = ToIr.toIr("A ?\n[ G F some A ]\nassert [ 1 = 1 ]\n");
        assertEquals(List.of(), input.messages());
        var options = new Z3Options(Map.of(), null, null, 0, 1, 10000, false, false, 256, 2);
        try (var backend = new Z3Backend(input, options);
                var output = new ByteArrayOutputStream(); var stream = new PrintStream(output)) {
            var io = new Repl.Io(null, stream, stream);
            assertEquals(List.of(Z3Backend.AssertionStatus.HOLDS), backend.checkAssertions().stream()
                    .map(Z3Backend.AssertionResult::status).toList());
            assertThrows(Z3Backend.Inconclusive.class, () -> backend.checkStatus(io, null, shown -> {}));
            assertFalse(output.toString(), output.toString().contains("vacuously"));
            assertFalse(output.toString(), output.toString().contains("Assertion holds"));
        }
    }

    @Test public void selectingNoAssertionDoesNotCheckFeasibility() throws Exception {
        var input = ToIr.toIr("A ?\n[ G F some A ]\nassert [ 1 = 1 ]\n");
        var options = new Z3Options(Map.of(), null, null, 0, 1, 10000, false, false, 256, 2);
        try (var backend = new Z3Backend(input, options);
                var output = new ByteArrayOutputStream(); var stream = new PrintStream(output)) {
            assertEquals(0, backend.checkStatus(new Repl.Io(null, stream, stream), 100, shown -> {}));
            assertEquals("", output.toString());
        }
    }
}
