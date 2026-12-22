package org.clafer.lsp;

import java.nio.file.Path;
import java.util.List;
import java.util.Optional;
import org.eclipse.lsp4j.DiagnosticSeverity;
import org.eclipse.lsp4j.Position;
import org.junit.Test;
import static org.junit.Assert.*;

public class PrecedenceDiagnosticTest {
    @Test public void warningHasAnExactRangeAndGroupingClearsIt() {
        String path = Path.of("precedence.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        var analysis = Analysis.of(uri, path, "A\n[ 1+1,3 = 5 ]\n", p -> Optional.empty());
        assertEquals(1, analysis.diagnostics().size());
        var warning = analysis.diagnostics().getFirst();
        assertEquals(DiagnosticSeverity.Warning, warning.getSeverity());
        assertEquals(new Position(1, 5), warning.getRange().getStart());
        assertEquals(new Position(1, 6), warning.getRange().getEnd());
        assertEquals("clafer", warning.getSource());
        assertEquals(List.of(), Analysis.of(uri, path, "A\n[ 1+(1,3) = 5 ]\n",
                p -> Optional.empty()).diagnostics());
    }

    @Test public void importedWarningsKeepTheFileAndSourcePosition() {
        Path path = Path.of("precedence-main.cfr").toAbsolutePath();
        var analysis = Analysis.of(path.toUri().toString(), path.toString(),
                "//# OPTIONS --import=precedence-part.cfr\nA\n",
                p -> p.endsWith("precedence-part.cfr") ? Optional.of("[ 1+1,3 = 5 ]\n") : Optional.empty());
        assertEquals(1, analysis.diagnostics().size());
        var warning = analysis.diagnostics().getFirst();
        assertEquals(DiagnosticSeverity.Warning, warning.getSeverity());
        assertTrue(warning.getMessage(), warning.getMessage().contains("precedence-part.cfr:1:6"));
    }
}
