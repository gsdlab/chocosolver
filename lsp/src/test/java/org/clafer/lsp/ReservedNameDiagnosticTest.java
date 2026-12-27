package org.clafer.lsp;

import java.nio.file.Path;
import java.util.Optional;
import org.eclipse.lsp4j.DiagnosticSeverity;
import org.eclipse.lsp4j.Position;
import org.junit.Test;
import static org.junit.Assert.*;

public class ReservedNameDiagnosticTest {
    @Test public void diagnosticsPointAtTheCollidingName() {
        Path path = Path.of("reserved-names.cfr").toAbsolutePath();
        for (String source : new String[]{"abstract Grid<W, H>\n", "Problem\n  ref -> bv32\n  [ ref = 1 ]\n"}) {
            var analysis = Analysis.of(path.toUri().toString(), path.toString(), source, p -> Optional.empty());
            assertEquals(1, analysis.diagnostics().size());
            var error = analysis.diagnostics().getFirst();
            assertEquals(DiagnosticSeverity.Error, error.getSeverity());
            boolean template = source.startsWith("abstract");
            assertEquals(new Position(template ? 0 : 1, template ? 14 : 2), error.getRange().getStart());
            assertEquals(new Position(template ? 0 : 1, template ? 15 : 5), error.getRange().getEnd());
            assertTrue(error.getMessage(), error.getMessage().contains(template
                    ? "reserved LTL temporal operator (Weak Until)" : "reserved for reference dereferencing"));
        }
    }
}
