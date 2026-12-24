package org.clafer.lsp;

import java.nio.file.Path;
import java.util.List;
import java.util.Optional;
import org.eclipse.lsp4j.DiagnosticSeverity;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * LSP diagnostics for {@code decimal} vs {@code double} literal mismatches.
 */
public class LiteralTypeDiagnosticTest {

    @Test
    public void doubleWithDecimalLiteralEmitsActionableDiagnosticAndClearsWithExponent() {
        String path = Path.of("double-literal.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();

        var bad = Analysis.of(uri, path, "val -> double\n[ val = 10.0 ]\n", p -> Optional.empty());
        assertEquals(1, bad.diagnostics().size());
        var error = bad.diagnostics().getFirst();
        assertEquals(DiagnosticSeverity.Error, error.getSeverity());
        assertEquals("clafer", error.getSource());
        assertEquals(1, error.getRange().getStart().getLine());
        assertTrue(error.getMessage(), error.getMessage().contains("TDouble"));
        assertTrue(error.getMessage(), error.getMessage().contains("scientific notation"));
        assertTrue(error.getMessage(), error.getMessage().contains("'10.0e0'"));

        var fixed = Analysis.of(uri, path, "val -> double\n[ val = 10.0e0 ]\n", p -> Optional.empty());
        assertEquals(List.of(), fixed.diagnostics());
    }

    @Test
    public void decimalWithDoubleLiteralEmitsActionableDiagnosticAndClearsWithoutExponent() {
        String path = Path.of("decimal-literal.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();

        var bad = Analysis.of(uri, path, "val -> decimal\n[ val = 1.0e1 ]\n", p -> Optional.empty());
        assertEquals(1, bad.diagnostics().size());
        var error = bad.diagnostics().getFirst();
        assertEquals(DiagnosticSeverity.Error, error.getSeverity());
        assertEquals("clafer", error.getSource());
        assertEquals(1, error.getRange().getStart().getLine());
        assertTrue(error.getMessage(), error.getMessage().contains("TDecimal"));
        assertTrue(error.getMessage(), error.getMessage().contains("TDouble"));
        assertTrue(error.getMessage(), error.getMessage().contains("'10.0'"));

        var fixed = Analysis.of(uri, path, "val -> decimal\n[ val = 10.0 ]\n", p -> Optional.empty());
        assertEquals(List.of(), fixed.diagnostics());
    }
}
