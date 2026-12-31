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

    @Test
    public void initializerTargetSubtypingAndImportsPreserveHint() {
        String path = Path.of("literal-extra.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();

        var initBad = Analysis.of(uri, path, "val -> double = 10.0\n", p -> Optional.empty());
        assertEquals(1, initBad.diagnostics().size());
        var initErr = initBad.diagnostics().getFirst();
        assertEquals(0, initErr.getRange().getStart().getLine());
        assertTrue(initErr.getMessage(), initErr.getMessage().contains("TDouble"));
        assertTrue(initErr.getMessage(), initErr.getMessage().contains("'10.0e0'"));

        var subBad = Analysis.of(uri, path, "abstract A -> double\na : A -> 10.0\n", p -> Optional.empty());
        assertEquals(1, subBad.diagnostics().size());
        var subErr = subBad.diagnostics().getFirst();
        assertEquals(1, subErr.getRange().getStart().getLine());
        assertTrue(subErr.getMessage(), subErr.getMessage().contains("Improper target subtyping for clafer 'a'"));
        assertTrue(subErr.getMessage(), subErr.getMessage().contains("'10.0e0'"));

        Path mainPath = Path.of("literal-main.cfr").toAbsolutePath();
        var imported = Analysis.of(mainPath.toUri().toString(), mainPath.toString(),
                "//# OPTIONS --import=literal-part.cfr\nA\n",
                p -> p.endsWith("literal-part.cfr") ? Optional.of("val -> double\n[ val = 10.0 ]\n") : Optional.empty());
        assertEquals(1, imported.diagnostics().size());
        var impErr = imported.diagnostics().getFirst();
        assertTrue(impErr.getMessage(), impErr.getMessage().contains("literal-part.cfr:2:3"));
        assertTrue(impErr.getMessage(), impErr.getMessage().contains("'10.0e0'"));
    }
}
