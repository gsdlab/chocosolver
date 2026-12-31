package org.clafer.lsp;

import static org.junit.Assert.*;

import java.util.List;
import org.eclipse.lsp4j.Diagnostic;
import org.eclipse.lsp4j.Hover;
import org.eclipse.lsp4j.HoverParams;
import org.eclipse.lsp4j.Position;
import org.eclipse.lsp4j.TextDocumentIdentifier;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;

public class BitVecLspTest {

    private ServerHarness h;

    @Before
    public void start() throws Exception {
        h = new ServerHarness();
    }

    @After
    public void stop() throws Exception {
        h.close();
    }

    @Test
    public void validBitVecModelHasNoDiagnosticsAndSupportsHover() throws Exception {
        h.initialize();
        String uri = "file:///tmp/bv.cfr";
        h.open(uri, "inp -> bv64\n[ let m = inp & 0xF in rotl(inp, m) = 0x1234 ]\n");
        List<Diagnostic> ds = h.nextDiagnostics(uri).getDiagnostics();
        assertEquals(ds.toString(), List.of(), ds);

        Hover hover = h.server.getTextDocumentService()
                .hover(new HoverParams(new TextDocumentIdentifier(uri), new Position(1, 11))).get();
        assertNotNull(hover);
        assertTrue(hover.getContents().getRight().getValue(),
                hover.getContents().getRight().getValue().contains("inp -> bv64"));
    }

    @Test
    public void widthMismatchReportsDiagnosticInLsp() throws Exception {
        h.initialize();
        String uri = "file:///tmp/bv-bad.cfr";
        h.open(uri, "a -> bv8\nb -> bv16\n[ a + b = 0 ]\n");
        List<Diagnostic> ds = h.nextDiagnostics(uri).getDiagnostics();
        assertEquals(1, ds.size());
        assertTrue(ds.getFirst().getMessage(), ds.getFirst().getMessage().contains("width mismatch"));
    }
}
