package org.clafer.lsp;

import java.nio.file.Path;
import java.util.List;
import java.util.Optional;
import org.eclipse.lsp4j.Position;
import org.junit.Test;
import static org.junit.Assert.*;

public class IndexFoldTest {
    @Test public void indexBinderSupportsNavigationAndHover() {
        Path path = Path.of("fold.cfr").toAbsolutePath();
        String source = "c[3] ?\n[ all i in 0..2 | c[i] ]\n";
        var analysis = Analysis.of(path.toUri().toString(), path.toString(), source, p -> Optional.empty());
        assertEquals(List.of(), analysis.diagnostics());
        Position use = new Position(1, 20);
        var definition = analysis.index().definition(use).orElseThrow();
        assertEquals(new Position(1, 6), definition.getRange().getStart());
        assertTrue(analysis.index().hover(use).orElseThrow().contains("all i in 0..2"));
        assertEquals(2, analysis.index().references(use, true).size());
    }
}
