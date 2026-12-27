package org.clafer.lsp;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import java.util.List;
import org.eclipse.lsp4j.CompletionItem;
import org.eclipse.lsp4j.Diagnostic;
import org.eclipse.lsp4j.Hover;
import org.eclipse.lsp4j.HoverParams;
import org.eclipse.lsp4j.Location;
import org.eclipse.lsp4j.Position;
import org.eclipse.lsp4j.TextDocumentIdentifier;
import org.junit.After;
import org.junit.Before;
import org.junit.Test;

/**
 * LSP hover, completion, navigation, and diagnostics for {@code inverse(r)},
 * {@code closure(r)}, and {@code rclosure(r)}.
 */
public class RelationalOperatorsLspTest {

    private ServerHarness h;

    @Before
    public void start() throws Exception {
        h = new ServerHarness();
        h.initialize();
    }

    @After
    public void stop() throws Exception {
        h.close();
    }

    @Test
    public void validRelationalModelSupportsHoverDefinitionAndCompletion() throws Exception {
        String uri = "file:///tmp/rel.cfr";
        String model = """
                abstract Person
                  friend -> Person *
                  [ all p : Person | p in this.inverse(friend) ]
                  [ this not in this.closure(friend) ]
                  [ this in this.rclosure(friend) ]
                """;
        h.open(uri, model);
        List<Diagnostic> ds = h.nextDiagnostics(uri).getDiagnostics();
        assertEquals(ds.toString(), List.of(), ds);

        // Hover on `inverse`
        Hover invHover = h.server.getTextDocumentService()
                .hover(new HoverParams(new TextDocumentIdentifier(uri), new Position(2, 33))).get();
        assertNotNull(invHover);
        assertTrue(invHover.getContents().getRight().getValue(),
                invHover.getContents().getRight().getValue().contains("inverse(r)"));

        // Hover on `closure`
        Hover cloHover = h.server.getTextDocumentService()
                .hover(new HoverParams(new TextDocumentIdentifier(uri), new Position(3, 24))).get();
        assertNotNull(cloHover);
        assertTrue(cloHover.getContents().getRight().getValue(),
                cloHover.getContents().getRight().getValue().contains("closure(r)"));

        // Hover on `rclosure`
        Hover rcloHover = h.server.getTextDocumentService()
                .hover(new HoverParams(new TextDocumentIdentifier(uri), new Position(4, 20))).get();
        assertNotNull(rcloHover);
        assertTrue(rcloHover.getContents().getRight().getValue(),
                rcloHover.getContents().getRight().getValue().contains("rclosure(r)"));

        // Hover and go-to-definition on `friend` inside `inverse(friend)`
        Hover argHover = h.server.getTextDocumentService()
                .hover(new HoverParams(new TextDocumentIdentifier(uri), new Position(2, 41))).get();
        assertNotNull(argHover);
        assertTrue(argHover.getContents().getRight().getValue(),
                argHover.getContents().getRight().getValue().contains("friend -> Person"));

        List<? extends Location> defs = h.definition(uri, 2, 41);
        assertEquals(1, defs.size());
        assertEquals(1, defs.getFirst().getRange().getStart().getLine());

        // Completion after `this.` offers `inverse`, `closure`, and `rclosure`
        h.change(uri, model.replace("[ this in this.rclosure(friend) ]", "[ this. ]"));
        h.nextDiagnostics(uri);
        List<String> labels = h.completion(uri, 4, 9).stream().map(CompletionItem::getLabel).toList();
        assertTrue(labels.toString(), labels.contains("friend") && labels.contains("inverse")
                && labels.contains("closure") && labels.contains("rclosure"));
    }

    @Test
    public void invalidRelationalUsageReportsDiagnosticInLsp() throws Exception {
        String uri = "file:///tmp/rel-bad.cfr";
        h.open(uri, "abstract Person\n  age -> integer\nP : Person\n[ some P.inverse(age) ]\n");
        List<Diagnostic> ds = h.nextDiagnostics(uri).getDiagnostics();
        assertEquals(1, ds.size());
        assertTrue(ds.getFirst().getMessage(), ds.getFirst().getMessage().contains("primitive reference"));
    }
}
