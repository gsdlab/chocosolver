package org.clafer.lsp;

import java.nio.file.Path;
import java.util.List;
import java.util.Optional;
import org.eclipse.lsp4j.DocumentSymbol;
import org.eclipse.lsp4j.Location;
import org.eclipse.lsp4j.Position;
import org.junit.Test;
import static org.junit.Assert.*;

public class IndexedSequencesLspTest {

    @Test
    public void validIndexedAndParameterizedModelHasOutlineNavigationHoverAndZeroDiagnostics() {
        String source = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Word<N>
                    bit[N] ?
                    for i in 0..N-1
                        [ bit[i] || !bit[i] ]
                w : Word<4>
                """;
        String path = Path.of("indexed.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        Analysis analysis = Analysis.of(uri, path, source, p -> Optional.empty());
        assertEquals(List.of(), analysis.diagnostics());

        // Outline shows template params, array dimensions, and static for loop.
        List<DocumentSymbol> outline = analysis.outline();
        assertEquals(2, outline.size());
        assertEquals("Word<N>", outline.get(0).getName());
        assertEquals("bit[N]", outline.get(0).getChildren().get(0).getName());
        assertTrue(outline.get(0).getChildren().get(1).getName().startsWith("for i in "));

        // Go-to-definition and hover on template parameter N inside bit[N].
        Position nUse = new Position(2, 8);
        Optional<Location> nDef = analysis.index().definition(nUse);
        assertTrue("Expected definition for template parameter N", nDef.isPresent());
        assertEquals(1, nDef.get().getRange().getStart().getLine());
        Optional<String> nHover = analysis.index().hover(nUse);
        assertTrue(nHover.isPresent());
        assertTrue(nHover.get(), nHover.get().contains("parameter N of Word"));

        // Go-to-definition and hover on loop variable i inside [ bit[i] ... ].
        Position iUse = new Position(4, 14);
        Optional<Location> iDef = analysis.index().definition(iUse);
        assertTrue("Expected definition for loop variable i", iDef.isPresent());
        assertEquals(3, iDef.get().getRange().getStart().getLine());
        Optional<String> iHover = analysis.index().hover(iUse);
        assertTrue(iHover.isPresent());
        assertTrue(iHover.get(), iHover.get().contains("for i in "));

        // References for loop variable i include its declaration and both uses.
        List<Location> iRefs = analysis.index().references(iUse, true);
        assertEquals(3, iRefs.size());

        // Go-to-definition on indexed clafer name 'bit' inside bit[i] jumps to bit[N].
        Position bitUse = new Position(4, 11);
        Optional<Location> bitDef = analysis.index().definition(bitUse);
        assertTrue("Expected definition for indexed clafer bit", bitDef.isPresent());
        assertEquals(2, bitDef.get().getRange().getStart().getLine());

        // Go-to-definition on template instantiation 'Word' in w : Word<4> jumps to abstract Word<N>.
        Position wordUse = new Position(5, 5);
        Optional<Location> wordDef = analysis.index().definition(wordUse);
        assertTrue("Expected definition for Word<4>", wordDef.isPresent());
        assertEquals(1, wordDef.get().getRange().getStart().getLine());

        // Completion inside the for-loop body offers both loop variable i and template parameter N.
        List<String> labels = analysis.index().completion(new Position(4, 10), analysis.index()).stream()
                .map(Index.Completion::label).toList();
        assertTrue("Completion should include loop var i: " + labels, labels.contains("i"));
        assertTrue("Completion should include template param N: " + labels, labels.contains("N"));
    }

    @Test
    public void outOfBoundsIndexReportsPositionedDiagnosticInLsp() {
        String source = """
                a[3] ?
                [ a[5] ]
                """;
        String path = Path.of("oob.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        Analysis analysis = Analysis.of(uri, path, source, p -> Optional.empty());
        assertEquals(1, analysis.diagnostics().size());
        var diag = analysis.diagnostics().getFirst();
        assertEquals(1, diag.getRange().getStart().getLine());
        assertTrue(diag.getMessage(), diag.getMessage().contains("out of bounds"));
    }

    @Test
    public void referencesAndRenameCoverAllIndexedElementsAndMonomorphs() {
        String source = """
                abstract Word<N>
                    bit[N] ?
                w1 : Word<4>
                w2 : Word<8>
                [ w1.bit[0] && w2.bit[1] ]
                a[3] ?
                [ a[0] && a[1] && a[2] ]
                """;
        String path = Path.of("refs.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        Analysis analysis = Analysis.of(uri, path, source, p -> Optional.empty());
        assertEquals(List.of(), analysis.diagnostics());

        // References on Word include declaration + both Word<4> and Word<8>.
        Position wordDecl = new Position(0, 10);
        List<Location> wordRefs = analysis.index().references(wordDecl, true);
        assertEquals("Expected decl + 2 instantiations for Word: " + wordRefs, 3, wordRefs.size());

        // References on bit include declaration + uses across both monomorphs.
        Position bitDecl = new Position(1, 5);
        List<Location> bitRefs = analysis.index().references(bitDecl, true);
        assertEquals("Expected decl + 2 uses for bit: " + bitRefs, 3, bitRefs.size());

        // References and rename on indexed clafer `a` include declaration + all 3 indexed uses.
        Position aDecl = new Position(5, 0);
        List<Location> aRefs = analysis.index().references(aDecl, true);
        assertEquals("Expected decl + 3 uses for a: " + aRefs, 4, aRefs.size());
        Location aDef = analysis.index().definition(new Position(6, 10)).orElseThrow();
        List<Location> aRename = analysis.index().renameOccurrences(aDef);
        assertEquals("Expected rename to cover decl + all 3 uses: " + aRename, 4, aRename.size());
    }

    @Test
    public void groupCardinalityBindsOuterTemplateParamWhenInnerShadows() {
        String source = """
                abstract Outer<N>
                    abstract 1..N Inner<N>
                        x[N] ?
                    in1 : Inner<2>
                o : Outer<3>
                """;
        String path = Path.of("shadow-gcard.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        Analysis analysis = Analysis.of(uri, path, source, p -> Optional.empty());
        assertEquals(List.of(), analysis.diagnostics());

        // `N` in `1..N` (line 1, col 16) refers to Outer's N (line 0), not Inner's shadowing N (line 1).
        Optional<Location> gcardNDef = analysis.index().definition(new Position(1, 16));
        assertTrue(gcardNDef.isPresent());
        assertEquals(0, gcardNDef.get().getRange().getStart().getLine());
        // `N` in `x[N]` (line 2, col 10) refers to Inner's N (line 1).
        Optional<Location> innerNDef = analysis.index().definition(new Position(2, 10));
        assertTrue(innerNDef.isPresent());
        assertEquals(1, innerNDef.get().getRange().getStart().getLine());
    }

    @Test
    public void claferUseTypeParameterNavigatesToTemplateParam() {
        String source = """
                abstract RowT
                    c[2] -> integer
                abstract UseBox<T>
                    `T
                ub : UseBox<RowT>
                """;
        String path = Path.of("use-param.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        Analysis analysis = Analysis.of(uri, path, source, p -> Optional.empty());
        assertEquals(List.of(), analysis.diagnostics());

        Position tUse = new Position(3, 5);
        Optional<Location> tDef = analysis.index().definition(tUse);
        assertTrue("Expected definition for `T parameter", tDef.isPresent());
        assertEquals(2, tDef.get().getRange().getStart().getLine());
        Optional<String> tHover = analysis.index().hover(tUse);
        assertTrue(tHover.isPresent());
        assertTrue(tHover.get(), tHover.get().contains("parameter T of UseBox"));
        List<Location> tRefs = analysis.index().references(tUse, true);
        assertEquals(2, tRefs.size());
    }

    @Test
    public void b9GroupCardExcludesOwnTypeParamsAndAfterDotMatchesIndexedAndTemplateApps() {
        String gcardSource = """
                abstract Outer<N>
                    abstract 1..N Inner<M>
                        x[M] ?
                    in1 : Inner<2>
                o : Outer<3>
                """;
        String path = Path.of("b9-gcard.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        Analysis gcardAnalysis = Analysis.of(uri, path, gcardSource, p -> Optional.empty());
        assertEquals(List.of(), gcardAnalysis.diagnostics());

        // Inside `1..N` (line 1, col 16), Outer's `N` is in scope but Inner's own `M` must NOT be offered.
        List<String> gcardCompletions = gcardAnalysis.index()
                .completion(new Position(1, 16), gcardAnalysis.index()).stream()
                .map(Index.Completion::label).toList();
        assertTrue("Outer param N should be in scope inside groupCard: " + gcardCompletions,
                gcardCompletions.contains("N"));
        assertFalse("Inner param M must NOT be in scope inside its own groupCard: " + gcardCompletions,
                gcardCompletions.contains("M"));
        // Inside `x[M]` (line 2, col 10), Inner's `M` IS in scope.
        List<String> bodyCompletions = gcardAnalysis.index()
                .completion(new Position(2, 10), gcardAnalysis.index()).stream()
                .map(Index.Completion::label).toList();
        assertTrue("Inner param M should be in scope inside body: " + bodyCompletions,
                bodyCompletions.contains("M"));

        // AfterDot completion for `row[0].` and `Word<4>.` (both valid and broken-while-typing documents)
        String dotValid = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Word<N>
                    bit[N] ?
                w : Word<4>
                row[2]
                    val -> integer
                [ row[0].val = 1 ]
                [ some Word<4>.bit[0] ]
                """;
        String dotPath = Path.of("b9-dot.cfr").toAbsolutePath().toString();
        String dotUri = Path.of(dotPath).toUri().toString();
        Analysis knownAnalysis = Analysis.of(dotUri, dotPath, dotValid, p -> Optional.empty());
        assertEquals(List.of(), knownAnalysis.diagnostics());

        // Valid document: cursor right after `row[0].` (line 6, col 9) and `Word<4>.` (line 7, col 15)
        List<String> rowDotValid = knownAnalysis.index()
                .completion(new Position(6, 9), knownAnalysis.index()).stream()
                .map(Index.Completion::label).toList();
        assertTrue("row[0]. should complete val: " + rowDotValid, rowDotValid.contains("val"));
        List<String> wordDotValid = knownAnalysis.index()
                .completion(new Position(7, 15), knownAnalysis.index()).stream()
                .map(Index.Completion::label).toList();
        assertTrue("Word<4>. should complete bit: " + wordDotValid, wordDotValid.contains("bit"));

        // Broken-while-typing document using `known` index: `[ row[0].` and `[ Word<4>.`
        String dotTyping = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Word<N>
                    bit[N] ?
                w : Word<4>
                row[2]
                    val -> integer
                [ row[0].
                [ Word<4>.
                """;
        Analysis typingAnalysis = Analysis.of(dotUri, dotPath, dotTyping, p -> Optional.empty());
        List<String> rowDotTyping = typingAnalysis.index()
                .completion(new Position(6, 9), knownAnalysis.index()).stream()
                .map(Index.Completion::label).toList();
        assertTrue("Typing row[0]. should complete val: " + rowDotTyping, rowDotTyping.contains("val"));
        List<String> wordDotTyping = typingAnalysis.index()
                .completion(new Position(7, 10), knownAnalysis.index()).stream()
                .map(Index.Completion::label).toList();
        assertTrue("Typing Word<4>. should complete bit: " + wordDotTyping, wordDotTyping.contains("bit"));
    }

    @Test
    public void emptySliceBindingsAndAdjacentBracketHintInLsp() {
        String valid = """
                //# OPTIONS --minint=0 --maxint=5
                a[3] -> integer
                    [ this >= 0 && this <= 2 ]
                for i in 0..2
                    [ all x : a[0..i-1] | x.dref != a[i].dref ]
                [ let x = a[1..0] in (some x => x.dref = 0) ]
                abstract Wd<N>
                    t[N] -> integer
                    [ all x : t | x.dref >= 0 ]
                w : Wd<0>
                """;
        String path = Path.of("empty-slice-lsp.cfr").toAbsolutePath().toString();
        String uri = Path.of(path).toUri().toString();
        Analysis ok = Analysis.of(uri, path, valid, p -> Optional.empty());
        assertEquals(List.of(), ok.diagnostics());

        Analysis diag1 = Analysis.of(uri, path, "a -> integer[ this > 3 ]\n", p -> Optional.empty());
        assertFalse(diag1.diagnostics().isEmpty());
        assertTrue(diag1.diagnostics().get(0).getMessage().contains("add a space before '['"));

        Analysis diag2 = Analysis.of(uri, path, "a -> integer = 3[ this = 3 ]\n", p -> Optional.empty());
        assertFalse(diag2.diagnostics().isEmpty());
        assertTrue(diag2.diagnostics().get(0).getMessage().contains("add a space before '['"));
    }
}
