package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Frontend tests for compile-time indexed finite sequences ({@code T[N]},
 * {@code T[H][W]}), static {@code for}/{@code if} elaboration, slices and
 * wildcards, and size-/type-parameterized abstract clafers
 * ({@code abstract Word<N>}, {@code abstract Grid<H, W, T>}).
 */
public class IndexedSequencesTest {

    @Test
    public void indexedClaferDeclarationsAndExplicitRoundTrip() {
        String source = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Digit -> integer
                    [ this >= 1 && this <= 9 ]
                cell[2][3] : Digit
                [ cell[0][0] = 1 ]
                [ cell[1][2] = 9 ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        for (int r = 0; r < 2; r++) {
            for (int c = 0; c < 3; c++) {
                assertTrue("Missing cell_" + r + "_" + c + " in:\n" + explicit,
                        explicit.contains("cell_" + r + "_" + c));
            }
        }
        assertTrue(explicit.contains("cell_0_0"));
        assertTrue(explicit.contains("cell_1_2"));
        // Explicit output must compile cleanly back to itself.
        ToIr.Result roundTrip = ToIr.toIr(explicit);
        assertEquals(List.of(), roundTrip.messages());
        assertEquals(explicit, ExplicitPrinter.print(roundTrip.model(), false));
        // Must not emit spurious '__' warnings on generated names.
        Syntax.Model expanded = StaticExpansion.expand(ClaferParser.parse(source).model()).model();
        assertEquals("", Warnings.of(res, expanded, false));
    }

    @Test
    public void slicesWildcardsPartialAndBareReferences() {
        String source = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Digit -> integer
                    [ this >= 1 && this <= 9 ]
                cell[3][3] : Digit
                for r in 0..2
                    [ #(cell[r][0..2].dref) = 3 ]
                    [ #(cell[r][*].dref) = 3 ]
                    [ #(cell[r].dref) = 3 ]
                for c in 0..2
                    [ #(cell[*][c].dref) = 3 ]
                [ #cell = 9 ]
                [ #(cell[*][*]) = 9 ]
                [ #(cell[0..1][1..2].dref) >= 1 ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit.contains("cell_0_0"));
        assertTrue(explicit.contains("cell_2_2"));
    }

    @Test
    public void nestedIndexedClafersWithoutCommonSuperDistributeJoin() {
        String source = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Digit -> integer
                    [ this >= 1 && this <= 9 ]
                row[3]
                    c[3] : Digit
                    [ #(c[0..2].dref) = 3 ]
                for j in 0..2
                    [ #(row[0..2].c[j].dref) = 3 ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit.contains("row_0"));
        assertTrue(explicit.contains("row_2"));
    }

    @Test
    public void parameterizedAbstractClafersDeduplicateCanonicalArgs() {
        String source = """
                abstract Word<N>
                    bit[N] ?
                    [ some bit ]
                a : Word<4>
                b : Word<2 + 2>
                c : Word<8>
                [ all w : Word<4> | #w.bit >= 1 ]
                [ a.bit[0] <=> b.bit[0] ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        // Word<4> and Word<2 + 2> must share a single monomorphized abstract Word_4.
        assertTrue(explicit, explicit.contains("abstract 0..* Word_4"));
        assertTrue(explicit, explicit.contains("abstract 0..* Word_8"));
        assertFalse(explicit, explicit.contains("Word_4_1"));
        assertTrue(explicit, explicit.contains("a : Word_4"));
        assertTrue(explicit, explicit.contains("b : Word_4"));
        assertTrue(explicit, explicit.contains("c : Word_8"));
    }

    @Test
    public void typeParameterizedGridAndNestedTemplateApp() {
        String source = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Digit -> integer
                    [ this >= 1 && this <= 9 ]
                abstract Word<N>
                    bit[N] ?
                abstract Grid<R, C, T>
                    c[R][C] : T
                abstract SquareGrid<N, T> : Grid<N, N, T>
                    for i in 0..N-1
                        [ #(c[i][0..N-1].dref) = N ]
                abstract Box<T>
                    item : T
                board : SquareGrid<3, Digit>
                boxed : Box<Word<4>>
                [ board.c[0][2] = 5 ]
                [ boxed.item.bit[3] ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit, explicit.contains("abstract 0..* Grid_3_3_Digit"));
        assertTrue(explicit, explicit.contains("abstract 0..* SquareGrid_3_Digit : Grid_3_3_Digit"));
        assertTrue(explicit, explicit.contains("abstract 0..* Box_Word_4"));
    }

    @Test
    public void nestedTemplatesAndInheritedNestedTemplates() {
        String source = """
                abstract Outer<N>
                    abstract Inner<M>
                        slot[N][M] ?
                    in1 : Inner<N + 1>
                abstract SubOuter<N> : Outer<N>
                    in2 : Inner<2>
                    in3 : Outer<N>.Inner<3>
                o : Outer<2>
                s : SubOuter<2>
                [ o.in1.slot[1][2] ]
                [ s.in2.slot[0][1] ]
                [ s.in3.slot[1][2] ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void recursiveTemplateWithStaticIfBaseCaseAndSelfReference() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Chain<N>
                    val -> integer = N
                    if N > 1
                        tail : Chain<N - 1>
                abstract SelfRef<N>
                    bit[N] ?
                    peer -> SelfRef<N> ?
                head : Chain<4>
                s : SelfRef<3>
                [ head.val = 4 ]
                [ head.tail.val = 3 ]
                [ head.tail.tail.val = 2 ]
                [ head.tail.tail.tail.val = 1 ]
                [ s.bit[2] ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void forwardReferencesWorkInAnyOrder() {
        String source = """
                [ a.bit[2] ]
                [ x[1] = 3 ]
                a : Word<4>
                x[2] -> integer
                abstract Word<N>
                    bit[N] ?
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void parameterizedCardinalitiesAndGroupCardinalities() {
        String source = """
                abstract Item
                item[5] : Item
                abstract Bag<S>
                    1..S choice
                        itemOpt[S] ?
                    exact -> Item S
                    bounded -> Item 1..S
                    exprCard -> Item (S - 1)
                    openHigh -> Item S..*
                b : Bag<3>
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit, explicit.contains("1..3 choice"));
        assertTrue(explicit, explicit.contains("exact -> Item 3..3"));
        assertTrue(explicit, explicit.contains("bounded -> Item 1..3"));
        assertTrue(explicit, explicit.contains("exprCard -> Item 2..2"));
        assertTrue(explicit, explicit.contains("openHigh -> Item 3..*"));
    }

    @Test
    public void staticIfElseIfEmptyLoopsEmptySlicesAndNegativeLoopBounds() {
        String source = """
                //# OPTIONS --minint=-5 --maxint=10
                a[4] -> integer
                for i in 0..3
                    if i = 0
                        [ a[i] = 1 ]
                    else if i = 1
                        [ a[i] = 2 ]
                    else
                        [ a[i] = i + 1 ]
                for empty in 5..2
                    [ a[99] = 0 ]
                for d in -1..1
                    [ a[0] != d - 3 ]
                for i in 0..3
                    [ !(a[i] in a[0..i-1]) ]
                zero[0] ?
                [ no zero ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void loopAndTemplateVarShadowingAndMemberNamesAfterDot() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Box<N>
                    N_copy -> integer = N
                    a[N] -> integer
                    [ all N : a | N >= 0 ]
                b : Box<3>
                Holder
                    i -> integer = 7
                for i in 0..2
                    [ Holder.i = 7 ]
                    [ let i = 9 in b.a[0] <= i ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void backwardCompatibilityForContextualForNoLayoutAndComparisons() {
        // Clafer literally named 'for' still works.
        assertEquals(List.of(), ToIr.toIr("for ?\n[ for ]\n").messages());
        assertEquals(List.of(), ToIr.toIr("for -> integer = 3\n").messages());
        assertEquals(List.of(), ToIr.toIr("for 2\n").messages());
        // Comparisons with and without spaces around '<' and '>' still parse as comparisons.
        String cmp = """
                //# OPTIONS --minint=0 --maxint=10
                a -> integer
                b -> integer
                c -> integer
                d -> integer
                [ a < b && c > d ]
                [ a<b && c>d ]
                [ a<b ]
                """;
        assertEquals(List.of(), ToIr.toIr(cmp).messages());
        // --no-layout sibling constraints immediately after clafer headers still parse cleanly.
        String noLayout = "//# OPTIONS --no-layout\nabstract A { b [ b ] }\nC : A [ some C ]\ncell[2] -> integer [ cell[0] = 1 ]\n";
        assertEquals(List.of(), ToIr.toIr(noLayout).messages());
    }

    @Test
    public void crossFileImportOfParameterizedTemplates() throws Exception {
        Path dir = Files.createTempDirectory("clafer-templates");
        try {
            Path lib = dir.resolve("grid.cfr");
            Files.writeString(lib, """
                    abstract Word<N>
                        bit[N] ?
                    abstract Grid<R, C, T>
                        cell[R][C] : T
                    """);
            Path main = dir.resolve("main.cfr");
            Files.writeString(main, """
                    //# OPTIONS --import=grid.cfr --minint=0 --maxint=9
                    abstract Digit -> integer
                        [ this >= 1 && this <= 9 ]
                    g : Grid<2, 2, Digit>
                    w : Word<4>
                    [ g.cell[0][1] = 7 ]
                    [ w.bit[3] ]
                    """);
            ToIr.Result res = ToIr.read(main.toString());
            assertEquals(List.of(), res.messages());
        } finally {
            for (Path p : Files.list(dir).toList()) {
                Files.deleteIfExists(p);
            }
            Files.deleteIfExists(dir);
        }
    }

    @Test
    public void compilerOutputsWorkForIndexedAndParameterizedModels() throws Exception {
        Path dir = Files.createTempDirectory("clafer-cmd-indexed");
        try {
            Path model = dir.resolve("model.cfr");
            Files.writeString(model, """
                    //# OPTIONS --minint=0 --maxint=9
                    abstract Word<N>
                        bit[N] ?
                    w : Word<3>
                    for i in 0..2
                        [ w.bit[i] ]
                    """);
            for (List<String> args : List.of(
                    List.of("-m", "clafer", "-o", model.toString()),
                    List.of("-m", "clafer", "--core", "--record-provenance", "-o", model.toString()),
                    List.of("-m", "alloy", "-o", model.toString()),
                    List.of("-m", "json", "-o", model.toString()),
                    List.of("-m", "html", "-o", model.toString()),
                    List.of("-m", "graph", "-o", model.toString()),
                    List.of("-m", "cvlgraph", "-o", model.toString()),
                    List.of("-m", "clafer", "-i", "-o", model.toString()))) {
                ByteArrayOutputStream baos = new ByteArrayOutputStream();
                int code = new ClaferCommand(new ByteArrayInputStream(new byte[0]),
                        new PrintStream(baos, true, StandardCharsets.UTF_8)).run(args);
                assertEquals("Command failed for " + args + ": " + baos, 0, code);
                String out = baos.toString(StandardCharsets.UTF_8);
                assertFalse("Empty output for " + args, out.isBlank());
            }
        } finally {
            for (Path p : Files.list(dir).toList()) {
                Files.deleteIfExists(p);
            }
            Files.deleteIfExists(dir);
        }
    }

    @Test
    public void diagnosticsCatchInvalidArraysTemplatesLoopsAndBounds() {
        assertDiagnostic("abstract A[3]\n", "cannot be declared as an indexed sequence");
        assertDiagnostic("a<N>\n", "Only abstract clafers can declare compile-time parameters");
        assertDiagnostic("abstract A<N, N>\n", "Duplicate template parameter");
        assertDiagnostic("abstract A<this>\n", "cannot be a reserved keyword");
        assertDiagnostic("a[-1] ?\n", "non-negative");
        assertDiagnostic("x -> integer\na[x] ?\n", "compile-time integer constant");
        assertDiagnostic("a[1 / 0] ?\n", "Division by zero");
        assertDiagnostic("a[3] ?\n[ a[3] ]\n", "out of bounds");
        assertDiagnostic("a[3] ?\n[ a[-1] ]\n", "out of bounds");
        assertDiagnostic("a[3] ?\n[ some a[0..3] ]\n", "out of bounds");
        assertDiagnostic("a[3] ?\n[ a[0][0] ]\n", "Too many indices");
        assertDiagnostic("x ?\n[ x[0] ]\n", "is not an indexed clafer");
        assertDiagnostic("abstract A\na : A\n[ all x : A | x[0] ]\n", "local variable, not an indexed clafer");
        assertDiagnostic("abstract Word<N>\n  bit[N] ?\nw : Word<4, 8>\n", "expects 1 argument(s), got 2");
        assertDiagnostic("abstract Word<N>\n  bit[N] ?\nw : Word\n", "requires 1 argument(s)");
        assertDiagnostic("abstract Digit\nd : Digit<4>\n", "not a parameterized abstract clafer");
        assertDiagnostic("abstract Bad<N>\n  x : Bad<N + 1>\nb : Bad<0>\n", "depth limit");
        assertDiagnostic("a[200000] ?\n", "exceeds maximum limit");
        assertDiagnostic("a[2] ?\na_0 ?\n", "collides with another clafer");
        assertDiagnostic("abstract Bad<T>\n  bit[T] ?\nabstract D\nb : Bad<D>\n", "bound to type 'D'");
        assertDiagnostic("abstract Bag<S>\n  x 0..S\nb : Bag<-1>\n", "non-negative");
        assertDiagnostic("abstract Bag<S>\n  x 5..S\nb : Bag<2>\n", "exceeds upper bound");
        assertDiagnostic("for this in 0..2\n  [ 1 = 1 ]\n", "cannot be a reserved keyword");
    }

    private static void assertDiagnostic(String source, String expectedSubstring) {
        ToIr.Result res = ToIr.toIr(source);
        assertFalse("Expected error for:\n" + source, res.messages().isEmpty());
        String joined = String.join("\n", res.messages());
        assertTrue("Expected '" + expectedSubstring + "' in:\n" + joined,
                joined.contains(expectedSubstring));
    }
}
