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
        assertDiagnostic("a ?\na[3] ?\n", "collides with another declaration");
        assertDiagnostic("a[3] ?\na ?\n", "collides with");
        assertDiagnostic("this[3] ?\n", "cannot be named after a reserved keyword");
        assertDiagnostic("abstract integer<N>\n  bit[N] ?\n", "cannot be named after a reserved keyword");
        assertDiagnostic("cell[3][3] ?\n[ some cell[2..1][99] ]\n", "out of bounds");
        assertDiagnostic("for i in 0..50000\n  for j in 0..50000\n    if 1 = 2\n      a ?\n", "exceeded the maximum limit");
        assertDiagnostic("for i in -9223372036854775807..9223372036854775807\n  if 1 = 2\n    a ?\n", "exceeds the maximum limit");
        assertDiagnostic("abstract Outer\n  abstract Inner<M>\n    x[M] ?\nw : Outer.Inner\n", "requires 1 argument(s)");
        assertDiagnostic("abstract Grid<R, C>\n  row[R]\n    c[C] ?\n  [ some row.c[99] ]\ng : Grid<0, 3>\n", "out of bounds");
        assertDiagnostic("abstract C\n  x[100] ?\nabstract B\n  c[100] -> C\nabstract A\n  b[100] -> B\na : A\n[ some a.b.c.x ]\n", "exceeds maximum limit");
        assertDiagnostic("abstract Word<N>\n  bit[N] ?\n`Word\n", "requires 1 argument(s)");
        assertDiagnostic("abstract UseInt<N>\n  `N\nu : UseInt<3>\n", "requires a clafer type");
        assertDiagnostic("abstract A\nabstract B\nabstract UseUnion<T>\n  `T\nu : UseUnion<A ++ B>\n", "requires a single clafer name");
        assertDiagnostic("s : FwdBad\n  x : Inner<2>\nabstract 0..(0 - 1) FwdBad\n  abstract Inner<M>\n    a[M] ?\n", "non-negative");
        assertDiagnostic("a[1000][1000][-1] ?\n", "non-negative");
        assertDiagnostic("abstract Base\n  x_0 -> integer = 1\nSub : Base\n  x[2] -> integer\n", "collides with inherited clafer in 'Base'");
        assertDiagnostic("abstract Base\n  x[2] -> integer\nSub : Base\n  x_0 -> integer = 99\n", "collides with expanded element of inherited indexed clafer in 'Base'");
        // B1: non-numeric empty slices and untyped empty slice ref targets still fail cleanly
        assertDiagnostic("a[0] ?\n[ sum a = 0 ]\n", "Function 'sum' cannot be performed");
        assertDiagnostic("s[0] -> string\n[ sum s = 0 ]\n", "Function 'sum' cannot be performed");
        assertDiagnostic("d[0] -> decimal\n[ product d = 1 ]\n", "Function 'product' cannot be performed");
        assertDiagnostic("a[0] ?\n[ min a = 0 ]\n", "Function 'min' cannot be performed");
        assertDiagnostic("n[0] ?\np -> n ?\n", "Empty slice reference target has no superclafer");
        // B6: duplicate template declaration inside a for loop must be diagnosed
        assertDiagnostic("for i in 0..1\n  abstract T<N>\n    v -> integer = i + N\n",
                "Duplicate parameterized abstract clafer 'T'");
    }

    @Test
    public void nestedTemplateTrailingTokensAndSyntaxPrinterCardRoundTrip() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Word<N>
                    bit[N] ?
                abstract Box<T>
                    item : T
                x : Box<Word<4>> *
                y : Box<Word<4>> +
                z : Box<Box<Word<4>>> *
                [ some Box<Word<4>>.item ]
                [ #Box<Word<4>> + 1 >= 1 ]
                [ some (Box<Word<4>> ++ Box<Word<4>>) ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());

        // SyntaxPrinter preserves parentheses in CardExp / NCardExp so printed syntax parses back.
        for (String cardSource : List.of(
                "abstract Item\nabstract Bag<S>\n    exprCard -> Item (S - 1)\nb : Bag<3>\n",
                "abstract Item\nabstract Bag<S>\n    bounded -> Item 0..(S - 1)\nb : Bag<3>\n")) {
            ClaferParser.Result parsed = ClaferParser.parse(cardSource);
            assertEquals(List.of(), parsed.diagnostics());
            String printed = SyntaxPrinter.print(parsed.model());
            assertEquals(List.of(), ClaferParser.parse(printed, true).diagnostics());
            assertEquals(List.of(), ToIr.toIr("//# OPTIONS --no-layout\n" + printed).messages());
        }
    }

    @Test
    public void monomorphizationKeysAvoidCollisionsAcrossTypesIntsAndOperators() {
        String source = """
                //# OPTIONS --minint=-5 --maxint=10
                abstract A_B
                    v -> integer = 1
                ab : A_B
                abstract A
                    B
                        v -> integer = 2
                aInst : A
                abstract Holder<T>
                    item -> T
                h1 : Holder<A_B>
                h2 : Holder<A.B>
                [ h1.item.v = 1 ]
                [ h2.item.v = 2 ]

                abstract C
                abstract D
                c1 : C
                d1 : D
                abstract RefSet<T>
                    r -> T ?
                r1 : RefSet<C ++ D>
                r2 : RefSet<C -- D>
                r3 : RefSet<C ** D>

                abstract m1
                abstract Tag<K>
                    val -> integer = 1
                tInt : Tag<-1>
                tType : Tag<m1>

                abstract Pair_<N>
                    p[N] ?
                pr : Pair_<2>
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        // h1 and h2 must NOT alias the same monomorph.
        assertTrue(explicit, explicit.contains("h1 : Holder_A_B"));
        assertTrue(explicit, explicit.contains("h2 : Holder_A_B_1"));
        // RefSet<C ++ D>, RefSet<C -- D>, RefSet<C ** D> must be 3 distinct monomorphs.
        assertTrue(explicit, explicit.contains("r1 : RefSet_C_D"));
        assertTrue(explicit, explicit.contains("r2 : RefSet_C_D_1"));
        assertTrue(explicit, explicit.contains("r3 : RefSet_C_D_2"));
        // Tag<-1> and Tag<m1> must NOT alias each other.
        assertTrue(explicit, explicit.contains("tInt : Tag_m1"));
        assertTrue(explicit, explicit.contains("tType : Tag_m1_1"));
        // Trailing underscore template must not emit '__' warnings.
        Syntax.Model expanded = StaticExpansion.expand(ClaferParser.parse(source).model()).model();
        assertEquals("", Warnings.of(res, expanded, false));
    }

    @Test
    public void lexicalResolutionMatchesClaferOrderForAncestorsDescendantsAndRefTargets() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Port
                    c[3] -> integer
                abstract Component
                    c[2] -> integer
                    link -> Port
                        [ #c = 2 ]
                        [ #this.c = 3 ]
                        [ #this.dref.c = 3 ]
                p : Port
                comp : Component

                cell[2] -> integer
                System
                    sub
                        cell[3] -> integer
                    [ #cell = 3 ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        // Inside Component.link, bare `c` resolves to Component's 2-element c (no c_2 from Port).
        assertFalse("Component.link bare `c` must not pull Port.c_2:\n" + explicit,
                explicit.contains("this.parent.c_0 ++ this.parent.c_1 ++ this.dref.c_2"));
        // Inside System, bare `cell` resolves to descendant sub.cell (3 elements).
        assertTrue(explicit, explicit.contains("this.sub.cell_2"));
    }

    @Test
    public void forwardNestedTemplatesSuperPathsIndexedRefsConditionalTypesAndSliceUnions() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                // Forward references to nested and inherited nested templates and order-independent linking
                fwdOuter : Outer
                    fwd1 : Outer.Inner<2>
                [ fwdOuter.fwd1.slot[1] ]
                abstract SubOuter : Outer
                    fwd2 : Inner<3>
                subInst : SubOuter
                [ subInst.fwd2.slot[2] ]
                abstract Outer
                    abstract Inner<M>
                        slot[M] ?

                subHolder : Sub
                    a : Sub.Nested
                [ subHolder.a.x[0] = 1 ]
                abstract Sub : Base
                abstract Base
                    abstract Nested
                        x[3] -> integer

                // Super path through indexed clafer and ref target to indexed clafer
                box[1]
                    abstract Item
                        v[3] -> integer
                    bi : box[0].Item
                [ box[0].bi.v[2] = 5 ]

                abstract Node
                    v[3] -> integer
                n[2] : Node
                p -> n[0]
                [ p.v[1] = 2 ]
                [ #p.v = 3 ]

                // Conditional type argument (untaken branch must not instantiate) and indexed type argument
                abstract Word<N>
                    bit[N] ?
                abstract Holder<T>
                    item : T
                abstract Pick<N>
                    h : Holder<if N = 1 then Word<4> else Word<8>>
                picked : Pick<1>
                [ picked.h.item.bit[3] ]

                abstract Ref<T>
                    target -> T
                ref0 : Ref<n[0]>
                [ ref0.target.v[0] = 1 ]

                // Union of slices distributes `.val` cleanly across siblings without common super
                row[4]
                    val -> integer
                for i in 0..3
                    [ !(row[i].val.dref in (row[0..i-1] ++ row[i+1..3]).val.dref) ]

                // Zero-length outer array preserves nested indexed clafer schema
                abstract EmptyGrid<R, C>
                    gr[R]
                        gc[C] -> integer
                    [ #gr.gc[0..C-1] = 0 ]
                eg : EmptyGrid<0, 3>

                // ClaferUse with empty body and with type parameter
                abstract RowT
                    rc[2] -> integer
                HolderUse
                    `RowT
                    [ #this.RowT.rc[*] = 2 ]
                abstract UseBox<T>
                    `T
                ub : UseBox<RowT>
                [ #ub.RowT.rc = 2 ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit, explicit.contains("abstract 0..* Word_4"));
        assertFalse("Untaken conditional branch Word<8> must not instantiate:\n" + explicit,
                explicit.contains("Word_8"));
        // ModelGraph.cvl emits distinct nodes for each expanded element.
        String cvl = ModelGraph.cvl(res, "test");
        assertTrue(cvl, cvl.contains("bit_0"));
        assertTrue(cvl, cvl.contains("bit_3"));
    }

    @Test
    public void uninstantiatedTemplateCheckRespectsLocalsAndRegularChildren() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Word<N>
                    bit[N] ?
                abstract Foo
                f : Foo
                [ all Word : Foo | some Word ]
                [ let Word = f in some Word ]
                abstract Other
                    [ Word = 5 ]
                    Word -> integer
                abstract BaseW
                    Word -> integer
                abstract SubW : BaseW
                    [ Word = 5 ]
                o : Other
                sw : SubW
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void syntaxPrinterRoundTripsIndexedDeclsSlicesNestedTemplatesAndCommaTypeArgs() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Digit -> integer
                    [ this >= 1 && this <= 9 ]
                abstract Word<N>
                    bit[N] ?
                abstract Box<T>
                    item : T
                abstract C
                abstract D
                abstract RefSet<T>
                    r -> T ?
                abstract Bag1<S>
                    exprCard -> C (S - 1)
                abstract Bag2<S>
                    bounded -> C 0..(S - 1)
                cell[2][2] : Digit
                b : Box<Word<4>>
                rs : RefSet<(C, D)>
                bg1 : Bag1<3>
                bg2 : Bag2<3>
                for i in 0..1
                    if i = 0
                        [ #(cell[i][0..1].dref) = 2 ]
                    else
                        [ #(cell[*][i].dref) = 2 ]
                [ some Box<Word<4>>.item ]
                """;
        ClaferParser.Result parsed = ClaferParser.parse(source);
        assertEquals(List.of(), parsed.diagnostics());
        String printed = SyntaxPrinter.print(parsed.model());
        // SyntaxPrinter keeps adjacent '[' and '<' and parenthesizes comma-union type args.
        assertTrue(printed, printed.contains("Word<N>"));
        assertTrue(printed, printed.contains("cell[2][2]"));
        assertTrue(printed, printed.contains("Box<Word<4>>"));
        assertTrue(printed, printed.contains("RefSet<(C, D)>"));
        // Parse printed syntax back cleanly and compile to IR.
        // Add line breaks between top-level bodyless clafers since BNFC render puts sibling headers on one line.
        ClaferParser.Result reparsed = ClaferParser.parse(printed, true);
        assertEquals("Re-parse failed for:\n" + printed, List.of(), reparsed.diagnostics());
        assertEquals(printed, SyntaxPrinter.print(reparsed.model()));
        // Also verify HtmlGenerator parenthesizes comma union inside TemplateApp.
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String html = HtmlGenerator.render(res, false);
        assertTrue(html, html.contains("RefSet</span></a>&lt;(C, D)&gt;"));
    }

    @Test
    public void inheritedMonomorphShadowingHygieneAndClaferUseCollisions() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                // 1. Sub template monomorph avoids colliding with inherited Base.Inner_2
                abstract Base1
                    abstract Inner_2
                        y -> integer = 9
                abstract Sub1 : Base1
                    abstract Inner<N>
                        x[N] ?
                    a : Inner_2
                    b : Inner<2>
                s1 : Sub1
                [ s1.a.y = 9 ]
                [ s1.b.x[1] ]

                // 2. Sub2 declares its own Inner_2 while calling inherited Base2.Inner<2>
                //    (including when Base2.Inner<2> was already instantiated elsewhere)
                abstract Base2
                    abstract Inner<N>
                        x[N] ?
                    pre : Inner<2>
                abstract Sub2 : Base2
                    abstract Inner_2
                        y -> integer = 7
                    a : Inner_2
                    b : Inner<2>
                s2 : Sub2
                [ s2.a.y = 7 ]
                [ s2.b.x[1] ]

                // 3. Top-level Word<4> avoids being shadowed by nested abstract or concrete Word_4
                abstract Word<N>
                    bit[N] ?
                wTop : Word<4>
                Holder
                    abstract Word_4
                        z -> integer = 5
                    a : Word_4
                    b : Word<4>
                ConcreteShadow
                    Word_4 -> integer = 6
                    [ Word_4 = 6 && some Word<4> ]
                [ Holder.a.z = 5 ]
                [ Holder.b.bit[3] ]

                // 4. ClaferUse name in same scope does not collide with monomorph
                abstract Tag_2
                    v -> integer = 3
                TagScope
                    abstract Tag<N>
                        t[N] ?
                    tInst : Tag<2>
                    `Tag_2
                [ TagScope.Tag_2.v = 3 ]
                [ TagScope.tInst.t[1] ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit, explicit.contains("Inner_2_1"));
        assertTrue(explicit, explicit.contains("Word_4_1"));
        assertTrue(explicit, explicit.contains("Tag_2_1"));
    }

    @Test
    public void commaUnionSlicesSetRefTargetsIndexedNestedTemplatesAndNoLayoutCardBoundaries() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                // Comma union distributes join across slices without common super
                row[4]
                    val -> integer
                [ #(row[0..1], row[2..3]).val.dref = 4 ]
                [ #(row[1] ++ row[3]).val.dref = 2 ]

                // Set-expression reference target resolves target scope for indexed members
                abstract Node
                    v[3] -> integer
                n[2] : Node
                p -> n[0] ++ n[1]
                [ #p.v[*] = 3 ]

                // Nested template inside a specific indexed clafer element
                box[2]
                    abstract Inner<N>
                        k[N] ?
                abstract Box1Inner : box[1].Inner<3>
                [ #Box1Inner.k = 3 ]
                [ #box[1].Inner<3>.k[*] = 3 ]

                // Zero-length dimension after large dimensions succeeds with 0 elements
                zeroTail[1000][1000][0] ?
                [ no zeroTail ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());

        // --no-layout: next-line parameterized groupCard and sibling clafer named after param are not stolen by card()
        String noLayout = """
                //# OPTIONS --no-layout
                abstract Bag<S> {
                    a
                    (S - 1)..S choice {
                        x[S] ?
                    }
                    b
                    S -> integer
                }
                bag : Bag<2>
                """;
        ToIr.Result nlRes = ToIr.toIr(noLayout);
        assertEquals(List.of(), nlRes.messages());
        String nlExplicit = ExplicitPrinter.print(nlRes.model(), false);
        assertTrue(nlExplicit, nlExplicit.contains("1..2 choice"));

        // clocklessValues handles ':=' inside static for/if blocks cleanly under ClaferCommand --core
        Path dir = Files.createTempDirectory("clafer-cmd-clockless");
        try {
            Path model = dir.resolve("clockless.cfr");
            Files.writeString(model, """
                    //# OPTIONS --minint=0 --maxint=10
                    for i in 0..1
                        if i = 0
                            x -> integer := 1
                    """);
            ByteArrayOutputStream baos = new ByteArrayOutputStream();
            int code = new ClaferCommand(new ByteArrayInputStream(new byte[0]),
                    new PrintStream(baos, true, StandardCharsets.UTF_8))
                    .run(List.of("-m", "clafer", "--core", "-o", model.toString()));
            assertEquals("ClaferCommand failed: " + baos, 0, code);
        } finally {
            for (Path p : Files.list(dir).toList()) {
                Files.deleteIfExists(p);
            }
            Files.deleteIfExists(dir);
        }
    }

    @Test
    public void b1EmptySlicesWorkInAggregatesDrefComparisonsAndTypedReferenceTargets() {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Buffer<N>
                    slot[N] -> integer
                    total -> integer = sum slot
                    prod -> integer = product slot
                buf0 : Buffer<0>
                buf2 : Buffer<2>

                a[3] -> integer
                prefix[3] -> integer
                prefProd[3] -> integer
                for i in 0..2
                    [ prefix[i] = sum a[0..i-1] + a[i] ]
                    [ prefProd[i] = product a[0..i-1] * a[i] ]
                    [ !(a[i].dref in a[0..i-1].dref) ]

                row[3]
                    val -> integer
                for i in 0..2
                    [ !(row[i].val.dref in row[0..i-1].val.dref) ]

                str[3] -> string
                for i in 0..2
                    [ !(str[i].dref in str[0..i-1].dref) ]

                dec[3] -> decimal
                for i in 0..2
                    [ !(dec[i].dref in dec[0..i-1].dref) ]
                [ sum dec[0..-1] = 0 ]

                // min/max on empty numeric slice keep empty-set form (not folded to 0)
                [ no (min a[0..-1]) && no (max a[0..-1]) ]

                // Typed empty slice reference targets (N = 0 and lo > hi)
                abstract Node
                    v[2] -> integer
                abstract Graph<N>
                    n[N] : Node
                    p -> n[0..N-1] ?
                    [ #p.v = 0 || some p ]
                g0 : Graph<0>
                g2 : Graph<2>
                nArr[2] : Node
                pEmpty -> nArr[0..-1] ?
                rawArr[2]
                    k -> integer
                pRawEmpty -> rawArr[0..-1] ?
                pPrimEmpty -> a[0..-1].dref ?
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit, explicit.contains("Buffer_0"));
        assertTrue(explicit, explicit.contains("Node -- Node"));
    }

    @Test
    public void b2ZeroLengthArraysDoNotInstantiateTemplatesAndTerminateRecursion() {
        String optArrSource = """
                abstract Word<N> 1..2
                    bit[N] ?
                abstract OptArr<N>
                    arr[N] : Word<N>
                a : OptArr<0>
                """;
        ToIr.Result optRes = ToIr.toIr(optArrSource);
        assertEquals(List.of(), optRes.messages());
        String optExplicit = ExplicitPrinter.print(optRes.model(), false);
        assertFalse("Word_0 must NOT be instantiated for OptArr<0>:\n" + optExplicit,
                optExplicit.contains("Word_0"));

        String treeSource = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Tree<N>
                    val -> integer = N
                    child[if N > 0 then 2 else 0] : Tree<N - 1>
                    [ sum child.val >= 0 ]
                t : Tree<2>

                abstract RefTree<N>
                    child[if N > 0 then 2 else 0] -> RefTree<N - 1>
                rt : RefTree<2>
                """;
        ToIr.Result treeRes = ToIr.toIr(treeSource);
        assertEquals(List.of(), treeRes.messages());
        String treeExplicit = ExplicitPrinter.print(treeRes.model(), false);
        assertTrue(treeExplicit, treeExplicit.contains("Tree_2"));
        assertTrue(treeExplicit, treeExplicit.contains("Tree_1"));
        assertTrue(treeExplicit, treeExplicit.contains("Tree_0"));
        assertFalse(treeExplicit, treeExplicit.contains("Tree_m1"));
    }

    @Test
    public void b3RecursiveTemplateWithForwardNestedTemplateCall() {
        // Exact B3 repro: StaticExpansion must preserve BOTH Outer_2.Holder.Inner_2 and Outer_1.Holder.Inner_1
        // (previously global preExpanded caused Outer_1's Holder to overwrite Outer_2's Holder).
        String exactRepro = """
                abstract Outer<N>
                    fwd : Holder.Inner<N>
                    if N > 1
                        sub : Outer<N - 1>
                    abstract Holder
                        abstract Inner<M>
                            x[M] ?
                o : Outer<2>
                """;
        StaticExpansion.Result expRes = StaticExpansion.expand(ClaferParser.parse(exactRepro).model());
        assertEquals(List.of(), expRes.diagnostics());
        String printed = SyntaxPrinter.print(expRes.model());
        assertTrue(printed, printed.contains("Inner_2"));
        assertTrue(printed, printed.contains("Inner_1"));

        // Full end-to-end ToIr with properly nested holder instance AND reference to forward nested template
        String fullModel = """
                abstract Outer<N>
                    h : Holder
                        fwd : Holder.Inner<N>
                    refFwd -> Holder.Inner<N> ?
                    if N > 1
                        sub : Outer<N - 1>
                    abstract Holder
                        abstract Inner<M>
                            x[M] ?
                o : Outer<2>
                [ o.h.fwd.x[1] ]
                [ o.sub.h.fwd.x[0] ]
                """;
        ToIr.Result res = ToIr.toIr(fullModel);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit, explicit.contains("Inner_2"));
        assertTrue(explicit, explicit.contains("Inner_1"));
    }

    @Test
    public void b4TypeValScopingQualificationAndCanonicalIndexCacheKeys() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Box<T>
                    target -> T

                // 1. Nested indexed clafer passed as type argument (both after and before declaration)
                Container1
                    arr[2]
                        v -> integer = 7
                    b : Box<arr[0]>
                Container2
                    b : Box<arr[0]>
                    arr[2]
                        v -> integer = 8
                [ Container1.b.target.v = 7 ]
                [ Container2.b.target.v = 8 ]

                // 2. Same-named local types in distinct scopes produce distinct monomorphs
                C1
                    Local
                        v -> integer = 1
                    b : Box<Local>
                C2
                    Local
                        v -> integer = 2
                    b : Box<Local>
                [ C1.b.target.v = 1 ]
                [ C2.b.target.v = 2 ]

                // 3. Canonicalized constant index expressions share a single monomorph (even forward-declared)
                abstract Ref<T>
                    target -> T
                rFwd : Ref<n[1 + 1]>
                n[3]
                    v -> integer
                rLit : Ref<n[2]>
                [ rFwd.target.v = rLit.target.v ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertTrue(explicit, explicit.contains("Box_Container1_arr_0"));
        assertTrue(explicit, explicit.contains("Box_Container2_arr_0"));
        assertTrue(explicit, explicit.contains("Box_C1_Local"));
        assertTrue(explicit, explicit.contains("Box_C2_Local"));
        assertTrue(explicit, explicit.contains("rFwd : Ref_n_2"));
        assertTrue(explicit, explicit.contains("rLit : Ref_n_2"));
        assertFalse(explicit, explicit.contains("Ref_n_2_1"));
    }

    @Test
    public void b5LexicalGlobalSiblingAbstractSuperAndZeroLengthDescendantResolution() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                // 1. Global unique nested lookup
                Board
                    cell[3] -> integer
                [ cell[0] = 5 ]

                // 2. Sibling-container descendant lookup
                Outer
                    A
                        x[3] -> integer
                    B
                        [ x[0] = 5 ]

                // 3. Global unique nested reference target and super
                Container
                    abstract Inner
                        v[3] -> integer
                p -> Inner
                [ #p.v = 3 ]
                abstract Sub : Inner
                    [ v[0] = 1 ]

                // 4. Concrete local clafer shadowing an abstract super must not hijack superScope
                abstract Shared
                    w[3] -> integer
                ShadowScope
                    Shared -> integer = 4
                    sub : Shared
                        [ w[0] = 2 ]

                // 5. Zero-length outer array prototype included in descendant search
                abstract EmptyGrid<R, C>
                    gr[R]
                        gc[C] -> integer
                    [ #gc = 0 ]
                eg : EmptyGrid<0, 3>
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void b6HygieneIndexedPreReservationBidirectionalSubtypesAndTrailingUnderscore() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                // 1. Pre-reservation of indexed clafer base + element names prevents order-dependent collision
                abstract x<N>
                    v -> integer = N
                w : x<0>
                x_0[2] ?
                [ w.v = 0 && x_0[0] && x_0[1] ]

                // 2. Reverse-order bidirectional hygiene: Sub allocates Inner_2 before Base.Inner<2>
                abstract Base
                    abstract Inner<N>
                        a[N] ?
                abstract Sub : Base
                    abstract Inner<N>
                        b[N] -> integer
                    s1 : Inner<2>
                baseInst : Base
                    b1 : Inner<2>
                subInst : Sub
                [ subInst.s1.b[0] = 5 ]
                [ baseInst.b1.a[1] ]

                // 3. Trailing underscore indexed clafer avoids '__' warning
                pair_[2] ?
                [ pair_[0] && pair_[1] ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertFalse("pair_[2] must not emit pair__0:\n" + explicit, explicit.contains("pair__0"));
        assertTrue(explicit, explicit.contains("pair_0"));
        assertTrue(explicit, explicit.contains("pair_1"));
        Syntax.Model expanded = StaticExpansion.expand(ClaferParser.parse(source).model()).model();
        assertEquals("", Warnings.of(res, expanded, false));
    }

    @Test
    public void b7ModelGraphCvlDistinguishesMonomorphAndIndexedChildrenWithSameSpan() {
        String source = """
                abstract Word<N>
                    bit[N] ?
                w2 : Word<2>
                w4 : Word<4>
                row[2]
                    c[2] ?
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String cvl = ModelGraph.cvl(res, "cvl_distinct");
        assertTrue(cvl, cvl.contains("Word_2__bit_0"));
        assertTrue(cvl, cvl.contains("Word_4__bit_0"));
        assertTrue(cvl, cvl.contains("row_0__c_0"));
        assertTrue(cvl, cvl.contains("row_1__c_0"));
    }

    @Test
    public void b8OverlappingSliceUnionAndExplicitUnionRetainOperands() {
        String source = """
                //# OPTIONS --minint=0 --maxint=30
                a[3] -> integer
                [ sum (a[0..1] ++ a[1..2]) = 10 ]
                [ sum (a[0] ++ a[0]) = 4 ]
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        // Overlapping slice union a[0..1] ++ a[1..2] must retain both occurrences of a_1 in its sum
        String[] lines = explicit.split("\n");
        String sliceSumLine = java.util.Arrays.stream(lines)
                .filter(l -> l.contains("= 10")).findFirst().orElseThrow();
        assertEquals("a_1 should appear twice in overlapping slice sum: " + sliceSumLine,
                2, sliceSumLine.split("a_1", -1).length - 1);
        String explicitDupLine = java.util.Arrays.stream(lines)
                .filter(l -> l.contains("= 4")).findFirst().orElseThrow();
        assertEquals("a_0 should appear twice in explicit a[0] ++ a[0] sum: " + explicitDupLine,
                2, explicitDupLine.split("a_0", -1).length - 1);
    }

    @Test
    public void boundVariablesOverEmptySlicesPreserveElementAndPrimitiveTypes() {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                a[3] -> integer
                    [ this >= 0 && this <= 2 ]
                for i in 0..2
                    [ all x : a[0..i-1] | x.dref != a[i].dref ]
                [ all disj x; y : a[1..0] | x.dref != y.dref ]
                [ some x : a[1..0] | x.dref >= 0 => 1 = 0 ]
                [ no x : a[1..0] | x.dref < 0 ]
                [ lone x : a[1..0] | x.dref = 0 ]
                [ !(one x : a[1..0] | x.dref = 0) ]
                [ let x = a[1..0] in (some x => x.dref = 0) ]
                [ let x = a[1..0] in (sum x = 0 && product x = 1) ]
                [ sum (let x = a[1..0] in x) = 0 ]
                [ let y = (let x = a[1..0] in x) in (some y => y.dref = 0) ]
                [ all x : a[1..0] | x >= 0 && x + 1 > 0 && -x <= 0 && x = 5 ]
                [ all x : a[1..0] | x = a[0] + a[1] ]
                [ all disj x; y : a[1..0] | x < y ]
                [ let p = a[0].dref in (some a[1..0] => a[1..0] = p) ]
                [ all x : a[1..0].dref | x >= 0 ]
                [ let x = a[1..0].dref in (sum x = 0) ]

                row[3]
                    c ?
                    v -> integer
                [ all x : row[1..0] | some x.c && x.v.dref >= 0 ]
                [ let x = row[1..0] in (some x => some x.c) ]
                [ let x = row[1..0] in (let y = x.v in sum y = 0) ]

                // Compound empty domains: union of unrelated ref arrays, difference, intersection, if-then-else
                b[2] -> integer
                flag ?
                [ all x : (a[1..0] ++ b[1..0]) | x.dref >= 0 ]
                [ all x : (a[1..0] -- a[0]) | x.dref >= 0 ]
                [ all x : (a[0..2] ** a[1..0]) | x.dref >= 0 ]
                [ all x : (if flag then a[1..0] else a[1..0]) | x.dref >= 0 ]
                [ let x = (if flag then a[1..0] else a[1..0]) in (some x => x.dref = 0) ]

                // Shadowing between empty and non-empty quantifier bindings
                [ all x : a[1..0] | all x : a[0..2] | x.dref >= 0 ]
                [ all x : a[0..2] | all x : a[1..0] | x.dref >= 0 ]

                // Zero-length arrays in parameterized abstract clafers
                abstract Wd<N>
                    t[N] -> integer
                    [ all x : t | x.dref >= 0 ]
                    [ all x : t | x >= 0 ]
                    [ all x : t | x.parent = this ]
                w0 : Wd<0>
                w2 : Wd<2>

                abstract WdLet<N>
                    t[N] -> integer
                    [ let x = t in (some x => x.dref = 0) ]
                wl0 : WdLet<0>

                abstract Elem -> integer
                abstract WdElem<N>
                    t[N] : Elem
                    [ let x = t in (some x => x.dref = 0) ]
                we0 : WdElem<0>
                we2 : WdElem<2>

                abstract Grid<R, C>
                    r[R]
                        c[C] -> integer
                    [ all x : r | all y : x.c | y.dref >= 0 ]
                    [ all x : r | sum x.c = 0 || some x.c ]
                g02 : Grid<0, 2>
                g20 : Grid<2, 0>
                g00 : Grid<0, 0>
                """;
        ToIr.Result res = ToIr.toIr(source);
        assertEquals(List.of(), res.messages());
    }

    @Test
    public void guardedEmptySelectionsValidateNavigationAndPreserveRootParent() {
        for (String receiver : List.of("(if 1 = 1 then A[1..0] else A[1..0])",
                "(A[1..0] ** A[0])")) {
            String prefix = "A[2]\n  x[2] -> integer\n[ no " + receiver;
            for (String member : List.of("missing", "dref")) {
                String source = prefix + "." + member + " ]\n";
                assertFalse(source, ToIr.toIr(source).messages().isEmpty());
            }
            String source = prefix + ".parent ]\n";
            assertEquals(source, List.of(), ToIr.toIr(source).messages());
        }
    }

    @Test
    public void boundVariablesOverEmptySlicesStillDiagnoseTypeAndBoundsErrors() {
        // Type mismatch inside zero-length template quantifier body
        assertDiagnostic("""
                abstract Wd<N>
                    t[N] -> integer
                    [ all x : t | x.dref = "bad" ]
                w : Wd<0>
                """, "cannot be performed");
        // Dereferencing a non-reference zero-length array in numeric comparison
        assertDiagnostic("""
                abstract Wd<N>
                    t[N] ?
                    [ all x : t | x.dref >= 0 ]
                w : Wd<0>
                """, "cannot be performed");
        // Subscripting a local variable bound to an empty slice
        assertDiagnostic("""
                a[3] -> integer
                [ all x : a[1..0] | x[0] = 0 ]
                """, "local variable");
        // Out-of-bounds child subscript through empty bound variable
        assertDiagnostic("""
                row[2]
                    c[2] -> integer
                [ all x : row[1..0] | x.c[5].dref = 0 ]
                """, "out of bounds");
    }

    @Test
    public void adjacentBracketAfterDeclarationSuggestsSpaceForConstraint() {
        assertDiagnostics("a -> integer[ this > 3 ]\n",
                "'integer' is not an indexed clafer", "add a space before '['");
        assertDiagnostics("abstract A\nb : A[ 1 = 1 ]\n",
                "'A' is not an indexed clafer", "add a space before '['");
        assertDiagnostics("a -> integer = 3[ this = 3 ]\n",
                "Only indexed clafers can be subscripted with '[...]'", "add a space before '['");
        assertDiagnostics("Outer\n    abstract A\nb : Outer.A[ 1 = 1 ]\n",
                "'A' in 'Outer' is not an indexed clafer", "add a space before '['");
        assertDiagnostics("a[ this > 3 ]\n",
                "add a space before '['");
        assertDiagnostics("abstract A[ 1 = 1 ]\n",
                "add a space before '['");
        assertDiagnostics("a -> integer[ this > 0 this < 5 ]\n",
                "add a space before '['");

        // Adding a space before '[' parses as a constraint as before
        ToIr.Result ok = ToIr.toIr("""
                //# OPTIONS --minint=0 --maxint=10
                abstract A
                a -> integer [ a > 3 ]
                b : A [ 1 = 1 ]
                c -> integer = 3 [ c = 3 ]
                """);
        assertEquals(List.of(), ok.messages());
    }

    /** Sequences of bitvectors expand to the same model as the elements written out. */
    @Test
    public void bitVectorSequencesExpandLikePlainClafers() {
        assertSameModel("""
                w[0x2] -> bv8
                for i in 1..1
                    [ w[i] = rotl(w[i - 1], 1) | ~w[0] ]
                [ bvconcat(w[0], w[1]) >>> 4 = 0xff ]
                [ (w[0] & w[1]) = 3 ]
                [ sum w[1..0] = 0 ]
                [ product w[1..0] = 1 ]
                a[2] ?
                [ lone (a[0] & a[0..1]) ]
                """, """
                w_0 -> bv8
                w_1 -> bv8
                [ w_1 = rotl(w_0, 1) | ~w_0 ]
                [ bvconcat(w_0, w_1) >>> 4 = 0xff ]
                [ (w_0 & w_1) = 3 ]
                [ bv8(0) = 0 ]
                [ bv8(1) = 1 ]
                a_0 ?
                a_1 ?
                [ lone (a_0 & (a_0 ++ a_1)) ]
                """);
    }

    /** {@code >>>} is one token, but closes three nested template argument lists. */
    @Test
    public void unsignedShiftTokenClosesNestedTemplateArguments() {
        String nested = """
                abstract Leaf<N>
                    v[N] -> bv8
                abstract Box<T>
                    t : T
                a : Box<Box<Leaf<2>>>
                b : Box<Box<Box<Leaf<2>>>>
                [ a.t.t.v[1] >>> 1 = a.t.t.v[0] >> 1 ]
                """;
        assertSameModel(nested, nested.replace(">>>\n", "> > >\n").replace(">>>>", "> > > >")
                .replace("Leaf<2>>", "Leaf<2> >"));
    }

    @Test
    public void bitVectorSequencesPrintAndParseBack() {
        String source = """
                abstract Wd<N, T>
                    v[N] -> T
                w : Wd<(if 2 > 1 then (1 + 1) * 2 else 3), bv8>
                [ (w.v[0] | w.v[1]) ^ bvand(w.v[0], ~w.v[1]) = extract(bvconcat(w.v[2..2], w.v[3]), 7, 0) << 1 ]
                << maximize (toUInt(w.v[0] >> 1)) >>
                """;
        ClaferParser.Result parsed = ClaferParser.parse(source);
        assertEquals(List.of(), parsed.diagnostics());
        String printed = SyntaxPrinter.print(parsed.model());
        ClaferParser.Result reparsed = ClaferParser.parse(printed);
        assertEquals(printed, List.of(), reparsed.diagnostics());
        assertEquals(printed, SyntaxPrinter.print(reparsed.model()));
        assertEquals(List.of(), ToIr.toIr(source).messages());
    }

    @Test
    public void loopSubstitutionFoldsClosedIntegerArithmetic() {
        String loopSource = """
                abstract Golfer
                    rank -> integer
                p[4] : Golfer
                for i in 0..3
                    [ p[i].rank = i + 1 ]
                """;
        String literalSource = """
                abstract Golfer
                    rank -> integer
                p[4] : Golfer
                [ p[0].rank = 1 ]
                [ p[1].rank = 2 ]
                [ p[2].rank = 3 ]
                [ p[3].rank = 4 ]
                """;
        assertSameModel(literalSource, loopSource);

        String complexOps = """
                a[4] -> integer
                for i in 0..3
                    [ a[i] = (i * 2 + (3 - 1)) / 2 + (i % 2) ]
                b[3] -> integer
                for i in -1..1
                    [ b[i + 1] = -i ]
                """;
        ToIr.Result res = ToIr.toIr(complexOps);
        assertEquals(List.of(), res.messages());
        String explicit = ExplicitPrinter.print(res.model(), false);
        assertFalse("Unfolded loop arithmetic leaked into explicit IR:\n" + explicit,
                explicit.contains(" + ") || explicit.contains(" * ") || explicit.contains(" / ")
                        || explicit.contains(" % ") || explicit.contains("-(-"));
        assertTrue(explicit, explicit.contains("b_0.dref = 1"));
        assertTrue(explicit, explicit.contains("b_1.dref = 0"));
        assertTrue(explicit, explicit.contains("b_2.dref = -1"));

        // Division/remainder by zero must not crash static expansion (remains unfolded).
        String divByZero = """
                x -> integer
                for i in 0..0
                    [ x = 1 / i ]
                """;
        assertEquals(List.of(), ToIr.toIr(divByZero).messages());

        // Bitvector contextual range checks still fail on folded out-of-range constants.
        assertDiagnostic("""
                x -> bv8
                for i in 1..1
                    [ x = 255 + i ]
                """, "does not fit in bv8");

        // Explicit bv<N>(...) narrowing casts on loop expressions stay valid modular conversions.
        assertEquals(List.of(), ToIr.toIr("""
                x[16] -> bv8
                for i in 0..15
                    [ x[i] = bv8(i * 32) ]
                y -> bv8
                for i in 1..1
                    [ y = bv8(255 + i) ]
                """).messages());

        // Folding stops at signed 64-bit bounds so unbounded integer arithmetic in loops still compiles.
        assertEquals(List.of(), ToIr.toIr("""
                x -> integer
                for i in 1..1
                    [ x = 9223372036854775807 + i ]
                y -> integer
                for i in (-9223372036854775807 - 1)..(-9223372036854775807 - 1)
                    [ y = -i ]
                """).messages());

        // Nested constant expressions independent of loop variables remain untouched.
        String unrelated = """
                x -> integer
                y -> integer
                for i in 0..0
                    [ x = 1 + 2 ]
                    [ y = (1 + 2) + 0 ]
                """;
        ToIr.Result unrelRes = ToIr.toIr(unrelated);
        assertEquals(List.of(), unrelRes.messages());
        String unrelExplicit = ExplicitPrinter.print(unrelRes.model(), false);
        assertTrue(unrelExplicit, unrelExplicit.contains("[x.dref = (1 + 2)]"));
        assertTrue(unrelExplicit, unrelExplicit.contains("[y.dref = ((1 + 2) + 0)]"));
    }

    private static void assertSameModel(String expected, String actual) {
        ToIr.Result a = ToIr.toIr(expected), b = ToIr.toIr(actual);
        assertEquals(List.of(), a.messages());
        assertEquals(List.of(), b.messages());
        assertEquals(ExplicitPrinter.print(a.model(), false), ExplicitPrinter.print(b.model(), false));
    }

    private static void assertDiagnostic(String source, String expectedSubstring) {
        assertDiagnostics(source, expectedSubstring);
    }

    private static void assertDiagnostics(String source, String... expectedSubstrings) {
        ToIr.Result res = ToIr.toIr(source);
        assertFalse("Expected error for:\n" + source, res.messages().isEmpty());
        String joined = String.join("\n", res.messages());
        for (String expectedSubstring : expectedSubstrings) {
            assertTrue("Expected '" + expectedSubstring + "' in:\n" + joined,
                    joined.contains(expectedSubstring));
        }
    }
}
