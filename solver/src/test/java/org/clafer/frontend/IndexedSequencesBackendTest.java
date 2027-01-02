package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.List;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOptimizer;
import org.clafer.compiler.ClaferSolver;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * End-to-end 3-backend (Choco-solver, Z3, Alloy) verification of indexed finite
 * sequences ({@code T[N]}, {@code T[R][C]}), static {@code for}/{@code if},
 * slices, and parameterized abstract clafers ({@code abstract Word<N>},
 * {@code abstract Grid<R, C, T>}) on representative models from the
 * SAT/SMT by Example study.
 */
public class IndexedSequencesBackendTest {

    private static final Repl.Io QUIET = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    @Test(timeout = 60000)
    public void bitVectorSequencesOnZ3() throws Exception {
        String source = """
                abstract Buf<T, N>
                    d[N] -> T
                b : Buf<bv4, 3>
                [ all disj x; y : b.d | x.dref != y.dref ]
                [ max (b.d.dref) = 2 ]
                """;
        ToIr.Result ir = ToIr.toIr(source);
        assertEquals(List.of(), ir.messages());
        try (Z3Backend z3 = new Z3Backend(ir)) {
            int count = 0;
            while (z3.nextInstance() != null) {
                count++;
            }
            assertEquals(6, count);
        }
    }

    /**
     * 9x9 Inkala Sudoku (SSBE 8.1.1) expressed in pure Clafer using indexed
     * sequences ({@code abstract Row { c[9] : Digit }}, {@code r[9] : Row}),
     * static {@code for} loops, and 2D box slices — matching the exact static
     * structure of {@code sudoku/grid.cfr} in ~14 lines instead of 47.
     * Also checks flat {@code cell[9][9] : Digit} with slices on Z3.
     * Verifies the unique solution on both Choco-solver and Z3.
     */
    @Test(timeout = 60000)
    public void sudoku9x9UniqueSolutionOnChocoAndZ3() throws Exception {
        String rowBased = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Digit -> integer
                    [ this >= 1 && this <= 9 ]
                abstract Row
                    c[9] : Digit
                    [ #(c[0..8].dref) = 9 ]
                r[9] : Row
                for col in 0..8
                    [ #Row.c[col].dref = 9 ]
                for br in 0..2
                    for bc in 0..2
                        [ #(r[br * 3 .. br * 3 + 2].c[bc * 3 .. bc * 3 + 2].dref) = 9 ]

                // Inkala givens from sudoku/book.cfr
                [ r[0].c[2] = 5 ]
                [ r[0].c[3] = 3 ]
                [ r[1].c[0] = 8 ]
                [ r[1].c[7] = 2 ]
                [ r[2].c[1] = 7 ]
                [ r[2].c[4] = 1 ]
                [ r[2].c[6] = 5 ]
                [ r[3].c[0] = 4 ]
                [ r[3].c[5] = 5 ]
                [ r[3].c[6] = 3 ]
                [ r[4].c[1] = 1 ]
                [ r[4].c[4] = 7 ]
                [ r[4].c[8] = 6 ]
                [ r[5].c[2] = 3 ]
                [ r[5].c[3] = 2 ]
                [ r[5].c[7] = 8 ]
                [ r[6].c[1] = 6 ]
                [ r[6].c[3] = 5 ]
                [ r[6].c[8] = 9 ]
                [ r[7].c[2] = 4 ]
                [ r[7].c[7] = 3 ]
                [ r[8].c[5] = 9 ]
                [ r[8].c[6] = 7 ]
                """;
        ToIr.Result ir = compile(rowBased);
        long t0 = System.nanoTime();
        try (Z3Backend z3 = new Z3Backend(ir)) {
            assertNotNull("Z3 should find Sudoku solution", z3.nextInstance());
            assertNull("Inkala Sudoku solution must be unique on Z3", z3.nextInstance());
        }
        long t1 = System.nanoTime();
        ClaferSolver choco = chocoSolver(ir);
        assertTrue("Choco-solver should find Sudoku solution", choco.find());
        assertFalse("Inkala Sudoku solution must be unique on Choco-solver", choco.find());
        long t2 = System.nanoTime();
        System.out.printf("Sudoku 9x9 Row+c[9]: Z3=%.3fs, Choco-solver=%.3fs%n", (t1 - t0) / 1e9, (t2 - t1) / 1e9);

        // Flat 2D cell[9][9] : Digit with 2D slices on Z3.
        String flat2d = """
                //# OPTIONS --minint=0 --maxint=9
                abstract Digit -> integer
                    [ this >= 1 && this <= 9 ]
                cell[9][9] : Digit
                for r in 0..8
                    [ #(cell[r][0..8].dref) = 9 ]
                for c in 0..8
                    [ #(cell[0..8][c].dref) = 9 ]
                for br in 0..2
                    for bc in 0..2
                        [ #(cell[br * 3 .. br * 3 + 2][bc * 3 .. bc * 3 + 2].dref) = 9 ]
                [ cell[0][2] = 5 ]
                [ cell[0][3] = 3 ]
                [ cell[1][0] = 8 ]
                [ cell[1][7] = 2 ]
                [ cell[2][1] = 7 ]
                [ cell[2][4] = 1 ]
                [ cell[2][6] = 5 ]
                [ cell[3][0] = 4 ]
                [ cell[3][5] = 5 ]
                [ cell[3][6] = 3 ]
                [ cell[4][1] = 1 ]
                [ cell[4][4] = 7 ]
                [ cell[4][8] = 6 ]
                [ cell[5][2] = 3 ]
                [ cell[5][3] = 2 ]
                [ cell[5][7] = 8 ]
                [ cell[6][1] = 6 ]
                [ cell[6][3] = 5 ]
                [ cell[6][8] = 9 ]
                [ cell[7][2] = 4 ]
                [ cell[7][7] = 3 ]
                [ cell[8][5] = 9 ]
                [ cell[8][6] = 7 ]
                """;
        long t3 = System.nanoTime();
        ToIr.Result flatIr = compile(flat2d);
        try (Z3Backend z3 = new Z3Backend(flatIr)) {
            assertNotNull("Z3 should find 2D Sudoku solution", z3.nextInstance());
            assertNull("Inkala 2D Sudoku solution must be unique on Z3", z3.nextInstance());
        }
        long t4 = System.nanoTime();
        System.out.printf("Sudoku 9x9 cell[9][9]: Z3=%.3fs%n", (t4 - t3) / 1e9);
    }

    /**
     * 4x4 Domino Tiling (SSBE 22.7.2) expressed as a generic {@code DominoGrid<R, C>}
     * abstraction using 2D indexed {@code MatchedNode}s and clamped neighborhood slices.
     * Verifies exact 36 tilings across Choco-solver, Z3, and Alloy.
     */
    @Test(timeout = 60000)
    public void dominoTiling4x4HasExact36SolutionsAcrossAllThreeBackends() throws Exception {
        String source = """
                abstract MatchedNode
                    partner -> MatchedNode
                    [ partner != this ]
                    [ partner.partner = this ]

                abstract DominoGrid<R, C>
                    c[R][C] : MatchedNode
                    for r in 0..R-1
                        for col in 0..C-1
                            [ c[r][col].partner in (c[if r > 0 then r - 1 else 0 .. if r + 1 < R then r + 1 else R - 1][col]
                                                 ++ c[r][if col > 0 then col - 1 else 0 .. if col + 1 < C then col + 1 else C - 1]) ]

                board : DominoGrid<4, 4>
                """;
        ToIr.Result ir = compile(source);
        assertEquals("Choco-solver 4x4 domino count", 36, countChoco(ir, 40));
        assertEquals("Z3 4x4 domino count", 36, countZ3(ir, 40));
        assertEquals("Alloy 4x4 domino count", 36, countAlloy(ir, 40));
    }

    /**
     * Generic {@code Word<N>} and {@code RippleAdder<N>} instantiated at N=4.
     * Proves arithmetic equivalence {@code a + b = sum + 16 * carryOut} across
     * all 256 input combinations via assertions on Choco-solver, Z3, and Alloy.
     */
    @Test(timeout = 60000)
    public void genericRippleAdder4MatchesIntegerAdditionAcrossAllThreeBackends() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=32
                abstract FullAdder
                    a ?
                    b ?
                    carryIn ?
                    sumOut ?
                    carryOut ?
                    [ sumOut <=> ((a xor b) xor carryIn) ]
                    [ carryOut <=> ((a && b) || (carryIn && (a xor b))) ]

                abstract Word<N>
                    bit[N] ?

                abstract RippleAdder<N>
                    a : Word<N>
                    b : Word<N>
                    out : Word<N>
                    s[N] : FullAdder
                    carryOut ?
                    for i in 0..N-1
                        [ s[i].a <=> a.bit[i] ]
                        [ s[i].b <=> b.bit[i] ]
                        [ out.bit[i] <=> s[i].sumOut ]
                        if i = 0
                            [ no s[i].carryIn ]
                        else
                            [ s[i].carryIn <=> s[i - 1].carryOut ]
                    [ carryOut <=> s[N - 1].carryOut ]

                adder : RippleAdder<4>
                aVal -> integer = (if adder.a.bit[0] then 1 else 0) + (if adder.a.bit[1] then 2 else 0) + (if adder.a.bit[2] then 4 else 0) + (if adder.a.bit[3] then 8 else 0)
                bVal -> integer = (if adder.b.bit[0] then 1 else 0) + (if adder.b.bit[1] then 2 else 0) + (if adder.b.bit[2] then 4 else 0) + (if adder.b.bit[3] then 8 else 0)
                sVal -> integer = (if adder.out.bit[0] then 1 else 0) + (if adder.out.bit[1] then 2 else 0) + (if adder.out.bit[2] then 4 else 0) + (if adder.out.bit[3] then 8 else 0) + (if adder.carryOut then 16 else 0)

                assert [ aVal + bVal = sVal ]
                """;
        ToIr.Result ir = compile(source);
        // Choco-solver: check assertion holds (no counterexample)
        var built = ToAst.toAst(ir.model());
        assertEquals(List.of(), built.diagnostics());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "adder.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), built.model());
        assertEquals(1, built.assertions().length);
        var assertionSolver = ClaferCompiler.compile(built.model(), scope, built.assertions()[0]);
        assertFalse("Choco-solver found counterexample to RippleAdder<4> equivalence", assertionSolver.find());
        // Z3: check assertion holds
        try (Z3Backend z3 = new Z3Backend(ir)) {
            var checks = z3.checkAssertions();
            assertEquals(1, checks.size());
            assertEquals("Z3 assertion should hold: " + checks.get(0),
                    Z3Backend.AssertionStatus.HOLDS, checks.get(0).status());
        }
        // Alloy: check assertion holds (bitwidth 6 covers 0..31)
        AlloyBackend alloy = new AlloyBackend(() -> ir, "adder.cfr", new AlloyBackend.Options(6, true, false));
        try {
            alloy.prepare();
            int status = alloy.checkStatus(QUIET, null, shown -> {});
            assertEquals("Alloy assertions should all pass", 0, status);
        } finally {
            alloy.quit();
        }
    }

    /**
     * Parameterized Social Golfer ({@code Group<S>}, {@code Week<G, S>}) using
     * parameterized cardinalities ({@code members -> Golfer S}), slices, and nested
     * {@code for} loops. Verifies 3 groups of 2 players for 3 weeks on Choco-solver and Z3.
     */
    @Test(timeout = 60000)
    public void parameterizedSocialGolferSolvesOnChocoAndZ3() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Golfer
                    rank -> integer

                p[6] : Golfer
                for i in 0..5
                    [ p[i].rank = i + 1 ]

                abstract Group<S>
                    s[S] -> Golfer
                    members -> Golfer S
                    [ members.dref = s[0..S-1].dref ]
                    for i in 0..S-2
                        [ s[i].rank < s[i + 1].rank ]

                abstract Week<NumGroups, S>
                    g[NumGroups] : Group<S>
                    for i in 0..NumGroups-2
                        for j in i+1..NumGroups-1
                            [ no (g[i].members.dref ** g[j].members.dref) ]
                    for i in 0..NumGroups-2
                        [ g[i].s[0].rank < g[i + 1].s[0].rank ]

                w[3] : Week<3, 2>

                for a in 0..1
                    for b in a+1..2
                        for i in 0..2
                            for j in 0..2
                                [ #(w[a].g[i].members.dref ** w[b].g[j].members.dref) <= 1 ]
                """;
        ToIr.Result ir = compile(source);
        assertTrue("Choco-solver should solve Social Golfer 3-2-3", chocoSolver(ir).find());
        try (Z3Backend z3 = new Z3Backend(ir)) {
            assertNotNull("Z3 should solve Social Golfer 3-2-3", z3.nextInstance());
        }
    }

    /**
     * 2D Game of Life still-life ({@code StillLife<R, C>}) using clamped 2D slices
     * and set difference {@code -- c[r][col]} to count live 8-neighbors.
     * Verifies non-empty still life on Choco-solver, Z3, and Alloy.
     */
    @Test(timeout = 60000)
    public void gameOfLifeStillLife4x4SolvesAcrossAllThreeBackends() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=16
                abstract StillLife<R, C>
                    c[R][C] ?
                    [ some c ]
                    for r in 0..R-1
                        for col in 0..C-1
                            [ let n = #(c[max (0, (r - 1)) .. min ((R - 1), (r + 1))][max (0, (col - 1)) .. min ((C - 1), (col + 1))] -- c[r][col]) in
                              (c[r][col] => (n = 2 || n = 3)) && (!c[r][col] => n != 3) ]

                life : StillLife<4, 4>
                """;
        ToIr.Result ir = compile(source);
        assertTrue("Choco-solver should find 4x4 still life", chocoSolver(ir).find());
        try (Z3Backend z3 = new Z3Backend(ir)) {
            assertNotNull("Z3 should find 4x4 still life", z3.nextInstance());
        }
        assertTrue("Alloy should find 4x4 still life", countAlloy(ir, 1) == 1);
    }

    /**
     * Temporal 1D cyclic shift register ({@code final tape { c[5] ? }}) using
     * {@code for} loops with modular index arithmetic {@code (i + 4) % 5}.
     * Verifies temporal lasso traces on both Z3 and Alloy.
     */
    @Test(timeout = 60000)
    public void temporalCyclicShiftRegisterSolvesOnZ3AndAlloy() throws Exception {
        String source = """
                //# OPTIONS --tl=6
                final tape
                    c[5] ?
                [ initially (tape.c[0] && no tape.c[1..4]) ]
                for i in 0..4
                    [ X tape.c[i] <=> tape.c[(i + 4) % 5] ]
                assert [ G (#tape.c = 1) ]
                """;
        ToIr.Result ir = compile(source);
        try (Z3Backend z3 = new Z3Backend(ir)) {
            assertNotNull("Z3 should find cyclic shift trace", z3.nextTrace());
            var checks = z3.checkAssertions();
            assertEquals(1, checks.size());
            assertEquals("Z3 temporal assertion should hold: " + checks.get(0),
                    Z3Backend.AssertionStatus.HOLDS, checks.get(0).status());
        }
        AlloyBackend alloy = new AlloyBackend(() -> ir, "shift.cfr", new AlloyBackend.Options(4, false, false, 6));
        try {
            alloy.prepare();
            assertTrue("Model must be dynamic", alloy.isDynamic());
            assertNotNull("Alloy should find cyclic shift trace", alloy.next(QUIET));
            assertEquals("Alloy temporal assertion should hold", 0,
                    alloy.checkStatus(QUIET, null, shown -> {}));
        } finally {
            alloy.quit();
        }
    }

    /**
     * Parameterized optimization model ({@code Buffer<N>}) using {@code sum} over
     * indexed sequences and {@code << minimize ... >>} on Choco-solver and Z3.
     */
    @Test(timeout = 60000)
    public void parameterizedBufferOptimizationWorksOnChocoAndZ3() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=50
                abstract Buffer<N>
                    slot[N] -> integer
                    for i in 0..N-1
                        [ slot[i] >= i + 1 && slot[i] <= 10 ]
                    total -> integer = sum slot

                buf : Buffer<4>
                << minimize buf.total >>
                """;
        ToIr.Result ir = compile(source);
        // Minimum total is 1 + 2 + 3 + 4 = 10.
        var built = ToAst.toAst(ir.model());
        assertEquals(List.of(), built.diagnostics());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "buf.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), built.model());
        ClaferOptimizer choco = ClaferCompiler.compile(built.model(), scope, built.objectives()[0]);
        assertTrue("Choco-solver should find optimum", choco.find());
        assertEquals(10, choco.optimalValues()[0]);

        try (Z3Backend z3 = new Z3Backend(ir)) {
            var batch = z3.nextParetoBatch();
            assertNotNull("Z3 should find optimum", batch);
            assertEquals(10L, ((ClaferModel.BigIntValue) batch.values().get(0)).value().longValueExact());
        }
    }

    /**
     * B1 end-to-end verification across Choco-solver, Z3, and Alloy:
     * zero-length {@code Buffer<0>} sum/product identities, prefix sums/products,
     * empty-slice {@code .dref} all-different comparisons, strict D3 {@code min}/{@code max}
     * empty-set semantics, and typed empty-slice reference targets (optional SAT vs mandatory UNSAT).
     */
    @Test(timeout = 60000)
    public void b1EmptySlicesAggregatesDrefAndRefTargetsAcrossBackends() throws Exception {
        // 1. Buffer<0> sum = 0 and product = 1 on Choco-solver and Z3
        String buf0 = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Buffer<N>
                    slot[N] -> integer
                    total -> integer = sum slot
                    prod -> integer = product slot
                buf : Buffer<0>
                assert [ buf.total = 0 && buf.prod = 1 ]
                """;
        ToIr.Result buf0Ir = compile(buf0);
        assertTrue("Choco-solver Buffer<0> should be SAT", chocoSolver(buf0Ir).find());
        assertAssertionHoldsChoco(buf0Ir);
        try (Z3Backend z3 = new Z3Backend(buf0Ir)) {
            assertNotNull("Z3 Buffer<0> should be SAT", z3.nextInstance());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, z3.checkAssertions().get(0).status());
        }

        // 2. Prefix sums on Choco-solver, Z3, and Alloy
        String prefixSum = """
                //# OPTIONS --minint=0 --maxint=20
                a[3] -> integer
                prefix[3] -> integer
                [ a[0] = 2 && a[1] = 3 && a[2] = 5 ]
                for i in 0..2
                    [ prefix[i] = sum a[0..i-1] + a[i] ]
                assert [ prefix[0] = 2 && prefix[1] = 5 && prefix[2] = 10 ]
                """;
        ToIr.Result prefixIr = compile(prefixSum);
        assertAssertionHoldsChoco(prefixIr);
        try (Z3Backend z3 = new Z3Backend(prefixIr)) {
            assertEquals(Z3Backend.AssertionStatus.HOLDS, z3.checkAssertions().get(0).status());
        }
        assertAssertionHoldsAlloy(prefixIr, 6);

        // 3. Empty-slice .dref all-different over {1,2,3} yields exact 3! = 6 permutations across Choco-solver, Z3, Alloy
        String drefAllDiff = """
                //# OPTIONS --minint=1 --maxint=3
                a[3] -> integer
                for i in 0..2
                    [ a[i] >= 1 && a[i] <= 3 ]
                    [ !(a[i].dref in a[0..i-1].dref) ]
                """;
        ToIr.Result drefIr = compile(drefAllDiff);
        assertEquals("Choco-solver permutations", 6, countChoco(drefIr, 10));
        assertEquals("Z3 permutations", 6, countZ3(drefIr, 10));
        assertEquals("Alloy permutations", 6, countAlloy(drefIr, 10));

        // 4. Strict D3 empty-set semantics for min/max on Z3: no (min a[0..-1]) is SAT, min a[0..-1] = 0 is UNSAT
        ToIr.Result minEmptySat = compile("//# OPTIONS --minint=0 --maxint=5\na[2] -> integer\n[ no (min a[0..-1]) && no (max a[0..-1]) ]\n");
        try (Z3Backend z3 = new Z3Backend(minEmptySat)) {
            assertNotNull("Z3 no (min a[0..-1]) must be SAT", z3.nextInstance());
        }
        ToIr.Result minEmptyUnsat = compile("//# OPTIONS --minint=0 --maxint=5\na[2] -> integer\n[ min a[0..-1] = 0 ]\n");
        try (Z3Backend z3 = new Z3Backend(minEmptyUnsat)) {
            assertNull("Z3 min a[0..-1] = 0 must be UNSAT (D3 empty set != {0})", z3.nextInstance());
        }

        // 5. Empty slice reference target: optional p ? is SAT (with no p), mandatory p is UNSAT across all 3 backends
        String optEmptyRef = """
                abstract Node
                abstract Graph<N>
                    n[N] : Node
                    p -> n[0..N-1] ?
                g : Graph<0>
                assert [ no g.p ]
                """;
        ToIr.Result optRefIr = compile(optEmptyRef);
        assertTrue("Choco-solver optional empty ref target must be SAT", chocoSolver(optRefIr).find());
        assertAssertionHoldsChoco(optRefIr);
        try (Z3Backend z3 = new Z3Backend(optRefIr)) {
            assertNotNull("Z3 optional empty ref target must be SAT", z3.nextInstance());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, z3.checkAssertions().get(0).status());
        }
        assertEquals("Alloy optional empty ref target must be SAT", 1, countAlloy(optRefIr, 5));
        assertAssertionHoldsAlloy(optRefIr, 4);

        String mandEmptyRef = """
                abstract Node
                abstract Graph<N>
                    n[N] : Node
                    p -> n[0..N-1]
                g : Graph<0>
                """;
        ToIr.Result mandRefIr = compile(mandEmptyRef);
        assertEquals("Choco-solver mandatory empty ref target must be UNSAT", 0, countChocoOrInsufficient(mandRefIr, 5));
        try (Z3Backend z3 = new Z3Backend(mandRefIr)) {
            assertNull("Z3 mandatory empty ref target must be UNSAT", z3.nextInstance());
        }
        assertEquals("Alloy mandatory empty ref target must be UNSAT", 0, countAlloy(mandRefIr, 5));

        // Also test empty slice p -> n[0..-1] when Node DOES have concrete instances (n[2] : Node)
        String mandEmptySliceRef = """
                abstract Node
                n[2] : Node
                p -> n[0..-1]
                """;
        ToIr.Result mandSliceIr = compile(mandEmptySliceRef);
        assertFalse("Choco-solver mandatory p -> n[0..-1] must be UNSAT", chocoSolver(mandSliceIr).find());
        try (Z3Backend z3 = new Z3Backend(mandSliceIr)) {
            assertNull("Z3 mandatory p -> n[0..-1] must be UNSAT", z3.nextInstance());
        }
        assertEquals("Alloy mandatory p -> n[0..-1] must be UNSAT", 0, countAlloy(mandSliceIr, 5));

        String optEmptySliceRef = """
                abstract Node
                n[2] : Node
                p -> n[0..-1] ?
                assert [ no p ]
                """;
        ToIr.Result optSliceIr = compile(optEmptySliceRef);
        assertTrue("Choco-solver optional p -> n[0..-1] ? must be SAT", chocoSolver(optSliceIr).find());
        assertAssertionHoldsChoco(optSliceIr);
        try (Z3Backend z3 = new Z3Backend(optSliceIr)) {
            assertNotNull("Z3 optional p -> n[0..-1] ? must be SAT", z3.nextInstance());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, z3.checkAssertions().get(0).status());
        }
        assertEquals("Alloy optional p -> n[0..-1] ? must be SAT", 1, countAlloy(optSliceIr, 5));
        assertAssertionHoldsAlloy(optSliceIr, 4);
    }

    /**
     * B2 end-to-end verification across Choco-solver, Z3, and Alloy:
     * {@code OptArr<0>} must be SAT (no {@code Word_0} emitted) and
     * conditional recursive {@code Tree<2>} terminates cleanly and solves.
     */
    @Test(timeout = 60000)
    public void b2OptArrZeroIsSatAndTreeTerminatesAcrossBackends() throws Exception {
        String optArr = """
                abstract Word<N> 1..2
                    bit[N] ?
                abstract OptArr<N>
                    arr[N] : Word<N>
                a : OptArr<0>
                """;
        ToIr.Result optIr = compile(optArr);
        assertTrue("Choco-solver OptArr<0> must be SAT", chocoSolver(optIr).find());
        try (Z3Backend z3 = new Z3Backend(optIr)) {
            assertNotNull("Z3 OptArr<0> must be SAT", z3.nextInstance());
        }
        assertEquals("Alloy OptArr<0> must be SAT", 1, countAlloy(optIr, 5));

        String tree = """
                //# OPTIONS --minint=0 --maxint=10
                abstract Tree<N>
                    val -> integer = N
                    child[if N > 0 then 2 else 0] : Tree<N - 1>
                t : Tree<2>
                assert [ t.val = 2 && t.child[0].val = 1 && t.child[1].child[0].val = 0 ]
                """;
        ToIr.Result treeIr = compile(tree);
        assertTrue("Choco-solver Tree<2> must be SAT", chocoSolver(treeIr).find());
        assertAssertionHoldsChoco(treeIr);
        try (Z3Backend z3 = new Z3Backend(treeIr)) {
            assertNotNull("Z3 Tree<2> must be SAT", z3.nextInstance());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, z3.checkAssertions().get(0).status());
        }
        assertAssertionHoldsAlloy(treeIr, 4);
    }

    /**
     * B8 end-to-end verification on Choco-solver and Z3:
     * overlapping slice union {@code sum (a[0..1] ++ a[1..2])} retains both occurrences of {@code a_1},
     * whereas explicit {@code sum (a[0] ++ a[0])} retains Clafer's union-operand sum semantics.
     */
    @Test(timeout = 60000)
    public void b8OverlappingSliceUnionRetainsOccurrencesOnChocoAndZ3() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                a[3] -> integer
                [ a[0] = 2 && a[1] = 3 && a[2] = 5 ]
                assert [ sum (a[0..1] ++ a[1..2]) = 13 ]
                assert [ sum (a[0] ++ a[0]) = 4 ]
                """;
        ToIr.Result ir = compile(source);
        assertAssertionHoldsChoco(ir);
        try (Z3Backend z3 = new Z3Backend(ir)) {
            var checks = z3.checkAssertions();
            assertEquals(2, checks.size());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, checks.get(0).status());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, checks.get(1).status());
        }
    }

    /**
     * End-to-end verification across Choco-solver, Z3, and Alloy for variables bound
     * to empty slices in quantifiers (including {@code disj}) and {@code let}
     * expressions, as well as zero-length arrays inside parameterized abstracts.
     */
    @Test(timeout = 60000)
    public void boundVariablesOverEmptySlicesSolveConsistentlyAcrossAllBackends() throws Exception {
        // 1. Pairwise distinct values over {0, 1} for 3 slots: UNSAT (with empty a[0..-1] at i = 0).
        // Z3 supports unions of distinct sibling references directly; Choco-solver and Alloy require a shared super-ref.
        String unsatPairwise = """
                //# OPTIONS --minint=0 --maxint=5
                a[3] -> integer
                    [ this >= 0 && this <= 1 ]
                for i in 0..2
                    [ all x : a[0..i-1] | x.dref != a[i].dref ]
                """;
        ToIr.Result unsatIr = compile(unsatPairwise);
        assertEquals("Z3 should be UNSAT", 0, countZ3(unsatIr, 5));

        String unsatPairwiseSuper = """
                //# OPTIONS --minint=0 --maxint=5
                abstract Slot -> integer
                    [ this >= 0 && this <= 1 ]
                a[3] : Slot
                for i in 0..2
                    [ all x : a[0..i-1] | x.dref != a[i].dref ]
                """;
        ToIr.Result unsatSuperIr = compile(unsatPairwiseSuper);
        assertEquals("Choco-solver should be UNSAT", 0, countChoco(unsatSuperIr, 5));
        assertEquals("Z3 should be UNSAT", 0, countZ3(unsatSuperIr, 5));
        assertEquals("Alloy should be UNSAT", 0, countAlloy(unsatSuperIr, 5));

        // 2. Pairwise distinct values over {0, 1, 2} for 3 slots: 3! = 6 instances
        String satPairwise = """
                //# OPTIONS --minint=0 --maxint=5
                a[3] -> integer
                    [ this >= 0 && this <= 2 ]
                for i in 0..2
                    [ all x : a[0..i-1] | x.dref != a[i].dref ]
                """;
        ToIr.Result satIr = compile(satPairwise);
        assertEquals("Z3 should find 6 permutations", 6, countZ3(satIr, 10));

        String satPairwiseSuper = """
                //# OPTIONS --minint=0 --maxint=5
                abstract Slot -> integer
                    [ this >= 0 && this <= 2 ]
                a[3] : Slot
                for i in 0..2
                    [ all x : a[0..i-1] | x.dref != a[i].dref ]
                """;
        ToIr.Result satSuperIr = compile(satPairwiseSuper);
        assertEquals("Choco-solver should find 6 permutations", 6, countChoco(satSuperIr, 10));
        assertEquals("Z3 should find 6 permutations", 6, countZ3(satSuperIr, 10));
        assertEquals("Alloy should find 6 permutations", 6, countAlloy(satSuperIr, 10));

        // 3. Disjoint quantifiers, let bindings, child navigation, and Wd<0> zero-length template
        String combined = """
                //# OPTIONS --minint=0 --maxint=5
                a[3] -> integer
                    [ this = 1 ]
                row[2]
                    c ?
                    [ c ]
                abstract Wd<N>
                    t[N] -> integer
                    [ all x : t | x.dref >= 0 ]
                    [ let x = t in (some x => x.dref = 0) ]
                w0 : Wd<0>
                abstract Grid<R, C>
                    r[R]
                        c[C] -> integer
                    [ all x : r | all y : x.c | y.dref >= 0 ]
                g0 : Grid<0, 2>
                g1 : Grid<2, 0>

                assert [ all disj x; y : a[1..0] | x.dref != y.dref ]
                assert [ no x : a[1..0] | x.dref = 1 ]
                assert [ lone x : a[1..0] | x.dref = 1 ]
                assert [ !(some x : a[1..0] | x.dref = 1) ]
                assert [ !(one x : a[1..0] | x.dref = 1) ]
                assert [ let x = a[1..0] in (some x => x.dref = 0) ]
                assert [ all x : row[1..0] | some x.c ]
                assert [ let x = a[1..0] in (sum x = 0 && product x = 1) ]
                assert [ all x : a[1..0] | x >= 0 && x + 1 > 0 ]
                """;
        ToIr.Result combinedIr = compile(combined);
        assertEquals("Choco-solver combined empty-slice model should have 1 instance", 1, countChoco(combinedIr, 5));
        assertAssertionHoldsChoco(combinedIr);
        try (Z3Backend z3 = new Z3Backend(combinedIr)) {
            assertNotNull("Z3 combined empty-slice model must be SAT", z3.nextInstance());
            for (var check : z3.checkAssertions()) {
                assertEquals("Z3 assertion should hold: " + check, Z3Backend.AssertionStatus.HOLDS, check.status());
            }
        }
        assertEquals("Alloy combined empty-slice model should have 1 instance", 1, countAlloy(combinedIr, 5));
        assertAssertionHoldsAlloy(combinedIr, 4);

        // 4. Standalone Wd<0> with no other concrete clafers
        String standaloneWd0 = """
                abstract Wd<N>
                    t[N] -> integer
                    [ all x : t | x.dref >= 0 ]
                w : Wd<0>
                """;
        ToIr.Result wd0Ir = compile(standaloneWd0);
        assertEquals("Choco-solver standalone Wd<0> should have 1 instance", 1, countChoco(wd0Ir, 5));
        assertEquals("Z3 standalone Wd<0> should have 1 instance", 1, countZ3(wd0Ir, 5));
        assertEquals("Alloy standalone Wd<0> should have 1 instance", 1, countAlloy(wd0Ir, 5));

        // 5. Double, decimal, real, and string on Wd<0> in Z3
        String primWd0 = """
                abstract WdDbl<N>
                    t[N] -> double
                    [ all x : t | x.dref >= 0.0e0 ]
                    [ let x = t in (some x => x.dref = 0.0e0) ]
                abstract WdDec<N>
                    t[N] -> decimal
                    [ all x : t | x.dref >= 0.0 ]
                    [ let x = t in (some x => x.dref = 0.0) ]
                abstract WdReal<N>
                    t[N] -> real
                    [ all x : t | x.dref >= 0 ]
                    [ let x = t in (some x => x.dref = 0) ]
                abstract WdStr<N>
                    t[N] -> string
                    [ all x : t | x.dref = "ok" ]
                    [ let x = t in (some x => x.dref = "ok") ]
                d : WdDbl<0>
                c : WdDec<0>
                r : WdReal<0>
                s : WdStr<0>
                """;
        ToIr.Result primWd0Ir = compile(primWd0);
        assertEquals("Z3 primitive Wd<0> should have 1 instance", 1, countZ3(primWd0Ir, 5));

        // 6. Nested let-to-quantifier loop: let x = a[0..i-1] in (some x => (all y : x | y.dref != a[i].dref))
        String letToQuant = """
                //# OPTIONS --minint=0 --maxint=5
                abstract Slot -> integer
                    [ this >= 0 && this <= 2 ]
                a[3] : Slot
                for i in 0..2
                    [ let x = a[0..i-1] in (some x => (all y : x | y.dref != a[i].dref)) ]
                """;
        ToIr.Result letToQuantIr = compile(letToQuant);
        assertEquals("Choco-solver let-to-quant should find 6 permutations", 6, countChoco(letToQuantIr, 10));
        assertEquals("Z3 let-to-quant should find 6 permutations", 6, countZ3(letToQuantIr, 10));
        assertEquals("Alloy let-to-quant should find 6 permutations", 6, countAlloy(letToQuantIr, 10));
    }

    @Test(timeout = 60000)
    public void sliceUnionsMatchExplicitAndLetBoundOccurrences() throws Exception {
        for (String operand : List.of("a[0] ++ a[0]", "a[0..0] ++ a[0..0]",
                "let s = a[0..0] in s ++ s")) {
            ToIr.Result ir = compile("a[2] -> integer\n[ a[0] = 2 ]\n[ sum (" + operand + ") = 4 ]\n");
            assertTrue(operand, chocoSolver(ir).find());
            try (Z3Backend z3 = new Z3Backend(ir)) {
                assertNotNull(operand, z3.nextInstance());
            }
        }
    }

    @Test(timeout = 60000)
    public void emptyTrailingSlicesRetainReceiverDefinedness() throws Exception {
        for (String selection : List.of("x[1..0]", "x[1..0].dref", "z", "z[*]", "z[*].dref")) {
            for (int divisor : List.of(0, 1)) {
                String source = "d -> integer = " + divisor + "\nA[2]\n"
                        + "  x[2] -> integer\n  z[0] -> integer\n"
                        + "[ no (if (1 / d = 0) then A[0] else A[1])." + selection + " ]\n";
                ToIr.Result ir = compile(source);
                try (Z3Backend z3 = new Z3Backend(ir)) {
                    assertEquals(source, divisor != 0, z3.nextInstance() != null);
                }
            }
        }
    }

    @Test(timeout = 60000)
    public void temporalEmptySliceReferenceTargetsUseLegalAlloyBounds() throws Exception {
        for (String cardinality : List.of("?", "1")) {
            ToIr.Result ir = compile("//# OPTIONS --tl=2\nn[2] ?\np -> n[0..-1] "
                    + cardinality + "\n[ initially (no p) ]\n");
            try (Z3Backend z3 = new Z3Backend(ir)) {
                assertEquals(cardinality, cardinality.equals("?"), z3.nextTrace() != null);
            }
            AlloyBackend alloy = new AlloyBackend(() -> ir, "test.cfr",
                    new AlloyBackend.Options(4, true, false));
            try {
                alloy.prepare();
                assertEquals(cardinality, cardinality.equals("?"), alloy.next(QUIET) != null);
            } finally {
                alloy.quit();
            }
        }
    }

    @Test
    public void emptyDecimalAggregateRetainsItsType() {
        for (String suffix : List.of("", ".dref")) {
            for (String size : List.of("0", "2")) {
                String source = "d[" + size + "] -> decimal\nv -> double\n[ sum d[1..0]"
                        + suffix + " = v ]\n";
                assertFalse(source, ToIr.toIr(source).messages().isEmpty());
            }
        }
        compile("d[2] -> decimal\nv -> decimal\n[ sum d[1..0] = v ]\n");
    }

    private static void assertAssertionHoldsChoco(ToIr.Result ir) throws Exception {
        var built = ToAst.toAst(ir.model());
        assertEquals(List.of(), built.diagnostics());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "test.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), built.model());
        assertTrue(built.assertions().length > 0);
        for (var assertion : built.assertions()) {
            assertFalse("Choco-solver found counterexample to assertion",
                    ClaferCompiler.compile(built.model(), scope, assertion).find());
        }
    }

    private static void assertAssertionHoldsAlloy(ToIr.Result ir, int bitwidth) throws Exception {
        AlloyBackend alloy = new AlloyBackend(() -> ir, "test.cfr", new AlloyBackend.Options(bitwidth, true, false));
        try {
            alloy.prepare();
            assertEquals("Alloy assertion should hold", 0, alloy.checkStatus(QUIET, null, shown -> {}));
        } finally {
            alloy.quit();
        }
    }

    private static ToIr.Result compile(String source) {
        ToIr.Result ir = ToIr.toIr(source);
        assertEquals("Compile failed:\n" + String.join("\n", ir.messages()), List.of(), ir.messages());
        return ir;
    }

    private static ClaferSolver chocoSolver(ToIr.Result ir) throws Exception {
        var built = ToAst.toAst(ir.model());
        assertEquals(List.of(), built.diagnostics());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "test.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), built.model());
        return ClaferCompiler.compile(built.model(), scope);
    }

    private static int countChoco(ToIr.Result ir, int limit) throws Exception {
        ClaferSolver solver = chocoSolver(ir);
        int count = 0;
        while (count < limit && solver.find()) {
            count++;
        }
        return count;
    }

    private static int countChocoOrInsufficient(ToIr.Result ir, int limit) throws Exception {
        try {
            return countChoco(ir, limit);
        } catch (org.clafer.ast.analysis.InsufficientScopeException e) {
            return 0;
        }
    }

    private static int countZ3(ToIr.Result ir, int limit) throws Exception {
        try (Z3Backend z3 = new Z3Backend(ir)) {
            int count = 0;
            while (count < limit && z3.nextInstance() != null) {
                count++;
            }
            return count;
        }
    }

    private static int countAlloy(ToIr.Result ir, int limit) throws Exception {
        AlloyBackend alloy = new AlloyBackend(() -> ir, "test.cfr", new AlloyBackend.Options(4, true, false));
        try {
            alloy.prepare();
            int count = 0;
            while (count < limit) {
                var shown = alloy.next(QUIET);
                if (shown == null) {
                    break;
                }
                assertTrue(shown.solution() instanceof Solution.Instance);
                count++;
            }
            return count;
        } finally {
            alloy.quit();
        }
    }
}
