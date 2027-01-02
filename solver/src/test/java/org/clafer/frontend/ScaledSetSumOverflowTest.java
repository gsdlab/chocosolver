package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.util.List;
import java.util.Map;
import org.clafer.ast.ToAst;
import org.clafer.common.IntegerRangeException;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.domain.Domain;
import org.clafer.domain.Domains;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.ir.Irs;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Regression tests for #286: Choco-solver integer overflow in scaled set sums, wide
 * domain sizes, and GlobalCardAnalyzer integer scope bounds.
 */
public class ScaledSetSumOverflowTest {

    private static ClaferSolver compileChoco(String source, int minint, int maxint, ClaferOption option) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model()).toBuilder()
                .intLow(minint).intHigh(maxint);
        return ClaferCompiler.compile(ast.model(), scope, option);
    }

    private static boolean hasZ3Instance(String source, int minint, int maxint) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var options = new Z3Options(
                Map.of(),
                BigInteger.valueOf(minint),
                BigInteger.valueOf(maxint),
                0,
                0,
                10000,
                false,
                false,
                256,
                1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(input, options)) {
            return z3.next(quiet) != null;
        }
    }

    private static void assertValidScaledSumInstance(InstanceModel instance, long factor, long minX, boolean upperBound) {
        java.util.Set<Integer> uniqueW = new java.util.HashSet<>();
        long xVal = 0;
        boolean foundX = false;
        for (InstanceClafer top : instance.getTopClafers()) {
            if (top.getType().getName().equals("Item")) {
                for (InstanceClafer child : top.getChildren()) {
                    if (child.getType().getName().equals("w")) {
                        uniqueW.add((Integer) child.getRef());
                    }
                }
            } else if (top.getType().getName().equals("x")) {
                xVal = (Integer) top.getRef();
                foundX = true;
            }
        }
        long wSum = uniqueW.stream().mapToLong(Integer::longValue).sum();
        assertTrue("Missing x in instance: " + instance, foundX);
        assertTrue("Expected x >= " + minX + " but got " + xVal, xVal >= minX);
        if (upperBound) {
            assertTrue("Expected x (" + xVal + ") <= " + factor + " * setSum(w) (" + (factor * wSum) + ")",
                    xVal <= factor * wSum);
        } else {
            assertTrue("Expected x (" + xVal + ") >= " + factor + " * setSum(w) (" + (factor * wSum) + ")",
                    xVal >= factor * wSum);
        }
    }

    @Test(timeout = 60000)
    public void issue286WrongInstanceReproducerRejectsOverflowingScale() throws Exception {
        String source = """
                Item 3
                  w -> integer
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var err = assertThrows("Expected IntegerRangeException for " + option,
                    IntegerRangeException.class,
                    () -> compileChoco(source, -300_000_000, 300_000_000, option));
            assertTrue(err.getMessage(), err.getMessage().contains("--backend z3"));
        }
        assertTrue(hasZ3Instance(source, -300_000_000, 300_000_000));
    }

    @Test(timeout = 60000)
    public void issue286FalseUnsatReproducerRejectsOverflowingScale() throws Exception {
        String twoItems = """
                Item 2
                  w -> integer
                  [ w >= -100000000 ]
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertThrows("Expected IntegerRangeException for Item 2 at +/-4e8 with " + option,
                    IntegerRangeException.class,
                    () -> compileChoco(twoItems, -400_000_000, 400_000_000, option));
        }
        assertTrue(hasZ3Instance(twoItems, -400_000_000, 400_000_000));

        String threeItems = """
                Item 3
                  w -> integer
                  [ w >= -100000000 ]
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            assertThrows("Expected IntegerRangeException for Item 3 at +/-3e8 with " + option,
                    IntegerRangeException.class,
                    () -> compileChoco(threeItems, -300_000_000, 300_000_000, option));
        }
        assertTrue(hasZ3Instance(threeItems, -300_000_000, 300_000_000));
    }

    @Test(timeout = 60000)
    public void issue286WideSetSumThrowsRangeErrorInsteadOfTroveCrash() throws Exception {
        String scaled = """
                Item 3
                  w -> integer
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        assertThrows(IntegerRangeException.class,
                () -> compileChoco(scaled, -400_000_000, 400_000_000, ClaferOption.Default));

        // Even without scaling, Item 3 at +/-4e8 has set-sum bounds [-1.2e9, 1.2e9] whose
        // width (2.4e9) exceeds Choco-solver's IntVar range limit; must fail with IntegerRangeException.
        String unscaled = """
                Item 3
                  w -> integer
                x -> integer
                [ x <= Item.w ]
                [ x >= 100000000 ]
                """;
        assertThrows(IntegerRangeException.class,
                () -> compileChoco(unscaled, -400_000_000, 400_000_000, ClaferOption.Default));

        // Wide set cardinality (requires SetVar over 800M envelope) throws IntegerRangeException
        // instead of crashing Trove or running out of heap memory.
        String wideSetCard = """
                Item 3
                  w -> integer
                [ #(Item.w.dref) = 2 ]
                """;
        var cardErr = assertThrows(IntegerRangeException.class,
                () -> compileChoco(wideSetCard, -400_000_000, 400_000_000, ClaferOption.Default));
        assertTrue(cardErr.getMessage(), cardErr.getMessage().contains("set envelope"));

        // Set sum whose endpoints themselves overflow int32.
        String eightItems = """
                Item 8
                  w -> integer
                x -> integer
                [ x <= Item.w ]
                """;
        var err = assertThrows(IntegerRangeException.class,
                () -> compileChoco(eightItems, -400_000_000, 400_000_000, ClaferOption.Default));
        assertTrue(err.getMessage(), err.getMessage().contains("set sum"));
    }

    @Test(timeout = 60000)
    public void issue286WideIntegerScopeThrowsRangeErrorInsteadOfGlobalCardCrash() throws Exception {
        String unconstrained = "w -> integer\n";
        assertThrows(IntegerRangeException.class,
                () -> compileChoco(unconstrained, -2_000_000_000, 2_000_000_000, ClaferOption.Default));
        assertThrows(IntegerRangeException.class,
                () -> compileChoco(unconstrained, -2_147_483_647, 2_147_483_646, ClaferOption.Default));
        assertThrows(IntegerRangeException.class,
                () -> compileChoco(unconstrained, -2_000_000_000, Integer.MAX_VALUE, ClaferOption.Default));

        // Narrowed by FBBT inside +/-2e9 still compiles and solves cleanly.
        String narrowed = "w -> integer\n[ w in 1, 2 ]\n";
        var solver = compileChoco(narrowed, -2_000_000_000, 2_000_000_000, ClaferOption.Default);
        assertEquals(2, solver.allInstances().length);
    }

    @Test(timeout = 60000)
    public void representableWideScaledSetSumsSolveSoundly() throws Exception {
        // Item 2 at +/-3e8: Item.w in [-6e8, 6e8] fits in Choco-solver IntVar; 3 * Item.w in [-1.8e9, 1.8e9]
        // fits in Domain but exceeds 32-bit IntAffineView/PropScalar range width (3.6e9).
        String twoItems = """
                Item 2
                  w -> integer
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(twoItems, -300_000_000, 300_000_000, option);
            assertTrue("Expected SAT with " + option, solver.find());
            assertValidScaledSumInstance(solver.instance(), 3L, 100_000_000L, true);
        }

        // Valid witness where 3 * Item.w exceeds maxint (3 * 4e8 = 1.2e9 > 3e8).
        String aboveMaxInt = """
                Item 2
                  w -> integer
                  [ w >= 200000000 ]
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        for (ClaferOption option : List.of(ClaferOption.Default, ClaferOption.Basic)) {
            var solver = compileChoco(aboveMaxInt, -300_000_000, 300_000_000, option);
            assertTrue("Expected SAT when 3*Item.w > maxint with " + option, solver.find());
            assertValidScaledSumInstance(solver.instance(), 3L, 100_000_000L, true);
        }

        // Impossible case must be UNSAT.
        String impossible = """
                Item 2
                  w -> integer
                  [ w <= 0 ]
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        assertFalse(compileChoco(impossible, -300_000_000, 300_000_000, ClaferOption.Default).find());

        // Negative scale and reified linear comparison on wide scaled set sum.
        String negativeAndReified = """
                Item 2
                  w -> integer
                x -> integer
                Flag ?
                [ Flag <=> (x >= (-3) * Item.w) ]
                [ some Flag ]
                [ x >= 100000000 ]
                """;
        var negSolver = compileChoco(negativeAndReified, -300_000_000, 300_000_000, ClaferOption.Default);
        assertTrue(negSolver.find());
        assertValidScaledSumInstance(negSolver.instance(), -3L, 100_000_000L, false);

        // Item 3 at +/-2e8 also has Item.w in [-6e8, 6e8] and 3 * Item.w in [-1.8e9, 1.8e9].
        String threeAtTwoE8 = """
                Item 3
                  w -> integer
                x -> integer
                [ x <= 3 * Item.w ]
                [ x >= 100000000 ]
                """;
        var solver3 = compileChoco(threeAtTwoE8, -200_000_000, 200_000_000, ClaferOption.Default);
        assertTrue(solver3.find());
        assertValidScaledSumInstance(solver3.instance(), 3L, 100_000_000L, true);

        // Set-sum deduplication on wide domains: equal elements contribute only once.
        String deduplicated = """
                Item 2
                  w -> integer
                  [ w >= 100000000 && w <= 100000001 ]
                x -> integer
                [ x <= Item.w && x >= Item.w ]
                """;
        // Distinct pairs with symmetry breaking: {100000000} -> 100000000,
        // {100000001} -> 100000001, {100000000, 100000001} -> 200000001.
        // Crucially, x is never 200000000 or 200000002 (bag sums).
        var dedupSolver = compileChoco(deduplicated, -250_000_000, 250_000_000, ClaferOption.Basic);
        java.util.Set<Integer> seenX = new java.util.HashSet<>();
        while (dedupSolver.find()) {
            InstanceModel inst = dedupSolver.instance();
            java.util.Set<Integer> ws = new java.util.HashSet<>();
            Integer x = null;
            for (InstanceClafer top : inst.getTopClafers()) {
                if (top.getType().getName().equals("Item")) {
                    ws.add((Integer) top.getChildren()[0].getRef());
                } else if (top.getType().getName().equals("x")) {
                    x = (Integer) top.getRef();
                }
            }
            assertEquals(ws.stream().mapToInt(Integer::intValue).sum(), x.intValue());
            seenX.add(x);
        }
        assertEquals(java.util.Set.of(100_000_000, 100_000_001, 200_000_001), seenX);
    }

    @Test(timeout = 60000)
    public void nonLinearUseOfTooWideScaledExprThrowsRangeError() throws Exception {
        // (3 * Item.w) / 2 requires materializing 3 * Item.w as a Choco-solver IntVar/view,
        // whose range width 3.6e9 exceeds Choco-solver's 32-bit IntAffineView limit.
        String nonLinear = """
                Item 2
                  w -> integer
                x -> integer
                [ x = (3 * Item.w) / 2 ]
                """;
        assertThrows(IntegerRangeException.class,
                () -> compileChoco(nonLinear, -300_000_000, 300_000_000, ClaferOption.Default));
    }

    @Test(timeout = 60000)
    public void normalRangeScaledLinearComparisonAndMediumSetEnvelopesStayFast() throws Exception {
        // Blocking #1 from PR #291 review: envelopes between 2^20 and 2^24 (e.g. doorLocks at
        // +/-50000 with 1.2M elements, or Item 3 at +/-1e6 with 2M elements) must stay representable.
        String mediumSet = """
                Item 3
                  w -> integer
                [ 7 in Item.w ]
                [ min Item.w < -5 ]
                """;
        var mediumSolver = compileChoco(mediumSet, -1_000_000, 1_000_000, ClaferOption.Default);
        assertTrue("Expected SAT for Item 3 at +/-1e6", mediumSolver.find());

        // Blocking #2 from PR #291 review: normal-range scaled linear comparisons must fall through
        // to the standard Choco-solver lowering instead of eagerly calling compileLinearCompare.
        String normalScaled = """
                Item 1
                  w -> integer
                x -> integer
                [ 2 * (sum i : Item where i.w < 30000 | i.w) = x * (max Item.w) ]
                """;
        var normalSolver = compileChoco(normalScaled, -100_000, 100_000, ClaferOption.Default);
        int found = 0;
        while (found < 3 && normalSolver.find()) found++;
        assertEquals(3, found);

        // Small-scope exact-bounds soundness regression from PR #291 review.
        String smallScope = """
                Item 2
                  w -> integer
                x -> integer
                [ x = 3 * Item.w - 1000 ]
                [ x >= 100 ]
                """;
        var smallSolver = compileChoco(smallScope, -300, 300, ClaferOption.Default);
        assertTrue("Expected SAT for small-scope scaled sum", smallSolver.find());
    }

    @Test(timeout = 60000)
    public void wideSquareConstraintsDoNotExhaustMemoryAndRemainSoundWhenReified() throws Exception {
        // Reproducer #1 from PR #291 re-review: `x * x` with |x| >= 46341 must prune x via
        // PropSquareLong instead of falling back to PropTimesNaiveWithLong and OOMing.
        String neqSquare = """
                Item 4
                  w -> integer
                x -> integer
                y -> integer
                z -> integer
                [ y != x * x ]
                [ z <= 0 ]
                """;
        var solver1 = compileChoco(neqSquare, -50_000_000, 100_000_000, ClaferOption.Default);
        int found1 = 0;
        while (found1 < 3 && solver1.find()) {
            InstanceModel inst = solver1.instance();
            long x = 0, y = 0, z = 1;
            for (InstanceClafer top : inst.getTopClafers()) {
                switch (top.getType().getName()) {
                    case "x" -> x = (Integer) top.getRef();
                    case "y" -> y = (Integer) top.getRef();
                    case "z" -> z = (Integer) top.getRef();
                }
            }
            assertNotEquals(y, x * x);
            assertTrue(z <= 0);
            found1++;
        }
        assertEquals(3, found1);

        // Reproducer #2 from PR #291 re-review at +/-3e8.
        String leqSquare = """
                Item 1
                  w -> integer
                  [ w >= 0 ]
                x -> integer
                y -> integer
                [ 7 * (y * x) = 0 ]
                [ x * x <= y * #Item + 0 ]
                """;
        var solver2 = compileChoco(leqSquare, -300_000_000, 300_000_000, ClaferOption.Default);
        int found2 = 0;
        while (found2 < 3 && solver2.find()) {
            InstanceModel inst = solver2.instance();
            long x = 0, y = 0;
            for (InstanceClafer top : inst.getTopClafers()) {
                switch (top.getType().getName()) {
                    case "x" -> x = (Integer) top.getRef();
                    case "y" -> y = (Integer) top.getRef();
                }
            }
            assertEquals(0L, 7L * y * x);
            assertTrue(x * x <= y);
            found2++;
        }
        assertEquals(3, found2);

        // Reified square must not restrict x at compile time when the guard is false, and must
        // still detect overflow-scale falsehood when the guard is true.
        String reifiedFalseGuard = """
                Flag ?
                x -> integer
                y -> integer
                [ Flag => (y = x * x) ]
                [ no Flag => (x >= 100000 && y = 0) ]
                [ no Flag ]
                """;
        var reifiedFalseSolver = compileChoco(reifiedFalseGuard, -1_000_000, 1_000_000, ClaferOption.Default);
        assertTrue(reifiedFalseSolver.find());

        String reifiedTrueGuardOverflow = """
                Flag ?
                x -> integer
                y -> integer
                [ Flag => (y = x * x) ]
                [ some Flag && x >= 50000 && y <= 1000000 ]
                """;
        assertFalse(compileChoco(reifiedTrueGuardOverflow, -1_000_000, 1_000_000, ClaferOption.Default).find());

        String reifiedTrueGuardValid = """
                Flag ?
                x -> integer
                y -> integer
                [ Flag => (y = x * x) ]
                [ some Flag && x = 1000 && y = 1000000 ]
                """;
        assertTrue(compileChoco(reifiedTrueGuardValid, -1_000_000, 1_000_000, ClaferOption.Default).find());
    }

    @Test
    public void domainAndIrsOverflowGuards() {
        Domain wide = Domains.boundDomain(-1_200_000_000, 1_200_000_000);
        assertEquals(2_400_000_001L, wide.sizeLong());
        assertEquals(Integer.MAX_VALUE, wide.size());

        assertThrows(IntegerRangeException.class, () -> Domains.boundDomain(0, Integer.MAX_VALUE));
        assertThrows(IntegerRangeException.class, () -> Domains.boundDomain(Integer.MIN_VALUE, 0).minus());
        assertThrows(IntegerRangeException.class, () -> Domains.boundDomain(-Integer.MAX_VALUE, 0).minus());
        assertThrows(IntegerRangeException.class, () -> Irs.minus(Irs.constant(Integer.MIN_VALUE)));
        assertThrows(IntegerRangeException.class, () -> Irs.minus(Irs.constant(-Integer.MAX_VALUE)));
        assertThrows(IntegerRangeException.class,
                () -> Irs.mul(Irs.constant(100_000), Irs.constant(100_000), Domains.boundDomain(-10, 10)));
    }
}
