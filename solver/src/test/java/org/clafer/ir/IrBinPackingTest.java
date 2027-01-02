package org.clafer.ir;

import org.chocosolver.solver.Model;
import org.clafer.common.IntegerRangeException;
import org.clafer.common.UnsatisfiableException;
import org.clafer.domain.Domains;
import org.clafer.ir.analysis.deduction.FBBT;
import org.clafer.ir.compiler.IrCompiler;
import org.clafer.ir.compiler.IrSolutionMap;
import static org.clafer.ir.Irs.*;
import static org.junit.Assert.*;
import org.junit.Test;

/**
 * Unit tests for {@link IrBinPacking}, its FBBT deducer, and Choco-solver lowering.
 */
public class IrBinPackingTest {

    @Test
    public void testConstantSimplification() {
        IrIntVar load0 = boundInt("l0", 0, 10);
        IrIntVar load1 = boundInt("l1", 0, 10);
        assertEquals(
                and(equal(load0, 5), equal(load1, 3)),
                binPacking(new IrIntExpr[]{constant(0), constant(1), constant(0)},
                        new int[]{2, 3, 3},
                        new IrIntExpr[]{load0, load1}));
        assertEquals(False, binPacking(new IrIntExpr[]{constant(2)}, new int[]{4}, new IrIntExpr[]{load0, load1}));
        assertEquals(and(equal(load0, 0), equal(load1, 0)),
                binPacking(new IrIntExpr[0], new int[0], new IrIntExpr[]{load0, load1}));
    }

    @Test
    public void testFbbtItemEliminationAndForcing() {
        IrModule module = new IrModule();
        IrIntVar item0 = boundInt("item0", 0, 1); // size 8 -> only fits in bin 1
        IrIntVar item1 = boundInt("item1", 0, 1); // size 3 -> forced into bin 0 by bin 1 capacity
        IrIntVar load0 = boundInt("load0", 0, 5);
        IrIntVar load1 = boundInt("load1", 0, 10);
        module.addVariables(item0, item1, load0, load1);
        module.addConstraint(binPacking(
                new IrIntExpr[]{item0, item1},
                new int[]{8, 3},
                new IrIntExpr[]{load0, load1}));

        var result = new FBBT().propagate(module);
        var coalesce = result.getFst();
        assertEquals(constant(1), coalesce.get(item0));
        assertEquals(constant(0), coalesce.get(item1));
        assertEquals(constant(3), coalesce.get(load0));
        assertEquals(constant(8), coalesce.get(load1));
    }

    @Test(expected = UnsatisfiableException.class)
    public void testFbbtDetectsUnsatisfiableTotalLoad() {
        IrModule module = new IrModule();
        IrIntVar item0 = boundInt("item0", 0, 1);
        IrIntVar item1 = boundInt("item1", 0, 1);
        IrIntVar load0 = boundInt("load0", 0, 4);
        IrIntVar load1 = boundInt("load1", 0, 4);
        module.addVariables(item0, item1, load0, load1);
        module.addConstraint(binPacking(
                new IrIntExpr[]{item0, item1},
                new int[]{5, 5},
                new IrIntExpr[]{load0, load1}));
        new FBBT().propagate(module);
    }

    @Test
    public void testChocoLoweringExactSolutions() {
        IrModule module = new IrModule();
        IrIntVar item0 = boundInt("item0", 0, 1);
        IrIntVar item1 = boundInt("item1", 0, 1);
        IrIntVar item2 = boundInt("item2", 0, 1);
        IrIntVar load0 = boundInt("load0", 0, 5);
        IrIntVar load1 = boundInt("load1", 0, 5);
        module.addVariables(item0, item1, item2, load0, load1);
        module.addConstraint(binPacking(
                new IrIntExpr[]{item0, item1, item2},
                new int[]{2, 3, 4},
                new IrIntExpr[]{load0, load1}));

        Model model = new Model();
        IrSolutionMap map = IrCompiler.compile(module, model, true);
        int solutions = 0;
        while (model.getSolver().solve()) {
            int b0 = map.getValue(item0);
            int b1 = map.getValue(item1);
            int b2 = map.getValue(item2);
            int l0 = map.getValue(load0);
            int l1 = map.getValue(load1);
            assertEquals((b0 == 0 ? 2 : 0) + (b1 == 0 ? 3 : 0) + (b2 == 0 ? 4 : 0), l0);
            assertEquals((b0 == 1 ? 2 : 0) + (b1 == 1 ? 3 : 0) + (b2 == 1 ? 4 : 0), l1);
            solutions++;
        }
        // Only {2,3} + {4} and {4} + {2,3} fit in capacities (5, 5).
        assertEquals(2, solutions);
    }

    @Test(expected = IllegalArgumentException.class)
    public void testRejectsNegativeItemSize() {
        IrIntVar item0 = boundInt("item0", 0, 1);
        IrIntVar load0 = boundInt("load0", -10, 10);
        IrIntVar load1 = boundInt("load1", -10, 10);
        binPacking(new IrIntExpr[]{item0}, new int[]{-5}, new IrIntExpr[]{load0, load1});
    }

    @Test
    public void testConstantFoldingHandlesOverflowAndExcessLoad() {
        IrIntVar loadNeg = boundInt("loadNeg", Integer.MIN_VALUE, 10);
        assertEquals(False, binPacking(
                new IrIntExpr[]{constant(0), constant(0)},
                new int[]{Integer.MAX_VALUE, 1},
                new IrIntExpr[]{loadNeg}));

        IrIntVar freeItem = boundInt("freeItem", 0, 1);
        IrIntVar load0 = boundInt("load0", 0, 5);
        IrIntVar load1 = boundInt("load1", 0, 10);
        assertEquals(False, binPacking(
                new IrIntExpr[]{constant(0), freeItem},
                new int[]{6, 2},
                new IrIntExpr[]{load0, load1}));
    }

    @Test
    public void testRejectsNonConstantTotalItemSizeOverflow() {
        IrIntVar item0 = boundInt("item0", 0, 1);
        IrIntVar item1 = boundInt("item1", 0, 1);
        IrIntVar load0 = boundInt("load0", 0, 1_500_000_000);
        IrIntVar load1 = boundInt("load1", 0, 1_500_000_000);

        assertThrows(IntegerRangeException.class, () -> binPacking(
                new IrIntExpr[]{item0, item1},
                new int[]{1_500_000_000, 1_500_000_000},
                new IrIntExpr[]{load0, load1}));

        assertThrows(IntegerRangeException.class, () -> binPacking(
                new IrIntExpr[]{item0, item1},
                new int[]{Integer.MAX_VALUE, Integer.MAX_VALUE},
                new IrIntExpr[]{load0, load1}));

        assertThrows(IntegerRangeException.class, () -> binPacking(
                new IrIntExpr[]{constant(0), item1},
                new int[]{1_500_000_000, 1_500_000_000},
                new IrIntExpr[]{load0, load1}));

        assertThrows(IntegerRangeException.class, () -> new IrBinPacking(
                new IrIntExpr[]{item0, item1},
                new int[]{Integer.MAX_VALUE, 1},
                new IrIntExpr[]{load0, load1},
                Domains.TrueFalseDomain));

        // All-constant bins fold without constructing IrBinPacking and do not overflow.
        assertEquals(
                and(equal(load0, 1_500_000_000), equal(load1, 1_500_000_000)),
                binPacking(
                        new IrIntExpr[]{constant(0), constant(1)},
                        new int[]{1_500_000_000, 1_500_000_000},
                        new IrIntExpr[]{load0, load1}));
    }
}
