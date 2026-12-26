package org.clafer.ir;

import org.clafer.common.UnsatisfiableException;
import org.junit.Test;
import static org.clafer.ir.Irs.*;
import static org.junit.Assert.*;

public class IrArithmeticDefinednessTest {
    @Test public void constantZeroDivisorsAreUnsatisfiableEvenWithZeroNumerators() {
        assertThrows(UnsatisfiableException.class, () -> div(Zero, Zero));
        assertThrows(UnsatisfiableException.class, () -> mod(Zero, Zero));
    }

    @Test public void zeroNumeratorsOnlyFoldWithProvablyNonzeroDivisors() {
        var possiblyZero = boundInt("possiblyZero", -2, 2);
        assertTrue(div(Zero, possiblyZero) instanceof IrDiv);
        assertTrue(mod(Zero, possiblyZero) instanceof IrMod);
        for (var nonzero : new IrIntExpr[]{boundInt("positive", 1, 2), boundInt("negative", -2, -1)}) {
            assertEquals(Zero, div(Zero, nonzero));
            assertEquals(Zero, mod(Zero, nonzero));
        }
    }
}
