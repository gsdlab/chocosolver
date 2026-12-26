package org.clafer.ir.analysis.deduction;

import org.clafer.domain.Domain;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrMul;

/**
 *
 * @author jimmy
 */
class MulDeducer implements IntDeducer<IrMul> {

    @Override
    public void deduce(IrMul ir, Domain domain, Deduction deduction) {
        // TODO improve
        IrIntExpr multiplicand = ir.getMultiplicand();
        IrIntExpr multiplier = ir.getMultiplier();
        if (multiplicand.isConstant()) {
            propagateMul(domain, multiplicand.getLowBound(), ir.getMultiplier(), deduction);
        }
        if (multiplier.isConstant()) {
            propagateMul(domain, multiplier.getLowBound(), ir.getMultiplicand(), deduction);
        }
    }

    private void propagateMul(Domain product, int scale, IrIntExpr multiplicand, Deduction deduction) {
        if (scale > 0) {
            deduction.greaterThanEqual(multiplicand, clampInt(divCeil(product.getLowBound(), scale)));
            deduction.lessThanEqual(multiplicand, clampInt(divFloor(product.getHighBound(), scale)));
        } else if (scale < 0) {
            deduction.lessThanEqual(multiplicand, clampInt(divFloor(product.getLowBound(), scale)));
            deduction.greaterThanEqual(multiplicand, clampInt(divCeil(product.getHighBound(), scale)));
        }
    }

    private static long divFloor(long a, long b) {
        long q = a / b;
        long r = a % b;
        if (r != 0 && ((a ^ b) < 0)) {
            q--;
        }
        return q;
    }

    private static long divCeil(long a, long b) {
        long q = a / b;
        long r = a % b;
        if (r != 0 && ((a ^ b) > 0)) {
            q++;
        }
        return q;
    }

    private static int clampInt(long value) {
        if (value < Integer.MIN_VALUE) {
            return Integer.MIN_VALUE;
        }
        if (value >= Integer.MAX_VALUE) {
            return Integer.MAX_VALUE - 1;
        }
        return (int) value;
    }
}
