package org.clafer.ir;

import java.util.Arrays;
import org.clafer.common.Check;
import org.clafer.common.IntegerRangeException;
import org.clafer.domain.BoolDomain;

/**
 * Bin-packing constraint with non-negative item sizes summing to at most
 * {@link Integer#MAX_VALUE}: for each bin {@code b},
 * {@code binLoads[b] = sum_{i : itemBins[i] == b} itemSizes[i]}.
 */
public class IrBinPacking extends IrAbstractBool {

    private final IrIntExpr[] itemBins;
    private final int[] itemSizes;
    private final IrIntExpr[] binLoads;

    IrBinPacking(IrIntExpr[] itemBins, int[] itemSizes, IrIntExpr[] binLoads, BoolDomain domain) {
        super(domain);
        this.itemBins = Check.noNullsNotEmpty(itemBins);
        this.itemSizes = Check.notNull(itemSizes);
        this.binLoads = Check.noNullsNotEmpty(binLoads);
        if (itemBins.length != itemSizes.length) {
            throw new IllegalArgumentException();
        }
        long totalSize = 0;
        for (int size : itemSizes) {
            if (size < 0) {
                throw new IllegalArgumentException("Negative bin-packing item size: " + size);
            }
            totalSize += size;
        }
        if (totalSize > Integer.MAX_VALUE) {
            throw new IntegerRangeException("bin-packing total item size", 0, totalSize);
        }
    }

    public IrIntExpr[] getItemBins() {
        return itemBins;
    }

    public int[] getItemSizes() {
        return itemSizes;
    }

    public IrIntExpr[] getBinLoads() {
        return binLoads;
    }

    @Override
    public boolean isNegative() {
        return false;
    }

    @Override
    public IrBoolExpr negate() {
        return new IrNot(this, getDomain().invert());
    }

    @Override
    public <A, B> B accept(IrBoolExprVisitor<A, B> visitor, A a) {
        return visitor.visit(this, a);
    }

    @Override
    public <A, B> B accept(IrIntExprVisitor<A, B> visitor, A a) {
        return visitor.visit(this, a);
    }

    @Override
    public boolean equals(Object obj) {
        if (obj instanceof IrBinPacking) {
            IrBinPacking other = (IrBinPacking) obj;
            return Arrays.equals(itemBins, other.itemBins)
                    && Arrays.equals(itemSizes, other.itemSizes)
                    && Arrays.equals(binLoads, other.binLoads)
                    && super.equals(other);
        }
        return false;
    }

    @Override
    public int hashCode() {
        return Arrays.hashCode(itemBins) ^ Arrays.hashCode(itemSizes) ^ Arrays.hashCode(binLoads);
    }

    @Override
    public String toString() {
        return "binPacking(" + Arrays.toString(itemBins) + ", " + Arrays.toString(itemSizes)
                + ", " + Arrays.toString(binLoads) + ")";
    }
}
