package org.clafer.ir.analysis.deduction;

import java.util.PrimitiveIterator;
import org.clafer.domain.Domain;
import org.clafer.domain.Domains;
import org.clafer.ir.IrBinPacking;
import org.clafer.ir.IrIntExpr;

/**
 * Feasibility-based bounds tightening for {@link IrBinPacking}.
 */
class BinPackingDeducer implements BoolDeducer<IrBinPacking> {

    @Override
    public void deduce(IrBinPacking ir, Deduction deduction) {
        IrIntExpr[] itemBins = ir.getItemBins();
        int[] itemSizes = ir.getItemSizes();
        IrIntExpr[] binLoads = ir.getBinLoads();
        int nbBins = binLoads.length;

        Domain validBins = Domains.boundDomain(0, nbBins - 1);
        long totalSize = 0;
        for (int i = 0; i < itemBins.length; i++) {
            deduction.within(itemBins[i], validBins);
            totalSize += itemSizes[i];
        }

        long[] minLoads = new long[nbBins];
        long[] maxLoads = new long[nbBins];
        for (int i = 0; i < itemBins.length; i++) {
            Domain d = itemBins[i].getDomain();
            int size = itemSizes[i];
            if (d.isConstant()) {
                int b = d.getLowBound();
                if (b >= 0 && b < nbBins) {
                    minLoads[b] += size;
                    maxLoads[b] += size;
                }
            } else {
                PrimitiveIterator.OfInt iter = d.iterator();
                while (iter.hasNext()) {
                    int b = iter.next();
                    if (b >= 0 && b < nbBins) {
                        maxLoads[b] += size;
                    }
                }
            }
        }

        for (int b = 0; b < nbBins; b++) {
            if (minLoads[b] > binLoads[b].getHighBound() || maxLoads[b] < binLoads[b].getLowBound()) {
                deduction.within(binLoads[b], Domains.EmptyDomain);
                return;
            }
            if (minLoads[b] > binLoads[b].getLowBound()) {
                deduction.greaterThanEqual(binLoads[b], (int) minLoads[b]);
            }
            if (maxLoads[b] < binLoads[b].getHighBound()) {
                deduction.lessThanEqual(binLoads[b], (int) maxLoads[b]);
            }
        }

        for (int i = 0; i < itemBins.length; i++) {
            Domain d = itemBins[i].getDomain();
            if (d.isConstant()) {
                continue;
            }
            int size = itemSizes[i];
            PrimitiveIterator.OfInt iter = d.iterator();
            while (iter.hasNext()) {
                int b = iter.next();
                if (b < 0 || b >= nbBins) {
                    continue;
                }
                if (minLoads[b] + size > binLoads[b].getHighBound()) {
                    deduction.notEqual(itemBins[i], b);
                } else if (maxLoads[b] - size < binLoads[b].getLowBound()) {
                    deduction.equal(itemBins[i], b);
                }
            }
        }

        long sumLow = 0;
        long sumHigh = 0;
        for (int b = 0; b < nbBins; b++) {
            sumLow += binLoads[b].getLowBound();
            sumHigh += binLoads[b].getHighBound();
        }
        for (int b = 0; b < nbBins; b++) {
            long lb = totalSize - (sumHigh - binLoads[b].getHighBound());
            long ub = totalSize - (sumLow - binLoads[b].getLowBound());
            if (lb > binLoads[b].getHighBound() || ub < binLoads[b].getLowBound()) {
                deduction.within(binLoads[b], Domains.EmptyDomain);
                return;
            }
            if (lb > binLoads[b].getLowBound()) {
                deduction.greaterThanEqual(binLoads[b], (int) lb);
            }
            if (ub < binLoads[b].getHighBound()) {
                deduction.lessThanEqual(binLoads[b], (int) ub);
            }
        }
    }
}
