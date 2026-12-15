package org.clafer.ir.analysis.deduction;

import org.clafer.domain.Domain;
import org.clafer.domain.Domains;
import org.clafer.ir.IrAdd;
import org.clafer.ir.IrIntExpr;

/**
 *
 * @author jimmy
 */
class AddDeducer implements IntDeducer<IrAdd> {

    @Override
    public void deduce(IrAdd ir, Domain domain, Deduction deduction) {
        IrIntExpr[] addends = ir.getAddends();
        if (addends.length == 1) {
            deduction.within(addends[0], domain.intersection(ir.getDomain()).offset(-(long) ir.getOffset()));
        } else {
            for (IrIntExpr addend : addends) {
                Domain addendDomain = addend.getDomain();
                // The difference of two valid int bounds need not fit in an int.
                // Intersect in long arithmetic before converting back to the domain.
                long low = (long) domain.getLowBound() - ir.getDomain().getHighBound()
                        + addendDomain.getHighBound();
                long high = (long) domain.getHighBound() - ir.getDomain().getLowBound()
                        + addendDomain.getLowBound();
                Domain bound = low > addendDomain.getHighBound() || high < addendDomain.getLowBound()
                        ? Domains.EmptyDomain
                        : addendDomain.boundBetween(
                                (int) Math.max(low, addendDomain.getLowBound()),
                                (int) Math.min(high, addendDomain.getHighBound()));
                deduction.within(addend, bound);
            }
        }
    }
}
