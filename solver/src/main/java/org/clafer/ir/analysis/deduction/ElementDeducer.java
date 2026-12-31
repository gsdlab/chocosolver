package org.clafer.ir.analysis.deduction;

import org.clafer.domain.Domain;
import org.clafer.ir.IrElement;
import org.clafer.ir.IrIntExpr;

/**
 *
 * @author jimmy
 */
class ElementDeducer implements IntDeducer<IrElement> {

    @Override
    public void deduce(IrElement ir, Domain domain, Deduction deduction) {
        IrIntExpr index = ir.getIndex();
        Domain[] domains = ir.getArray().getDomains();
        Domain dom = index.getDomain().boundBetween(0, domains.length - 1)
                .retainAll(i -> domain.intersects(domains[i]));
        deduction.within(index, dom);
    }
}
