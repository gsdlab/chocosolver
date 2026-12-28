package org.clafer.ir.analysis.deduction;

import org.clafer.domain.Domain;
import org.clafer.ir.IrIntExpr;
import org.clafer.ir.IrSetArrayExpr;
import org.clafer.ir.IrSetElement;

/**
 *
 * @author jimmy
 */
class SetElementDeducer implements SetDeducer<IrSetElement> {

    @Override
    public void deduceKer(IrSetElement ir, Domain ker, Deduction deduction) {
        IrIntExpr index = ir.getIndex();
        IrSetArrayExpr array = ir.getArray();
        Domain[] envs = array.getEnvs();
        Domain dom = index.getDomain().boundBetween(0, envs.length - 1)
                .retainAll(i -> ker.isSubsetOf(envs[i]));
        deduction.within(index, dom);
    }

    @Override
    public void deduceEnv(IrSetElement ir, Domain env, Deduction deduction) {
        IrIntExpr index = ir.getIndex();
        IrSetArrayExpr array = ir.getArray();
        Domain[] kers = array.getKers();
        Domain dom = index.getDomain().boundBetween(0, kers.length - 1)
                .retainAll(i -> env.isSupersetOf(kers[i]));
        deduction.within(index, dom);
    }

    @Override
    public void deduceCard(IrSetElement ir, Domain card, Deduction deduction) {
        IrIntExpr index = ir.getIndex();
        IrSetArrayExpr array = ir.getArray();
        Domain[] cards = array.getCards();
        Domain dom = index.getDomain().boundBetween(0, cards.length - 1)
                .retainAll(i -> card.intersects(cards[i]));
        deduction.within(index, dom);
    }
}
