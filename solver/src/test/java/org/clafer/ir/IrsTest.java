package org.clafer.ir;

import org.chocosolver.solver.Model;
import org.chocosolver.solver.variables.SetVar;
import org.clafer.domain.Domains;
import static org.clafer.ir.Irs.EmptySet;
import static org.clafer.ir.Irs.False;
import static org.clafer.ir.Irs.True;
import static org.clafer.ir.Irs.array;
import static org.clafer.ir.Irs.boundInt;
import static org.clafer.ir.Irs.constant;
import static org.clafer.ir.Irs.set;
import static org.clafer.ir.Irs.singleton;
import static org.clafer.ir.Irs.subarray;
import static org.clafer.ir.Irs.subsetEq;
import org.clafer.ir.compiler.IrCompiler;
import org.clafer.ir.compiler.IrSolutionMap;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/**
 * @author Michał Antkiewicz
 */
public class IrsTest {

    /**
     * A constant subarray that runs past the end of the array is padded with
     * -1, as in Constraints.subarray, instead of reading past the end.
     */
    @Test
    public void testConstantSubarrayPastTheEnd() {
        IrIntArrayExpr sub = subarray(array(constant(1), constant(2), constant(3)), constant(2), constant(3));

        assertTrue(sub instanceof IrIntArrayVar);
        IrIntExpr[] elements = ((IrIntArrayVar) sub).getArray();
        assertEquals(3, elements.length);
        assertEquals(constant(3), elements[0]);
        assertEquals(constant(-1), elements[1]);
        assertEquals(constant(-1), elements[2]);
    }

    @Test
    public void testSubsetEqSimplifications() {
        IrIntVar value = boundInt("v", 0, 1);
        IrSetExpr single = singleton(value);
        IrSetVar maybeEmpty = set("s", Domains.boundDomain(0, 1), Domains.EmptyDomain, Domains.boundDomain(0, 1));
        IrSetVar nonEmpty = set("n", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(1, 2));
        IrSetVar atLeastTwo = set("two", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(2, 3));
        IrSetVar outsideKer = set("k", Domains.boundDomain(0, 2), Domains.constantDomain(2), Domains.boundDomain(1, 2));

        assertEquals(True, subsetEq(maybeEmpty, maybeEmpty));
        assertEquals(True, subsetEq(EmptySet, single));
        assertTrue(subsetEq(maybeEmpty, single) instanceof IrSubsetEq);
        assertTrue(subsetEq(nonEmpty, single) instanceof IrSetEquality);
        assertEquals(False, subsetEq(atLeastTwo, single));
        assertEquals(False, subsetEq(outsideKer, single));
    }

    @Test
    public void testSingletonSubsetEqPrunesCardinalityAtRoot() throws Exception {
        IrModule module = new IrModule();
        IrIntVar value = boundInt("v", 0, 2);
        IrSetVar sub = set("sub", Domains.boundDomain(0, 2), Domains.EmptyDomain, Domains.boundDomain(0, 3));
        module.addConstraint(subsetEq(sub, singleton(value)));

        Model model = new Model();
        // Disable FBBT coalescing so SubsetEqDeducer does not pre-prune sub's
        // cardinality before IrCompiler.visit(IrSingleton) and PropSubsetEqCard run.
        IrSolutionMap map = IrCompiler.compile(module, model, false);
        SetVar compiledSub = map.getVar(sub).getRight();
        assertEquals(0, compiledSub.getCard().getLB());
        assertEquals(3, compiledSub.getCard().getUB());

        model.getSolver().propagate();

        assertEquals(0, compiledSub.getCard().getLB());
        assertEquals(1, compiledSub.getCard().getUB());
    }
}
