package org.clafer.ir;

import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.IntVar;
import org.clafer.choco.constraint.Constraints;
import org.clafer.ir.IrQuickTest.Solution;
import static org.clafer.ir.Irs.acyclic;
import org.clafer.test.NonEmpty;
import org.junit.Test;
import org.junit.runner.RunWith;

/**
 * IR equivalence and FBBT deduction tests for {@code acyclic(edges, true)} (#333).
 */
@RunWith(IrQuickTest.class)
public class IrRootedAcyclicTest {

    @Test(timeout = 60000)
    public IrBoolExpr setup(@NonEmpty IrIntVar[] edges) {
        return acyclic(edges, true);
    }

    @Solution
    public Constraint setup(IntVar[] edges) {
        return Constraints.acyclic(edges, true);
    }
}
