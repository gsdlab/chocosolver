package org.clafer.choco.constraint;

import org.chocosolver.solver.Model;
import org.chocosolver.solver.constraints.Constraint;
import org.chocosolver.solver.variables.SetVar;
import static org.chocosolver.solver.variables.Var.dom;
import static org.chocosolver.solver.variables.Var.env;
import static org.chocosolver.solver.variables.Var.ker;
import static org.clafer.choco.constraint.ConstraintQuickTest.$;
import org.clafer.choco.constraint.ConstraintQuickTest.Check;
import org.clafer.choco.constraint.ConstraintQuickTest.Input;
import static org.junit.Assert.assertArrayEquals;
import org.junit.Test;
import org.junit.runner.RunWith;

/**
 *
 * @author jimmy
 */
@RunWith(ConstraintQuickTest.class)
public class SetEqualTest {

    @Input(solutions = 8)
    public Object testSetEqual(Model model) {
        /*
         * import Control.Monad
         *
         * powerset = filterM (const [True, False])
         *
         * solutions = do
         *     s1 <- powerset [-1..2]
         *     s2 <- powerset [-2..1]
         *     guard $ s1 == s2
         *     return (s1, s2)
         */
        return $(model.setVar("s1", ker(), env(-1, 0, 1, 2)),
                model.setVar("s2", ker(), env(-2, -1, 0, 1)));
    }

    @Input(solutions = 0)
    public Object testKernelUnionExceedsCardinality(Model model) {
        SetVar s1 = model.setVar("s1", ker(3, 4), env(1, 2, 3, 4));
        s1.setCard(model.intVar("|s1|", dom(2, 3)));
        SetVar s2 = model.setVar("s2", ker(1, 2, 3), env(-4, -3, 1, 2, 3, 4));
        s2.setCard(model.intVar("|s2|", dom(3, 4)));
        return $(s1, s2);
    }

    @Check
    public void check(int[] s1, int[] s2) {
        assertArrayEquals(s1, s2);
    }

    @ArcConsistent(entailed = true)
    @Test(timeout = 60000)
    public Constraint setup(SetVar s1, SetVar s2) {
        return Constraints.equal(s1, s1.getCard(), s2, s2.getCard());
    }
}
