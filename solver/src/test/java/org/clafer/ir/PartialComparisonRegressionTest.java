package org.clafer.ir;

import java.util.Set;
import java.util.TreeSet;
import org.chocosolver.solver.Model;
import org.clafer.common.UnsatisfiableException;
import org.clafer.ir.compiler.IrCompiler;
import org.junit.Test;
import static org.clafer.ir.Irs.*;
import static org.junit.Assert.*;

/** Domain-based comparison folding must retain the validity of its operands. */
public class PartialComparisonRegressionTest {

    private enum Comparison {
        Equal, NotEqual, LessThan, LessThanEqual;

        boolean evaluate(int left, int right) {
            return switch (this) {
                case Equal -> left == right;
                case NotEqual -> left != right;
                case LessThan -> left < right;
                case LessThanEqual -> left <= right;
            };
        }

        IrBoolExpr expression(IrIntExpr left, IrIntExpr right) {
            return switch (this) {
                case Equal -> equal(left, right);
                case NotEqual -> notEqual(left, right);
                case LessThan -> lessThan(left, right);
                case LessThanEqual -> lessThanEqual(left, right);
            };
        }
    }

    @Test(timeout = 60000)
    public void negationPreservesDefinedDivisorsAcrossComparisonFolds() {
        for (int numerator : new int[]{-5, 0, 5}) {
            for (int[] range : new int[][]{{0, 5}, {-5, 0}}) {
                for (Comparison comparison : Comparison.values()) {
                    for (Integer rhs : new Integer[]{Integer.MIN_VALUE + 1, -6, -1, 0, 1, 6, Integer.MAX_VALUE - 1, null}) {
                        for (boolean reverse : new boolean[]{false, true}) {
                            for (boolean negate : new boolean[]{false, true}) {
                                Set<Integer> expected = new TreeSet<>();
                                for (int d = range[0]; d <= range[1]; d++) {
                                    if (d != 0) {
                                        int left = numerator / d;
                                        int right = rhs == null ? left : rhs;
                                        if (comparison.evaluate(reverse ? right : left, reverse ? left : right) != negate) {
                                            expected.add(d);
                                        }
                                    }
                                }
                                for (boolean coalesce : new boolean[]{false, true}) {
                                    var divisor = boundInt("divisor", range[0], range[1]);
                                    var quotient = div(numerator, divisor);
                                    var other = rhs == null ? quotient : constant(rhs);
                                    var predicate = comparison.expression(reverse ? other : quotient, reverse ? quotient : other);
                                    Set<Integer> actual = new TreeSet<>();
                                    try {
                                        var module = new IrModule().addVariable(divisor);
                                        module.addConstraint(negate ? not(predicate) : predicate);
                                        var model = new Model();
                                        var solution = IrCompiler.compile(module, model, coalesce);
                                        while (model.getSolver().solve()) {
                                            assertTrue("Duplicate divisor", actual.add(solution.getValue(divisor)));
                                        }
                                    } catch (UnsatisfiableException e) {
                                        // Compile-time contradictions represent the empty solution set.
                                    }
                                    assertEquals(numerator + "/d " + comparison + " " + rhs
                                            + ", reverse=" + reverse + ", negate=" + negate + ", coalesce=" + coalesce,
                                            expected, actual);
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}
