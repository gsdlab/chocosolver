package org.clafer;

import java.util.Arrays;
import java.util.HashSet;
import java.util.Set;
import java.util.stream.Collectors;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstBoolExpr;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstSetExpr;
import static org.clafer.ast.Asts.card;
import static org.clafer.ast.Asts.constant;
import static org.clafer.ast.Asts.domainRestriction;
import static org.clafer.ast.Asts.equal;
import static org.clafer.ast.Asts.global;
import static org.clafer.ast.Asts.ifOnlyIf;
import static org.clafer.ast.Asts.join;
import static org.clafer.ast.Asts.newModel;
import static org.clafer.ast.Asts.not;
import static org.clafer.ast.Asts.notEqual;
import static org.clafer.ast.Asts.parent;
import static org.clafer.ast.Asts.ref;
import static org.clafer.ast.Asts.relation;
import static org.clafer.ast.Asts.some;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;
import org.junit.Test;

/** Regressions for the AST/IR soundness failures in issue #243. */
public class AstCompilerSoundnessTest {

    @Test(timeout = 60000)
    public void constantParentJoinsSelectEveryParentsOwnChildren() {
        checkConstantJoin(new int[]{}, new int[]{}, true);
        checkConstantJoin(new int[]{0}, new int[]{0, 1}, true);
        checkConstantJoin(new int[]{1}, new int[]{2, 3}, true);
        checkConstantJoin(new int[]{0, 1}, new int[]{0, 1, 2, 3}, true);
        checkConstantJoin(new int[]{1, 2}, new int[]{2, 3, 4, 5}, true);
        checkConstantJoin(new int[]{1}, new int[]{0, 1}, false);
        checkConstantJoin(new int[]{0, 1}, new int[]{0, 1}, false);
    }

    private static void checkConstantJoin(int[] parents, int[] children, boolean satisfiable) {
        AstModel model = newModel();
        AstConcreteClafer p = model.addChild("P").withCard(0, 3);
        AstConcreteClafer c = p.addChild("c").withCard(2, 2);
        model.addConstraint(equal(card(global(p)), constant(3)));
        model.addConstraint(equal(join(constant(p, parents), c), constant(c, children)));

        ClaferSolver solver = ClaferCompiler.compile(model, Scope.defaultScope(3).setScope(c, 6));
        assertEquals(Arrays.toString(parents) + " -> " + Arrays.toString(children),
                satisfiable, solver.find());
        if (satisfiable) {
            Set<Integer> actual = new HashSet<>();
            for (InstanceClafer parent : solver.instance().getTopClafers(p)) {
                if (Arrays.stream(parents).anyMatch(id -> id == parent.getId())) {
                    for (InstanceClafer child : parent.getChildren(c)) {
                        actual.add(child.getId());
                    }
                }
            }
            assertEquals(Arrays.stream(children).boxed().collect(Collectors.toSet()), actual);
        }
    }

    @Test(timeout = 60000)
    public void referencesAlwaysPointToLiveTargets() {
        for (ClaferOption option : new ClaferOption[]{ClaferOption.Basic, ClaferOption.Optimized,
                ClaferOption.Optimized.basicSymmetryBreaking(), ClaferOption.Basic.fullSymmetryBreaking()}) {
            AstModel model = newModel();
            AstConcreteClafer item = model.addChild("Item").withCard(0, 2);
            AstConcreteClafer r = model.addChild("R").refTo(item).withCard(1, 1);
            ClaferSolver solver = ClaferCompiler.compile(model, Scope.defaultScope(2), option);
            Set<String> assignments = new HashSet<>();
            while (solver.find()) {
                InstanceModel instance = solver.instance();
                Object target = instance.getTopClafer(r).getRef();
                assertNotNull("A live reference must have a live target", target);
                assertTrue(Arrays.asList(instance.getTopClafers(item)).contains(target));
                assertFalse(instance.toString().isEmpty());
                int[] ids = Arrays.stream(instance.getTopClafers(item)).mapToInt(InstanceClafer::getId).sorted().toArray();
                assignments.add(Arrays.toString(ids) + " -> " + ((InstanceClafer) target).getId());
            }
            assertFalse(assignments.isEmpty());
            if (option.isBasicSymmetryBreaking()) {
                assertEquals(Set.of("[0] -> 0", "[1] -> 1", "[0, 1] -> 0", "[0, 1] -> 1"), assignments);
            }
        }
    }

    @Test(timeout = 60000)
    public void childRelationIsNeverUnequalToItself() {
        AstModel model = newModel();
        AstAbstractClafer type = model.addAbstract("T");
        AstConcreteClafer x = model.addChild("X").withCard(2, 2);
        AstConcreteClafer y = x.addChild("y").extending(type).withCard(0, 1);
        model.addConstraint(notEqual(relation(y), relation(y)));
        assertFalse(ClaferCompiler.compile(model, Scope.defaultScope(4)).find());
    }

    @Test(timeout = 60000)
    public void relationComparisonsRespectEqualityInEveryRepresentation() {
        for (boolean leftSet : new boolean[]{false, true}) {
            for (boolean rightSet : new boolean[]{false, true}) {
                for (int comparison = 0; comparison < 4; comparison++) {
                    checkRelationComparison(leftSet, rightSet, comparison);
                }
            }
        }
    }

    private static void checkRelationComparison(boolean leftSet, boolean rightSet, int comparison) {
        AstModel model = newModel();
        AstConcreteClafer a = model.addChild("A").withCard(2, 2);
        AstConcreteClafer b = a.addChild("B").withCard(0, 1).refTo(a);
        AstSetExpr left = parent(b);
        AstSetExpr right = ref(b);
        // Domain restriction represents a function as an array of sets and
        // removes the uninitialized value for absent B instances.
        if (leftSet) {
            left = domainRestriction(global(b), left);
        }
        if (rightSet) {
            right = domainRestriction(global(b), right);
        }
        AstConcreteClafer flag = model.addChild("different").withCard(0, 1);
        AstBoolExpr condition = comparison == 0 ? equal(left, right) : notEqual(left, right);
        if (comparison == 2) {
            condition = not(condition);
        }
        model.addConstraint(comparison == 3 ? ifOnlyIf(some(global(flag)), condition) : condition);
        ClaferSolver solver = ClaferCompiler.compile(model, Scope.defaultScope(2));
        boolean foundEqual = false;
        boolean foundDifferent = false;
        boolean foundEmpty = false;
        while (solver.find()) {
            InstanceModel instance = solver.instance();
            boolean same = true;
            int children = 0;
            for (InstanceClafer owner : instance.getTopClafers(a)) {
                for (InstanceClafer child : owner.getChildren(b)) {
                    children++;
                    assertNotNull(child.getRef());
                    same &= owner.getId() == ((InstanceClafer) child.getRef()).getId();
                }
            }
            if (comparison == 3) {
                assertEquals(!same, instance.getTopClafers(flag).length == 1);
            } else {
                assertEquals(comparison != 1, same);
            }
            foundEqual |= same;
            foundDifferent |= !same;
            foundEmpty |= children == 0;
        }
        assertEquals(comparison != 1, foundEqual);
        assertEquals(comparison == 1 || comparison == 3, foundDifferent);
        assertEquals(comparison != 1, foundEmpty);
    }
}
