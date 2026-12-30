package org.clafer.compiler;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.Card;
import org.clafer.ast.analysis.InsufficientScopeException;
import org.clafer.instance.InstanceClafer;
import org.clafer.scope.Scope;
import org.junit.Test;
import static org.clafer.ast.Asts.*;
import static org.junit.Assert.*;

/** Exact graph-set regressions for the absent-parent ordering found reviewing #327. */
public class OptionalParentReferenceSymmetryTest {
    private static final List<ClaferOption> MODES = List.of(ClaferOption.Default,
            ClaferOption.Default.basicOptimizations(), ClaferOption.Basic,
            ClaferOption.Default.basicSymmetryBreaking());

    private record Fixture(AstModel model, AstConcreteClafer fn, AstConcreteClafer t,
            AstConcreteClafer likes, Scope scope) {}

    private static Fixture fixture(int targets, Card parentCard, boolean optionalChild, boolean abstractTarget) {
        AstModel model = newModel();
        AstAbstractClafer p = model.addAbstract("P");
        AstAbstractClafer q = abstractTarget ? model.addAbstract("Q").extending(p) : null;
        AstConcreteClafer fn = model.addChild("Fn").extending(abstractTarget ? q : p).withCard(targets, targets);
        AstConcreteClafer likes = p.addChild("likes").refTo(abstractTarget ? q : fn)
                .withCard(optionalChild ? Optional : Mandatory);
        AstConcreteClafer t = model.addChild("T").extending(p).withCard(parentCard);
        var scope = Scope.defaultScope(2).setScope(p, targets + 2).setScope(fn, targets)
                .setScope(t, 2).setScope(likes, targets + 2);
        if (q != null) {
            scope.setScope(q, targets);
        }
        return new Fixture(model, fn, t, likes, scope.toScope());
    }

    @Test(timeout = 60000)
    public void optionalParentWithMandatoryReferenceKeepsTheDisjointTargetGraph() {
        // abstract P { likes -> Fn }; Fn : P 2; T : P 0..2
        // [ one T ]; [ no (T.likes.dref & Fn.likes.dref) ]
        for (boolean abstractTarget : List.of(false, true)) {
            Fixture fixture = fixture(2, new Card(0, 2), false, abstractTarget);
            fixture.model().addConstraint(one(fixture.t()));
            fixture.model().addConstraint(none(inter(
                    joinRef(join(global(fixture.t()), fixture.likes())),
                    joinRef(join(global(fixture.fn()), fixture.likes())))));
            for (ClaferOption mode : MODES) {
                // Both Fn objects point to Fn0, while the sole T points to Fn1.
                // Swapping the Fn labels gives the same graph.
                assertEquals(mode + " abstract target=" + abstractTarget,
                        Set.of("[0, 0]|[1]"), enumerate(fixture, mode, false));
            }
        }
    }

    @Test(timeout = 120000)
    public void optionalAndMandatoryReferencesPreserveEveryParentCardinality() {
        List<Card> cards = List.of(new Card(0, 0), Optional, Mandatory,
                new Card(0, 2), new Card(1, 2), new Card(2, 2), Any, Many);
        for (int targets = 0; targets <= 2; targets++) {
            for (Card parentCard : cards) {
                for (boolean optionalChild : List.of(false, true)) {
                    Set<String> expected = oracle(targets, parentCard, optionalChild);
                    for (boolean abstractTarget : List.of(false, true)) {
                        Fixture fixture = fixture(targets, parentCard, optionalChild, abstractTarget);
                        for (ClaferOption mode : MODES) {
                            try {
                                assertEquals("Targets=" + targets + " parent=" + parentCard
                                                + " optional child=" + optionalChild
                                                + " abstract target=" + abstractTarget + " " + mode,
                                        expected, enumerate(fixture, mode, optionalChild));
                            } catch (InsufficientScopeException ex) {
                                // A mandatory parent/reference with no target is rejected
                                // during scope analysis, before enumeration can begin.
                                assertEquals(0, targets);
                                assertFalse(optionalChild);
                                assertTrue(parentCard.getLow() > 0);
                                assertEquals(Set.of(), expected);
                            }
                        }
                    }
                }
            }
        }
    }

    private static Set<String> enumerate(Fixture fixture, ClaferOption mode, boolean optionalChild) {
        ClaferSolver solver = ClaferCompiler.compile(fixture.model(), fixture.scope(), mode);
        Set<String> graphs = new HashSet<>();
        while (solver.find()) {
            var instance = solver.instance();
            InstanceClafer[] fns = instance.getTopClafers(fixture.fn());
            InstanceClafer[] ts = instance.getTopClafers(fixture.t());
            List<InstanceClafer> sources = new ArrayList<>(Arrays.asList(fns));
            sources.addAll(Arrays.asList(ts));
            int[] targets = new int[sources.size()];
            for (int i = 0; i < targets.length; i++) {
                InstanceClafer[] children = sources.get(i).getChildren();
                assertTrue(children.length <= 1);
                if (!optionalChild) {
                    assertEquals("Every live parent has its mandatory child", 1, children.length);
                }
                targets[i] = children.length == 0 ? -1 : Arrays.asList(fns).indexOf(children[0].getRef());
                if (children.length > 0) {
                    assertEquals(fixture.likes(), children[0].getType());
                    assertTrue("Every live reference targets a live Fn", targets[i] >= 0);
                }
            }
            graphs.add(canonical(targets, fns.length));
        }
        return graphs;
    }

    /** Enumerate every labelled assignment, including absent optional children. */
    private static Set<String> oracle(int fns, Card parentCard, boolean optionalChild) {
        Set<String> expected = new HashSet<>();
        int choices = fns + (optionalChild ? 1 : 0);
        for (int ts = parentCard.getLow(); ts <= Math.min(2, parentCard.getHigh()); ts++) {
            int assignments = (int) Math.pow(choices, fns + ts);
            for (int assignment = 0; assignment < assignments; assignment++) {
                int encoding = assignment;
                int[] targets = new int[fns + ts];
                for (int i = 0; i < targets.length; i++) {
                    targets[i] = encoding % choices - (optionalChild ? 1 : 0);
                    encoding /= choices;
                }
                expected.add(canonical(targets, fns));
            }
        }
        return expected;
    }

    /** T cannot be targeted, so its rows are an unordered multiset. */
    private static String canonical(int[] targets, int fns) {
        String best = null;
        int[][] permutations = switch (fns) {
            case 0 -> new int[][]{new int[0]};
            case 1 -> new int[][]{{0}};
            case 2 -> new int[][]{{0, 1}, {1, 0}};
            default -> throw new IllegalArgumentException("Unexpected target count " + fns);
        };
        for (int[] permutation : permutations) {
            int[] fnTargets = new int[fns];
            int[] tTargets = new int[targets.length - fns];
            for (int i = 0; i < targets.length; i++) {
                int target = targets[i] < 0 ? -1 : permutation[targets[i]];
                if (i < fns) {
                    fnTargets[permutation[i]] = target;
                } else {
                    tTargets[i - fns] = target;
                }
            }
            Arrays.sort(tTargets);
            String signature = Arrays.toString(fnTargets) + "|" + Arrays.toString(tTargets);
            if (best == null || signature.compareTo(best) < 0) {
                best = signature;
            }
        }
        return best;
    }
}
