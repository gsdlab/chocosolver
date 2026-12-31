package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

/** Tests for Z3 navigation-path optimization in {@link ExpressionEncoder} (gsdlab/clafer#75). */
public class Z3NavigationOptimizerTest {

    private static Z3Backend backend(String source) throws Exception {
        return backend(source, Z3Options.DEFAULT);
    }

    private static Z3Backend backend(String source, Z3Options options) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, options);
    }

    private static int countStatic(String source) throws Exception {
        try (var b = backend(source)) {
            int n = 0;
            while (b.nextInstance() != null) n++;
            return n;
        }
    }

    private static int countTemporal(String source, Z3Options options) throws Exception {
        try (var b = backend(source, options)) {
            int n = 0;
            while (b.nextTrace() != null) n++;
            return n;
        }
    }

    @Test
    public void issue75DeepGlobalChainAvoidsNestedParentConjunctions() throws Exception {
        String source = """
                a
                  b ?
                    c
                    d ?
                      e ?
                [ a.b.d.e ]
                """;
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        GuardedLowering lowering = new GuardedLowering();
        Ir.Model core = lowering.lower(input, false);
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var numeric = new NumericEncoding(session.context, 0);
            var slots = new SlotAllocator(session.context, core, input.scopes().orElseThrow(), Z3Options.DEFAULT);
            var encoder = new ExpressionEncoder(session.context, slots, numeric, lowering);
            Ir.Constraint constraint = core.elements().stream()
                    .filter(Ir.Constraint.class::isInstance)
                    .map(Ir.Constraint.class::cast)
                    .findFirst().orElseThrow();
            var value = encoder.evaluate(constraint.exp(), new ExpressionEncoder.Environment(slots.root, Map.of()));
            // Collapsed a.b.d.e evaluates directly to the single BoolConst e.alive() rather than nested (and ...).
            var truth = encoder.truth(value);
            assertTrue("Expected direct slot alive atom instead of nested conjunction: " + truth,
                    truth.isConst() && truth.isBool());
        }
        assertEquals(1, countStatic(source));
    }

    @Test
    public void deepThisChainAndQuantifiedNavigationPreserveExactCounts() throws Exception {
        String thisChain = """
                a ?
                  b ?
                    d ?
                      e ?
                  [ some this.b.d.e ]
                """;
        // a=0 (1) or a=b=d=e=1 (1) => 2
        assertEquals(2, countStatic(thisChain));

        String multiParent = """
                box 2
                  item ?
                    val -> integer
                    [ val = 1 || val = 2 ]
                  [ some this.item ]
                [ all x : box | x.item.val = 1 ]
                """;
        assertEquals(1, countStatic(multiParent));
    }

    @Test
    public void inheritedChildOnSubtypeDoesNotCollapseToSuperExtent() throws Exception {
        String source = """
                abstract Base
                  flag ?
                x : Base
                y : Base
                [ some x.flag ]
                [ no y.flag ]
                """;
        assertEquals(1, countStatic(source));
    }

    @Test
    public void optionalReferenceAndEmptyPrefixDoNotCollapse() throws Exception {
        String refModel = """
                a ?
                  b ?
                r -> a ?
                [ some r.dref.b ]
                """;
        assertEquals(1, countStatic(refModel));

        String emptyDiff = """
                a
                  b
                [ some (a -- a).b ]
                """;
        assertEquals(0, countStatic(emptyDiff));
    }

    @Test
    public void letBoundNonAliveFilteredLocalDoesNotDropFilterGuard() throws Exception {
        String source = """
                a 2
                  flag ?
                x -> a
                [ let filtered = (a -- x) in some filtered.flag ]
                [ no (a -- x).flag ]
                """;
        assertEquals(0, countStatic(source));
    }

    @Test
    public void relationalOperatorsPreserveBinaryRelationComposition() throws Exception {
        String source = """
                abstract Node
                  succ -> Node ?
                A : Node
                B : Node
                [ B in A.closure(succ) ]
                [ A in B.inverse(succ) ]
                [ A in A.rclosure(succ) ]
                [ #closure(Node.succ) >= 1 ]
                """;
        assertEquals(3, countStatic(source));
    }

    @Test
    public void temporalRaisedScopeAndParentNavigationAreSound() throws Exception {
        // Under raised scope 2 for non-final 0..1 'a', a0 having G(no this.b) and F(some this.b.e)
        // must remain UNSAT even if another atom a1 is born with b.e at state 1.
        String trap = """
                //# OPTIONS --tl=2
                a ?
                  b ?
                    e ?
                  [ initially (no this.b) ]
                  [ G (no this.b) ]
                  [ F (some this.b.e) ]
                [ initially (some a) ]
                """;
        var scope2 = Z3Options.DEFAULT.withScopes(Map.of("a", 2L, "b", 2L, "e", 2L));
        assertEquals(0, countTemporal(trap, scope2));

        // Parent navigation inside a temporal operator under raised scope 2.
        String parentTemp = """
                //# OPTIONS --tl=2
                a ?
                  flag ?
                  b ?
                    [ X (some this.parent.flag) ]
                [ initially (some a.b && no a.flag) ]
                [ X (some a && no a.flag) ]
                """;
        assertEquals(0, countTemporal(parentTemp, Z3Options.DEFAULT));
        assertTrue(countTemporal(parentTemp, Z3Options.DEFAULT.withScopes(Map.of("a", 2L, "b", 2L, "flag", 2L))) > 0);
    }

    @Test
    public void temporalKInductionWithDeepNavigationProvesAndRefutes() throws Exception {
        String source = """
                //# OPTIONS --tl=3
                final sys
                  sub
                    flag ?
                [ initially (some sys.sub.flag) ]
                [ G (some sys.sub.flag => X (some sys.sub.flag)) ]
                assert [ G (some sys.sub.flag) ]
                assert [ G (no sys.sub.flag) ]
                """;
        try (var b = backend(source)) {
            var results = b.checkAssertionsByKInduction(5);
            assertEquals(2, results.size());
            assertEquals(Z3Backend.InductionStatus.PROVED, results.get(0).status());
            assertEquals(Z3Backend.InductionStatus.COUNTEREXAMPLE, results.get(1).status());
        }
    }

    @Test
    public void unsatCoreRetainsParentPresenceWhenGlobalJoinCollapses() throws Exception {
        String source = """
                a ?
                  b ?
                [ no a ]
                [ some a.b ]
                """;
        try (var b = backend(source)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            var lines = core.stream().map(ci -> ci.span().line()).toList();
            assertTrue("Expected [ no a ] (line 3) in core: " + core, lines.contains(3));
            assertTrue("Expected [ some a.b ] (line 4) in core: " + core, lines.contains(4));
        }
    }
}
