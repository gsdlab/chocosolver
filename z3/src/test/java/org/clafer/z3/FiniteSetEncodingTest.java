package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

/** Correctness, soundness-boundary, and benchmark tests for {@link FiniteSetEncoding}. */
public class FiniteSetEncodingTest {
    private Z3Backend backend(String source) throws Exception {
        return backend(source, Z3Options.DEFAULT);
    }

    private Z3Backend backend(String source, Z3Options options) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return new Z3Backend(input, options);
    }

    private int countAll(String source) throws Exception {
        try (var b = backend(source)) {
            int n = 0;
            while (b.nextInstance() != null) assertTrue("unexpectedly many instances", ++n <= 500);
            return n;
        }
    }

    private static long choose(int n, int k) {
        if (k < 0 || k > n) return 0;
        long r = 1;
        for (int i = 1; i <= k; i++) r = r * (n - i + 1) / i;
        return r;
    }

    /** Exact count of pairs of k-subsets of an n-element set whose intersection size satisfies pred. */
    private static int expectedPairs(int n, int sizeA, int sizeB, java.util.function.IntPredicate pred) {
        int total = 0;
        for (int mA = 0; mA < (1 << n); mA++) {
            if (Integer.bitCount(mA) != sizeA) continue;
            for (int mB = 0; mB < (1 << n); mB++) {
                if (Integer.bitCount(mB) != sizeB) continue;
                if (pred.test(Integer.bitCount(mA & mB))) total++;
            }
        }
        return total;
    }

    @Test public void intersectionCardinalityOperatorsAndQuantifiersMatchExactCounts() throws Exception {
        String base = "enum T = t1 | t2 | t3 | t4 | t5\nA -> T 2\nB -> T 2\n";
        // Direct comparisons #(A ** B) op k and reversed k op #(A ** B).
        assertEquals(expectedPairs(5, 2, 2, c -> c <= 0), countAll(base + "[ #(A.dref ** B.dref) <= 0 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c <= 1), countAll(base + "[ #(A.dref ** B.dref) <= 1 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c <= 2), countAll(base + "[ #(A.dref ** B.dref) <= 2 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c <= 5), countAll(base + "[ #(A.dref ** B.dref) <= 5 ]\n"));
        assertEquals(0, countAll(base + "[ #(A.dref ** B.dref) <= -1 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c < 1), countAll(base + "[ #(A.dref ** B.dref) < 1 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c < 2), countAll(base + "[ #(A.dref ** B.dref) < 2 ]\n"));
        assertEquals(0, countAll(base + "[ #(A.dref ** B.dref) < 0 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c >= 1), countAll(base + "[ #(A.dref ** B.dref) >= 1 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c >= 2), countAll(base + "[ #(A.dref ** B.dref) >= 2 ]\n"));
        assertEquals(0, countAll(base + "[ #(A.dref ** B.dref) >= 3 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c > 0), countAll(base + "[ #(A.dref ** B.dref) > 0 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c > 1), countAll(base + "[ #(A.dref ** B.dref) > 1 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c == 0), countAll(base + "[ #(A.dref ** B.dref) = 0 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c == 1), countAll(base + "[ #(A.dref ** B.dref) = 1 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c == 2), countAll(base + "[ #(A.dref ** B.dref) = 2 ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c != 1), countAll(base + "[ #(A.dref ** B.dref) != 1 ]\n"));

        // Reversed operand orders and set quantifiers.
        assertEquals(expectedPairs(5, 2, 2, c -> c <= 1), countAll(base + "[ 1 >= #(A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c < 2), countAll(base + "[ 2 > #(A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c >= 2), countAll(base + "[ 2 <= #(A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c > 1), countAll(base + "[ 1 < #(A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c == 1), countAll(base + "[ 1 = #(A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c != 0), countAll(base + "[ 0 != #(A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c == 0), countAll(base + "[ no (A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c >= 1), countAll(base + "[ some (A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c <= 1), countAll(base + "[ lone (A.dref ** B.dref) ]\n"));
        assertEquals(expectedPairs(5, 2, 2, c -> c == 1), countAll(base + "[ one (A.dref ** B.dref) ]\n"));
    }

    @Test public void negatedConditionalLetBoundAndChainedIntersectionsAreExact() throws Exception {
        String base = "enum T = t1 | t2 | t3 | t4\nA -> T 2\nB -> T 2\n";
        // Negated polarities must invert cleanly.
        assertEquals(expectedPairs(4, 2, 2, c -> c > 1), countAll(base + "[ !(#(A.dref ** B.dref) <= 1) ]\n"));
        assertEquals(expectedPairs(4, 2, 2, c -> c > 1), countAll(base + "[ !(lone (A.dref ** B.dref)) ]\n"));
        assertEquals(expectedPairs(4, 2, 2, c -> c >= 1), countAll(base + "[ !(no (A.dref ** B.dref)) ]\n"));

        // Conditional (flag => ...), disjunctive, and let-bound forms.
        int totalPairs = expectedPairs(4, 2, 2, c -> true);
        int le1 = expectedPairs(4, 2, 2, c -> c <= 1);
        assertEquals(totalPairs + le1, countAll(base + "flag ?\n[ flag => #(A.dref ** B.dref) <= 1 ]\n"));
        assertEquals(le1, countAll(base + "[ let s = A.dref ** B.dref in #s <= 1 ]\n"));
        assertEquals(expectedPairs(4, 2, 2, c -> c == 1),
                countAll(base + "[ let a = A.dref in let b = B.dref in #(a ** b) = 1 ]\n"));

        // Three-way chained intersection and constant/integer operand sets.
        String three = "enum T = t1 | t2 | t3 | t4\nA -> T 2\nB -> T 2\nC -> T 2\n";
        assertEquals((int) (choose(4, 2) - 1),
                countAll("enum T = t1 | t2 | t3 | t4\nA -> T 2\n[ #(A.dref ** (t1 ++ t2)) <= 1 ]\n"));
        try (var b = backend(three + "[ #((A.dref ** B.dref) ** C.dref) = 2 ]\n")) {
            var inst = b.nextInstance();
            assertNotNull(inst);
        }
        // Integer constant-set intersection.
        assertEquals(2, countAll("x -> integer 2\n[ x in 1, 2, 3 ]\n[ #(x.dref ** (1, 2)) <= 1 ]\n"));
        // Empty set intersection.
        assertEquals((int) choose(4, 2), countAll("enum T = t1 | t2 | t3 | t4\nA -> T 2\n[ #(A.dref ** noclafer) <= 0 ]\n"));
    }

    @Test public void optionalMembersOptionalParentsSubtypesAndBagsStaySound() throws Exception {
        // Optional set-reference members (0..2) must not falsely get fixed cardinality 2.
        int optExpected = 0;
        for (int sA = 0; sA <= 2; sA++)
            for (int sB = 0; sB <= 2; sB++)
                optExpected += expectedPairs(3, sA, sB, c -> c <= 1);
        assertEquals(optExpected, countAll("enum T = a | b | c\nA -> T 0..2\nB -> T 0..2\n[ #(A.dref ** B.dref) <= 1 ]\n"));

        // Optional parent with disjoint mandatory children: must remain satisfiable when parent is absent,
        // and must not apply unconditional clique cover globally.
        String optParent = "enum T = a | b | c | d\nBox ?\n  g1 -> T 2\n  g2 -> T 2\n  [ no (g1.dref ** g2.dref) ]\n"
                + "[ no Box || some g1 ]\n";
        assertEquals(1 + 6, countAll(optParent));

        // Concrete supertype with optional subtype under the same parent (explicit IR): direct A slot is NOT alwaysAlive!
        String subModel = """
                abstract 0..* T 0..* {}
                0..* a : T 1..1 {}
                0..* b : T 1..1 {}
                0..* A -> T 1..1 {}
                0..* B : A -> T 0..1 {}
                0..* C -> T 1..1 {}
                [no ((A.dref) ** (C.dref))]
                [some B]
                [no (A -- B)]
                """;
        var parsedSub = ExplicitParser.parse(subModel);
        assertEquals(List.of(), parsedSub.diagnostics());
        var subInput = new ToIr.Result(parsedSub.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("T", 2L, "a", 1L, "b", 1L, "A", 2L, "B", 1L, "C", 1L), -128, 127, 16, 0)),
                ModelFiles.of("", subModel), Names.None);
        try (var b = new Z3Backend(subInput)) {
            assertNotNull("B alone satisfies A's multiplicity 1 without direct A", b.nextInstance());
        }

        // Bag references can repeat targets: A ->> T 2 has distinct size 1 or 2, so A and B disjoint
        // over T={a,b,c} MUST still allow A={a,a}, B={b,b} (leaving c uncovered!).
        String bagModel = "enum T = a | b | c\nA ->> T 2\nB ->> T 2\n[ no (A.dref ** B.dref) ]\n[ no (c ** (A.dref ++ B.dref)) ]\n";
        try (var b = backend(bagModel)) {
            assertNotNull("Bag references must not trigger fixed-cardinality set partition cover", b.nextInstance());
        }

        // Strict definedness must hold even when an IMPLIES antecedent folds to false via pinned ints.
        String strictDead = "w1\n  idx -> integer\n  [ idx = 0 ]\nw2\n  idx -> integer\n  [ idx = 1 ]\n"
                + "[ w2.idx < w1.idx => 1 / 0 = 0 ]\n";
        try (var b = backend(strictDead)) {
            assertNull("Strict definedness must reject 1/0 even under false pinned implication", b.nextInstance());
        }
    }

    @Test public void monotonicLookupGuardsAgainstPartialSubtypesDecreasingAndNonMonotonicTables() throws Exception {
        // Optional attribute trap: `other` has no `rank`, so `other.rank` is empty (evaluates to 0),
        // making `s1.rank < s2.rank` (0 < 1) TRUE even though other's slot ID > p1's slot ID!
        String partialAttribute = """
                abstract Entity
                  rank -> integer ?
                p1 : Entity
                  [ rank = 1 ]
                p2 : Entity
                  [ rank = 2 ]
                other : Entity
                  [ no rank ]
                s1 -> Entity
                s2 -> Entity
                [ s1 = other && s2 = p1 ]
                [ s1.rank < s2.rank ]
                """;
        try (var b = backend(partialAttribute)) {
            assertNotNull("Optional attribute lookup defaulting to 0 must remain satisfiable", b.nextInstance());
        }

        // Subtype-only attribute in explicit IR (cast/join): `other` has no `rank` child at all.
        String partialSubtype = """
                abstract 0..* Entity 0..* {}
                abstract 0..* Golfer : Entity 0..* { 0..* rank -> int 1..1 {} }
                0..* p1 : Golfer 1..1 { [(this.rank.dref) = 1] }
                0..* p2 : Golfer 1..1 { [(this.rank.dref) = 2] }
                0..* other : Entity 1..1 {}
                0..* s1 -> Entity 1..1 {}
                0..* s2 -> Entity 1..1 {}
                [(s1.dref) = other]
                [(s2.dref) = p1]
                [(s1.dref.rank.dref) < (s2.dref.rank.dref)]
                """;
        var parsed = ExplicitParser.parse(partialSubtype);
        assertEquals(List.of(), parsed.diagnostics());
        var explicitInput = new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("Entity", 3L, "Golfer", 2L, "rank", 2L,
                        "p1", 1L, "p2", 1L, "other", 1L, "s1", 1L, "s2", 1L), -128, 127, 16, 0)),
                ModelFiles.of("", partialSubtype), Names.None);
        try (var b = new Z3Backend(explicitInput)) {
            assertNotNull("Partial subtype lookup defaulting to 0 must remain satisfiable", b.nextInstance());
        }

        // Strictly decreasing rank table: s1.rank < s2.rank iff s1 > s2 in slot order.
        String decreasing = """
                abstract Golfer
                  rank -> integer
                p1 : Golfer
                  [ rank = 30 ]
                p2 : Golfer
                  [ rank = 20 ]
                p3 : Golfer
                  [ rank = 10 ]
                s1 -> Golfer
                s2 -> Golfer
                [ s1.rank < s2.rank ]
                """;
        assertEquals(3, countAll(decreasing));
        try (var b = backend(decreasing + "[ s1 = p3 && s2 = p1 ]\n")) {
            assertNotNull(b.nextInstance());
        }
        try (var b = backend(decreasing + "[ s1 = p1 && s2 = p3 ]\n")) {
            assertNull(b.nextInstance());
        }

        // Non-monotonic rank table: must fall back cleanly to nested ITE.
        String nonMonotonic = """
                abstract Golfer
                  rank -> integer
                p1 : Golfer
                  [ rank = 2 ]
                p2 : Golfer
                  [ rank = 1 ]
                p3 : Golfer
                  [ rank = 3 ]
                s1 -> Golfer
                s2 -> Golfer
                [ s1.rank < s2.rank ]
                """;
        assertEquals(3, countAll(nonMonotonic));
        try (var b = backend(nonMonotonic + "[ s1 = p2 && s2 = p1 ]\n")) {
            assertNotNull(b.nextInstance());
        }

        // Contradictory pins remain unsatisfiable.
        String contradictory = "p1\n  rank -> integer\n  [ rank = 1 ]\n  [ rank = 2 ]\n";
        try (var b = backend(contradictory)) {
            assertNull(b.nextInstance());
        }
    }

    @Test public void assertionsUnsatCoresAndTemporalModelsStayExact() throws Exception {
        // Assertions on base() solver with set intersections.
        String withAssertions = """
                enum T = a | b | c | d
                A -> T 2
                B -> T 2
                [ no (A.dref ** B.dref) ]
                assert [ #(A.dref ** B.dref) <= 1 ]
                assert [ #(A.dref ** B.dref) = 0 ]
                assert [ some (A.dref ** B.dref) ]
                """;
        try (var b = backend(withAssertions)) {
            assertEquals(6, countAll("enum T = a | b | c | d\nA -> T 2\nB -> T 2\n[ no (A.dref ** B.dref) ]\n"));
            var results = b.checkAssertions();
            assertEquals(List.of(Z3Backend.AssertionStatus.HOLDS, Z3Backend.AssertionStatus.HOLDS,
                    Z3Backend.AssertionStatus.COUNTEREXAMPLE),
                    results.stream().map(Z3Backend.AssertionResult::status).toList());
        }

        // Unsat core on unsatisfiable intersection model has clean source-mapped core items (no nulls).
        String unsatCoreModel = """
                enum T = a | b | c
                A -> T 2
                B -> T 2
                [ no (A.dref ** B.dref) ]
                """;
        try (var b = backend(unsatCoreModel)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            assertFalse(core.isEmpty());
            for (var item : core) assertNotNull("unsat core must not leak untracked definitions", item);
            assertTrue(core.toString(), core.stream().anyMatch(c -> c.span().line() == 4));
        }

        // Temporal model with intersection cardinality and captured let across states.
        String temporal = """
                enum T = a | b | c | d
                A -> T 2
                [ G (let prev = A.dref in X (#(prev ** A.dref) <= 1)) ]
                """;
        var opts = new Z3Options(Map.of(), null, null, 10000, 0, 10000, true, false, 256, 3);
        try (var b = backend(temporal, opts)) {
            assertNotNull(b.nextTrace());
        }
    }

    @Test public void unsatCoreRetainsLiveReferenceTargetsForBagIntersections() throws Exception {
        String declarations = "abstract T\nt1 : T\nA ->> T 2\nB ->> T 2\n";
        // Two bag heads may repeat the sole target. Only the tracked reference-domain
        // clauses rule out two distinct targets in their dereferenced intersection.
        for (String constraint : List.of(
                "#(A.dref ** B.dref) = 2",
                "#(A.dref ** B.dref) >= 2",
                "#(A.dref ** B.dref) > 1",
                "2 <= #(A.dref ** B.dref)",
                "!(#(A.dref ** B.dref) != 2)",
                "!(lone (A.dref ** B.dref))",
                "let s = A.dref ** B.dref in #s = 2",
                "#((A.dref ** B.dref) ** A.dref) = 2")) {
            try (var b = backend(declarations + "[ " + constraint + " ]\n")) {
                assertNull(constraint, b.nextInstance());
                // Repeated extraction must preserve the original source mapping.
                for (int attempt = 0; attempt < 2; attempt++) {
                    var core = b.unsatCore();
                    assertTrue(constraint + ": " + core, core.stream().anyMatch(c ->
                            c.description().equals("constraint") && c.span().line() == 5));
                    assertTrue(constraint + ": " + core, core.stream().anyMatch(c ->
                            c.description().equals("live reference target")
                                    && (c.span().line() == 3 || c.span().line() == 4)));
                }
            }
        }
    }

    @Test public void bagIntersectionCoreChecksLeaveEnumerationAndAssertionsIndependent() throws Exception {
        String source = """
                abstract T
                t1 : T
                A ->> T 2
                B ->> T 2
                [ #(A.dref ** B.dref) = 1 ]
                assert [ #(A.dref ** B.dref) <= 1 ]
                assert [ #(A.dref ** B.dref) = 2 ]
                """;
        try (var b = backend(source)) {
            assertTrue(b.unsatCore().isEmpty());
            assertNotNull(b.nextInstance());
            assertNull(b.nextInstance());
            assertTrue("exhausted enumeration is not an unsatisfiable model", b.unsatCore().isEmpty());
            assertEquals(List.of(Z3Backend.AssertionStatus.HOLDS, Z3Backend.AssertionStatus.COUNTEREXAMPLE),
                    b.checkAssertions().stream().map(Z3Backend.AssertionResult::status).toList());
        }
    }

    @Test public void bagIntersectionDefinednessCoreRetainsReferenceTargets() throws Exception {
        try (var b = backend("""
                abstract T
                t1 : T
                A ->> T 2
                B ->> T 2
                [ 0 / (#(A.dref ** B.dref) - 1) = 0 ]
                """)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            assertTrue(core.toString(), core.stream().anyMatch(c ->
                    c.description().startsWith("definedness of constraint") && c.span().line() == 5));
            assertTrue(core.toString(), core.stream().anyMatch(c ->
                    c.description().equals("live reference target")
                            && (c.span().line() == 3 || c.span().line() == 4)));
        }
    }

    @Test public void unsatCoreRetainsParentPresenceProvenanceForOptionalAndMandatoryParents() throws Exception {
        // Optional parent P ? with subtype R: [ some R ] forces r alive, so UNSAT against
        // [ no (P.r.dref ** Q.q.dref) ] strictly requires r's tracked "parent presence" axiom
        // (r.alive() => P.alive()). Stripping P.alive() inside untracked `in!` definitions
        // would omit "parent presence" from the unsat core.
        String optionalParent = """
                enum T = t1 | t2
                abstract R -> T
                P ?
                  r : R
                Q
                  q -> T 2
                [ some R ]
                [ no (P.r.dref ** Q.q.dref) ]
                """;
        String optionalBaseline = optionalParent.replace(
                "[ no (P.r.dref ** Q.q.dref) ]",
                "[ all x : P.r.dref | x not in Q.q.dref ]");
        try (var b = backend(optionalParent); var base = backend(optionalBaseline)) {
            assertNull(b.nextInstance());
            assertNull(base.nextInstance());
            var core = b.unsatCore();
            var baseCore = base.unsatCore();
            assertFalse(core.isEmpty());
            for (var item : core) assertNotNull("unsat core must not leak untracked definitions", item);
            assertTrue("baseline core must require parent presence on r: " + baseCore,
                    baseCore.stream().anyMatch(c -> "parent presence".equals(c.description()) && c.span().line() == 4));
            assertTrue("finite-set core must retain parent presence on r: " + core,
                    core.stream().anyMatch(c -> "parent presence".equals(c.description()) && c.span().line() == 4));
            assertTrue("finite-set core must include [ some R ]: " + core,
                    core.stream().anyMatch(c -> c.span().line() == 7));
            assertTrue("finite-set core must include [ no (P.r.dref ** Q.q.dref) ]: " + core,
                    core.stream().anyMatch(c -> c.span().line() == 8));
        }

        // Mandatory parent P: without either P's "multiplicity lower bound" or r's "parent presence",
        // P.alive() = false would make P.r.dref empty and satisfy every remaining constraint.
        String mandatoryParent = """
                enum T = t1 | t2
                abstract R -> T
                P
                  r : R
                Q
                  q -> T 2
                [ some R ]
                [ no (P.r.dref ** Q.q.dref) ]
                """;
        try (var b = backend(mandatoryParent)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            assertFalse(core.isEmpty());
            for (var item : core) assertNotNull("unsat core must not leak untracked definitions", item);
            boolean hasParentProvenance = core.stream().anyMatch(c ->
                    ("parent presence".equals(c.description()) && c.span().line() == 4)
                    || ("multiplicity lower bound".equals(c.description()) && c.span().line() == 3));
            assertTrue("mandatory-parent core must retain P presence provenance: " + core, hasParentProvenance);
        }
    }

    @Test(timeout = 15000) public void searchRewritesMemoizeSharedDagsAndRewriteIffAndConstantDomains() throws Exception {
        // Depth-25 shared Boolean DAG under pinned-int search rewrites must complete in linear time
        // (exponential blowup if memoization keys on fresh Z3 wrapper object identity instead of AST ID).
        StringBuilder dag = new StringBuilder();
        dag.append("w1\n  idx -> integer\n  [ idx = 0 ]\n");
        dag.append("w2\n  idx -> integer\n  [ idx = 1 ]\n");
        dag.append("a ?\nb ?\n[ ");
        int depth = 25;
        for (int i = 1; i <= depth; i++) {
            if (i == 1) dag.append("let x1 = (some a => some b) in ");
            else dag.append("let x").append(i).append(" = (x").append(i - 1).append(" => !x").append(i - 1).append(") in ");
        }
        dag.append("(w1.idx < w2.idx && (x").append(depth).append(" || !x").append(depth).append(")) ]\n");
        var tightOpts = new Z3Options(Map.of(), null, null, 5000, 0, 2000, false, false);
        try (var b = backend(dag.toString(), tightOpts)) {
            assertNotNull("shared Boolean DAG must rewrite in linear time", b.nextInstance());
        }

        // Biconditional (<=>, represented as Z3_OP_EQ on BoolSort) and xor/implies search rewrites.
        String iffModel = """
                abstract Golfer
                  r -> integer
                p1 : Golfer
                  [ r = 10 ]
                p2 : Golfer
                  [ r = 20 ]
                s1 -> Golfer
                s2 -> Golfer
                flag ?
                [ (s1.r < s2.r) <=> some flag ]
                assert [ some flag => s1 = p1 ]
                """;
        // (s1, s2) in {p1,p2}^2: 1 pair with s1.r < s2.r (flag=true), 3 pairs otherwise (flag=false) -> 4 total.
        assertEquals(4, countAll(iffModel));
        var irIff = ToIr.toIr(iffModel);
        assertEquals(List.of(), irIff.messages());
        var lowering = new GuardedLowering();
        var lowered = lowering.lower(irIff, false);
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var numeric = new NumericEncoding(session.context, irIff.scopes().orElseThrow().decimalDigits());
            var slots = new SlotAllocator(session.context, lowered, irIff.scopes().orElseThrow(), Z3Options.DEFAULT);
            var encoder = new ExpressionEncoder(session.context, slots, numeric, lowering);
            new StructuralEncoder(session, slots, encoder).encode(lowered, null, null);
            String rewritten = Arrays.stream(session.enumeration.getAssertions())
                    .map(Object::toString)
                    .reduce("", (acc, s) -> acc + "\n" + s);
            assertFalse("monotonic lookup inside <=> must rewrite to direct ref comparison: " + rewritten,
                    rewritten.contains("(ite (and alive!"));
            assertFalse("finishSearch must clear stale searchRewrites", encoder.finiteSets.hasSearchRewrites());
        }
        try (var b = backend(iffModel)) {
            assertEquals(List.of(Z3Backend.AssertionStatus.HOLDS),
                    b.checkAssertions().stream().map(Z3Backend.AssertionResult::status).toList());
            // Repeated assertion checks remain consistent with clean post-encoding state.
            assertEquals(List.of(Z3Backend.AssertionStatus.HOLDS),
                    b.checkAssertions().stream().map(Z3Backend.AssertionResult::status).toList());
        }

        // Implication with false pinned RHS folds to negation of LHS; xor with pinned LHS folds cleanly.
        String foldOps = """
                w1
                  idx -> integer
                  [ idx = 0 ]
                w2
                  idx -> integer
                  [ idx = 1 ]
                flag ?
                [ some flag => w2.idx < w1.idx ]
                [ (w1.idx < w2.idx) xor some flag ]
                """;
        assertEquals(1, countAll(foldOps));

        // Oversized constant IntNum set (> MAX_DOMAIN_SIZE) intersected with small constant set, and disjoint constants.
        StringBuilder bigConst = new StringBuilder();
        for (int i = 1; i <= 140; i++) {
            if (i > 1) bigConst.append(" ++ ");
            bigConst.append(i);
        }
        String big = bigConst.toString();
        assertEquals(1, countAll("[ one ((" + big + ") ** (1 ++ 200)) ]\n"));
        assertEquals(1, countAll("[ no ((" + big + ") ** (200 ++ 201)) ]\n"));
        assertEquals(1, countAll("[ #((" + big + ") ** (1 ++ 2)) = 2 ]\n"));
        assertEquals(1, countAll("[ no ((1 ++ 2) ** (3 ++ 4)) ]\n"));
        assertEquals(0, countAll("[ some ((1 ++ 2) ** (3 ++ 4)) ]\n"));
    }

    @Test(timeout = 20000) public void optimizationKInductionSubtypePartitionsAndReferenceEqualitiesStayExact() throws Exception {
        // Optimization (ParetoSearch) with PB intersection cardinality and clique-cover constraints.
        String optMaxX = """
                enum T = a | b | c | d
                A -> T 2
                B -> T 2
                x -> integer
                [ x >= 0 && x <= 5 ]
                [ #(A.dref ** B.dref) <= 1 ]
                << maximize x >>
                """;
        try (var b = backend(optMaxX)) {
            var batch = b.nextParetoBatch();
            assertNotNull(batch);
            assertEquals(5, ((BigIntValue) batch.values().getFirst()).value().intValueExact());
            int ties = 0;
            while (batch.nextInstance() != null) ties++;
            assertEquals(expectedPairs(4, 2, 2, c -> c <= 1), ties);
            assertNull(b.nextParetoBatch());
        }

        String optMaxCard = """
                enum T = a | b | c | d
                A -> T 2
                B -> T 2
                [ #(A.dref ** B.dref) <= 1 ]
                << maximize #(A.dref ** B.dref) >>
                """;
        try (var b = backend(optMaxCard)) {
            var batch = b.nextParetoBatch();
            assertNotNull(batch);
            assertEquals(1, ((BigIntValue) batch.values().getFirst()).value().intValueExact());
            int ties = 0;
            while (batch.nextInstance() != null) ties++;
            assertEquals(expectedPairs(4, 2, 2, c -> c == 1), ties);
            assertNull(b.nextParetoBatch());
        }

        String optPareto = """
                enum T = a | b | c | d
                A -> T 2
                B -> T 2
                x -> integer
                [ x >= 0 && x <= 2 ]
                [ no (A.dref ** B.dref) ]
                << minimize x >>
                << maximize x >>
                """;
        try (var b = backend(optPareto)) {
            int batches = 0;
            Z3Backend.ParetoBatch batch;
            while ((batch = b.nextParetoBatch()) != null) {
                batches++;
                int ties = 0;
                while (batch.nextInstance() != null) ties++;
                assertEquals(6, ties);
            }
            assertEquals(3, batches);
        }

        // K-induction with finite-domain set intersections.
        String kiModel = """
                enum T = a | b | c | d
                A -> T 2
                B -> T 2
                [ G (no (A.dref ** B.dref)) ]
                assert [ G (#(A.dref ** B.dref) <= 1) ]
                """;
        var kiOpts = new Z3Options(Map.of(), null, null, 5000, 0, 10000, true, false, 256, 3);
        try (var b = backend(kiModel, kiOpts)) {
            var res = b.checkAssertionsByKInduction(3);
            assertEquals(1, res.size());
            assertEquals(Z3Backend.InductionStatus.PROVED, res.getFirst().status());
        }

        // Subtype clique covers, optional targets forced alive by full partition cover,
        // fixedCard == domain.size(), duplicate active guards, and ReferenceSetEquality + intersection.
        assertEquals(0, countAll("""
                abstract T
                abstract Sub : T
                t1 : Sub
                t2 : Sub
                t3 : T
                A -> Sub 2
                B -> T 2
                [ no (A.dref ** B.dref) ]
                """));
        assertEquals(1, countAll("""
                abstract T
                abstract Sub : T
                t1 : Sub
                t2 : Sub
                t3 : T
                t4 : T
                A -> Sub 2
                B -> T 2
                [ no (A.dref ** B.dref) ]
                """));
        assertEquals(6, countAll("""
                abstract T
                t1 : T
                t2 : T
                t3 : T
                t4 : T ?
                A -> T 2
                B -> T 2
                [ no (A.dref ** B.dref) ]
                """));
        assertEquals(1, countAll("enum T = t1 | t2\nA -> T 2\nB -> T 2\n[ #(A.dref ** B.dref) <= 2 ]\n"));
        assertEquals(5, countAll("""
                enum T = t1 | t2 | t3
                flag ?
                A -> T 2
                [ #(A.dref ** (if some flag then (t1 ++ t2) else noclafer)) <= 1 ]
                """));
        assertEquals(24, countAll("""
                enum T = t1 | t2 | t3 | t4
                A -> T 2
                B -> T 2
                C -> T 0..2
                [ C.dref = (A.dref ** B.dref) ]
                [ #C = 1 ]
                """));
    }

    @Test(timeout = 90000) public void socialGolfer545DirectAndIdiomaticSolveQuicklyWithValidSchedules() throws Exception {
        String direct545 = socialGolferDirect(5, 4, 5);
        String idiomatic545 = socialGolferIdiomatic(5, 4, 5);
        Z3Options opts = new Z3Options(Map.of(), null, null, 30000, 0, 10000, false, false);

        try (var b = backend(direct545, opts)) {
            var sol = b.nextInstance();
            assertNotNull("5-4-5 direct model must solve within timeout", sol);
            verifySocialGolferSchedule(sol.model(), 5, 4, 5, true);
        }
        try (var b = backend(idiomatic545, opts)) {
            var sol = b.nextInstance();
            assertNotNull("5-4-5 idiomatic model must solve within timeout", sol);
            verifySocialGolferSchedule(sol.model(), 5, 4, 5, false);
        }
        // Replacing `#(...) <= 1` with `lone (...)` must also solve quickly.
        String idiomaticLone = idiomatic545.replace("#(x.members.dref ** y.members.dref) <= 1",
                "lone (x.members.dref ** y.members.dref)");
        try (var b = backend(idiomaticLone, opts)) {
            var sol = b.nextInstance();
            assertNotNull("5-4-5 idiomatic lone(...) model must solve within timeout", sol);
            verifySocialGolferSchedule(sol.model(), 5, 4, 5, false);
        }
        // Unsatisfiable 2-2-4 (cannot play 4 weeks with 4 players in pairs without repeating a pair).
        try (var b = backend(socialGolferDirect(2, 2, 4), opts)) {
            assertNull("2-2-4 must be unsatisfiable", b.nextInstance());
            assertFalse(b.unsatCore().isEmpty());
        }
    }

    @Test(timeout = 90000) public void unfoldedConstantRankExpressionsEnablePinnedIntMonotonicLookup() throws Exception {
        // Non-loop explicit arithmetic expressions (e.g. `0 + 1`, `10 / 3`, `11 % 7`, `-(-5)`)
        // remain unfolded in the IR and directly exercise FiniteSetEncoding.collectPinnedInts().
        String unfoldedNoLoop = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 0 + 1 ]
                p2 : Item
                  [ (1 + 1) = rank ]
                p3 : Item
                  [ rank = 10 / 3 ]
                p4 : Item
                  [ rank = (2 * 3) - 2 ]
                p5 : Item
                  [ rank = (12 % 7) ]
                s1 -> Item
                s2 -> Item
                s3 -> Item
                members -> Item 3
                [ members.dref = s1.dref ++ s2.dref ++ s3.dref ]
                [ s1.rank < s2.rank ]
                [ s2.rank < s3.rank ]
                """;
        assertEquals(choose(5, 3), countAll(unfoldedNoLoop));
        assertEquals("Constant arithmetic rank expressions must trigger direct ref equalities",
                3, countDirectRefEqualities(unfoldedNoLoop));

        // Negative truncated division/remainder must match Clafer semantics (`-7 / 2 = -3`, `-7 % 2 = -1`).
        String negativeArith = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = (-7) / 2 ]
                p2 : Item
                  [ rank = (-7) % 2 ]
                p3 : Item
                  [ rank = -(1 - 3) ]
                s1 -> Item
                s2 -> Item
                members -> Item 2
                [ members.dref = s1.dref ++ s2.dref ]
                [ s1.rank < s2.rank ]
                """;
        assertEquals(choose(3, 2), countAll(negativeArith));
        assertEquals(2, countDirectRefEqualities(negativeArith));

        // Issue #319 reproducer: 5-4-5 Social Golfer with `for i in 0..19 { [ p[i].rank = i + 1 ] }`
        // and with non-loop raw `(0 + 1)` expressions must both trigger direct equalities and solve quickly.
        String indexed545 = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Golfer
                  rank -> integer
                p[20] : Golfer
                for i in 0..19
                  [ p[i].rank = i + 1 ]

                abstract Group<Size>
                  s[Size] -> Golfer
                  members -> Golfer Size
                  [ members.dref = s.dref ]
                  for i in 0..(Size - 2)
                    [ s[i].rank < s[i + 1].rank ]

                abstract Week<NumGroups, Size>
                  index -> integer
                  g[NumGroups] : Group<Size>
                  for i in 0..(NumGroups - 2)
                    for j in (i + 1)..(NumGroups - 1)
                      [ no (g[i].members.dref ** g[j].members.dref) ]
                  for i in 0..(NumGroups - 2)
                    [ g[i].s[0].rank < g[i + 1].s[0].rank ]

                w[5] : Week<5, 4>
                for wk in 0..4
                  [ w[wk].index = wk ]

                for a in 0..3
                  for b in (a + 1)..4
                    for i in 0..4
                      for j in 0..4
                        [ #(w[a].g[i].members.dref ** w[b].g[j].members.dref) <= 1 ]
                for a in 0..3
                  [ w[a].g[0].s[1].rank < w[a + 1].g[0].s[1].rank ]
                """;
        assertTrue("Expected ordered set-equality direct ref equalities on indexed 5-4-5",
                countDirectRefEqualities(indexed545) >= 100);
        Z3Options opts = new Z3Options(Map.of(), null, null, 30000, 0, 10000, false, false);
        try (var b = backend(indexed545, opts)) {
            var sol = b.nextInstance();
            assertNotNull("Indexed 5-4-5 with i + 1 must solve quickly", sol);
            verifySocialGolferSchedule(sol.model(), 5, 4, 5, false);
        }

        // Same 5-4-5 model with non-loop `(k + 1)` expressions exercising Z3 directly (bypassing loop folding).
        String rawArith545 = socialGolferDirect(5, 4, 5);
        for (int i = 1; i <= 20; i++) {
            rawArith545 = rawArith545.replace("  [ rank = " + i + " ]",
                    "  [ rank = " + (i - 1) + " + 1 ]");
        }
        assertTrue("Expected direct ref equalities on raw (k + 1) 5-4-5",
                countDirectRefEqualities(rawArith545) >= 100);
        try (var b = backend(rawArith545, opts)) {
            var sol = b.nextInstance();
            assertNotNull("Raw (k + 1) 5-4-5 must solve quickly via Z3 constant folding", sol);
            verifySocialGolferSchedule(sol.model(), 5, 4, 5, true);
        }

        // Deep sum spines (2500-deep ite chain) must not cause StackOverflowError in constantInt64.
        String deepSum = """
                //# OPTIONS --minint=0 --maxint=0
                a ->> integer 2500
                x -> integer
                [ x = sum a ]
                """;
        assertEquals(0, countDirectRefEqualities(deepSum));
        try (var b = backend(deepSum, opts)) {
            assertNotNull("Deep sum spine must not StackOverflow in collectPinnedInts", b.nextInstance());
        }
    }

    @Test public void orderedSetEqualityPreservesExactCountsOrderingVariantsAndCores() throws Exception {
        // Ascending rank: equality before and after order constraints, and both orientations (A = B, B = A).
        String ascBase = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                p4 : Item
                  [ rank = 4 ]
                p5 : Item
                  [ rank = 5 ]
                s1 -> Item
                s2 -> Item
                s3 -> Item
                members -> Item 3
                """;
        assertEquals(choose(5, 3), countAll(ascBase
                + "[ members.dref = s1.dref ++ s2.dref ++ s3.dref ]\n"
                + "[ s1.rank < s2.rank ]\n[ s2.rank < s3.rank ]\n"));
        assertEquals(choose(5, 3), countAll(ascBase
                + "[ s1.rank < s2.rank ]\n[ s2.rank < s3.rank ]\n"
                + "[ s1.dref ++ s2.dref ++ s3.dref = members.dref ]\n"));

        // Descending rank (flipped monotonic order): members[0..2] must bind to s3, s2, s1 respectively.
        String descModel = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 5 ]
                p2 : Item
                  [ rank = 4 ]
                p3 : Item
                  [ rank = 3 ]
                p4 : Item
                  [ rank = 2 ]
                p5 : Item
                  [ rank = 1 ]
                s1 -> Item
                s2 -> Item
                s3 -> Item
                members -> Item 3
                [ members.dref = s1.dref ++ s2.dref ++ s3.dref ]
                [ s1.rank < s2.rank ]
                [ s2.rank < s3.rank ]
                """;
        try (var b = backend(descModel)) {
            int n = 0;
            org.clafer.ig.Solution.Instance inst;
            while ((inst = b.nextInstance()) != null) {
                n++;
                Map<Id, Integer> ranks = new HashMap<>();
                int r1 = -1, r2 = -1, r3 = -1;
                Set<Integer> mem = new HashSet<>();
                for (Clafer top : inst.model().topLevel()) {
                    if (top.uid().startsWith("p")) {
                        Clafer rk = top.children().getFirst();
                        ranks.put(top.id(), ((BigIntValue) rk.value()).value().intValueExact());
                    }
                }
                for (Clafer top : inst.model().topLevel()) {
                    switch (top.uid()) {
                        case "s1" -> r1 = ranks.get(((AliasValue) top.value()).alias());
                        case "s2" -> r2 = ranks.get(((AliasValue) top.value()).alias());
                        case "s3" -> r3 = ranks.get(((AliasValue) top.value()).alias());
                        case "members" -> mem.add(ranks.get(((AliasValue) top.value()).alias()));
                    }
                }
                assertTrue(r1 < r2 && r2 < r3);
                assertEquals(Set.of(r1, r2, r3), mem);
            }
            assertEquals(choose(5, 3), n);
        }

        // Permuted + transitive strict order (s2 < s3 < mid = p4 < s1 -> C(3, 2) * 1 = 3)
        // and negated-inequality strict order (s1 < s2 < s3 -> C(5, 3) = 10).
        assertEquals(3, countAll(ascBase
                + "mid -> Item\n"
                + "[ members.dref = s1.dref ++ s2.dref ++ s3.dref ]\n"
                + "[ s2.rank < s3.rank ]\n[ s3.rank < mid.rank ]\n[ mid.rank < s1.rank ]\n"
                + "[ mid = p4 ]\n"));
        assertEquals(choose(5, 3), countAll(ascBase
                + "[ members.dref = s1.dref ++ s2.dref ++ s3.dref ]\n"
                + "[ !(s2.rank <= s1.rank) ]\n[ !(s3.rank <= s2.rank) ]\n"));

        // Optional member and bag reference must not be falsely treated as strictly ordered leaves.
        // 3 items: s2 absent -> members has 2 items while s1 has 1 -> 0; s2 present -> s1 < s2 gives 3.
        assertEquals(3, countAll("""
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                s1 -> Item
                s2 -> Item ?
                members -> Item 2
                [ some s2 => s1.rank < s2.rank ]
                [ members.dref = s1.dref ++ s2.dref ]
                """));
        assertEquals(choose(4, 2), countAll("""
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                p4 : Item
                  [ rank = 4 ]
                s1 -> Item
                s2 -> Item
                members ->> Item 2
                [ s1.rank < s2.rank ]
                [ members.dref = s1.dref ++ s2.dref ]
                """));

        // Two interchangeable set-reference leaf groups equated directly.
        assertEquals(choose(4, 2), countAll("""
                enum T = t1 | t2 | t3 | t4
                A -> T 2
                B -> T 2
                [ A.dref = B.dref ]
                """));

        // Partial order (s3 unconstrained) must NOT be collapsed to a single permutation.
        // Out of 4 items, choose 3 distinct items (4 ways); s3 can be any of the 3, and s1 < s2 fixes the other 2 -> 12.
        assertEquals(12, countAll("""
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                p4 : Item
                  [ rank = 4 ]
                s1 -> Item
                s2 -> Item
                s3 -> Item
                members -> Item 3
                [ members.dref = s1.dref ++ s2.dref ++ s3.dref ]
                [ s1.rank < s2.rank ]
                """));

        // Conditional, negated, and optional-reference guards must remain unmodified.
        // 3 items, s1 < s2 gives 3 ordered pairs; flag absent -> members can be any of 3 pairs (9);
        // flag present -> members must equal {s1, s2} (3); total = 12.
        assertEquals(12, countAll("""
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                flag ?
                s1 -> Item
                s2 -> Item
                members -> Item 2
                [ s1.rank < s2.rank ]
                [ some flag => members.dref = s1.dref ++ s2.dref ]
                """));
        // Negated equality: 3 ordered (s1, s2) pairs * (3 - 1) non-matching members pairs = 6.
        assertEquals(6, countAll("""
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                s1 -> Item
                s2 -> Item
                members -> Item 2
                [ s1.rank < s2.rank ]
                [ !(members.dref = s1.dref ++ s2.dref) ]
                """));

        // Contradictory/cyclic order remains UNSAT with accurate unsat core.
        String cyclic = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                s1 -> Item
                s2 -> Item
                members -> Item 2
                [ members.dref = s1.dref ++ s2.dref ]
                [ s1.rank < s2.rank ]
                [ s2.rank < s1.rank ]
                """;
        try (var b = backend(cyclic)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            assertFalse(core.isEmpty());
            assertTrue(core.toString(), core.stream().anyMatch(c -> c.span().line() == 11 || c.span().line() == 12));
        }

        // Unsat core provenance for conflicting ordered-set equality stays on base domain.
        String coreConflict = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                s1 -> Item
                s2 -> Item
                members -> Item 2
                [ members.dref = s1.dref ++ s2.dref ]
                [ s1.rank < s2.rank ]
                [ no (members.dref ** s1.dref) ]
                """;
        try (var b = backend(coreConflict)) {
            assertNull(b.nextInstance());
            var core = b.unsatCore();
            assertTrue(core.toString(), core.stream().anyMatch(c -> c.span().line() == 12));
            assertTrue(core.toString(), core.stream().anyMatch(c -> c.span().line() == 14));
        }

        // Verify direct componentwise (= ref!i ref!j) activation on positive cases (including `>`
        // and `!(>=)` under both ascending and descending ranks) and non-activation on negative cases.
        String gtAsc = ascBase
                + "[ members.dref = s1.dref ++ s2.dref ++ s3.dref ]\n"
                + "[ s2.rank > s1.rank ]\n[ !(s2.rank >= s3.rank) ]\n";
        assertEquals(choose(5, 3), countAll(gtAsc));
        assertEquals(3, countDirectRefEqualities(gtAsc));

        String gtDesc = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 5 ]
                p2 : Item
                  [ rank = 4 ]
                p3 : Item
                  [ rank = 3 ]
                p4 : Item
                  [ rank = 2 ]
                s1 -> Item
                s2 -> Item
                s3 -> Item
                members -> Item 3
                [ members.dref = s1.dref ++ s2.dref ++ s3.dref ]
                [ s2.rank > s1.rank ]
                [ !(s2.rank >= s3.rank) ]
                """;
        assertEquals(choose(4, 3), countAll(gtDesc));
        assertEquals(3, countDirectRefEqualities(gtDesc));
        assertEquals(3, countDirectRefEqualities(descModel));

        // Partial order and bag references must NOT emit direct ref equalities.
        assertEquals(0, countDirectRefEqualities(ascBase
                + "[ members.dref = s1.dref ++ s2.dref ++ s3.dref ]\n[ s1.rank < s2.rank ]\n"));
        assertEquals(0, countDirectRefEqualities("""
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                s1 -> Item
                s2 -> Item
                members ->> Item 2
                [ s1.rank < s2.rank ]
                [ members.dref = s1.dref ++ s2.dref ]
                """));

        // Interaction with sibling-group SymmetryBreaking and Pareto optimization.
        String symOpt = """
                abstract Item
                  rank -> integer
                p1 : Item
                  [ rank = 1 ]
                p2 : Item
                  [ rank = 2 ]
                p3 : Item
                  [ rank = 3 ]
                p4 : Item
                  [ rank = 4 ]
                abstract Box
                  s1 -> Item
                  s2 -> Item
                  score -> integer
                  members -> Item 2
                  [ score = s1.rank ]
                  [ members.dref = s1.dref ++ s2.dref ]
                  [ s1.rank < s2.rank ]
                boxes : Box 2
                [ no (boxes.members.dref ** p4) || some boxes ]
                << minimize sum boxes.score >>
                """;
        assertEquals(4, countDirectRefEqualities(symOpt));
        try (var b = backend(symOpt)) {
            var batch = b.nextParetoBatch();
            assertNotNull(batch);
            // Both boxes can have s1 = p1 (score = 1), minimizing sum boxes.score to 2.
            assertEquals(2, ((BigIntValue) batch.values().getFirst()).value().intValueExact());
            int ties = 0;
            while (batch.nextInstance() != null) ties++;
            // With s1 = p1 in both boxes, s2 in {p2, p3, p4} -> 6 unordered pairs of identical boxes.
            assertEquals(6, ties);
        }
    }

    private static int countDirectRefEqualities(String source) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var lowering = new GuardedLowering();
        var lowered = lowering.lower(ir, false);
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var numeric = new NumericEncoding(session.context, ir.scopes().orElseThrow().decimalDigits());
            var slots = new SlotAllocator(session.context, lowered, ir.scopes().orElseThrow(), Z3Options.DEFAULT);
            var encoder = new ExpressionEncoder(session.context, slots, numeric, lowering);
            new StructuralEncoder(session, slots, encoder).encode(lowered, null, null);
            int count = 0;
            for (var assertion : session.enumeration.getAssertions()) {
                if (assertion.isEq()) {
                    var args = assertion.getArgs();
                    if (args.length == 2 && args[0].isConst() && args[1].isConst()
                            && args[0].toString().startsWith("ref!") && args[1].toString().startsWith("ref!")) {
                        count++;
                    }
                }
            }
            return count;
        }
    }

    private static String socialGolferDirect(int groups, int players, int weeks) {
        int n = groups * players;
        StringBuilder sb = new StringBuilder();
        sb.append("//# OPTIONS --minint=0 --maxint=").append(Math.max(n, weeks)).append('\n');
        sb.append("abstract Golfer\n  rank -> integer\n");
        for (int i = 1; i <= n; i++) sb.append("p").append(i).append(" : Golfer\n  [ rank = ").append(i).append(" ]\n");
        sb.append("abstract Group\n");
        for (int i = 1; i <= players; i++) sb.append("  s").append(i).append(" -> Golfer\n");
        sb.append("  members -> Golfer ").append(players).append("\n  [ members.dref = ");
        for (int i = 1; i <= players; i++) {
            if (i > 1) sb.append(" ++ ");
            sb.append("s").append(i).append(".dref");
        }
        sb.append(" ]\n");
        for (int i = 1; i < players; i++)
            sb.append("  [ s").append(i).append(".rank < s").append(i + 1).append(".rank ]\n");
        sb.append("abstract Week\n  index -> integer\n");
        for (int i = 1; i <= groups; i++) sb.append("  g").append(i).append(" : Group\n");
        for (int i = 1; i <= groups; i++)
            for (int j = i + 1; j <= groups; j++)
                sb.append("  [ no (g").append(i).append(".members.dref ** g").append(j).append(".members.dref) ]\n");
        for (int i = 1; i < groups; i++)
            sb.append("  [ g").append(i).append(".s1.rank < g").append(i + 1).append(".s1.rank ]\n");
        for (int w = 1; w <= weeks; w++)
            sb.append("w").append(w).append(" : Week\n  [ index = ").append(w - 1).append(" ]\n");
        for (int i = 1; i <= groups; i++)
            for (int j = 1; j <= groups; j++)
                sb.append("[ all a; b : Week | a.index < b.index => #(a.g").append(i)
                        .append(".members.dref ** b.g").append(j).append(".members.dref) <= 1 ]\n");
        sb.append("[ all a; b : Week | a.index < b.index => a.g1.s2.rank < b.g1.s2.rank ]\n");
        return sb.toString();
    }

    private static String socialGolferIdiomatic(int groups, int players, int weeks) {
        int n = groups * players;
        StringBuilder sb = new StringBuilder();
        sb.append("//# OPTIONS --minint=0 --maxint=").append(Math.max(n, weeks)).append('\n');
        sb.append("abstract Golfer\n  rank -> integer\n");
        for (int i = 1; i <= n; i++) sb.append("p").append(i).append(" : Golfer\n  [ rank = ").append(i).append(" ]\n");
        sb.append("abstract Group\n  members -> Golfer ").append(players).append('\n');
        sb.append("abstract Week\n  index -> integer\n  groups : Group ").append(groups).append('\n');
        sb.append("  [ all disj x; y : groups | no (x.members.dref ** y.members.dref) ]\n");
        for (int w = 1; w <= weeks; w++)
            sb.append("w").append(w).append(" : Week\n  [ index = ").append(w - 1).append(" ]\n");
        sb.append("[ all disj a; b : Week | all x : a.groups | all y : b.groups | #(x.members.dref ** y.members.dref) <= 1 ]\n");
        return sb.toString();
    }

    private static void verifySocialGolferSchedule(ClaferModel model, int groups, int players, int weeks, boolean checkSym) {
        Map<Id, Integer> golferRank = new HashMap<>();
        List<Clafer> weekNodes = new ArrayList<>();
        for (Clafer top : model.topLevel()) {
            if (top.uid().startsWith("p")) {
                Clafer rank = top.children().stream().filter(c -> c.uid().equals("rank")).findFirst().orElseThrow();
                golferRank.put(top.id(), ((BigIntValue) rank.value()).value().intValueExact());
            } else if (top.uid().startsWith("w")) {
                weekNodes.add(top);
            }
        }
        assertEquals(groups * players, golferRank.size());
        assertEquals(weeks, weekNodes.size());

        List<List<Set<Integer>>> schedule = new ArrayList<>();
        int prevWeekS2 = -1;
        for (Clafer w : weekNodes) {
            List<Clafer> groupNodes = w.children().stream()
                    .filter(c -> c.uid().startsWith("g")).toList();
            assertEquals(groups, groupNodes.size());
            Set<Integer> weekPlayers = new HashSet<>();
            List<Set<Integer>> weekGroups = new ArrayList<>();
            int prevGroupS1 = -1;
            int gIdx = 0;
            for (Clafer g : groupNodes) {
                Set<Integer> members = new HashSet<>();
                for (Clafer child : g.children()) {
                    if (child.uid().equals("members")) {
                        int r = golferRank.get(((AliasValue) child.value()).alias());
                        assertTrue("duplicate golfer in group", members.add(r));
                    }
                }
                assertEquals(players, members.size());
                if (checkSym) {
                    List<Integer> seats = new ArrayList<>();
                    for (int s = 1; s <= players; s++) {
                        String suid = "s" + s;
                        Clafer seat = g.children().stream().filter(c -> c.uid().equals(suid)).findFirst().orElseThrow();
                        seats.add(golferRank.get(((AliasValue) seat.value()).alias()));
                    }
                    assertEquals("members must equal s1..sP", new HashSet<>(seats), members);
                    for (int s = 1; s < players; s++) assertTrue("s_i < s_{i+1}", seats.get(s - 1) < seats.get(s));
                    assertTrue("g_i.s1 < g_{i+1}.s1", prevGroupS1 < seats.get(0));
                    prevGroupS1 = seats.get(0);
                    if (gIdx == 0) {
                        assertTrue("w_a.g1.s2 < w_b.g1.s2", prevWeekS2 < seats.get(1));
                        prevWeekS2 = seats.get(1);
                    }
                }
                for (int p : members) assertTrue("golfer repeated in same week", weekPlayers.add(p));
                weekGroups.add(members);
                gIdx++;
            }
            assertEquals(groups * players, weekPlayers.size());
            schedule.add(weekGroups);
        }

        // Every pair of groups in different weeks shares at most one golfer.
        for (int w1 = 0; w1 < weeks; w1++) {
            for (int w2 = w1 + 1; w2 < weeks; w2++) {
                for (Set<Integer> g1 : schedule.get(w1)) {
                    for (Set<Integer> g2 : schedule.get(w2)) {
                        int overlap = 0;
                        for (int p : g1) if (g2.contains(p)) overlap++;
                        assertTrue("cross-week overlap must be <= 1, got " + overlap, overlap <= 1);
                    }
                }
            }
        }
    }
}
