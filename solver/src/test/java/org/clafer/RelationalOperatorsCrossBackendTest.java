package org.clafer;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertTrue;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferSolver;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;

/**
 * Cross-backend verification (Choco-solver, Z3, Alloy) for {@code inverse(r)},
 * {@code closure(r)}, and {@code rclosure(r)} in static and temporal Clafer models.
 */
public class RelationalOperatorsCrossBackendTest {

    private static final int DEFAULT_SCOPE = 4;
    private static final int INSTANCE_LIMIT = 256;
    private static final Repl.Io QUIET = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private static ToIr.Result compile(String source) {
        ToIr.Result ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        return ir;
    }

    private static int chocoCount(String source) {
        ToIr.Result ir = compile(source);
        ToAst.Result built = ToAst.toAst(ir.model());
        assertEquals(built.diagnostics().toString(), List.of(), built.diagnostics());
        Scope scope = Scope.defaultScope(DEFAULT_SCOPE).toScope();
        if (ir.scopes().isPresent()) {
            scope = ScopeFile.parse(ir.scopes().get().scopeFile(), "test.cfr-scope")
                    .applyTo(scope, built.model());
        }
        ClaferSolver solver = ClaferCompiler.compile(built.model(), scope);
        int count = 0;
        while (solver.find()) {
            count++;
            assertTrue("Exceeded Choco-solver limit", count <= INSTANCE_LIMIT);
        }
        return count;
    }

    private static int z3Count(String source) throws Exception {
        ToIr.Result ir = compile(source);
        try (Z3Backend backend = new Z3Backend(ir)) {
            int count = 0;
            while (backend.nextInstance() != null) {
                count++;
                assertTrue("Exceeded Z3 limit", count <= INSTANCE_LIMIT);
            }
            return count;
        }
    }

    private static int alloyCount(String source) throws Exception {
        ToIr.Result ir = compile(source);
        AlloyBackend backend = new AlloyBackend(() -> ir, "test.cfr", new AlloyBackend.Options(4, true, false));
        try {
            backend.prepare();
            Set<String> unique = new HashSet<>();
            int count = 0;
            for (var shown = backend.next(QUIET); shown != null; shown = backend.next(QUIET)) {
                assertTrue(shown.solution() instanceof Solution.Instance);
                String json = JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo);
                assertTrue("Duplicate Alloy instance: " + json, unique.add(json));
                count++;
                assertTrue("Exceeded Alloy limit", count <= INSTANCE_LIMIT);
            }
            return count;
        } finally {
            backend.quit();
        }
    }

    private static void assertAllThree(String label, String source, int expected) throws Exception {
        assertEquals(label + " (Choco-solver)", expected, chocoCount(source));
        assertEquals(label + " (Z3)", expected, z3Count(source));
        assertEquals(label + " (Alloy)", expected, alloyCount(source));
    }

    private static boolean alloyHasTrace(String source, int tl) throws Exception {
        ToIr.Result ir = compile(source);
        AlloyBackend backend = new AlloyBackend(() -> ir, "test.cfr", new AlloyBackend.Options(4, true, false, tl));
        try {
            backend.prepare();
            return backend.next(QUIET) != null;
        } finally {
            backend.quit();
        }
    }

    private static Z3Options z3WithTl(int tl) {
        return new Z3Options(Map.of(), null, null, 0, 0, 10000, false, false, 256, tl);
    }

    private static boolean z3HasTrace(String source, int tl) throws Exception {
        ToIr.Result ir = compile(source);
        try (Z3Backend backend = new Z3Backend(ir, z3WithTl(tl))) {
            return backend.nextTrace() != null;
        }
    }

    private static int alloyCheckStatus(String source, int tl) throws Exception {
        ToIr.Result ir = compile(source);
        AlloyBackend backend = new AlloyBackend(() -> ir, "test.cfr", new AlloyBackend.Options(4, true, false, tl));
        try {
            backend.prepare();
            return backend.checkStatus(QUIET, null, shown -> {});
        } finally {
            backend.quit();
        }
    }

    private static int z3CheckStatus(String source, int tl) throws Exception {
        ToIr.Result ir = compile(source);
        try (Z3Backend backend = new Z3Backend(ir, z3WithTl(tl))) {
            return backend.checkStatus(QUIET, null, shown -> {});
        }
    }

    @Test
    public void inverseSymmetricRelationMatchesQuantifiedEquivalence() throws Exception {
        // 3 named people with optional friend -> Person ?, require Alice has at least one incoming friend
        // and verify inverse(friend) agrees with quantified reverse lookup.
        String model = """
                abstract Person
                    friend -> Person ?
                    [ all p : Person | p in this.inverse(friend) <=> this in p.friend ]
                Alice : Person
                    [ some this.inverse(friend) ]
                Bob : Person
                Carol : Person
                """;
        // Each of Alice, Bob, Carol has 4 choices (none, Alice, Bob, Carol) -> 4^3 = 64 total.
        // None pointing to Alice: 3^3 = 27. So 64 - 27 = 37 instances.
        assertAllThree("inverse symmetric", model, 37);
    }

    @Test
    public void inverseDomainNotEqualRangeQualifiedAndBare() throws Exception {
        // Service -> Machine with qualified Service.machine and chained navigation to attributes.
        String model = """
                abstract Service
                    cost -> integer
                    machine -> Machine
                abstract Machine
                    [ sum this.inverse(Service.machine).cost <= 5 ]
                S1 : Service
                    [ cost = 2 ]
                S2 : Service
                    [ cost = 4 ]
                M1 : Machine
                    [ some this.inverse(machine) ]
                M2 : Machine
                """;
        // S1(2) and S2(4) cannot both be on the same machine (2 + 4 = 6 > 5).
        // So (S1 -> M1, S2 -> M2) or (S1 -> M2, S2 -> M1): 2 instances.
        assertAllThree("inverse Service.machine", model, 2);
    }

    @Test
    public void inverseParentOnOptionalChildren() throws Exception {
        // Regression from PR #310 review: inverse(B.parent) must not treat absent optional child B as present.
        String single = """
                A
                    B ?
                    [ some this.inverse(B.parent) ]
                """;
        assertAllThree("single A optional B with some inverse(B.parent)", single, 1);

        String twoParents = """
                A1
                    B1 ?
                    [ some this.inverse(B1.parent) ]
                A2
                    B2 ?
                    [ no this.inverse(B2.parent) ]
                """;
        assertAllThree("optional child present vs absent under inverse(parent)", twoParents, 1);

        String multiParents = """
                abstract Box
                    item ?
                Box1 : Box
                    [ some this.inverse(Box.item.parent) ]
                Box2 : Box
                    [ no this.inverse(Box.item.parent) ]
                """;
        assertAllThree("abstract parent optional child under inverse(parent)", multiParents, 1);
    }

    @Test
    public void closureMultiHopChainAndAcyclicity() throws Exception {
        // Multi-hop reachability (manual_transitive_closure.cfr pattern).
        String chain = """
                abstract TimeLevel
                    aggregatesTo -> TimeLevel ?
                Year2012 : TimeLevel
                    [ no aggregatesTo ]
                Jan2012 : TimeLevel
                    [ aggregatesTo = Year2012 ]
                Week1 : TimeLevel
                    [ aggregatesTo = Jan2012 ]
                Week1AggregatesTo -> TimeLevel * = Week1.closure(aggregatesTo)
                [ Week1AggregatesTo = Jan2012, Year2012 ]
                """;
        assertAllThree("multi-hop chain", chain, 1);

        // Acyclic functional graphs on 3 named nodes (each node has 0 or 1 outgoing edge, no cycles or self-loops).
        // Valid acyclic graphs with outdegree <= 1 on 3 labeled vertices:
        // 0 edges: 1
        // 1 edge: 3*2 = 6
        // 2 edges: 3*2 (chains) + 3 (in-stars) = 9
        // 3 edges: impossible without a cycle -> 0. Total = 16.
        String acyclic = """
                abstract Node
                    succ -> Node ?
                    [ this not in this.closure(succ) ]
                N1 : Node
                N2 : Node
                N3 : Node
                """;
        assertAllThree("acyclic 3-node functional graph", acyclic, 16);
    }

    @Test
    public void closureCyclicGraphAndSelfLoops() throws Exception {
        // Exactly a 3-cycle on N1, N2, N3: every node reaches all 3 nodes (including itself) via closure,
        // and no node has a direct self-loop.
        // Two 3-cycles: N1->N2->N3->N1 and N1->N3->N2->N1.
        String cycle3 = """
                abstract Node
                    succ -> Node
                    [ this not in this.succ ]
                    [ Node in this.closure(succ) ]
                N1 : Node
                N2 : Node
                N3 : Node
                """;
        assertAllThree("3-cycles", cycle3, 2);

        // Unsatisfiable acyclicity with forced cycle.
        String unsatCycle = """
                abstract Node
                    dep -> Node ?
                    [ this not in this.closure(dep) ]
                A : Node
                    [ dep = B ]
                B : Node
                    [ dep = C ]
                C : Node
                    [ dep = A ]
                """;
        assertAllThree("unsatisfiable cycle", unsatCycle, 0);
    }

    @Test
    public void reflexiveClosureAndOptionalNodes() throws Exception {
        // Every node always belongs to its own rclosure(succ), even with zero edges.
        String chain = """
                abstract Node
                    succ -> Node ?
                N1 : Node
                    [ succ = N2 ]
                N2 : Node
                    [ no succ ]
                N3 : Node
                    [ no succ ]
                [ N1 in N1.rclosure(succ) ]
                [ N2 in N1.rclosure(succ) ]
                [ N3 not in N1.rclosure(succ) ]
                [ N1 not in N1.closure(succ) ]
                """;
        assertAllThree("rclosure vs closure", chain, 1);

        // Standalone #rclosure(Node.succ) on optional concrete subclafers:
        // absent nodes must NOT contribute diagonal self-pairs.
        String optionalNodes = """
                abstract Node
                    succ -> Node ?
                    [ no succ ]
                N1 : Node ?
                N2 : Node ?
                [ #rclosure(Node.succ) = 1 ]
                """;
        // Exactly one of N1, N2 is present (so #rclosure = 1): 2 instances.
        assertAllThree("standalone #rclosure with optional nodes", optionalNodes, 2);
    }

    @Test
    public void undirectedClosureAndCompositionAndDomainRestriction() throws Exception {
        // Undirected reachability via edge ++ inverse(edge): 3 labeled nodes with 2 directed edges
        // forming a connected undirected tree, no self-loops or antiparallel edges.
        String undirected = """
                abstract Node
                    edge -> Node ?
                    [ this not in this.edge ]
                    [ Node in this.rclosure(edge ++ inverse(edge)) ]
                N1 : Node
                N2 : Node
                N3 : Node
                [ #Node.edge = 2 ]
                """;
        // Spanning trees on 3 labeled nodes = 3 trees; each has 2 edges.
        // Since each node has outdegree <= 1 (`edge -> Node ?`), an orientation of a 2-edge tree
        // cannot have a node with outdegree 2:
        // For path a - b - c, valid orientations: a->b->c, c->b->a, a->b<-c (3 orientations per tree).
        // Wait: b->a and b->c would give b outdegree 2 (disallowed by `?`).
        // So 3 trees * 3 valid orientations = 9 instances!
        assertAllThree("undirected connected spanning orientation", undirected, 9);

        // Composition step1.step2 inside closure.
        String composed = """
                abstract Node
                    step -> Mid ?
                abstract Mid
                    to -> Node ?
                N1 : Node
                N2 : Node
                M1 : Mid
                [ N1.step = M1 ]
                [ M1.to = N2 ]
                [ no N2.step ]
                [ N2 in N1.closure(step.to) ]
                [ N1 not in N2.closure(step.to) ]
                """;
        assertAllThree("composed relation closure", composed, 1);

        // Domain restriction Active <: succ inside closure.
        String restricted = """
                abstract Node
                    succ -> Node ?
                Active -> Node *
                N1 : Node
                    [ succ = N2 ]
                N2 : Node
                    [ succ = N3 ]
                N3 : Node
                    [ no succ ]
                [ Active = N1 ]
                [ N2 in N1.closure(Active <: succ) ]
                [ N3 not in N1.closure(Active <: succ) ]
                """;
        assertAllThree("domain-restricted closure", restricted, 1);
    }

    @Test
    public void inheritedRefinedAndTopLevelReferences() throws Exception {
        // Inherited reference: edge : Link * where abstract Link -> Node
        String inherited = """
                abstract Link -> Node
                abstract Node
                    edge : Link ?
                N1 : Node
                    [ edge = N2 ]
                N2 : Node
                    [ edge = N3 ]
                N3 : Node
                    [ no edge ]
                [ N3 in N1.closure(edge) ]
                [ N1 in N2.inverse(edge) ]
                """;
        assertAllThree("inherited reference relation", inherited, 1);

        // Abstract nested reference refined by concrete subclafers
        String refined = """
                abstract Node
                    abstract succ -> Node ?
                N1 : Node
                    n1Next : succ -> N2
                N2 : Node
                    n2Next : succ -> N3
                N3 : Node
                [ N3 in N1.closure(succ) ]
                [ N1 in N2.inverse(succ) ]
                """;
        assertAllThree("refined abstract reference relation", refined, 1);

        // Top-level reference clafer with dref
        String topDref = """
                abstract Node -> Node
                N1 : Node
                    [ this.dref = N2 ]
                N2 : Node
                    [ this.dref = N3 ]
                N3 : Node
                    [ this.dref = N3 ]
                [ N3 in N1.closure(dref) ]
                [ N1 in N2.inverse(Node.dref) ]
                """;
        assertAllThree("top-level reference dref", topDref, 1);

        // Compatible subtype -> supertype closure (SubNode -> Node)
        String subtypeClosure = """
                abstract Node
                abstract SubNode : Node
                    subNext -> Node ?
                S1 : SubNode
                    [ subNext = S2 ]
                S2 : SubNode
                    [ subNext = T ]
                T : Node
                [ T in S1.closure(subNext) ]
                """;
        assertAllThree("subtype to supertype closure", subtypeClosure, 1);
    }

    @Test
    public void chocoUnionWithInverseAndClosureRobustness() throws Exception {
        // Regression for PR #297: union containing elements of inverse or closure relations must not overflow.
        String unionRel = """
                abstract Node
                    succ -> Node ?
                    [ #(this.inverse(succ) ++ this.closure(succ)) <= 2 ]
                N1 : Node
                    [ succ = N2 ]
                N2 : Node
                    [ succ = N3 ]
                N3 : Node
                    [ no succ ]
                """;
        assertAllThree("union with inverse and closure", unionRel, 1);

        String unionParentInverse = """
                A
                    B ?
                    C ?
                    [ #(this.inverse(B.parent) ++ this.C) = 2 ]
                """;
        assertAllThree("union of inverse(parent) and sibling", unionParentInverse, 1);
    }

    @Test
    public void temporalChangingRelationsAlloyAndZ3() throws Exception {
        // Dynamic graph where edges evolve over time: N3 is initially unreachable from N1,
        // then becomes reachable, and inverse(succ) tracks the changing incoming edges.
        String evolving = """
                abstract final Node
                    succ -> Node ?
                N1 : Node
                N2 : Node
                N3 : Node
                [ initially (no N1.succ && no N2.succ && no N3.succ) ]
                [ initially (N3 not in N1.closure(succ) && N1 in N1.rclosure(succ) && no N3.inverse(succ)) ]
                [ initially (X (N1.succ = N2 && N2.succ = N3 && N3 in N1.closure(succ) && N2 in N3.inverse(succ))) ]
                assert [ all a; b : Node | a in b.inverse(succ) <=> b in a.succ ]
                assert [ all a : Node | a in a.rclosure(succ) ]
                """;
        assertTrue("Alloy should find temporal trace", alloyHasTrace(evolving, 3));
        assertTrue("Z3 should find temporal trace", z3HasTrace(evolving, 3));

        assertEquals("Alloy assertions should hold", 0, alloyCheckStatus(evolving, 3));
        assertEquals("Z3 assertions should hold", 0, z3CheckStatus(evolving, 3));

        // Failing temporal assertion: cycle can form in a later state.
        String failing = """
                abstract final Node
                    succ -> Node ?
                N1 : Node
                N2 : Node
                [ initially (no N1.succ && no N2.succ) ]
                assert [ all n : Node | n not in n.closure(succ) ]
                """;
        assertEquals("Alloy should find cycle counterexample", 2, alloyCheckStatus(failing, 3));
        assertEquals("Z3 should find cycle counterexample", 2, z3CheckStatus(failing, 3));
    }

    @Test
    public void temporalOptionalParentInverseAndAbsentNodeRclosure() throws Exception {
        // Optional temporal child B: inverse(B.parent) must be empty when B is absent, non-empty when B is present.
        String optParent = """
                final A
                    B ?
                [ initially (no B && no A.inverse(B.parent)) ]
                [ initially (X (some B && some A.inverse(B.parent))) ]
                assert [ some A.inverse(B.parent) <=> some A.B ]
                """;
        assertTrue("Alloy temporal optional parent inverse", alloyHasTrace(optParent, 3));
        assertTrue("Z3 temporal optional parent inverse", z3HasTrace(optParent, 3));
        assertEquals("Alloy temporal optional parent assertion", 0, alloyCheckStatus(optParent, 3));
        assertEquals("Z3 temporal optional parent assertion", 0, z3CheckStatus(optParent, 3));

        // Optional temporal node disappears: once absent, rclosure(succ) must not include it.
        String optRclosure = """
                abstract Node
                    succ -> Node ?
                N1 : Node ?
                [ initially (some N1 && N1 in N1.rclosure(succ)) ]
                [ initially (X (no N1 && no N1.rclosure(succ) && #rclosure(Node.succ) = 0)) ]
                """;
        assertTrue("Alloy temporal absent rclosure", alloyHasTrace(optRclosure, 3));
        assertTrue("Z3 temporal absent rclosure", z3HasTrace(optRclosure, 3));
    }

    @Test
    public void plainSetDomainAndRangeRestrictionsPreserveBaseSemantics() throws Exception {
        // Regression (#315 review blocker 1): `<:` and `:>` outside relational calls must not
        // force relation-mode conversion on their operands.
        String domPlain = """
                abstract Node
                N1 : Node ?
                N2 : Node ?
                [ some (N1 <: Node) ]
                """;
        assertEquals("Z3 plain N1 <: Node", 2, z3Count(domPlain));
        assertEquals("Alloy plain N1 <: Node", 2, alloyCount(domPlain));

        String rngPlain = """
                abstract Node
                N1 : Node ?
                N2 : Node ?
                [ some (Node :> N2) ]
                """;
        assertEquals("Z3 plain Node :> N2", 2, z3Count(rngPlain));
        assertEquals("Alloy plain Node :> N2", 2, alloyCount(rngPlain));
        org.junit.Assert.assertThrows(org.clafer.ast.analysis.TypeException.class, () -> chocoCount(rngPlain));

        String domRef = """
                abstract Node
                    succ -> Node ?
                N1 : Node
                N2 : Node
                [ some (N1 <: succ) ]
                """;
        assertEquals("Z3 plain N1 <: succ", 5, z3Count(domRef));
        assertEquals("Alloy plain N1 <: succ", 5, alloyCount(domRef));
    }

    @Test
    public void subclaferDomainAndRangeRestrictionsAgreeAcrossAllBackends() throws Exception {
        // Regression (#315 review blocker 2): restricting a relation by a non-first subclafer
        // must upcast the restricting set to the relation's column type in Choco-solver.
        String rangeClosure = """
                abstract Node
                    succ -> Node *
                N1 : Node
                N2 : Node
                [ N2 in N1.closure(succ :> N2) ]
                """;
        assertAllThree("closure(succ :> N2)", rangeClosure, 8);

        String rangeRclosure = """
                abstract Node
                    succ -> Node *
                N1 : Node
                N2 : Node
                [ N2 in N1.rclosure(succ :> N2) ]
                """;
        assertAllThree("rclosure(succ :> N2)", rangeRclosure, 8);

        String rangeInverse = """
                abstract Node
                    succ -> Node *
                N1 : Node
                N2 : Node
                [ N1 in N2.inverse(succ :> N2) ]
                """;
        assertAllThree("inverse(succ :> N2)", rangeInverse, 8);

        String domClosure = """
                abstract Node
                    succ -> Node ?
                N1 : Node
                N2 : Node
                N3 : Node
                [ N3 in N2.closure(N2 <: succ) ]
                """;
        assertAllThree("closure(N2 <: succ)", domClosure, 16);

        String unionDomClosure = """
                abstract Node
                    succ -> Node ?
                N1 : Node
                N2 : Node
                N3 : Node
                [ N3 in N2.closure((N1 <: succ) ++ (N2 <: succ)) ]
                """;
        assertAllThree("closure((N1 <: succ) ++ (N2 <: succ))", unionDomClosure, 20);

        String nestedRangeInverse = """
                abstract Node
                    succ -> Node *
                N1 : Node
                N2 : Node
                [ #(N1.inverse(inverse(succ) :> N2)) = 1 ]
                """;
        assertAllThree("inverse(inverse(succ) :> N2)", nestedRangeInverse, 0);
    }

    @Test
    public void relationDifferenceAndIntersectionAgreeAcrossAllBackends() throws Exception {
        // Regression (#315 review blocker 3): Choco-solver must compile arity-2 relation `--` and `**`.
        String diffClosure = """
                abstract Node
                    a -> Node *
                    b -> Node *
                N1 : Node
                N2 : Node
                [ no N1.closure(a -- b) ]
                """;
        assertAllThree("closure(a -- b)", diffClosure, 144);

        String interClosure = """
                abstract Node
                    a -> Node *
                    b -> Node *
                N1 : Node
                N2 : Node
                [ some N1.closure(a ** b) ]
                """;
        assertAllThree("closure(a ** b)", interClosure, 112);

        String diffInverse = """
                abstract Node
                    a -> Node *
                    b -> Node *
                N1 : Node
                N2 : Node
                [ some N1.inverse(a -- b) ]
                """;
        assertAllThree("inverse(a -- b)", diffInverse, 112);

        String interInverse = """
                abstract Node
                    a -> Node *
                    b -> Node *
                N1 : Node
                N2 : Node
                [ some N1.inverse(a ** b) ]
                """;
        assertAllThree("inverse(a ** b)", interInverse, 112);

        // Subtype vs supertype relation difference & intersection (exercises arity-2 downcast).
        String subtypeDiffInter = """
                abstract Node
                    a -> Node ?
                abstract Sub : Node
                    b -> Node ?
                N1 : Node
                S1 : Sub
                [ some S1.inverse(Sub.b -- Node.a) ]
                """;
        int expectedSubDiff = z3Count(subtypeDiffInter);
        assertAllThree("inverse(Sub.b -- Node.a)", subtypeDiffInter, expectedSubDiff);

        String subtypeInter = """
                abstract Node
                    a -> Node ?
                abstract Sub : Node
                    b -> Node ?
                N1 : Node
                S1 : Sub
                [ some S1.inverse(Sub.b ** Node.a) ]
                """;
        int expectedSubInter = z3Count(subtypeInter);
        assertAllThree("inverse(Sub.b ** Node.a)", subtypeInter, expectedSubInter);
    }

    @Test
    public void supertypeSetJoinedWithSubtypeDomainRelationAgreesAcrossAllBackends() throws Exception {
        // Regression (#315 re-review blocker): joining a set S with a relation R whose domain
        // is a strict subtype of S (S.R = (S & dom(R)).R) must downcast S in Choco-solver.
        String personCelebrityThis = """
                abstract Person
                    likes -> Celebrity *
                    [ #this.inverse(likes) <= 1 ]
                abstract Celebrity : Person
                Alice : Person
                Bob : Person
                Cher : Celebrity
                """;
        assertAllThree("Person/Celebrity this.inverse(likes)", personCelebrityThis, 4);

        String personCelebrityQuant = """
                abstract Person
                    likes -> Celebrity *
                abstract Celebrity : Person
                Alice : Person
                Bob : Person
                Cher : Celebrity
                [ all p : Person | #p.inverse(likes) <= 1 ]
                """;
        assertAllThree("Person/Celebrity quantified p.inverse(likes)", personCelebrityQuant, 4);

        String nodeInverseRangeRef = """
                abstract Node
                    t -> N3 ?
                N1 : Node
                N2 : Node
                N3 : Node
                [ #Node.inverse(t) = 1 ]
                """;
        assertAllThree("Node.inverse(t) with t -> N3", nodeInverseRangeRef, 3);

        String nodeDoubleInverseSub = """
                abstract Node
                N1 : Node
                N2 : Node
                N3 : Node
                    s3 -> Node ?
                [ #Node.inverse(inverse(s3)) = 1 ]
                """;
        assertAllThree("Node.inverse(inverse(s3))", nodeDoubleInverseSub, 3);

        String midInverseTwoLevel = """
                abstract Node
                    t -> M2 ?
                abstract Mid : Node
                M1 : Mid
                M2 : Mid
                N1 : Node
                [ #Mid.inverse(t) = 2 ]
                """;
        assertAllThree("Mid.inverse(t) two-level hierarchy", midInverseTwoLevel, 3);

        String unionJoinMidDomain = """
                abstract Node
                    t -> Mid ?
                abstract Mid : Node
                M1 : Mid
                M2 : Mid
                N1 : Node
                [ #(N1 ++ M1).inverse(t) = 1 ]
                """;
        assertAllThree("(N1 ++ M1).inverse(t) with t -> Mid", unionJoinMidDomain, 12);

        String nodeInverseIntersection = """
                abstract Node
                    succ -> Node ?
                    t -> N3 ?
                N1 : Node
                N3 : Node
                [ #Node.inverse(succ ** t) = 1 ]
                """;
        int expectedInter = z3Count(nodeInverseIntersection);
        assertAllThree("Node.inverse(succ ** t)", nodeInverseIntersection, expectedInter);
    }
}
