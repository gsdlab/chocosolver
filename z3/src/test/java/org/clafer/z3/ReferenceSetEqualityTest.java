package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.z3.ExpressionEncoder.Term;
import org.clafer.z3.ExpressionEncoder.Value;
import org.clafer.z3.SlotAllocator.Slot;
import org.junit.Test;
import static org.junit.Assert.*;

public class ReferenceSetEqualityTest {
    private static final String TARGETS = "enum T = a | b | c\n";

    private static final class Fixture implements AutoCloseable {
        final SolverSession session = new SolverSession(Z3Options.DEFAULT);
        final Context ctx = session.context;
        final SlotAllocator slots;
        final ReferenceSetEquality equality;
        Fixture(String source) { this(source, false); }
        Fixture(String source, boolean temporal) {
            var input = ToIr.toIr(source);
            assertEquals(input.messages().toString(), List.of(), input.messages());
            var lowering = new GuardedLowering();
            var model = lowering.lower(input);
            slots = new SlotAllocator(ctx, model, input.scopes().orElseThrow(), Z3Options.DEFAULT,
                    temporal, 0, null, Set.of());
            var expressions = new ExpressionEncoder(ctx, slots, new NumericEncoding(ctx, 0), lowering);
            new StructuralEncoder(session, slots, expressions).encode(model, null, null);
            equality = new ReferenceSetEquality(ctx, slots);
        }
        List<Slot> extent(String name) { return slots.extent(slots.declarations.get(name)); }
        Value value(List<Term> terms) { return new Value(SlotAllocator.Kind.OBJECT, terms, ctx.mkTrue(), "T"); }
        Value references() { return value(extent("R").stream()
                .map(s -> new Term(ctx.mkAnd(s.parent().alive(), s.alive()), s.reference())).toList()); }
        Value target(String name) { return value(extent(name).stream()
                .map(s -> new Term(s.alive(), ctx.mkInt(s.id()))).toList()); }
        BoolExpr original(Value a, Value b) {
            List<BoolExpr> clauses = new ArrayList<>();
            for (var pair : List.of(List.of(a, b), List.of(b, a))) for (Term x : pair.get(0).terms()) {
                List<BoolExpr> matches = new ArrayList<>();
                for (Term y : pair.get(1).terms()) matches.add(ctx.mkAnd(y.active(), ctx.mkEq(x.value(), y.value())));
                clauses.add(ctx.mkImplies(x.active(), ctx.mkOr(matches.toArray(BoolExpr[]::new))));
            }
            return ctx.mkAnd(clauses.toArray(BoolExpr[]::new));
        }
        @Override public void close() { session.close(); }
    }

    @Test public void canonicalEqualityIsEquivalentForAllOptionalAndDuplicateTargets() {
        try (var f = new Fixture(TARGETS + "P ?\n  R -> T 0..2\n")) {
            var targets = f.extent("T");
            List<Term> terms = new ArrayList<>();
            // Independent guards cover empty sets, missing middle targets, duplicates,
            // and more targets than heads. The terms deliberately arrive out of order.
            for (int i : List.of(2, 0, 1, 2)) terms.add(new Term(f.ctx.mkBoolConst("present" + terms.size()),
                    f.ctx.mkInt(targets.get(i).id())));
            for (Value rhs : List.of(f.value(terms), f.value(List.of()),
                    f.value(List.of(new Term(f.ctx.mkBoolConst("rootPresent"), f.ctx.mkInt(0)))))) {
                Value lhs = f.references();
                var direct = f.equality.equal(lhs, rhs);
                assertNotNull(direct);
                BoolExpr original = f.original(lhs, rhs);
                assertEquals(Status.UNSATISFIABLE, f.session.enumeration.check(f.ctx.mkXor(original, direct.equality())));
                assertEquals(Status.UNSATISFIABLE, f.session.enumeration.check(
                        f.ctx.mkXor(original, f.equality.equal(rhs, lhs).equality())));
            }
        }
    }

    @Test public void canonicalAssignmentsPreserveEveryObservableAssignment() {
        try (var f = new Fixture(TARGETS + "A ?\nB ?\nP ?\n  R -> T 0..2\n")) {
            var heads = f.extent("R");
            var parent = f.extent("P").getFirst();
            var gates = List.of(parent, f.extent("A").getFirst(), f.extent("B").getFirst());
            var targets = f.extent("T");
            Value lhs = f.references(), rhs = f.value(List.of(
                    new Term(gates.get(1).alive(), f.ctx.mkInt(targets.get(0).id())),
                    new Term(gates.get(2).alive(), f.ctx.mkInt(targets.get(1).id()))));
            BoolExpr original = f.original(lhs, rhs), guarded = f.ctx.mkImplies(parent.alive(), original);
            var direct = f.equality.equal(lhs, rhs);
            var definitions = f.equality.assignments(guarded, original, direct);
            assertEquals(heads.size(), definitions.size());
            Solver before = f.ctx.mkSolver(), after = f.ctx.mkSolver();
            before.add(f.session.enumeration.getAssertions()); after.add(f.session.enumeration.getAssertions());
            before.add(guarded);
            after.add(f.ctx.mkImplies(parent.alive(), direct.equality()));
            after.add(definitions.toArray(BoolExpr[]::new));
            int satisfiable = 0;
            for (int presence = 0; presence < 8; presence++) for (int live = 0; live <= 2; live++)
                    for (int values = 0; values < 4; values++) {
                List<BoolExpr> assignment = new ArrayList<>();
                for (int i = 0; i < gates.size(); i++) assignment.add((presence & (1 << i)) != 0
                        ? gates.get(i).alive() : f.ctx.mkNot(gates.get(i).alive()));
                for (int i = 0; i < heads.size(); i++) {
                    Slot head = heads.get(i);
                    assignment.add(i < live ? head.alive() : f.ctx.mkNot(head.alive()));
                    if (i < live) assignment.add(f.ctx.mkEq(head.reference(), f.ctx.mkInt(targets.get((values >> i) & 1).id())));
                }
                var assumptions = assignment.toArray(BoolExpr[]::new);
                Status expected = before.check(assumptions);
                assertNotEquals(Status.UNKNOWN, expected);
                assertEquals("presence=" + presence + ", live=" + live + ", values=" + values, expected, after.check(assumptions));
                if (expected == Status.SATISFIABLE) satisfiable++;
            }
            assertTrue(satisfiable > 0);
        }
    }

    @Test public void conditionalOrNegatedEqualitiesDoNotDefineReferences() {
        try (var f = new Fixture(TARGETS + "P ?\n  R -> T 0..2\n")) {
            Value lhs = f.references(), rhs = f.target("T");
            BoolExpr original = f.original(lhs, rhs), other = f.ctx.mkBoolConst("unrelated");
            var direct = f.equality.equal(lhs, rhs);
            for (BoolExpr expression : List.of(f.ctx.mkNot(original), f.ctx.mkOr(original, other),
                    f.ctx.mkImplies(other, original), f.ctx.mkIff(other, original)))
                assertTrue(f.equality.assignments(expression, original, direct).isEmpty());
            assertFalse(f.equality.assignments(f.ctx.mkImplies(f.extent("P").getFirst().alive(),
                    f.ctx.mkAnd(other, original)), original, direct).isEmpty());
        }
    }

    @Test public void incompleteFilteredOrMixedSiblingGroupsKeepGenericEquality() {
        try (var f = new Fixture(TARGETS + "P 2\n  R -> T 0..2\n")) {
            assertNull(f.equality.equal(f.references(), f.target("T")));
            var first = f.extent("R").getFirst();
            assertNull(f.equality.equal(f.value(List.of(new Term(first.alive(), first.reference()))), f.target("T")));
            List<Term> filtered = f.slots.childrenOf(first.parent()).stream().map(s -> new Term(
                    f.ctx.mkAnd(s.alive(), f.ctx.mkBoolConst("filter")), s.reference())).toList();
            assertNull(f.equality.equal(f.value(filtered), f.target("T")));
        }
        for (String declaration : List.of("R ->> T 0..2\n", "R -> T 0..2\n  child ?\n",
                "R -> T 0..2\nselector -> R ?\n", "abstract R -> T 0..2\nS : R ?\nOther : R ?\n"))
            try (var f = new Fixture(TARGETS + declaration)) {
                assertNull(declaration, f.equality.equal(f.references(), f.target("T")));
            }
        try (var f = new Fixture(TARGETS + "R -> T 0..2\n", true)) {
            assertNull(f.equality.equal(f.references(), f.target("T")));
        }
    }

    @Test public void independentEmptyEqualitiesDoNotOverconstrainAbsentReferences() throws Exception {
        String source = "abstract T\nA : T ?\nB : T ?\nR -> T ?\n[ R = A ]\n[ R = B ]\nassert [ no R ]\n";
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        try (var backend = new Z3Backend(input)) {
            assertNotNull(backend.nextInstance());
            assertNull(backend.nextInstance());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, backend.checkAssertions().getFirst().status());
        }
    }

    @Test public void assertionsAndCoresKeepUnorderedTargetsAndFreeAbsentValues() {
        for (String source : List.of(TARGETS + "R -> T 2\n[ R = a ++ c ]\n",
                TARGETS + "R -> T 0..2\n[ no R ]\n[ R.dref = noclafer ]\n")) {
            try (var f = new Fixture(source)) {
                var heads = f.extent("R");
                BoolExpr assignment = source.contains("no R")
                        ? f.ctx.mkAnd(f.ctx.mkEq(heads.get(0).reference(), f.ctx.mkInt(99)),
                                f.ctx.mkEq(heads.get(1).reference(), f.ctx.mkInt(99)))
                        : f.ctx.mkGt((IntExpr) heads.get(0).reference(), (IntExpr) heads.get(1).reference());
                assertEquals(Status.SATISFIABLE, f.session.base().check(assignment));
                assertEquals(Status.UNSATISFIABLE, f.session.enumeration.check(assignment));
            }
        }
    }
}
