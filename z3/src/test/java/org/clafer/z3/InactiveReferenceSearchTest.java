package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class InactiveReferenceSearchTest {
    private static final String MODEL = "enum T = a | b\nR -> T 0..2\n  child ?\n";

    @Test public void canonicalSearchPreservesEveryObservableAssignment() {
        var input = ToIr.toIr(MODEL);
        assertEquals(List.of(), input.messages());
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var lowering = new GuardedLowering();
            var model = lowering.lower(input);
            var slots = new SlotAllocator(session.context, model, input.scopes().orElseThrow(), Z3Options.DEFAULT);
            var expressions = new ExpressionEncoder(session.context, slots, new NumericEncoding(session.context, 0), lowering);
            new StructuralEncoder(session, slots, expressions).encode(model, null, null);
            var refs = slots.extent(slots.declarations.get("R"));
            var targets = slots.extent(slots.declarations.get("T"));
            assertEquals(2, refs.size());
            assertEquals(2, targets.size());
            int satisfiable = 0;
            for (int live = 0; live < 4; live++) for (int values = 0; values < 4; values++)
                    for (int children = 0; children < 4; children++) {
                List<BoolExpr> assignment = new ArrayList<>();
                for (int i = 0; i < refs.size(); i++) {
                    var ref = refs.get(i);
                    boolean active = (live & (1 << i)) != 0;
                    assignment.add(active ? ref.alive() : session.context.mkNot(ref.alive()));
                    // An absent target value is not part of an observable assignment.
                    if (active) assignment.add(session.context.mkEq(ref.reference(),
                            session.context.mkInt(targets.get((values >> i) & 1).id())));
                    var child = slots.childrenOf(ref).getFirst();
                    assignment.add((children & (1 << i)) != 0 ? child.alive() : session.context.mkNot(child.alive()));
                }
                BoolExpr[] assumptions = assignment.toArray(BoolExpr[]::new);
                Status original = session.base().check(assumptions);
                assertNotEquals(Status.UNKNOWN, original);
                assertEquals("live=" + live + ", values=" + values + ", children=" + children,
                        original, session.enumeration.check(assumptions));
                if (original == Status.SATISFIABLE) satisfiable++;
            }
            // Prefix presence: 4 empty assignments, 8 with one live head,
            // and 8 with two live heads and different targets.
            assertEquals(20, satisfiable);
        }
    }

    @Test public void assertionAndCoreDomainsKeepArbitraryInactiveTargets() {
        var input = ToIr.toIr(MODEL);
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var lowering = new GuardedLowering();
            var model = lowering.lower(input);
            var slots = new SlotAllocator(session.context, model, input.scopes().orElseThrow(), Z3Options.DEFAULT);
            var expressions = new ExpressionEncoder(session.context, slots, new NumericEncoding(session.context, 0), lowering);
            new StructuralEncoder(session, slots, expressions).encode(model, null, null);
            var refs = slots.extent(slots.declarations.get("R"));
            List<BoolExpr> absent = new ArrayList<>(), arbitrary = new ArrayList<>();
            for (var ref : refs) {
                absent.add(session.context.mkNot(ref.alive()));
                arbitrary.add(session.context.mkEq(ref.reference(), session.context.mkInt(0)));
            }
            assertEquals(Status.SATISFIABLE, session.enumeration.check(absent.toArray(BoolExpr[]::new)));
            arbitrary.addAll(absent);
            assertEquals(Status.SATISFIABLE, session.base().check(arbitrary.toArray(BoolExpr[]::new)));
        }
    }

    @Test public void temporalFramesKeepTheirInactiveReferenceDomain() {
        var input = ToIr.toIr(MODEL);
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var lowering = new GuardedLowering();
            var model = lowering.lower(input);
            var slots = new SlotAllocator(session.context, model, input.scopes().orElseThrow(),
                    Z3Options.DEFAULT, true, 0, null, Set.of());
            var expressions = new ExpressionEncoder(session.context, slots, new NumericEncoding(session.context, 0), lowering);
            new StructuralEncoder(session, slots, expressions).encode(model, null, null);
            List<BoolExpr> absent = new ArrayList<>();
            for (var ref : slots.extent(slots.declarations.get("R"))) {
                absent.add(session.context.mkNot(ref.alive()));
                absent.add(session.context.mkEq(ref.reference(), session.context.mkInt(0)));
            }
            assertEquals(Status.SATISFIABLE, session.enumeration.check(absent.toArray(BoolExpr[]::new)));
        }
    }
}
