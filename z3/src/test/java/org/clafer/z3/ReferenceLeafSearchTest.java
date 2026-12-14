package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class ReferenceLeafSearchTest {
    @Test public void assertionAndCoreDomainsKeepUnorderedReferenceAssignments() {
        var input = ToIr.toIr("enum T = a | b\nR -> T 2\n");
        assertEquals(List.of(), input.messages());
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var lowering = new GuardedLowering();
            var model = lowering.lower(input);
            var slots = new SlotAllocator(session.context, model, input.scopes().orElseThrow(), Z3Options.DEFAULT);
            var expressions = new ExpressionEncoder(session.context, slots, new NumericEncoding(session.context, 0), lowering);
            new StructuralEncoder(session, slots, expressions).encode(model, null, null);
            SymmetryBreaking.encode(session, slots, model);
            var references = slots.extent(slots.declarations.get("R"));
            var reversed = session.context.mkGt((IntExpr) references.get(0).reference(),
                    (IntExpr) references.get(1).reference());
            assertEquals(Status.SATISFIABLE, session.base().check(reversed));
            assertEquals(Status.UNSATISFIABLE, session.enumeration.check(reversed));
            assertEquals(Status.SATISFIABLE, session.enumeration.check());
        }
    }

    @Test public void absentReferencesDoNotParticipateInSetUniqueness() {
        var input = ToIr.toIr("enum T = a | b | c\nR -> T 0..3\n");
        assertEquals(List.of(), input.messages());
        try (var session = new SolverSession(Z3Options.DEFAULT)) {
            var lowering = new GuardedLowering();
            var model = lowering.lower(input);
            var slots = new SlotAllocator(session.context, model, input.scopes().orElseThrow(), Z3Options.DEFAULT);
            var expressions = new ExpressionEncoder(session.context, slots, new NumericEncoding(session.context, 0), lowering);
            new StructuralEncoder(session, slots, expressions).encode(model, null, null);
            var refs = slots.extent(slots.declarations.get("R"));
            var targets = slots.extent(slots.declarations.get("T"));
            Context ctx = session.context;
            Solver solver = session.base();
            BoolExpr firstTarget = ctx.mkEq(refs.get(0).reference(), ctx.mkInt(targets.get(0).id()));
            BoolExpr repeatedTarget = ctx.mkEq(refs.get(1).reference(), ctx.mkInt(targets.get(0).id()));
            assertEquals(Status.UNSATISFIABLE, solver.check(refs.get(0).alive(), refs.get(1).alive(), firstTarget, repeatedTarget));
            assertEquals(Status.SATISFIABLE, solver.check(refs.get(0).alive(), ctx.mkNot(refs.get(1).alive()), firstTarget, repeatedTarget));
            List<BoolExpr> absent = new ArrayList<>();
            for (var ref : refs) {
                absent.add(ctx.mkNot(ref.alive()));
                absent.add(ctx.mkEq(ref.reference(), ctx.mkInt(-1)));
            }
            assertEquals(Status.SATISFIABLE, solver.check(absent.toArray(BoolExpr[]::new)));
        }
    }

    @Test public void childrenDoNotWeakenReferenceUniqueness() throws Exception {
        var input = ToIr.toIr("enum T = a | b\nR -> T 2\n  child ?\n");
        assertEquals(List.of(), input.messages());
        try (var backend = new Z3Backend(input)) {
            int count = 0;
            org.clafer.ig.Solution.Instance instance;
            while ((instance = backend.nextInstance()) != null) {
                assertTrue(++count <= 4);
                var targets = new HashSet<org.clafer.ig.ClaferModel.Value>();
                for (var clafer : instance.model().traverse())
                    if (clafer.uid().equals("R")) assertTrue(targets.add(clafer.value()));
                assertEquals(2, targets.size());
            }
            assertEquals(4, count);
        }
    }

    @Test public void onlyUnobservableStaticLeafIdentitiesCanBeReordered() {
        for (String tail : List.of("", "  child ?\n", "selector -> R\n")) {
            var input = ToIr.toIr("enum T = a | b\nR -> T 2\n" + tail);
            assertEquals(List.of(), input.messages());
            try (var ctx = new Context()) {
                var model = new GuardedLowering().lower(input);
                var slots = new SlotAllocator(ctx, model, input.scopes().orElseThrow(), Z3Options.DEFAULT);
                assertEquals(tail.isEmpty(), slots.interchangeableReferenceLeaves(slots.declarations.get("R")));
                var temporal = new SlotAllocator(ctx, model, input.scopes().orElseThrow(), Z3Options.DEFAULT,
                        true, 0, null, Set.of());
                assertFalse(temporal.interchangeableReferenceLeaves(temporal.declarations.get("R")));
            }
        }
        String pinned = "0..* Target 2..2 {}\n0..* R -> Target 2..2 {}\n[({[1]} :: R) in R]\n";
        var model = ExplicitParser.parse(pinned).model();
        try (var ctx = new Context()) {
            var slots = new SlotAllocator(ctx, model, new Scopes(Map.of("Target", 2L, "R", 2L), -8, 7, 16, 0), Z3Options.DEFAULT);
            assertFalse(slots.interchangeableReferenceLeaves(slots.declarations.get("R")));
        }
    }
}
