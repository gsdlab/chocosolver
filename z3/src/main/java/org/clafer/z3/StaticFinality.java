package org.clafer.z3;

import java.util.List;
import org.clafer.frontend.Core;
import org.clafer.frontend.Ir;
import org.clafer.z3.SlotAllocator.Slot;

/** Discharge generated finality only where the allocator shares state across every frame. */
final class StaticFinality {
    private final SlotAllocator first;

    StaticFinality(SlotAllocator first) { this.first = first; }

    List<Slot> contexts(String attachment) {
        return attachment == null ? List.of(first.root) : first.extent(first.declarations.get(attachment));
    }

    List<Slot> contexts(Ir.Constraint constraint, String attachment) {
        List<Slot> contexts = contexts(attachment);
        String origin = constraint.origin().map(Ir.Origin::construct).orElse("");
        if (!origin.equals("final") && !origin.equals("finalref")) return contexts;
        boolean reference = containsDref(constraint.exp());
        // Abstract declarations can have both static and dynamic concrete occurrences.
        // finaltarget concerns target lifetime and is never discharged by sharing the reference.
        return contexts.stream().filter(self -> !first.staticIds.contains(self.id())
                || reference && self.reference() == null).toList();
    }

    private static boolean containsDref(Ir.Node node) {
        return node instanceof Ir.Dref || Core.children(node).stream().anyMatch(StaticFinality::containsDref);
    }

    int pastDepth(Ir.Node node, GuardedLowering lowering) {
        return pastDepth(node, lowering, null);
    }

    private int pastDepth(Ir.Node node, GuardedLowering lowering, String attachment) {
        if (node instanceof Ir.Constraint c)
            return contexts(c, attachment).isEmpty() ? 0 : TemporalFormula.pastDepth(c, lowering);
        if (node instanceof Ir.Exp || node instanceof Ir.Assertion)
            return TemporalFormula.pastDepth(node, lowering);
        String context = node instanceof Ir.ClaferDecl d ? d.name().text() : attachment;
        return Core.children(node).stream().mapToInt(child -> pastDepth(child, lowering, context)).max().orElse(0);
    }
}
