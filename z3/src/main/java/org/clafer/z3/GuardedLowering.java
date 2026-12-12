package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.*;
import static org.clafer.frontend.Ir.*;

/** Carries declaration-guard identity through the existing frontend lowering. */
final class GuardedLowering {
    final Map<String, Exp> values = new HashMap<>();
    final Set<Exp> guards = Collections.newSetFromMap(new IdentityHashMap<>());
    private final Set<String> taken = new HashSet<>();

    Model lower(ToIr.Result input) {
        collectNames(input.model());
        Model m = input.model();
        Model marked = new Model(m.span(), m.options(), mark(m.elements()), m.objectives(), m.assertions());
        Model core = ToCore.toCore(marked, span -> {
            var p = input.files().position(span.line());
            return new Position(p.path(), p.line(), span.column());
        }, Set.of());
        collectGuards(core);
        return core;
    }

    private void collectNames(Node node) {
        if (node instanceof Name n) taken.add(n.text());
        if (node instanceof NameExp n) taken.add(n.name());
        for (Node child : Core.children(node)) collectNames(child);
    }

    private List<Element> mark(List<Element> elements) {
        List<Element> result = new ArrayList<>();
        for (Element e : elements) {
            if (e instanceof ClaferDecl d) {
                Optional<Initializer> initializer = d.initializer().map(i -> {
                    String name = "$z3_initializer_" + values.size();
                    while (!taken.add(name)) name += "_";
                    values.put(name, i.value());
                    return new Initializer(i.span(), i.kind(), new NameExp(i.value().span(), name));
                });
                result.add(new ClaferDecl(d.span(), d.isAbstract(), d.modifiers(), d.groupCard(), d.name(),
                        d.superName(), d.ref(), d.card(), d.abstractMultiplicity(), initializer, mark(d.elements()), d.origin()));
            } else result.add(e);
        }
        return result;
    }

    private boolean collectGuards(Node node) {
        boolean marked = node instanceof NameExp n && values.containsKey(n.name());
        for (Node child : Core.children(node)) marked |= collectGuards(child);
        // The RHS was opaque during lowering: any implication containing its marker
        // was introduced by ToCore, never written inside the user's initializer.
        if (marked && node instanceof Binary b && b.op() == BinaryOp.IMPLIES) guards.add(b);
        return marked;
    }
}
