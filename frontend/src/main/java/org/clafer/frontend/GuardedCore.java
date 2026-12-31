package org.clafer.frontend;

import java.util.*;
import static org.clafer.frontend.Ir.*;

/**
 * Carries declaration-guard identity through the existing frontend lowering, and lowers the
 * aggregates of values bound by {@code let} ({@link ValueAggregates}).
 */
public class GuardedCore {
    public final Set<String> markers = new HashSet<>();
    public final Set<Exp> guards = Collections.newSetFromMap(new IdentityHashMap<>());
    private final Set<String> taken = new HashSet<>();

    private enum Mode {
        CORE, TEMPORAL, ALLOY
    }

    public Model lower(ToIr.Result input) {
        return lower(input, false);
    }

    public Model lower(ToIr.Result input, boolean temporal) {
        return lower(input.model(), temporal ? Mode.TEMPORAL : Mode.CORE, span -> {
            var p = input.files().position(span.line());
            return new Position(p.path(), p.line(), span.column());
        });
    }

    public Model lower(Model model) {
        return lower(model, Mode.CORE, span -> new Position("model.cfr", span.line(), span.column()));
    }

    public Model lowerForAlloy(Model model) {
        return lower(model, Mode.ALLOY, span -> new Position("model.cfr", span.line(), span.column()));
    }

    private Model lower(Model m, Mode mode, java.util.function.Function<SourceSpan, Position> position) {
        collectNames(m);
        Model marked = new Model(m.span(), m.options(), mark(m.elements()), m.objectives(), m.assertions());
        if (lowersValueAggregates() && ValueAggregates.isIn(marked) && !containsBitVec(marked)) {
            ValueAggregates aggregates = new ValueAggregates(taken);
            marked = new Model(marked.span(), marked.options(), aggregates.elements(marked.elements()),
                    marked.objectives().stream().map(o -> new Objective(o.span(), o.maximize(),
                            aggregates.expression(o.exp()))).toList(),
                    marked.assertions().stream().map(a -> new Assertion(a.span(),
                            aggregates.expression(a.exp()), a.origin())).toList());
        }
        Model core = switch (mode) {
            case TEMPORAL -> ToCore.temporalCore(marked, position, Set.of());
            case ALLOY -> ToCore.alloyCore(marked, position, Set.of());
            case CORE -> ToCore.toCore(marked, position, Set.of());
        };
        if (!markers.isEmpty()) collectGuards(core);
        return core;
    }

    /** Whether the backend needs the aggregates of values lowered to those of references. */
    protected boolean lowersValueAggregates() {
        return true;
    }

    private static boolean containsBitVec(Node node) {
        if (node instanceof RefDecl r && BitVec.isTypeName(r.target().text())) return true;
        if (node instanceof BitVecLit) return true;
        if (node instanceof Call c && BitVec.isIrCall(c.function())) return true;
        for (Node child : Core.children(node)) if (containsBitVec(child)) return true;
        return false;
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
                    String name = "$defined_initializer_" + markers.size();
                    while (!taken.add(name)) name += "_";
                    markers.add(name);
                    return new Initializer(i.span(), i.kind(), new Call(i.value().span(), name, List.of(i.value())));
                });
                result.add(new ClaferDecl(d.span(), d.isAbstract(), d.modifiers(), d.groupCard(), d.name(),
                        d.superName(), d.ref(), d.card(), d.abstractMultiplicity(), initializer, mark(d.elements()), d.origin()));
            } else result.add(e);
        }
        return result;
    }

    private boolean collectGuards(Node node) {
        // This transparent wrapper lets ToCore inspect temporal operators and rewrite
        // the parent context, while shielding source implications from guard tagging.
        if (node instanceof Call c && markers.contains(c.function())) return true;
        boolean marked = false;
        for (Node child : Core.children(node)) marked |= collectGuards(child);
        // Outside the wrapper, these implications were introduced by ToCore.
        if (marked && node instanceof Binary b && b.op() == BinaryOp.IMPLIES) guards.add(b);
        return marked;
    }
}
