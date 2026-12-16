package org.clafer.frontend;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import org.clafer.frontend.Symbols.ClaferSymbol;
import org.clafer.frontend.Syntax.*;

/**
 * Inline concrete specializations before resolving their expressions again. Copies
 * keep source positions and names, with collision-free UIDs original__2, original__3,
 * ... (Clafer's ResolverInheritance.renameClafer'). Recursive families and families
 * whose type identity is observable retain inheritance. In particular, copying a
 * declaration must not erase a reference target, an enum, a refinement, or an
 * initializer on an abstract declaration.
 */
final class FlattenInheritance {
    record Result(Model model, Map<Node, String> uids) {}

    private final Symbols.Result symbols;
    private final Set<ClaferSymbol> retained = new HashSet<>();
    private final Set<String> taken = new HashSet<>();
    private final Map<String, Integer> counts = new HashMap<>();
    private final Map<Node, String> uids = new IdentityHashMap<>();

    private FlattenInheritance(Symbols.Result symbols, Names names) {
        this.symbols = symbols;
        symbols.all().forEach(c -> taken.add(c.uid()));
        // References and initial values belong to the abstract instance. Keep its
        // identity rather than silently dropping them when removing a super edge.
        for (ClaferSymbol c : symbols.all()) {
            if (c.isAbstract() && (c.isEnum() || c.reference().isPresent()
                    || c.initializer().isPresent() || c.parent().isPresent()
                    || c.writtenCard().isPresent()
                    || c.declaration() instanceof Clafer d && d.transition().isPresent())) retain(c);
        }
        // Shadowed member names are distinct relations in the unflattened model;
        // placing them in one block would turn legal shadowing into a duplicate.
        for (ClaferSymbol c : symbols.all()) {
            Set<String> members = new HashSet<>();
            for (ClaferSymbol a = c; a != null; a = a.superClafer().orElse(null)) {
                for (ClaferSymbol child : a.children()) {
                    if (!members.add(child.name())) c.superClafer().ifPresent(this::retain);
                }
            }
        }
        // A written super is precisely the edge being expanded. Other mentions of
        // an abstract type (or an externally named inherited member) need its identity.
        for (var use : names.uses().entrySet()) {
            if (symbols.all().stream().anyMatch(c -> c.superExp()
                    .map(e -> contains(e.span(), use.getKey())).orElse(false))) continue;
            ClaferSymbol c = use.getValue();
            if (c.isAbstract()) retain(c);
            for (ClaferSymbol p = c.parent().orElse(null); p != null; p = p.parent().orElse(null)) {
                if (p.isAbstract() && !contains(p.declaration().span(), use.getKey())) retain(p);
            }
        }
        for (ClaferSymbol c : symbols.all()) {
            if (c.isAbstract() && depends(c, c, new HashSet<>())) retain(c);
        }
        // If a nested type must remain, so must the enclosing family. Retaining
        // its ancestors also prevents a partial expansion from duplicating members.
        boolean changed;
        do {
            int before = retained.size();
            for (ClaferSymbol c : List.copyOf(retained)) {
                c.superClafer().ifPresent(this::retain);
                for (ClaferSymbol p = c.parent().orElse(null); p != null; p = p.parent().orElse(null)) retain(p);
            }
            for (ClaferSymbol c : symbols.all()) {
                if (c.isAbstract() && c.superClafer().filter(retained::contains).isPresent()) retain(c);
            }
            changed = retained.size() != before;
        } while (changed);
    }

    static Result expand(Model model, Symbols.Result symbols, Names names) {
        FlattenInheritance f = new FlattenInheritance(symbols, names);
        List<Declaration> declarations = new ArrayList<>();
        for (Declaration d : model.declarations()) {
            if (d instanceof Element e) declarations.add(f.element(e, false));
            else {
                declarations.add(d);
                symbols.of(d).ifPresent(c -> f.uids.put(d, c.uid()));
                if (d instanceof EnumDecl en) for (Ident id : en.literals())
                    symbols.of(id).ifPresent(c -> f.uids.put(id, c.uid()));
            }
        }
        return new Result(new Model(model.span(), declarations), f.uids);
    }

    private void retain(ClaferSymbol c) {
        if (c.isAbstract()) retained.add(c);
        else c.superClafer().ifPresent(this::retain);
    }

    private boolean depends(ClaferSymbol start, ClaferSymbol at, Set<ClaferSymbol> seen) {
        if (!seen.add(at)) return false;
        if (at.superClafer().filter(s -> s == start).isPresent()) return true;
        if (at.superClafer().filter(s -> depends(start, s, seen)).isPresent()) return true;
        return at.children().stream().anyMatch(c -> depends(start, c, seen));
    }

    private static boolean contains(SourceSpan outer, SourceSpan inner) {
        return (outer.line() < inner.line() || outer.line() == inner.line() && outer.column() <= inner.column())
                && (outer.endLine() > inner.endLine()
                || outer.endLine() == inner.endLine() && outer.endColumn() >= inner.endColumn());
    }

    private String copyUid(String original) {
        int n = counts.getOrDefault(original, 1) + 1;
        while (!taken.add(original + "__" + n)) n++;
        counts.put(original, n);
        return original + "__" + n;
    }

    private Element element(Element e, boolean copy) {
        return switch (e) {
            case Clafer c -> declaration(c, copy);
            case ClaferUse c -> declaration(c, copy);
            case Constraint c -> new Constraint(c.span(), c.exps().stream().map(FlattenInheritance::expression).toList());
            case Assertion a -> new Assertion(a.span(), a.exps().stream().map(FlattenInheritance::expression).toList());
            case Goal g -> new Goal(g.span(), g.kind(), g.exps().stream().map(FlattenInheritance::expression).toList());
        };
    }

    private Element declaration(Element source, boolean copy) {
        ClaferSymbol c = symbols.of(source).orElseThrow();
        if (c.isAbstract()) {
            remember(c);
            return source;
        }
        String uid = copy ? copyUid(c.uid()) : c.uid();
        List<Element> inherited = new ArrayList<>();
        ClaferSymbol sup = c.superClafer().orElse(null);
        ClaferSymbol remaining = sup;
        while (remaining != null && !retained.contains(remaining)) {
            for (Element child : block(remaining.declaration())) inherited.add(element(child, true));
            remaining = remaining.superClafer().orElse(null);
        }
        List<Element> elements = new ArrayList<>();
        for (Element child : block(source)) elements.add(element(child, copy));
        elements.addAll(inherited);
        SourceSpan span = source.span();
        // Preserve the already resolved defaults, including keyword group cards.
        Optional<GCard> group = Optional.of(c.groupCard().keyword()
                ? new GroupKeyword(span, keyword(c.groupCard().interval())) : interval(span, c.groupCard().interval()));
        List<TempModifier> modifiers = new ArrayList<>();
        if (source instanceof Clafer d) modifiers.addAll(d.modifiers());
        if (c.isInitial() && modifiers.stream().noneMatch(m -> m.kind() == TempModifierKind.Initial))
            modifiers.add(new TempModifier(span, TempModifierKind.Initial));
        if (c.isFinal() && modifiers.stream().noneMatch(m -> m.kind() == TempModifierKind.Final))
            modifiers.add(new TempModifier(span, TempModifierKind.Final));
        Optional<Super> superExp = remaining == null ? Optional.empty()
                : source instanceof Clafer d ? d.superClafer()
                : Optional.of(new Super(span, id(remaining.nameSpan(), remaining.name())));
        Clafer result = new Clafer(span, false, modifiers, group, new Ident(c.nameSpan(), c.name()), superExp,
                source instanceof Clafer d ? d.reference().map(r -> new Reference(r.span(), r.bag(), expression(r.exp()))) : Optional.empty(),
                Optional.of(interval(span, c.card())),
                source instanceof Clafer d ? d.init().map(i -> new Init(i.span(), i.how(), expression(i.exp()))) : Optional.empty(),
                source instanceof Clafer d ? d.transition().map(t -> new ClaferTransition(t.span(),
                        new TransArrow(t.arrow().span(), t.arrow().sync(), t.arrow().guard().map(FlattenInheritance::expression)),
                        expression(t.exp()))) : Optional.empty(),
                Optional.of(new Elements(span, elements)));
        uids.put(result, uid);
        return result;
    }

    private void remember(ClaferSymbol c) {
        uids.put(c.declaration(), c.uid());
        c.children().forEach(this::remember);
    }

    private static List<Element> block(Node n) {
        return switch (n) {
            case Clafer c -> c.elements().map(Elements::elements).orElse(List.of());
            case ClaferUse c -> c.elements().map(Elements::elements).orElse(List.of());
            default -> List.of();
        };
    }

    private static NCard interval(SourceSpan span, Symbols.Interval i) {
        return new NCard(span, Integer.toString(i.low()), i.high() < 0 ? Optional.empty() : Optional.of(Integer.toString(i.high())));
    }

    private static String keyword(Symbols.Interval i) {
        if (i.low() == 1) return i.high() == 1 ? "xor" : "or";
        return i.high() == 1 ? "mux" : "opt";
    }

    private static ClaferId id(SourceSpan span, String name) {
        return new ClaferId(span, new Name(span, List.of(new Ident(span, name))));
    }

    private static Exp expression(Exp e) {
        // Identity matters to typed JSON: two copies of a constraint have distinct
        // exported expressions even though they retain the same original source span.
        if (e instanceof ClaferId c) return new ClaferId(c.span(), c.name());
        if (e instanceof Literal l) return new Literal(l.span(), l.kind(), l.text());
        return Resolver.mapChildren(e, FlattenInheritance::expression);
    }
}
