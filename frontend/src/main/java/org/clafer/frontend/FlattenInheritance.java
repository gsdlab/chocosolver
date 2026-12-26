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

    private FlattenInheritance(Model model, Symbols.Result symbols, Names names) {
        this.symbols = symbols;
        symbols.all().forEach(c -> taken.add(c.uid()));
        Map<SourceSpan, Exp> joinLeftByRightSpan = collectJoinLefts(model);
        // References, initializers, transitions, explicit bounds, goals and assertions
        // belong to the abstract family; keep its identity rather than duplicating or dropping them.
        for (ClaferSymbol c : symbols.all()) {
            if (c.isAbstract() && (c.isEnum() || c.reference().isPresent()
                    || c.initializer().isPresent() || c.parent().isPresent()
                    || c.writtenCard().isPresent()
                    || c.declaration() instanceof Clafer d && d.transition().isPresent()
                    || hasGoalOrAssertion(c.declaration()))) retain(c);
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
        // Reference targets resolve globally against abstract trees first, so a
        // reference targeting a member of an abstract family (even from inside it)
        // must keep that family intact instead of pointing copies at a dead abstract.
        List<SourceSpan> refSpans = new ArrayList<>();
        for (ClaferSymbol owner : symbols.all()) {
            owner.reference().ifPresent(r -> {
                refSpans.add(r.span());
                r.clafer().ifPresent(this::retainWithAncestors);
            });
        }
        // A written super is precisely the edge being expanded. Other mentions of
        // an abstract type (or an externally named inherited member) need its identity.
        Map<ClaferSymbol, Set<String>> externalNames = new IdentityHashMap<>();
        for (var use : names.uses().entrySet()) {
            SourceSpan span = use.getKey();
            if (symbols.all().stream().anyMatch(c -> c.superExp()
                    .map(e -> contains(e.span(), span)).orElse(false))) continue;
            ClaferSymbol c = use.getValue();
            if (c.isAbstract()) retain(c);
            boolean inRef = refSpans.stream().anyMatch(rs -> contains(rs, span));
            Exp joinLeft = joinLeftByRightSpan.get(span);
            ClaferSymbol enclosing = innermostEnclosing(span);
            for (ClaferSymbol p = c.parent().orElse(null); p != null; p = p.parent().orElse(null)) {
                // A bare sibling name inside a nested member is resolved globally after
                // copying; multiple specializations can then make that name ambiguous.
                // Keep the family until copied expressions preserve these lexical bindings.
                boolean nestedSibling = joinLeft == null && enclosing != null
                        && inheritsFrom(enclosing, p) && !inheritsFromSelf(enclosing, p)
                        && !isWithinOrInherited(c, enclosing);
                if (p.isAbstract() && (inRef
                        || nestedSibling
                        || (!contains(p.declaration().span(), span)
                            && !isSafeMemberUse(joinLeft, p, enclosing, names)))) {
                    retain(p);
                }
            }
            for (ClaferSymbol a : symbols.all()) {
                if (a.isAbstract() && contains(a.declaration().span(), span) && !isWithinOrInherited(c, a)) {
                    externalNames.computeIfAbsent(a, k -> new HashSet<>()).add(c.name());
                }
            }
        }
        // Propagate external name uses across abstract supers and concrete children
        // of enclosing abstract clafers, then retain any abstract whose external
        // references would be lexically captured inside a concrete specialization.
        boolean propagated;
        do {
            propagated = false;
            for (ClaferSymbol c : symbols.all()) {
                if (c.superClafer().isEmpty()) continue;
                Set<String> fromSuper = externalNames.get(c.superClafer().get());
                if (fromSuper == null || fromSuper.isEmpty()) continue;
                if (c.isAbstract()) {
                    if (externalNames.computeIfAbsent(c, k -> new HashSet<>()).addAll(fromSuper)) propagated = true;
                } else {
                    for (ClaferSymbol p = c.parent().orElse(null); p != null; p = p.parent().orElse(null)) {
                        if (p.isAbstract() && externalNames.computeIfAbsent(p, k -> new HashSet<>()).addAll(fromSuper))
                            propagated = true;
                    }
                }
            }
        } while (propagated);
        for (ClaferSymbol b : symbols.all()) {
            if (b.isAbstract() || b.superClafer().isEmpty()) continue;
            for (ClaferSymbol a = b.superClafer().orElse(null); a != null; a = a.superClafer().orElse(null)) {
                Set<String> ext = externalNames.get(a);
                if (ext != null && !ext.isEmpty()) {
                    Set<String> scopeNames = introducedNames(b, a);
                    if (ext.stream().anyMatch(scopeNames::contains)) retain(a);
                }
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
        FlattenInheritance f = new FlattenInheritance(model, symbols, names);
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

    private void retainWithAncestors(ClaferSymbol c) {
        retain(c);
        for (ClaferSymbol p = c.parent().orElse(null); p != null; p = p.parent().orElse(null)) {
            if (p.isAbstract()) retain(p);
        }
    }

    private ClaferSymbol innermostEnclosing(SourceSpan span) {
        ClaferSymbol best = null;
        for (ClaferSymbol s : symbols.all()) {
            SourceSpan sSpan = s.declaration().span();
            if (contains(sSpan, span) && (best == null || contains(best.declaration().span(), sSpan))) {
                best = s;
            }
        }
        return best;
    }

    private static boolean inheritsFromSelf(ClaferSymbol sym, ClaferSymbol ancestor) {
        for (ClaferSymbol s = sym; s != null; s = s.superClafer().orElse(null)) {
            if (s == ancestor) return true;
        }
        return false;
    }

    private static boolean inheritsFrom(ClaferSymbol at, ClaferSymbol ancestor) {
        for (ClaferSymbol cur = at; cur != null; cur = cur.parent().orElse(null)) {
            if (inheritsFromSelf(cur, ancestor)) return true;
        }
        return false;
    }

    private static boolean isWithinOrInherited(ClaferSymbol symbol, ClaferSymbol clafer) {
        for (ClaferSymbol s = clafer; s != null; s = s.superClafer().orElse(null)) {
            if (isWithin(symbol, s)) return true;
        }
        return false;
    }

    private static Map<SourceSpan, Exp> collectJoinLefts(Model model) {
        Map<SourceSpan, Exp> out = new HashMap<>();
        Resolver.forEachExp(model, e -> {
            if (e instanceof Binary b && b.op() == BinaryOp.Join) {
                out.put(b.right().span(), b.left());
                if (b.right() instanceof ClaferId id && !id.name().path().isEmpty()) {
                    out.put(id.name().path().get(id.name().path().size() - 1).span(), b.left());
                }
            }
        });
        return out;
    }

    private static boolean isSafeMemberUse(Exp joinLeft, ClaferSymbol targetAbstract, ClaferSymbol enclosing,
            Names names) {
        if (joinLeft == null) {
            return inheritsFrom(enclosing, targetAbstract);
        }
        return safeJoinTarget(joinLeft, targetAbstract, enclosing, names);
    }

    private static boolean safeJoinTarget(Exp left, ClaferSymbol targetAbstract, ClaferSymbol enclosing, Names names) {
        if (left instanceof ClaferId id) {
            List<Ident> path = id.name().path();
            if (path.size() == 1) {
                String text = path.get(0).text();
                if (text.equals("this")) return inheritsFromSelf(enclosing, targetAbstract);
                if (text.equals("parent"))
                    return enclosing != null && inheritsFromSelf(enclosing.parent().orElse(null), targetAbstract);
            }
            ClaferSymbol sym = resolvedSymbol(id, names);
            if (sym == null) return false;
            if (!sym.isAbstract() && inheritsFromSelf(sym, targetAbstract)) return true;
            return isWithin(sym, targetAbstract) && inheritsFrom(enclosing, targetAbstract);
        }
        if (left instanceof Binary b && b.op() == BinaryOp.Join && b.right() instanceof ClaferId rightId) {
            if (!isAllClaferNav(b.left(), names)) return false;
            ClaferSymbol sym = resolvedSymbol(rightId, names);
            if (sym == null) return false;
            if (!sym.isAbstract() && inheritsFromSelf(sym, targetAbstract)) return true;
            return isWithin(sym, targetAbstract) && safeJoinTarget(b.left(), targetAbstract, enclosing, names);
        }
        return false;
    }

    private static boolean isAllClaferNav(Exp e, Names names) {
        if (e instanceof ClaferId id) {
            List<Ident> path = id.name().path();
            if (path.size() == 1 && (path.get(0).text().equals("this") || path.get(0).text().equals("parent"))) {
                return true;
            }
            return resolvedSymbol(id, names) != null;
        }
        return e instanceof Binary b && b.op() == BinaryOp.Join
                && isAllClaferNav(b.left(), names) && isAllClaferNav(b.right(), names);
    }

    private static ClaferSymbol resolvedSymbol(ClaferId id, Names names) {
        ClaferSymbol sym = names.uses().get(id.span());
        if (sym == null && !id.name().path().isEmpty()) {
            sym = names.uses().get(id.name().path().get(id.name().path().size() - 1).span());
        }
        return sym;
    }

    private static boolean hasGoalOrAssertion(Node n) {
        for (Element e : block(n)) {
            if (e instanceof Goal || e instanceof Assertion || hasGoalOrAssertion(e)) return true;
        }
        return false;
    }

    private static boolean isWithin(ClaferSymbol symbol, ClaferSymbol ancestor) {
        for (ClaferSymbol p = symbol; p != null; p = p.parent().orElse(null)) {
            if (p == ancestor) return true;
        }
        return false;
    }

    private Set<String> introducedNames(ClaferSymbol b, ClaferSymbol ancestor) {
        Set<String> out = new HashSet<>();
        out.add(b.name());
        for (ClaferSymbol s = b; s != null && s != ancestor; s = s.superClafer().orElse(null)) {
            for (ClaferSymbol child : s.children()) out.add(child.name());
        }
        addTargetChildren(b, out, new HashSet<>());
        for (ClaferSymbol p = b.parent().orElse(null); p != null; p = p.parent().orElse(null)) {
            out.add(p.name());
            for (ClaferSymbol ps = p; ps != null; ps = ps.superClafer().orElse(null)) {
                for (ClaferSymbol child : ps.children()) out.add(child.name());
            }
            addTargetChildren(p, out, new HashSet<>());
        }
        return out;
    }

    private void addTargetChildren(ClaferSymbol c, Set<String> out, Set<ClaferSymbol> seen) {
        for (ClaferSymbol s = c; s != null && seen.add(s); s = s.superClafer().orElse(null)) {
            Optional<ClaferSymbol> target = s.reference().flatMap(Symbols.Reference::clafer);
            if (target.isPresent()) {
                ClaferSymbol t = target.get();
                for (ClaferSymbol ts = t; ts != null; ts = ts.superClafer().orElse(null)) {
                    for (ClaferSymbol child : ts.children()) out.add(child.name());
                }
                addTargetChildren(t, out, seen);
            }
        }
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
            case ForLoop fl -> throw new IllegalStateException("Unexpanded for loop");
            case StaticIf si -> throw new IllegalStateException("Unexpanded static if");
        };
    }

    private Element declaration(Element source, boolean copy) {
        ClaferSymbol c = symbols.of(source).orElseThrow();
        if (c.isAbstract()) {
            if (!retained.contains(c) || !hasFlattenableDescendant(c) || !(source instanceof Clafer d)) {
                remember(c);
                return source;
            }
            List<Element> rewritten = new ArrayList<>();
            for (Element child : block(d)) rewritten.add(element(child, false));
            Clafer result = new Clafer(d.span(), d.isAbstract(), d.modifiers(), d.groupCard(), d.name(),
                    d.superClafer(), d.reference(), d.card(), d.init(), d.transition(),
                    Optional.of(new Elements(d.elements().map(Elements::span).orElse(d.span()), rewritten)));
            uids.put(result, c.uid());
            return result;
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
                : Optional.of(new Super(((ClaferUse) source).name().span(),
                        new ClaferId(((ClaferUse) source).name().span(), ((ClaferUse) source).name())));
        Optional<Reference> reference = source instanceof Clafer d && d.reference().isPresent()
                ? d.reference().map(r -> new Reference(r.span(), r.bag(), expression(r.exp())))
                : c.reference().map(r -> new Reference(r.span(), !r.isSet(), expression(r.target())));
        Clafer result = new Clafer(span, false, modifiers, group, new Ident(c.nameSpan(), c.name()), superExp,
                reference,
                Optional.of(interval(span, c.card())),
                source instanceof Clafer d ? d.init().map(i -> new Init(i.span(), i.how(), expression(i.exp()))) : Optional.empty(),
                source instanceof Clafer d ? d.transition().map(t -> new ClaferTransition(t.span(),
                        new TransArrow(t.arrow().span(), t.arrow().sync(), t.arrow().guard().map(FlattenInheritance::expression)),
                        expression(t.exp()))) : Optional.empty(),
                Optional.of(new Elements(span, elements)));
        uids.put(result, uid);
        return result;
    }

    private boolean hasFlattenableDescendant(ClaferSymbol c) {
        for (ClaferSymbol child : c.children()) {
            if (!child.isAbstract() && child.superClafer().filter(s -> !retained.contains(s)).isPresent()) {
                return true;
            }
            if (hasFlattenableDescendant(child)) return true;
        }
        return false;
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

    private static Exp expression(Exp e) {
        // Identity matters to typed JSON: two copies of a constraint have distinct
        // exported expressions even though they retain the same original source span.
        if (e instanceof ClaferId c) return new ClaferId(c.span(), c.name());
        if (e instanceof Literal l) return new Literal(l.span(), l.kind(), l.text());
        return Resolver.mapChildren(e, FlattenInheritance::expression);
    }
}
