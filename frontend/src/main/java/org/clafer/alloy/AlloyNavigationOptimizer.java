package org.clafer.alloy;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Ir.Binary;
import org.clafer.frontend.Ir.BinaryOp;
import org.clafer.frontend.Ir.Call;
import org.clafer.frontend.Ir.Cast;
import org.clafer.frontend.Ir.ClaferDecl;
import org.clafer.frontend.Ir.Connected;
import org.clafer.frontend.Ir.Constraint;
import org.clafer.frontend.Ir.Decl;
import org.clafer.frontend.Ir.Dref;
import org.clafer.frontend.Ir.Element;
import org.clafer.frontend.Ir.Exp;
import org.clafer.frontend.Ir.FilteredAggregate;
import org.clafer.frontend.Ir.IfThenElse;
import org.clafer.frontend.Ir.Join;
import org.clafer.frontend.Ir.NameExp;
import org.clafer.frontend.Ir.ParentOf;
import org.clafer.frontend.Ir.Quantified;
import org.clafer.frontend.Ir.QuantifiedSet;
import org.clafer.frontend.Ir.RootBlock;
import org.clafer.frontend.Ir.Temporal;
import org.clafer.frontend.Ir.Unary;
import org.clafer.frontend.Ir.UnaryOp;
import org.clafer.frontend.SourceSpan;

/**
 * Collapses redundant containment navigation hops on the Alloy solving path
 * ({@link AlloyGenerator#translate}) after core lowering, without altering
 * explicit IR or {@code claferc -m alloy} output.
 *
 * <ul>
 *   <li><b>Global declaring-parent hops</b> ({@code P.c -> c}): whenever
 *       {@code P} is {@code c}'s exact declaring parent (not a subtype of
 *       {@code P}) and every concrete instance of {@code c} is contained in
 *       {@code P} (or a subtype of {@code P}), Alloy's non-removable structural
 *       invariant {@code @r_c.univ in alive_P} guarantees
 *       {@code alive_P.@r_c = alive_c} in every state, for any cardinality and
 *       even under temporal operators.</li>
 *   <li><b>Singleton-context {@code this} chains</b> ({@code this.b.d.e -> e}):
 *       when {@code this}'s context clafer has global per-state upper bound
 *       {@code <= 1} and (in a temporal model, under a temporal operator) is
 *       static ({@code final} all the way to root), the inner {@code this.b} of
 *       a multi-hop child chain collapses to {@code b}, letting outer child
 *       joins collapse to the target clafer. Single-hop {@code this.b} is kept
 *       intact to avoid inflating SAT clauses on direct field accesses; in
 *       static models, 2-hop {@code this.b.c} through a singleton child
 *       {@code b} ({@code glHigh(b) <= 1}) is also kept intact because
 *       {@code alive_c = b.@r_c} retains a 1-atom join while detaching
 *       {@code c} from {@code self_.@r_b} (#353).</li>
 *   <li><b>Singleton-ancestor {@code this.parent...} chains</b>: when walking
 *       {@code k >= 1} concrete parents from {@code this} reaches a non-root
 *       ancestor {@code A} with global per-state upper bound {@code <= 1},
 *       {@code this.parent^k} collapses to {@code A} (in temporal models, every
 *       temporal operator in a concrete nested clafer is guarded by
 *       {@code parentExists}, ensuring the live parent chain up to {@code A}
 *       matches {@code alive_A}).</li>
 * </ul>
 *
 * <p>Binary relation positions ({@code ~}, {@code ^}, {@code *}, {@code <:},
 * {@code :>}, {@code connected}, non-child join RHS), reference-target
 * constraints, and finality constraints are never rewritten.
 */
final class AlloyNavigationOptimizer {

    record Result(List<Element> elements, List<AlloyInput.NestedAssertion> assertions) {
    }

    private final Map<String, ClaferDecl> decls = new HashMap<>();
    private final Map<String, String> parents = new HashMap<>();
    private final Map<String, List<String>> subs = new HashMap<>();
    private final Map<String, Integer> glHighMemo = new HashMap<>();
    private final Set<String> statics;
    private final boolean staticModel;
    private final boolean allowSingletonContext;
    private final Set<String> markers;
    private final Set<Exp> guards;

    private AlloyNavigationOptimizer(List<Element> elements, Set<String> statics, boolean staticModel,
            boolean allowSingletonContext, Set<String> markers, Set<Exp> guards) {
        this.statics = statics;
        this.staticModel = staticModel;
        this.allowSingletonContext = allowSingletonContext;
        this.markers = markers;
        this.guards = guards;
        collect(elements, null);
    }

    static Result optimize(List<Element> elements, List<AlloyInput.NestedAssertion> assertions,
            Set<String> statics, boolean staticModel, boolean allowSingletonContext,
            Set<String> markers, Set<Exp> guards) {
        AlloyNavigationOptimizer opt = new AlloyNavigationOptimizer(
                elements, statics, staticModel, allowSingletonContext, markers, guards);
        List<Element> optElements = opt.rewriteElements(elements, null, null);
        List<AlloyInput.NestedAssertion> optAssertions = new ArrayList<>(assertions.size());
        for (AlloyInput.NestedAssertion a : assertions) {
            Exp rewritten = opt.rewrite(a.exp(), a.clafer(), false, false, Set.of());
            optAssertions.add(rewritten == a.exp() ? a : new AlloyInput.NestedAssertion(a.span(), a.clafer(), rewritten));
        }
        return new Result(optElements, optAssertions);
    }

    private void collect(List<Element> elements, String parentUid) {
        for (Element e : elements) {
            if (e instanceof ClaferDecl c) {
                String uid = c.name().text();
                decls.put(uid, c);
                parents.put(uid, parentUid);
                c.superName().ifPresent(s -> subs.computeIfAbsent(s.text(), k -> new ArrayList<>()).add(uid));
                collect(c.elements(), uid);
            }
        }
    }

    /** Global per-state upper cardinality of {@code uid}, capped at 2 (meaning {@code > 1}). */
    private int glHigh(String uid) {
        Integer cached = glHighMemo.get(uid);
        return cached != null ? cached : glHigh(uid, new HashSet<>());
    }

    private int glHigh(String uid, Set<String> visiting) {
        Integer cached = glHighMemo.get(uid);
        if (cached != null) {
            return cached;
        }
        ClaferDecl c = decls.get(uid);
        if (c == null || !visiting.add(uid)) {
            return 2;
        }
        int high;
        if (c.isAbstract()) {
            long sum = 0;
            for (String sub : subs.getOrDefault(uid, List.of())) {
                sum += glHigh(sub, visiting);
                if (sum >= 2) {
                    sum = 2;
                    break;
                }
            }
            high = (int) sum;
        } else if (c.card().isUnbounded()) {
            high = 2;
        } else if (c.card().high() <= 0) {
            high = 0;
        } else {
            String p = parents.get(uid);
            if (p == null) {
                high = Math.min(2, c.card().high());
            } else {
                int pHigh = glHigh(p, visiting);
                high = pHigh == 0 ? 0 : (int) Math.min(2L, (long) pHigh * c.card().high());
            }
        }
        visiting.remove(uid);
        glHighMemo.put(uid, high);
        return high;
    }

    private boolean isSubtypeOf(String uid, String ancestor) {
        String cur = uid;
        Set<String> seen = new HashSet<>();
        while (cur != null && seen.add(cur)) {
            if (cur.equals(ancestor)) {
                return true;
            }
            ClaferDecl d = decls.get(cur);
            cur = d == null ? null : d.superName().map(Ir.Name::text).orElse(null);
        }
        return false;
    }

    private boolean isSafeChild(String childUid, String declaringParent) {
        if (declaringParent == null || declaringParent.equals(AlloyLtl.rootIdent)) {
            return false;
        }
        ClaferDecl c = decls.get(childUid);
        if (c == null || !declaringParent.equals(parents.get(childUid))) {
            return false;
        }
        if (!c.isAbstract()) {
            return true;
        }
        return allConcreteDescendantsUnder(childUid, declaringParent, new HashSet<>());
    }

    private boolean allConcreteDescendantsUnder(String uid, String declaringParent, Set<String> seen) {
        if (!seen.add(uid)) {
            return false;
        }
        for (String sub : subs.getOrDefault(uid, List.of())) {
            ClaferDecl d = decls.get(sub);
            if (d == null) {
                return false;
            }
            if (!d.isAbstract()) {
                String dp = parents.get(sub);
                if (dp == null || !isSubtypeOf(dp, declaringParent)) {
                    return false;
                }
            } else if (!allConcreteDescendantsUnder(sub, declaringParent, seen)) {
                return false;
            }
        }
        return true;
    }

    private static boolean isFinalityOrigin(Optional<Ir.Origin> origin) {
        if (origin.isEmpty()) {
            return false;
        }
        String kind = origin.get().construct();
        return kind.equals("final") || kind.equals("finalref") || kind.equals("finaltarget");
    }

    private List<Element> rewriteElements(List<Element> elements, String ctxUid, SourceSpan refSpan) {
        List<Element> out = null;
        boolean skippingRefTargets = refSpan != null;
        for (int i = 0; i < elements.size(); i++) {
            Element e = elements.get(i);
            if (skippingRefTargets) {
                if (e instanceof Constraint k && k.origin().isEmpty() && k.span().equals(refSpan)) {
                    if (out != null) {
                        out.add(e);
                    }
                    continue;
                }
                skippingRefTargets = false;
            }
            Element rewritten = rewriteElement(e, ctxUid);
            if (rewritten != e && out == null) {
                out = new ArrayList<>(elements.size());
                for (int j = 0; j < i; j++) {
                    out.add(elements.get(j));
                }
            }
            if (out != null) {
                out.add(rewritten);
            }
        }
        return out == null ? elements : out;
    }

    private Element rewriteElement(Element e, String ctxUid) {
        return switch (e) {
            case ClaferDecl c -> {
                SourceSpan childRefSpan = c.ref().map(Ir.RefDecl::span).orElse(null);
                List<Element> childEls = rewriteElements(c.elements(), c.name().text(), childRefSpan);
                yield childEls == c.elements() ? c
                        : new ClaferDecl(c.span(), c.isAbstract(), c.modifiers(), c.groupCard(), c.name(),
                                c.superName(), c.ref(), c.card(), c.abstractMultiplicity(), c.initializer(),
                                childEls, c.origin());
            }
            case Constraint k -> {
                if (isFinalityOrigin(k.origin())) {
                    yield k;
                }
                Exp rewritten = rewrite(k.exp(), ctxUid, false, false, Set.of());
                yield rewritten == k.exp() ? k : new Constraint(k.span(), rewritten, k.origin());
            }
            case RootBlock b -> {
                List<Constraint> out = null;
                List<Constraint> cs = b.constraints();
                for (int i = 0; i < cs.size(); i++) {
                    Constraint k = cs.get(i);
                    Constraint rk = (Constraint) rewriteElement(k, null);
                    if (rk != k && out == null) {
                        out = new ArrayList<>(cs.size());
                        for (int j = 0; j < i; j++) {
                            out.add(cs.get(j));
                        }
                    }
                    if (out != null) {
                        out.add(rk);
                    }
                }
                yield out == null ? b : new RootBlock(b.span(), out);
            }
            default -> e;
        };
    }

    private String resolveSingletonParentChain(ParentOf p, String ctxUid) {
        if (ctxUid == null) {
            return null;
        }
        int steps = 0;
        Exp cur = p;
        while (cur instanceof ParentOf parentOf) {
            steps++;
            cur = parentOf.left();
        }
        if (!(cur instanceof Ir.This)) {
            return null;
        }
        String u = ctxUid;
        for (int i = 0; i < steps; i++) {
            ClaferDecl d = decls.get(u);
            if (d == null || d.isAbstract()) {
                return null;
            }
            u = parents.get(u);
            if (u == null) {
                return null;
            }
        }
        return glHigh(u) <= 1 ? u : null;
    }

    private Exp rewrite(Exp e, String ctxUid, boolean underTemporal, boolean relation, Set<String> locals) {
        return rewrite(e, ctxUid, underTemporal, relation, 0, null, locals);
    }

    private Exp rewrite(Exp e, String ctxUid, boolean underTemporal, boolean relation,
            int outerChildHops, String expectedChildUid, Set<String> locals) {
        return switch (e) {
            case Join j -> {
                if (relation) {
                    Exp l = rewrite(j.left(), ctxUid, underTemporal, true, locals);
                    Exp r = rewrite(j.right(), ctxUid, underTemporal, true, locals);
                    yield l == j.left() && r == j.right() ? j : new Join(j.span(), l, r);
                }
                boolean isChildName = j.right() instanceof NameExp rn && decls.containsKey(rn.name());
                String childUid = isChildName ? ((NameExp) j.right()).name() : null;
                boolean canCollapseChild = isChildName && !locals.contains(childUid);
                int matchedOuter = canCollapseChild && childUid.equals(expectedChildUid) ? outerChildHops : 0;
                int leftHops = 0;
                String leftExpected = null;
                if (canCollapseChild) {
                    String declParent = parents.get(childUid);
                    if (isSafeChild(childUid, declParent)) {
                        leftHops = matchedOuter + 1;
                        leftExpected = declParent;
                    }
                }
                Exp l = rewrite(j.left(), ctxUid, underTemporal, false, leftHops, leftExpected, locals);
                Exp r = isChildName ? j.right()
                        : rewrite(j.right(), ctxUid, underTemporal, true, locals);
                if (canCollapseChild) {
                    if (l instanceof NameExp ln && !locals.contains(ln.name())
                            && isSafeChild(childUid, ln.name())) {
                        yield new NameExp(j.span(), childUid);
                    }
                    if (allowSingletonContext && l instanceof Ir.This && matchedOuter >= 1
                            && isSafeChild(childUid, ctxUid) && glHigh(ctxUid) <= 1
                            && (staticModel || !underTemporal || statics.contains(ctxUid))) {
                        int minOuterHops = (staticModel && glHigh(childUid) <= 1) ? 2 : 1;
                        if (matchedOuter >= minOuterHops) {
                            yield new NameExp(j.span(), childUid);
                        }
                    }
                }
                yield l == j.left() && r == j.right() ? j : new Join(j.span(), l, r);
            }
            case ParentOf p -> {
                if (!relation && allowSingletonContext) {
                    String ancestor = resolveSingletonParentChain(p, ctxUid);
                    // A local bound to the ancestor's UID would capture the synthesized name.
                    if (ancestor != null && !locals.contains(ancestor)) {
                        yield new NameExp(p.span(), ancestor);
                    }
                }
                Exp l = rewrite(p.left(), ctxUid, underTemporal, false, locals);
                yield l == p.left() ? p : new ParentOf(p.span(), l);
            }
            case Dref d -> {
                Exp l = rewrite(d.left(), ctxUid, underTemporal, false, locals);
                yield l == d.left() ? d : new Dref(d.span(), l);
            }
            case Unary u -> {
                boolean argRel = u.op() == UnaryOp.INVERSE
                        || u.op() == UnaryOp.CLOSURE
                        || u.op() == UnaryOp.REFLEXIVE_CLOSURE;
                Exp a = rewrite(u.arg(), ctxUid, underTemporal, argRel, locals);
                yield a == u.arg() ? u : new Unary(u.span(), u.op(), a);
            }
            case Binary b -> {
                List<Exp> ops = b.operands();
                List<Exp> out = null;
                for (int i = 0; i < ops.size(); i++) {
                    boolean opRel = relation;
                    if (b.op() == BinaryOp.DOMAIN && ops.size() == 2) {
                        opRel = i == 1 && relation;
                    } else if (b.op() == BinaryOp.RANGE && ops.size() == 2) {
                        opRel = i == 0 && relation;
                    }
                    Exp orig = ops.get(i);
                    Exp r = rewrite(orig, ctxUid, underTemporal, opRel, locals);
                    if (r != orig && out == null) {
                        out = new ArrayList<>(ops.size());
                        for (int j = 0; j < i; j++) {
                            out.add(ops.get(j));
                        }
                    }
                    if (out != null) {
                        out.add(r);
                    }
                }
                if (out == null) {
                    yield b;
                }
                Binary rebuilt = new Binary(b.span(), b.op(), out);
                if (guards.contains(b)) {
                    guards.add(rebuilt);
                }
                yield rebuilt;
            }
            case IfThenElse ite -> {
                Exp c = rewrite(ite.condition(), ctxUid, underTemporal, false, locals);
                Exp t = rewrite(ite.then(), ctxUid, underTemporal, relation, locals);
                Exp o = rewrite(ite.otherwise(), ctxUid, underTemporal, relation, locals);
                yield c == ite.condition() && t == ite.then() && o == ite.otherwise() ? ite
                        : new IfThenElse(ite.span(), c, t, o);
            }
            case FilteredAggregate a -> {
                Exp dom = rewrite(a.domain(), ctxUid, underTemporal, false, locals);
                Set<String> inner = new HashSet<>(locals);
                inner.add(a.local().text());
                Exp flt = rewrite(a.filter(), ctxUid, underTemporal, false, inner);
                Exp body = rewrite(a.body(), ctxUid, underTemporal, false, inner);
                yield dom == a.domain() && flt == a.filter() && body == a.body() ? a
                        : new FilteredAggregate(a.span(), a.product(), a.local(), dom, flt, body);
            }
            case Quantified q -> {
                Set<String> inner = new HashSet<>(locals);
                List<Decl> declsIn = q.decls();
                List<Decl> declsOut = null;
                for (int i = 0; i < declsIn.size(); i++) {
                    Decl d = declsIn.get(i);
                    Exp set = rewrite(d.set(), ctxUid, underTemporal, false, inner);
                    Decl rd = set == d.set() ? d : new Decl(d.span(), d.disjoint(), d.locals(), set);
                    if (rd != d && declsOut == null) {
                        declsOut = new ArrayList<>(declsIn.size());
                        for (int j = 0; j < i; j++) {
                            declsOut.add(declsIn.get(j));
                        }
                    }
                    if (declsOut != null) {
                        declsOut.add(rd);
                    }
                    for (Ir.Name local : d.locals()) {
                        inner.add(local.text());
                    }
                }
                Exp body = rewrite(q.body(), ctxUid, underTemporal, false, inner);
                yield declsOut == null && body == q.body() ? q
                        : new Quantified(q.span(), q.quantifier(), declsOut == null ? declsIn : declsOut, body);
            }
            case QuantifiedSet qs -> {
                Exp s = rewrite(qs.set(), ctxUid, underTemporal, false, locals);
                yield s == qs.set() ? qs : new QuantifiedSet(qs.span(), qs.quantifier(), s);
            }
            case Call c -> {
                if (c.isLet()) {
                    Exp val = rewrite(c.args().get(1), ctxUid, underTemporal, false, locals);
                    Set<String> inner = new HashSet<>(locals);
                    inner.add(((NameExp) c.args().getFirst()).name());
                    Exp body = rewrite(c.args().get(2), ctxUid, underTemporal, relation, inner);
                    yield val == c.args().get(1) && body == c.args().get(2) ? c
                            : new Call(c.span(), c.function(), List.of(c.args().getFirst(), val, body));
                }
                if (markers.contains(c.function()) && c.args().size() == 1) {
                    Exp arg = rewrite(c.args().getFirst(), ctxUid, underTemporal, relation, locals);
                    yield arg == c.args().getFirst() ? c : new Call(c.span(), c.function(), List.of(arg));
                }
                List<Exp> argsOut = rewriteList(c.args(), ctxUid, underTemporal, locals);
                yield argsOut == c.args() ? c : new Call(c.span(), c.function(), argsOut);
            }
            case Cast c -> {
                Exp base = rewrite(c.base(), ctxUid, underTemporal, relation, locals);
                yield base == c.base() ? c : new Cast(c.span(), c.up(), base, c.type());
            }
            case Connected c -> {
                Exp nodes = rewrite(c.nodes(), ctxUid, underTemporal, false, locals);
                Exp rel = rewrite(c.relation(), ctxUid, underTemporal, true, locals);
                yield nodes == c.nodes() && rel == c.relation() ? c
                        : new Connected(c.span(), nodes, rel, c.directed());
            }
            case Temporal t -> {
                List<Exp> argsOut = rewriteList(t.args(), ctxUid, true, locals);
                yield argsOut == t.args() ? t : new Temporal(t.span(), t.op(), argsOut);
            }
            case Ir.Anchor a -> {
                Exp body = rewrite(a.body(), ctxUid, true, false, locals);
                yield body == a.body() ? a : new Ir.Anchor(a.span(), a.initially(), body);
            }
            case Ir.Pattern p -> {
                List<Exp> argsOut = rewriteList(p.args(), ctxUid, true, locals);
                yield argsOut == p.args() ? p : new Ir.Pattern(p.span(), p.kind(), p.scope(), argsOut);
            }
            case Ir.Transition tr -> {
                Exp from = rewrite(tr.from(), ctxUid, true, false, locals);
                Optional<Exp> guard = tr.guard().map(g -> rewrite(g, ctxUid, true, false, locals));
                Exp to = rewrite(tr.to(), ctxUid, true, false, locals);
                boolean guardSame = tr.guard().isEmpty() || guard.get() == tr.guard().get();
                yield from == tr.from() && guardSame && to == tr.to() ? tr
                        : new Ir.Transition(tr.span(), tr.sync(), from, guard, to);
            }
            default -> e;
        };
    }

    private List<Exp> rewriteList(List<Exp> exps, String ctxUid, boolean underTemporal, Set<String> locals) {
        List<Exp> out = null;
        for (int i = 0; i < exps.size(); i++) {
            Exp orig = exps.get(i);
            Exp r = rewrite(orig, ctxUid, underTemporal, false, locals);
            if (r != orig && out == null) {
                out = new ArrayList<>(exps.size());
                for (int j = 0; j < i; j++) {
                    out.add(exps.get(j));
                }
            }
            if (out != null) {
                out.add(r);
            }
        }
        return out == null ? exps : out;
    }
}
