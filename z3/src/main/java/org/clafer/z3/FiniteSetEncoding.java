package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import java.util.function.Consumer;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Ir.BinaryOp;
import org.clafer.frontend.Ir.Quantifier;
import org.clafer.z3.ExpressionEncoder.Term;
import org.clafer.z3.ExpressionEncoder.Type;
import org.clafer.z3.ExpressionEncoder.Value;
import org.clafer.z3.SlotAllocator.Kind;
import org.clafer.z3.SlotAllocator.Slot;

/**
 * Pure-Boolean / pseudo-Boolean lowering for small finite-domain set intersections
 * ({@code A ** B}, {@code #(A ** B) <= k}, {@code no/some/lone/one (A ** B)}).
 *
 * <p>Definitional membership and overlap Tseitin variables ({@code in!}, {@code both!})
 * are conservative extensions shared with both {@code enumeration} and {@code base}.
 * Redundant set-reference indicator cardinalities, exact disjoint-partition covers,
 * constant-pinned monotonic lookup rewrites, and ordered set-reference equalities are
 * applied only to static {@code enumeration} search. Reference-domain lowering relies on
 * tracked live-reference constraints; unsat cores lazily re-encode affected clauses
 * without that assumption.
 */
@SuppressWarnings({"rawtypes", "unchecked"})
final class FiniteSetEncoding {
    static final int MAX_DOMAIN_SIZE = 128;

    private record IndicatorKey(List<IntNum> domain, List<Term> terms) {}
    private record IndicatorSet(List<IntNum> domain, List<Term> raw, List<Term> canonical, BoolExpr[] flags, int fixedCard) {}
    private record PairKey(List<IntNum> domain, List<Term> first, List<Term> second) {
        static PairKey unordered(List<IntNum> domain, List<Term> a, List<Term> b) {
            if (a.equals(b)) return new PairKey(domain, a, a);
            int cmp = Integer.compare(a.hashCode(), b.hashCode());
            if (cmp == 0) cmp = a.toString().compareTo(b.toString());
            return cmp <= 0 ? new PairKey(domain, a, b) : new PairKey(domain, b, a);
        }
    }
    private record DisjointEdge(IndicatorSet left, IndicatorSet right) {}
    private record OrderedSetEquality(List<Slot> leaves, List<Slot> targets) {}
    private record MonotonicLookup(Slot keySlot, TreeMap<Long, Long> table, Long constant) {}

    private final Context ctx;
    private final SlotAllocator slots;
    private final ExpressionEncoder encoder;
    private final Map<Expr<?>, Slot> slotByRef = new HashMap<>();
    private final Map<Expr<?>, Slot> slotByAlive = new HashMap<>();
    private final Map<Slot, Boolean> alwaysAliveCache = new IdentityHashMap<>();

    private Consumer<BoolExpr> definitions;
    private boolean defining;
    private boolean referenceDomains = true;
    private boolean usedReferenceDomain;
    private int nextAuxId;

    private final Map<IndicatorKey, IndicatorSet> indicatorCache = new HashMap<>();
    private final Map<IndicatorKey, IndicatorSet> canonicalIndicators = new HashMap<>();
    private final Map<PairKey, BoolExpr[]> bothCache = new HashMap<>();
    private final List<BoolExpr> searchClauses = new ArrayList<>();
    private final Map<BoolExpr, DisjointEdge> constraintDisjointEdges = new LinkedHashMap<>();
    private final Map<BoolExpr, OrderedSetEquality> constraintOrderedSetEqualities = new LinkedHashMap<>();
    private final List<OrderedSetEquality> requiredOrderedSetEqualities = new ArrayList<>();
    private final Map<Integer, Set<Integer>> strictRefOrder = new LinkedHashMap<>();
    private final Map<List<IntNum>, Map<List<Term>, Set<List<Term>>>> topDisjointGraph = new LinkedHashMap<>();
    private final Map<Expr<?>, Long> pinnedInts = new HashMap<>();
    private final Map<BoolExpr, BoolExpr> searchRewrites = new LinkedHashMap<>();

    FiniteSetEncoding(Context ctx, SlotAllocator slots, ExpressionEncoder encoder) {
        this.ctx = ctx;
        this.slots = slots;
        this.encoder = encoder;
        for (Slot s : slots.slots) {
            slotByAlive.put(s.alive(), s);
            if (s.reference() != null) slotByRef.put(s.reference(), s);
        }
    }

    void attachDefinitions(Consumer<BoolExpr> definitions) {
        this.definitions = definitions;
        this.defining = definitions != null && !slots.temporal;
    }

    void beginConstraint() {
        usedReferenceDomain = false;
        constraintDisjointEdges.clear();
        constraintOrderedSetEqualities.clear();
        searchRewrites.clear();
    }

    boolean usedReferenceDomain() { return usedReferenceDomain; }

    /** Core clauses must not assume the separately tracked live-reference constraints. */
    void disableReferenceDomains() { referenceDomains = false; }

    boolean isDefining() { return defining; }
    void setDefining(boolean value) { defining = value && definitions != null && !slots.temporal; }

    boolean isKnownFalseInSearch(BoolExpr expr) {
        if (expr.isFalse()) return true;
        BoolExpr rewritten = searchRewrites.get(expr);
        return rewritten != null && rewritten.isFalse();
    }

    void recordSearchConstraint(BoolExpr guard, BoolExpr body) {
        if (slots.temporal || !isAlwaysAliveGuard(guard)) return;
        collectPinnedInts(body, new HashSet<>());
        if (!constraintDisjointEdges.isEmpty()) collectRequiredDisjointEdges(body, new HashSet<>());
        if (!constraintOrderedSetEqualities.isEmpty()) collectRequiredOrderedSetEqualities(body, new HashSet<>());
    }

    void recordSearchOrdering(BoolExpr guard, BoolExpr rewritten) {
        if (slots.temporal || !isAlwaysAliveGuard(guard)) return;
        collectStrictRefOrder(rewritten, new HashSet<>());
    }

    void recordSetEquality(BoolExpr eqExpr, Value a, Value b) {
        if (slots.temporal || !defining) return;
        OrderedSetEquality eq = matchOrderedSetEquality(a, b);
        if (eq == null) eq = matchOrderedSetEquality(b, a);
        if (eq != null) constraintOrderedSetEqualities.put(eqExpr, eq);
    }

    boolean hasSearchRewrites() { return !searchRewrites.isEmpty(); }

    BoolExpr applySearchRewrites(BoolExpr expr) {
        if (searchRewrites.isEmpty()) return expr;
        Map<Integer, Expr<?>> memo = new HashMap<>();
        return (BoolExpr) rewriteExpr(expr, memo);
    }

    void finishSearch(Solver enumeration) {
        defining = false;
        constraintDisjointEdges.clear();
        constraintOrderedSetEqualities.clear();
        searchRewrites.clear();
        pinnedInts.clear();
        if (slots.temporal) {
            requiredOrderedSetEqualities.clear();
            strictRefOrder.clear();
            return;
        }
        List<BoolExpr> extra = new ArrayList<>(searchClauses);
        searchClauses.clear();
        if (!requiredOrderedSetEqualities.isEmpty()) {
            addInterchangeableLeafOrderingEdges();
            Map<Integer, Set<Integer>> reachCache = new HashMap<>();
            for (OrderedSetEquality eq : requiredOrderedSetEqualities) {
                List<Slot> ordered = orderStrictly(eq.targets(), reachCache);
                if (ordered == null) continue;
                for (int i = 0; i < eq.leaves().size(); i++) {
                    Expr<?> lhs = eq.leaves().get(i).reference();
                    Expr<?> rhs = ordered.get(i).reference();
                    if (!lhs.equals(rhs)) extra.add(ctx.mkEq(lhs, rhs));
                }
            }
        }
        requiredOrderedSetEqualities.clear();
        strictRefOrder.clear();
        for (var entry : topDisjointGraph.entrySet()) {
            List<IntNum> domain = entry.getKey();
            var graph = entry.getValue();
            Set<List<Term>> visited = new HashSet<>();
            for (List<Term> start : graph.keySet()) {
                if (!visited.add(start)) continue;
                List<List<Term>> comp = new ArrayList<>();
                Deque<List<Term>> queue = new ArrayDeque<>();
                queue.add(start);
                while (!queue.isEmpty()) {
                    List<Term> cur = queue.remove();
                    comp.add(cur);
                    for (List<Term> nb : graph.getOrDefault(cur, Set.of()))
                        if (visited.add(nb)) queue.add(nb);
                }
                if (comp.size() < 2) continue;
                boolean isClique = true;
                int totalCard = 0;
                for (List<Term> u : comp) {
                    IndicatorSet ind = canonicalIndicators.get(new IndicatorKey(domain, u));
                    if (ind == null || ind.fixedCard() <= 0) {
                        isClique = false; break;
                    }
                    totalCard += ind.fixedCard();
                    Set<List<Term>> nbs = graph.getOrDefault(u, Set.of());
                    for (List<Term> v : comp) {
                        if (u != v && !nbs.contains(v)) { isClique = false; break; }
                    }
                    if (!isClique) break;
                }
                if (!isClique) continue;
                if (totalCard > domain.size()) {
                    extra.add(ctx.mkFalse());
                } else if (totalCard == domain.size()) {
                    for (int p = 0; p < domain.size(); p++) {
                        BoolExpr[] col = new BoolExpr[comp.size()];
                        for (int i = 0; i < comp.size(); i++)
                            col[i] = canonicalIndicators.get(new IndicatorKey(domain, comp.get(i))).flags()[p];
                        BoolExpr cover = encoder.any(Arrays.asList(col));
                        if (!cover.isTrue()) extra.add(cover);
                    }
                }
            }
        }
        topDisjointGraph.clear();
        canonicalIndicators.clear();
        if (!extra.isEmpty()) enumeration.add(extra.toArray(BoolExpr[]::new));
    }

    /** Specialized per-element intersection for small finite-domain unary sets. Returns null to fall back. */
    Value intersect(Value a, Value b, List<Type> common, BoolExpr defined) {
        if (common.size() != 1) return null;
        if (a.terms().isEmpty() || b.terms().isEmpty()) return new Value(common, List.of(), defined);
        if (allConstantIntNums(a) && allConstantIntNums(b)) return intersectConstantMaps(a, b, common, defined);
        List<IntNum> domain = candidateDomain(a, b, common.getFirst());
        if (domain == null) return null;
        if (domain.isEmpty()) return new Value(common, List.of(), defined);
        IndicatorSet indA = indicators(a, domain);
        IndicatorSet indB = indicators(b, domain);
        BoolExpr[] both = bothIndicators(indA, indB, domain);
        List<Term> out = new ArrayList<>();
        for (int i = 0; i < domain.size(); i++) {
            if (!both[i].isFalse()) out.add(new Term(both[i], domain.get(i)));
        }
        return new Value(common, out, defined);
    }

    /** Specialized SAT/PB lowering for {@code no/some/lone/one (A ** B)}. Returns null to fall back. */
    Value quantifiedIntersection(Quantifier q, Value a, Value b, List<Type> common, BoolExpr defined) {
        if (common.size() != 1) return null;
        if (a.terms().isEmpty() || b.terms().isEmpty()) {
            return emptyQuantifiedIntersection(q, defined);
        }
        if (a.terms().size() == 1 && b.terms().size() == 1) {
            Term ta = a.terms().getFirst(), tb = b.terms().getFirst();
            BoolExpr hit = encoder.and2(encoder.and2(ta.active(), tb.active()), encoder.same(ta, tb, false));
            BoolExpr truth = switch (q) {
                case NO -> encoder.not1(hit);
                case SOME, ONE -> hit;
                case LONE -> ctx.mkTrue();
                case ALL -> throw new IllegalArgumentException("all requires a body");
            };
            return encoder.bool(truth, defined);
        }
        List<IntNum> domain = candidateDomain(a, b, common.getFirst());
        if (domain == null) return null;
        if (domain.isEmpty()) return emptyQuantifiedIntersection(q, defined);
        IndicatorSet indA = indicators(a, domain);
        IndicatorSet indB = indicators(b, domain);
        if (q == Quantifier.NO) {
            List<BoolExpr> clauses = new ArrayList<>(domain.size());
            for (int i = 0; i < domain.size(); i++) {
                if (!indA.flags()[i].isFalse() && !indB.flags()[i].isFalse())
                    clauses.add(encoder.or2(encoder.not1(indA.flags()[i]), encoder.not1(indB.flags()[i])));
            }
            BoolExpr clause = encoder.all(clauses);
            if (defining && !clause.isTrue() && !clause.isFalse() && !indA.canonical().equals(indB.canonical())) {
                constraintDisjointEdges.put(clause, new DisjointEdge(indA, indB));
            }
            return encoder.bool(clause, defined);
        }
        if (q == Quantifier.SOME) {
            List<BoolExpr> hits = new ArrayList<>(domain.size());
            for (int i = 0; i < domain.size(); i++) {
                BoolExpr hit = encoder.and2(indA.flags()[i], indB.flags()[i]);
                if (!hit.isFalse()) hits.add(hit);
            }
            return encoder.bool(encoder.any(hits), defined);
        }
        BoolExpr[] both = bothIndicators(indA, indB, domain);
        BoolExpr truth = switch (q) {
            case LONE -> encodeAtMost(both, 1);
            case ONE -> encoder.and2(encoder.any(Arrays.asList(both)), encodeAtMost(both, 1));
            default -> throw new IllegalStateException();
        };
        return encoder.bool(truth, defined);
    }

    /** Specialized pure-Boolean / PB lowering for {@code #set op k} where {@code set} is a finite intersection. */
    Value compareCardinality(BinaryOp normOp, Value set, BigInteger k) {
        List<Term> terms = encoder.distinct(set);
        List<BoolExpr> active = new ArrayList<>(terms.size());
        for (Term t : terms) {
            if (!t.active().isFalse()) active.add(t.active());
        }
        BoolExpr[] alives = active.toArray(BoolExpr[]::new);
        int n = alives.length;
        BigInteger bn = BigInteger.valueOf(n);
        BoolExpr truth = switch (normOp) {
            case LE -> k.signum() < 0 ? ctx.mkFalse() : k.compareTo(bn) >= 0 ? ctx.mkTrue()
                    : encodeAtMost(alives, k.intValueExact());
            case LT -> k.signum() <= 0 ? ctx.mkFalse() : k.compareTo(bn) > 0 ? ctx.mkTrue()
                    : encodeAtMost(alives, k.intValueExact() - 1);
            case GE -> k.signum() <= 0 ? ctx.mkTrue() : k.compareTo(bn) > 0 ? ctx.mkFalse()
                    : encodeAtLeast(alives, k.intValueExact());
            case GT -> k.signum() < 0 ? ctx.mkTrue() : k.compareTo(bn) >= 0 ? ctx.mkFalse()
                    : encodeAtLeast(alives, k.intValueExact() + 1);
            case EQ -> k.signum() < 0 || k.compareTo(bn) > 0 ? ctx.mkFalse()
                    : encoder.and2(encodeAtLeast(alives, k.intValueExact()), encodeAtMost(alives, k.intValueExact()));
            case NE -> k.signum() < 0 || k.compareTo(bn) > 0 ? ctx.mkTrue()
                    : encoder.not1(encoder.and2(encodeAtLeast(alives, k.intValueExact()), encodeAtMost(alives, k.intValueExact())));
            default -> throw new IllegalArgumentException("Not a comparison: " + normOp);
        };
        return encoder.bool(truth, set.defined());
    }

    BoolExpr encodeAtMost(BoolExpr[] xs, int k) {
        if (k < 0) return ctx.mkFalse();
        List<BoolExpr> varTerms = new ArrayList<>(xs.length);
        int forced = 0;
        for (BoolExpr x : xs) {
            if (x.isTrue()) forced++;
            else if (!x.isFalse()) varTerms.add(x);
        }
        int rem = k - forced;
        if (rem < 0) return ctx.mkFalse();
        if (varTerms.size() <= rem) return ctx.mkTrue();
        if (rem == 0) {
            List<BoolExpr> neg = new ArrayList<>(varTerms.size());
            for (BoolExpr x : varTerms) neg.add(encoder.not1(x));
            return encoder.all(neg);
        }
        if (rem == 1 && varTerms.size() == 2) {
            return encoder.or2(encoder.not1(varTerms.get(0)), encoder.not1(varTerms.get(1)));
        }
        return ctx.mkAtMost(varTerms.toArray(BoolExpr[]::new), rem);
    }

    BoolExpr encodeAtLeast(BoolExpr[] xs, int k) {
        if (k <= 0) return ctx.mkTrue();
        List<BoolExpr> varTerms = new ArrayList<>(xs.length);
        int forced = 0;
        for (BoolExpr x : xs) {
            if (x.isTrue()) forced++;
            else if (!x.isFalse()) varTerms.add(x);
        }
        int rem = k - forced;
        if (rem <= 0) return ctx.mkTrue();
        if (varTerms.size() < rem) return ctx.mkFalse();
        if (rem == 1) return encoder.any(varTerms);
        if (rem == varTerms.size()) return encoder.all(varTerms);
        return ctx.mkAtLeast(varTerms.toArray(BoolExpr[]::new), rem);
    }

    /** Record search-only constant-folded or strictly-monotonic integer comparison rewrites. */
    void recordMonotonicSearchCompare(BinaryOp op, Value a, Value b, BoolExpr originalCmp) {
        if (slots.temporal || !defining || pinnedInts.isEmpty()) return;
        if (a.types().size() != 1 || b.types().size() != 1 || a.kind() != Kind.INTEGER || b.kind() != Kind.INTEGER)
            return;
        MonotonicLookup la = extractMonotonicLookup(a), lb = extractMonotonicLookup(b);
        if (la == null || lb == null) return;
        if (la.constant() != null && lb.constant() != null) {
            long x = la.constant(), y = lb.constant();
            boolean res = switch (op) {
                case LT -> x < y; case LE -> x <= y; case GT -> x > y; case GE -> x >= y;
                default -> throw new IllegalStateException();
            };
            searchRewrites.put(originalCmp, res ? ctx.mkTrue() : ctx.mkFalse());
            return;
        }
        if (la.keySlot() != null && lb.keySlot() != null && la.table().equals(lb.table()) && la.table().size() >= 2) {
            boolean inc = true, dec = true;
            Long prev = null;
            for (Long val : la.table().values()) {
                if (prev != null) {
                    if (val <= prev) inc = false;
                    if (val >= prev) dec = false;
                }
                prev = val;
            }
            if (inc) {
                searchRewrites.put(originalCmp, encoder.numbers.compare(op, la.keySlot().reference(), lb.keySlot().reference()));
            } else if (dec) {
                BinaryOp flipped = switch (op) {
                    case LT -> BinaryOp.GT; case LE -> BinaryOp.GE;
                    case GT -> BinaryOp.LT; case GE -> BinaryOp.LE;
                    default -> op;
                };
                searchRewrites.put(originalCmp, encoder.numbers.compare(flipped, la.keySlot().reference(), lb.keySlot().reference()));
            }
        }
    }

    /** True when every term's guard contains {@code v == c_i} for the same {@code v} and distinct {@code IntNum}s. */
    boolean mutuallyExclusiveGuards(List<Term> terms) {
        Map<Expr<?>, Set<IntNum>> byVar = null;
        for (Term t : terms) {
            Map<Expr<?>, IntNum> eqs = new LinkedHashMap<>();
            collectConstantEqualities(t.active(), eqs);
            if (eqs.isEmpty()) return false;
            if (byVar == null) {
                byVar = new LinkedHashMap<>();
                for (var entry : eqs.entrySet()) {
                    Set<IntNum> values = new HashSet<>();
                    values.add(entry.getValue());
                    byVar.put(entry.getKey(), values);
                }
            } else {
                byVar.entrySet().removeIf(entry -> {
                    IntNum val = eqs.get(entry.getKey());
                    return val == null || !entry.getValue().add(val);
                });
                if (byVar.isEmpty()) return false;
            }
        }
        return byVar != null && !byVar.isEmpty();
    }

    // ---- Internal helpers ----

    private Value emptyQuantifiedIntersection(Quantifier q, BoolExpr defined) {
        BoolExpr truth = switch (q) {
            case NO, LONE -> ctx.mkTrue();
            case SOME, ONE -> ctx.mkFalse();
            case ALL -> throw new IllegalArgumentException("all requires a body");
        };
        return encoder.bool(truth, defined);
    }

    private Value intersectConstantMaps(Value a, Value b, List<Type> common, BoolExpr defined) {
        Map<IntNum, List<BoolExpr>> mapA = new LinkedHashMap<>(), mapB = new LinkedHashMap<>();
        for (Term t : a.terms()) if (!t.active().isFalse())
            mapA.computeIfAbsent((IntNum) t.value(), k -> new ArrayList<>(1)).add(t.active());
        for (Term t : b.terms()) if (!t.active().isFalse())
            mapB.computeIfAbsent((IntNum) t.value(), k -> new ArrayList<>(1)).add(t.active());
        List<Term> out = new ArrayList<>();
        for (var entry : mapA.entrySet()) {
            List<BoolExpr> bs = mapB.get(entry.getKey());
            if (bs == null) continue;
            BoolExpr both = encoder.and2(encoder.any(entry.getValue()), encoder.any(bs));
            if (!both.isFalse()) out.add(new Term(both, entry.getKey()));
        }
        return new Value(common, out, defined);
    }

    private boolean allConstantIntNums(Value v) {
        for (Term t : v.terms()) if (!t.active().isFalse() && !(t.value() instanceof IntNum)) return false;
        return true;
    }

    private List<IntNum> distinctIntNums(Value v) {
        TreeMap<BigInteger, IntNum> sorted = new TreeMap<>();
        for (Term t : v.terms()) {
            if (t.active().isFalse()) continue;
            IntNum n = (IntNum) t.value();
            sorted.putIfAbsent(n.getBigInteger(), n);
        }
        return new ArrayList<>(sorted.values());
    }

    private List<IntNum> candidateDomain(Value a, Value b, Type commonType) {
        boolean constA = allConstantIntNums(a), constB = allConstantIntNums(b);
        if (constA && constB) {
            List<IntNum> keysA = distinctIntNums(a), keysB = distinctIntNums(b);
            Set<IntNum> setB = new HashSet<>(keysB);
            List<IntNum> common = new ArrayList<>();
            for (IntNum k : keysA) if (setB.contains(k)) common.add(k);
            if (common.size() <= MAX_DOMAIN_SIZE) return common;
        } else if (constA) {
            List<IntNum> keys = distinctIntNums(a);
            if (keys.size() <= MAX_DOMAIN_SIZE) return keys;
        } else if (constB) {
            List<IntNum> keys = distinctIntNums(b);
            if (keys.size() <= MAX_DOMAIN_SIZE) return keys;
        }
        if (!referenceDomains || commonType.kind() != Kind.OBJECT
                || commonType.objectType() == null || commonType.objectType().isEmpty())
            return null;
        if (a.terms().size() <= 1 && b.terms().size() <= 1) return null;
        List<Slot> pool = encoder.pool(commonType);
        if (pool.isEmpty() || pool.size() > MAX_DOMAIN_SIZE) return null;
        List<IntNum> keys = new ArrayList<>(pool.size());
        Set<IntNum> keySet = new HashSet<>(pool.size() * 2);
        for (Slot s : pool) {
            IntNum id = ctx.mkInt(s.id());
            keys.add(id);
            keySet.add(id);
        }
        if (!allTermsInDomain(a, keySet) || !allTermsInDomain(b, keySet)) return null;
        usedReferenceDomain = true;
        return keys;
    }

    /** Coverage holds under the structural live-reference clauses, not for arbitrary slot values. */
    private boolean allTermsInDomain(Value value, Set<IntNum> domainIds) {
        for (Term t : value.terms()) {
            if (t.active().isFalse()) continue;
            Expr<?> v = t.value();
            if (v instanceof IntNum n) {
                if (!domainIds.contains(n)) return false;
            } else {
                Slot s = slotByRef.get(v);
                if (s == null || s.kind() != Kind.OBJECT) return false;
                if (!containsGuard(t.active(), s.alive())) return false;
                Ir.RefDecl ref = slots.reference(s.declaration());
                if (ref == null) return false;
                Ir.ClaferDecl target = slots.declarations.get(ref.target().text());
                if (target == null) return false;
                for (Slot targetSlot : slots.extent(target)) {
                    if (!domainIds.contains(ctx.mkInt(targetSlot.id()))) return false;
                }
            }
        }
        return true;
    }

    private BoolExpr normalizeActive(Term t) {
        if (slots.temporal) return t.active();
        Slot head = slotByRef.get(t.value());
        if (head != null && presenceGuard(t.active(), head) && containsGuard(t.active(), head.alive())) {
            return head.alive();
        }
        return t.active();
    }

    private List<Term> activeTerms(Value value) {
        List<Term> out = new ArrayList<>(value.terms().size());
        for (Term t : value.terms()) {
            if (!t.active().isFalse()) out.add(t);
        }
        return out;
    }

    private List<Term> normalizeTerms(List<Term> terms) {
        List<Term> out = new ArrayList<>(terms.size());
        for (Term t : terms) {
            BoolExpr act = normalizeActive(t);
            if (!act.isFalse()) out.add(new Term(act, t.tuple()));
        }
        return out;
    }

    private IndicatorSet indicators(Value value, List<IntNum> domain) {
        List<Term> raw = activeTerms(value);
        IndicatorKey rawKey = new IndicatorKey(domain, raw);
        IndicatorSet cached = indicatorCache.get(rawKey);
        if (cached != null) return cached;
        boolean hasNonConst = false;
        for (Term t : raw) if (!(t.value() instanceof IntNum)) { hasNonConst = true; break; }
        BoolExpr[] flags = new BoolExpr[domain.size()];
        for (int i = 0; i < domain.size(); i++) {
            EncodingBudget.check();
            IntNum id = domain.get(i);
            List<BoolExpr> disj = new ArrayList<>(raw.size());
            for (Term t : raw) {
                Expr<?> v = t.value();
                if (v instanceof IntNum) {
                    if (v.equals(id)) disj.add(t.active());
                } else {
                    disj.add(encoder.and2(t.active(), ctx.mkEq(v, id)));
                }
            }
            BoolExpr expr = encoder.any(disj);
            if (defining && !expr.isTrue() && !expr.isFalse() && (hasNonConst || raw.size() > 1)) {
                BoolExpr c = ctx.mkBoolConst("in!" + nextAuxId++);
                definitions.accept(ctx.mkIff(c, expr));
                expr = c;
            }
            flags[i] = expr;
        }
        List<Term> canonical = normalizeTerms(raw);
        int fixedCard = fixedSetReferenceCardinality(canonical, domain);
        IndicatorSet result = new IndicatorSet(domain, raw, canonical, flags, fixedCard);
        if (defining) {
            indicatorCache.put(rawKey, result);
            IndicatorKey canonKey = new IndicatorKey(domain, canonical);
            IndicatorSet existing = canonicalIndicators.putIfAbsent(canonKey, result);
            if (existing == null) {
                if (fixedCard > 1) {
                    BoolExpr atLeast = encodeAtLeast(flags, fixedCard);
                    if (!atLeast.isTrue()) searchClauses.add(atLeast);
                    BoolExpr atMost = encodeAtMost(flags, fixedCard);
                    if (!atMost.isTrue()) searchClauses.add(atMost);
                }
            } else {
                // Static parent-presence axioms are asserted in enumeration (and tracked
                // separately in base), so equivalent raw/canonical guards can share
                // search propagation without weakening base/unsat-core provenance.
                for (int i = 0; i < domain.size(); i++) {
                    if (!flags[i].equals(existing.flags()[i])) {
                        searchClauses.add(ctx.mkIff(flags[i], existing.flags()[i]));
                    }
                }
            }
        }
        return result;
    }

    private BoolExpr[] bothIndicators(IndicatorSet indA, IndicatorSet indB, List<IntNum> domain) {
        PairKey key = PairKey.unordered(domain, indA.raw(), indB.raw());
        BoolExpr[] cached = bothCache.get(key);
        if (cached != null) return cached;
        BoolExpr[] out = new BoolExpr[domain.size()];
        for (int i = 0; i < domain.size(); i++) {
            BoolExpr both = encoder.and2(indA.flags()[i], indB.flags()[i]);
            if (defining && domain.size() > 1 && !both.isTrue() && !both.isFalse()
                    && !both.equals(indA.flags()[i]) && !both.equals(indB.flags()[i])) {
                BoolExpr c = ctx.mkBoolConst("both!" + nextAuxId++);
                definitions.accept(ctx.mkIff(c, both));
                both = c;
            }
            out[i] = both;
        }
        if (defining) bothCache.put(key, out);
        return out;
    }

    /** Exact cardinality when {@code norm} is a complete unconditionally-live set-reference sibling group. */
    private int fixedSetReferenceCardinality(List<Term> norm, List<IntNum> domain) {
        if (slots.temporal || norm.isEmpty()) return -1;
        Slot parent = null;
        Ir.ClaferDecl decl = null;
        Set<Slot> seen = Collections.newSetFromMap(new IdentityHashMap<>());
        for (Term t : norm) {
            Slot s = slotByRef.get(t.value());
            if (s == null || s.kind() != Kind.OBJECT || !s.alive().equals(t.active())) return -1;
            if (!alwaysAlive(s) || !seen.add(s)) return -1;
            if (parent == null) {
                parent = s.parent();
                decl = s.declaration();
                if (decl.isAbstract()) return -1;
                boolean isObjectSet = slots.hierarchy(decl).stream()
                        .flatMap(d -> d.ref().stream())
                        .anyMatch(r -> r.isSet() && SlotAllocator.kind(r.target().text()) == Kind.OBJECT);
                if (!isObjectSet) return -1;
            } else if (s.parent() != parent || s.declaration() != decl) {
                return -1;
            }
        }
        // Every target of the reference must lie in domain.
        Set<IntNum> domainSet = new HashSet<>(domain);
        Ir.RefDecl ref = slots.reference(decl);
        if (ref == null) return -1;
        Ir.ClaferDecl target = slots.declarations.get(ref.target().text());
        if (target == null) return -1;
        for (Slot targetSlot : slots.extent(target)) {
            if (!domainSet.contains(ctx.mkInt(targetSlot.id()))) return -1;
        }
        return norm.size();
    }

    private boolean alwaysAlive(Slot slot) {
        if (slots.temporal) return false;
        if (slot == slots.root) return true;
        Boolean cached = alwaysAliveCache.get(slot);
        if (cached != null) return cached;
        boolean result = true;
        for (Slot cur = slot; cur != null && cur != slots.root; cur = cur.parent()) {
            Ir.ClaferDecl d = cur.declaration();
            if (d.isAbstract()) { result = false; break; }
            Slot parent = cur.parent();
            long localCount = 0;
            for (Slot candidate : slots.extent(d)) if (candidate.parent() == parent) localCount++;
            if (localCount <= 0 || d.card().low() != localCount) { result = false; break; }
        }
        alwaysAliveCache.put(slot, result);
        return result;
    }

    private boolean isAlwaysAliveGuard(BoolExpr guard) {
        if (guard.isTrue()) return true;
        if (guard.isAnd()) {
            for (Expr<?> arg : guard.getArgs()) if (!isAlwaysAliveGuard((BoolExpr) arg)) return false;
            return true;
        }
        Slot s = slotByAlive.get(guard);
        return s != null && alwaysAlive(s);
    }

    private boolean presenceGuard(Expr<?> guard, Slot head) {
        if (guard.isTrue()) return true;
        if (guard.isAnd()) {
            for (Expr<?> arg : guard.getArgs()) if (!presenceGuard(arg, head)) return false;
            return true;
        }
        for (Slot cur = head; cur != null; cur = cur.parent()) if (guard.equals(cur.alive())) return true;
        return false;
    }

    private boolean containsGuard(Expr<?> guard, BoolExpr alive) {
        if (guard.equals(alive)) return true;
        if (guard.isAnd()) {
            for (Expr<?> arg : guard.getArgs()) if (containsGuard(arg, alive)) return true;
            return false;
        }
        if (guard.isOr()) {
            Expr<?>[] args = guard.getArgs();
            if (args.length == 0) return false;
            for (Expr<?> arg : args) if (!containsGuard(arg, alive)) return false;
            return true;
        }
        return false;
    }

    private void collectRequiredDisjointEdges(BoolExpr expr, Set<Integer> seen) {
        if (!seen.add(expr.getId())) return;
        if ((seen.size() & 255) == 0) EncodingBudget.check();
        DisjointEdge edge = constraintDisjointEdges.get(expr);
        if (edge != null) {
            IndicatorSet left = edge.left(), right = edge.right();
            if (left.domain().equals(right.domain()) && left.fixedCard() > 0 && right.fixedCard() > 0) {
                var graph = topDisjointGraph.computeIfAbsent(left.domain(), k -> new LinkedHashMap<>());
                graph.computeIfAbsent(left.canonical(), k -> new LinkedHashSet<>()).add(right.canonical());
                graph.computeIfAbsent(right.canonical(), k -> new LinkedHashSet<>()).add(left.canonical());
            }
            return;
        }
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) collectRequiredDisjointEdges((BoolExpr) arg, seen);
        } else if (expr.isImplies()) {
            Expr<?>[] args = expr.getArgs();
            if (isAlwaysAliveGuard((BoolExpr) args[0])) collectRequiredDisjointEdges((BoolExpr) args[1], seen);
        }
    }

    private OrderedSetEquality matchOrderedSetEquality(Value left, Value right) {
        List<Slot> leaves = extractOrderedSetRefLeaves(left);
        if (leaves == null) return null;
        List<Slot> targets = extractAlwaysAliveObjectRefs(right);
        if (targets == null || targets.size() != leaves.size()) return null;
        return new OrderedSetEquality(leaves, targets);
    }

    private List<Slot> extractOrderedSetRefLeaves(Value value) {
        List<Term> active = activeTerms(value);
        if (active.size() < 2) return null;
        Slot parent = null;
        Ir.ClaferDecl decl = null;
        Set<Slot> distinct = new LinkedHashSet<>();
        for (Term t : active) {
            Slot s = slotByRef.get(t.value());
            if (s == null || s.kind() != Kind.OBJECT || !alwaysAlive(s) || !isAlwaysAliveGuard(t.active()))
                return null;
            if (parent == null) {
                parent = s.parent();
                decl = s.declaration();
                if (!isOrderedObjectSetLeaves(decl)) return null;
            } else if (s.parent() != parent || s.declaration() != decl) {
                return null;
            }
            distinct.add(s);
        }
        if (distinct.size() < 2) return null;
        List<Slot> sorted = new ArrayList<>(distinct);
        sorted.sort(Comparator.comparingInt(Slot::id));
        return sorted;
    }

    private List<Slot> extractAlwaysAliveObjectRefs(Value value) {
        List<Term> active = activeTerms(value);
        if (active.size() < 2) return null;
        Set<Slot> distinct = new LinkedHashSet<>();
        for (Term t : active) {
            Slot s = slotByRef.get(t.value());
            if (s == null || s.kind() != Kind.OBJECT || !alwaysAlive(s) || !isAlwaysAliveGuard(t.active()))
                return null;
            distinct.add(s);
        }
        return distinct.size() < 2 ? null : new ArrayList<>(distinct);
    }

    private void collectRequiredOrderedSetEqualities(BoolExpr expr, Set<Integer> seen) {
        if (!seen.add(expr.getId())) return;
        if ((seen.size() & 255) == 0) EncodingBudget.check();
        OrderedSetEquality eq = constraintOrderedSetEqualities.get(expr);
        if (eq != null) {
            requiredOrderedSetEqualities.add(eq);
            return;
        }
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) collectRequiredOrderedSetEqualities((BoolExpr) arg, seen);
        } else if (expr.isImplies()) {
            Expr<?>[] args = expr.getArgs();
            if (isAlwaysAliveGuard((BoolExpr) args[0])) collectRequiredOrderedSetEqualities((BoolExpr) args[1], seen);
        }
    }

    private void collectStrictRefOrder(BoolExpr expr, Set<Integer> seen) {
        if (!seen.add(expr.getId())) return;
        if ((seen.size() & 255) == 0) EncodingBudget.check();
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) collectStrictRefOrder((BoolExpr) arg, seen);
            return;
        }
        if (expr.isImplies()) {
            Expr<?>[] args = expr.getArgs();
            if (isAlwaysAliveGuard((BoolExpr) args[0])) collectStrictRefOrder((BoolExpr) args[1], seen);
            return;
        }
        if (expr.isLT()) {
            Expr<?>[] args = expr.getArgs();
            addStrictRefEdge(args[0], args[1]);
        } else if (expr.isGT()) {
            Expr<?>[] args = expr.getArgs();
            addStrictRefEdge(args[1], args[0]);
        } else if (expr.isNot()) {
            Expr<?> inner = expr.getArgs()[0];
            if (inner.isLE()) {
                Expr<?>[] args = inner.getArgs();
                addStrictRefEdge(args[1], args[0]);
            } else if (inner.isGE()) {
                Expr<?>[] args = inner.getArgs();
                addStrictRefEdge(args[0], args[1]);
            }
        }
    }

    private void addStrictRefEdge(Expr<?> smaller, Expr<?> larger) {
        Slot a = slotByRef.get(unwrapAlwaysAliveIte(smaller));
        Slot b = slotByRef.get(unwrapAlwaysAliveIte(larger));
        if (a != null && b != null && a.kind() == Kind.OBJECT && b.kind() == Kind.OBJECT
                && alwaysAlive(a) && alwaysAlive(b)) {
            strictRefOrder.computeIfAbsent(a.id(), k -> new LinkedHashSet<>()).add(b.id());
        }
    }

    private boolean isOrderedObjectSetLeaves(Ir.ClaferDecl decl) {
        if (!slots.interchangeableReferenceLeaves(decl)) return false;
        return slots.hierarchy(decl).stream()
                .flatMap(t -> t.ref().stream())
                .anyMatch(r -> r.isSet() && SlotAllocator.kind(r.target().text()) == Kind.OBJECT);
    }

    private void addInterchangeableLeafOrderingEdges() {
        for (Ir.ClaferDecl d : slots.declarations.values()) {
            if (!isOrderedObjectSetLeaves(d)) continue;
            Map<Integer, List<Slot>> byParent = new LinkedHashMap<>();
            for (Slot s : slots.extent(d)) {
                if (s.kind() == Kind.OBJECT && alwaysAlive(s)) {
                    byParent.computeIfAbsent(s.parent().id(), k -> new ArrayList<>()).add(s);
                }
            }
            for (List<Slot> group : byParent.values()) {
                if (group.size() < 2) continue;
                group.sort(Comparator.comparingInt(Slot::id));
                for (int i = 1; i < group.size(); i++) {
                    strictRefOrder.computeIfAbsent(group.get(i - 1).id(), k -> new LinkedHashSet<>())
                            .add(group.get(i).id());
                }
            }
        }
    }

    /**
     * Returns the unique strictly ascending permutation of {@code targets} implied by
     * {@link #strictRefOrder}, or {@code null} if the edges do not form a cycle-free total order.
     */
    private List<Slot> orderStrictly(List<Slot> targets, Map<Integer, Set<Integer>> reachCache) {
        int k = targets.size();
        Slot[] ordered = new Slot[k];
        for (Slot start : targets) {
            int startId = start.id();
            Set<Integer> reachable = reachableFrom(startId, reachCache);
            if (reachable == null) return null;
            int after = 0;
            for (Slot other : targets) {
                int otherId = other.id();
                if (otherId != startId && reachable.contains(otherId)) after++;
            }
            int pos = k - 1 - after;
            if (ordered[pos] != null) return null;
            ordered[pos] = start;
        }
        return Arrays.asList(ordered);
    }

    /** Returns all slot IDs reachable from {@code startId} via >= 1 strict edges, or {@code null} on a cycle. */
    private Set<Integer> reachableFrom(int startId, Map<Integer, Set<Integer>> cache) {
        if (cache.containsKey(startId)) return cache.get(startId);
        Set<Integer> reachable = new HashSet<>();
        Deque<Integer> queue = new ArrayDeque<>();
        for (Integer nb : strictRefOrder.getOrDefault(startId, Set.of())) {
            if (reachable.add(nb)) queue.add(nb);
        }
        int steps = 0;
        while (!queue.isEmpty()) {
            if ((++steps & 255) == 0) EncodingBudget.check();
            int cur = queue.remove();
            if (cur == startId) {
                cache.put(startId, null);
                return null;
            }
            for (Integer nb : strictRefOrder.getOrDefault(cur, Set.of())) {
                if (reachable.add(nb)) queue.add(nb);
            }
        }
        cache.put(startId, reachable);
        return reachable;
    }

    private void collectPinnedInts(BoolExpr expr, Set<Integer> seen) {
        if (!seen.add(expr.getId())) return;
        if ((seen.size() & 255) == 0) EncodingBudget.check();
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) collectPinnedInts((BoolExpr) arg, seen);
            return;
        }
        if (expr.isImplies()) {
            Expr<?>[] args = expr.getArgs();
            if (isAlwaysAliveGuard((BoolExpr) args[0])) collectPinnedInts((BoolExpr) args[1], seen);
            return;
        }
        if (expr.isEq()) {
            Expr<?>[] args = expr.getArgs();
            Long rhsVal = constantInt64(args[1]);
            if (rhsVal != null) {
                Expr<?> lhs = unwrapAlwaysAliveIte(args[0]);
                Slot s = slotByRef.get(lhs);
                if (s != null && s.kind() == Kind.INTEGER && alwaysAlive(s)) pinnedInts.putIfAbsent(lhs, rhsVal);
            } else {
                Long lhsVal = constantInt64(args[0]);
                if (lhsVal != null) {
                    Expr<?> rhs = unwrapAlwaysAliveIte(args[1]);
                    Slot s = slotByRef.get(rhs);
                    if (s != null && s.kind() == Kind.INTEGER && alwaysAlive(s)) pinnedInts.putIfAbsent(rhs, lhsVal);
                }
            }
        }
    }

    private Expr<?> unwrapAlwaysAliveIte(Expr<?> expr) {
        if (expr.isITE()) {
            Expr<?>[] args = expr.getArgs();
            if (isAlwaysAliveGuard((BoolExpr) args[0])) return unwrapAlwaysAliveIte(args[1]);
        }
        return expr;
    }

    private Long pinnedValue(Expr<?> expr) {
        Long c = constantInt64(expr);
        if (c != null) return c;
        return pinnedInts.get(unwrapAlwaysAliveIte(expr));
    }

    private static final int MAX_CONST_EVAL_NODES = 256;
    private static final int MAX_CONST_EVAL_BITS = 256;

    /**
     * Evaluates a ground Z3 integer expression (such as an unfolded loop expression
     * {@code (+ 0 1)}, {@code (- 5 2)}, {@code (* 2 3)}, or truncated division/remainder)
     * to a signed 63-bit {@code long} if it is a closed constant integer expression.
     */
    private Long constantInt64(Expr<?> expr) {
        if (expr instanceof IntNum n) {
            return n.getBigInteger().bitLength() <= 62 ? n.getInt64() : null;
        }
        if (!expr.isInt() || expr.getNumArgs() == 0) return null;
        BigInteger val = evalConstInt(expr, new HashMap<>(), new HashMap<>(), new int[1]);
        return val != null && val.bitLength() <= 62 ? val.longValueExact() : null;
    }

    private BigInteger evalConstInt(Expr<?> expr, Map<Integer, BigInteger> intMemo,
            Map<Integer, Boolean> boolMemo, int[] visits) {
        if (expr instanceof IntNum n) {
            BigInteger v = n.getBigInteger();
            return v.bitLength() <= MAX_CONST_EVAL_BITS ? v : null;
        }
        int id = expr.getId();
        if (intMemo.containsKey(id)) {
            return intMemo.get(id);
        }
        if (++visits[0] > MAX_CONST_EVAL_NODES) return null;
        BigInteger result = null;
        if (expr.isITE()) {
            Expr<?>[] args = expr.getArgs();
            BoolExpr cond = (BoolExpr) args[0];
            if (isAlwaysAliveGuard(cond)) {
                result = evalConstInt(args[1], intMemo, boolMemo, visits);
            } else {
                Boolean b = evalConstBool(cond, intMemo, boolMemo, visits);
                if (b != null) result = evalConstInt(b ? args[1] : args[2], intMemo, boolMemo, visits);
            }
        } else if (expr.isUMinus()) {
            BigInteger v = evalConstInt(expr.getArgs()[0], intMemo, boolMemo, visits);
            if (v != null) result = v.negate();
        } else if (expr.isAdd()) {
            BigInteger acc = BigInteger.ZERO;
            boolean ok = true;
            for (Expr<?> arg : expr.getArgs()) {
                BigInteger v = evalConstInt(arg, intMemo, boolMemo, visits);
                if (v == null) { ok = false; break; }
                acc = acc.add(v);
                if (acc.bitLength() > MAX_CONST_EVAL_BITS) { ok = false; break; }
            }
            if (ok) result = acc;
        } else if (expr.isSub()) {
            Expr<?>[] args = expr.getArgs();
            if (args.length == 1) {
                BigInteger v = evalConstInt(args[0], intMemo, boolMemo, visits);
                if (v != null) result = v.negate();
            } else if (args.length >= 2) {
                BigInteger acc = evalConstInt(args[0], intMemo, boolMemo, visits);
                boolean ok = acc != null;
                for (int i = 1; ok && i < args.length; i++) {
                    BigInteger v = evalConstInt(args[i], intMemo, boolMemo, visits);
                    if (v == null) { ok = false; break; }
                    acc = acc.subtract(v);
                    if (acc.bitLength() > MAX_CONST_EVAL_BITS) { ok = false; break; }
                }
                if (ok) result = acc;
            }
        } else if (expr.isMul()) {
            BigInteger acc = BigInteger.ONE;
            boolean ok = true;
            for (Expr<?> arg : expr.getArgs()) {
                BigInteger v = evalConstInt(arg, intMemo, boolMemo, visits);
                if (v == null) { ok = false; break; }
                acc = acc.multiply(v);
                if (acc.bitLength() > MAX_CONST_EVAL_BITS) { ok = false; break; }
            }
            if (ok) result = acc;
        } else if (expr.isIDiv()) {
            Expr<?>[] args = expr.getArgs();
            BigInteger a = evalConstInt(args[0], intMemo, boolMemo, visits);
            BigInteger b = evalConstInt(args[1], intMemo, boolMemo, visits);
            if (a != null && b != null && b.signum() != 0) {
                result = smtIntDiv(a, b);
            }
        } else if (expr.isModulus()) {
            Expr<?>[] args = expr.getArgs();
            BigInteger a = evalConstInt(args[0], intMemo, boolMemo, visits);
            BigInteger b = evalConstInt(args[1], intMemo, boolMemo, visits);
            if (a != null && b != null && b.signum() != 0) {
                result = a.subtract(b.multiply(smtIntDiv(a, b)));
            }
        }
        if (result != null && result.bitLength() > MAX_CONST_EVAL_BITS) result = null;
        intMemo.put(id, result);
        return result;
    }

    /** Exact SMT-LIB2 Euclidean integer division (div a b) for b != 0. */
    private static BigInteger smtIntDiv(BigInteger a, BigInteger b) {
        BigInteger[] qr = a.divideAndRemainder(b);
        BigInteger q = qr[0], r = qr[1];
        if (r.signum() < 0) {
            q = b.signum() > 0 ? q.subtract(BigInteger.ONE) : q.add(BigInteger.ONE);
        }
        return q;
    }

    private Boolean evalConstBool(BoolExpr expr, Map<Integer, BigInteger> intMemo,
            Map<Integer, Boolean> boolMemo, int[] visits) {
        if (expr.isTrue()) return Boolean.TRUE;
        if (expr.isFalse()) return Boolean.FALSE;
        int id = expr.getId();
        if (boolMemo.containsKey(id)) return boolMemo.get(id);
        if (++visits[0] > MAX_CONST_EVAL_NODES) return null;
        Boolean result = null;
        if (expr.isNot()) {
            Boolean v = evalConstBool((BoolExpr) expr.getArgs()[0], intMemo, boolMemo, visits);
            if (v != null) result = !v;
        } else if (expr.isAnd()) {
            boolean sawUnknown = false;
            for (Expr<?> arg : expr.getArgs()) {
                Boolean v = evalConstBool((BoolExpr) arg, intMemo, boolMemo, visits);
                if (Boolean.FALSE.equals(v)) { result = Boolean.FALSE; sawUnknown = false; break; }
                if (v == null) sawUnknown = true;
            }
            if (result == null && !sawUnknown) result = Boolean.TRUE;
        } else if (expr.isOr()) {
            boolean sawUnknown = false;
            for (Expr<?> arg : expr.getArgs()) {
                Boolean v = evalConstBool((BoolExpr) arg, intMemo, boolMemo, visits);
                if (Boolean.TRUE.equals(v)) { result = Boolean.TRUE; sawUnknown = false; break; }
                if (v == null) sawUnknown = true;
            }
            if (result == null && !sawUnknown) result = Boolean.FALSE;
        } else if (expr.isXor()) {
            Expr<?>[] args = expr.getArgs();
            Boolean a = evalConstBool((BoolExpr) args[0], intMemo, boolMemo, visits);
            Boolean b = evalConstBool((BoolExpr) args[1], intMemo, boolMemo, visits);
            if (a != null && b != null) result = a ^ b;
        } else if (expr.isImplies()) {
            Expr<?>[] args = expr.getArgs();
            Boolean a = evalConstBool((BoolExpr) args[0], intMemo, boolMemo, visits);
            if (Boolean.FALSE.equals(a)) {
                result = Boolean.TRUE;
            } else if (Boolean.TRUE.equals(a)) {
                result = evalConstBool((BoolExpr) args[1], intMemo, boolMemo, visits);
            }
        } else if (expr.isEq()) {
            Expr<?>[] args = expr.getArgs();
            if (args[0].isInt() && args[1].isInt()) {
                BigInteger a = evalConstInt(args[0], intMemo, boolMemo, visits);
                BigInteger b = evalConstInt(args[1], intMemo, boolMemo, visits);
                if (a != null && b != null) result = a.equals(b);
            } else if (args[0].isBool() && args[1].isBool()) {
                Boolean a = evalConstBool((BoolExpr) args[0], intMemo, boolMemo, visits);
                Boolean b = evalConstBool((BoolExpr) args[1], intMemo, boolMemo, visits);
                if (a != null && b != null) result = a.equals(b);
            }
        } else if (expr.isLT() || expr.isLE() || expr.isGT() || expr.isGE()) {
            Expr<?>[] args = expr.getArgs();
            if (args[0].isInt() && args[1].isInt()) {
                BigInteger a = evalConstInt(args[0], intMemo, boolMemo, visits);
                BigInteger b = evalConstInt(args[1], intMemo, boolMemo, visits);
                if (a != null && b != null) {
                    int cmp = a.compareTo(b);
                    if (expr.isLT()) result = cmp < 0;
                    else if (expr.isLE()) result = cmp <= 0;
                    else if (expr.isGT()) result = cmp > 0;
                    else result = cmp >= 0;
                }
            }
        }
        boolMemo.put(id, result);
        return result;
    }

    private MonotonicLookup extractMonotonicLookup(Value v) {
        Value compacted = encoder.compact(v);
        if (compacted.terms().isEmpty()) return null;
        if (compacted.terms().size() == 1 && isAlwaysAliveGuard(compacted.terms().getFirst().active())) {
            Long c = pinnedValue(compacted.terms().getFirst().value());
            return c == null ? null : new MonotonicLookup(null, null, c);
        }
        Expr<?> sharedKey = null;
        TreeMap<Long, Long> table = new TreeMap<>();
        for (Term t : compacted.terms()) {
            Long val = pinnedValue(t.value());
            if (val == null) return null;
            Map<Expr<?>, IntNum> eqs = new LinkedHashMap<>();
            if (!onlyAlwaysAliveAndConstantEqs(t.active(), eqs) || eqs.size() != 1) return null;
            var entry = eqs.entrySet().iterator().next();
            if (entry.getValue().getBigInteger().bitLength() > 62) return null;
            Expr<?> key = entry.getKey();
            long id = entry.getValue().getInt64();
            if (sharedKey == null) sharedKey = key;
            else if (!sharedKey.equals(key)) return null;
            if (table.put(id, val) != null) return null;
        }
        if (sharedKey == null) return null;
        Slot keySlot = slotByRef.get(sharedKey);
        if (keySlot == null || keySlot.kind() != Kind.OBJECT || !alwaysAlive(keySlot)) return null;
        Ir.RefDecl ref = slots.reference(keySlot.declaration());
        if (ref == null) return null;
        Ir.ClaferDecl target = slots.declarations.get(ref.target().text());
        if (target == null) return null;
        List<Slot> targetExtent = slots.extent(target);
        if (targetExtent.isEmpty()) return null;
        // Every possible live target of keySlot must be present in the lookup table,
        // ensuring the lookup can never fall through to the empty-set default 0.
        for (Slot targetSlot : targetExtent) {
            if (!table.containsKey((long) targetSlot.id())) return null;
        }
        return new MonotonicLookup(keySlot, table, null);
    }

    private boolean onlyAlwaysAliveAndConstantEqs(BoolExpr expr, Map<Expr<?>, IntNum> eqs) {
        if (expr.isTrue()) return true;
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) if (!onlyAlwaysAliveAndConstantEqs((BoolExpr) arg, eqs)) return false;
            return true;
        }
        if (expr.isEq()) {
            Expr<?>[] args = expr.getArgs();
            if (args[0] instanceof IntNum n && !(args[1] instanceof IntNum)) {
                IntNum prev = eqs.put(args[1], n);
                return prev == null || prev.equals(n);
            }
            if (args[1] instanceof IntNum n && !(args[0] instanceof IntNum)) {
                IntNum prev = eqs.put(args[0], n);
                return prev == null || prev.equals(n);
            }
            return false;
        }
        return isAlwaysAliveGuard(expr);
    }

    private void collectConstantEqualities(Expr<?> expr, Map<Expr<?>, IntNum> out) {
        if (expr.isAnd()) {
            for (Expr<?> arg : expr.getArgs()) collectConstantEqualities(arg, out);
        } else if (expr.isEq()) {
            Expr<?>[] args = expr.getArgs();
            if (args[0] instanceof IntNum n && !(args[1] instanceof IntNum)) out.put(args[1], n);
            else if (args[1] instanceof IntNum n && !(args[0] instanceof IntNum)) out.put(args[0], n);
        }
    }

    private Expr<?> rewriteExpr(Expr<?> expr, Map<Integer, Expr<?>> memo) {
        int id = expr.getId();
        Expr<?> hit = memo.get(id);
        if (hit != null) return hit;
        if ((memo.size() & 255) == 0) EncodingBudget.check();
        if (expr instanceof BoolExpr b) {
            BoolExpr direct = searchRewrites.get(b);
            if (direct != null) { memo.put(id, direct); return direct; }
            if (b.isAnd()) {
                Expr<?>[] args = b.getArgs();
                List<BoolExpr> out = new ArrayList<>(args.length);
                boolean changed = false;
                for (Expr<?> arg : args) {
                    BoolExpr next = (BoolExpr) rewriteExpr(arg, memo);
                    if (next.getId() != arg.getId()) changed = true;
                    out.add(next);
                }
                BoolExpr res = changed ? encoder.all(out) : b;
                memo.put(id, res);
                return res;
            }
            if (b.isOr()) {
                Expr<?>[] args = b.getArgs();
                List<BoolExpr> out = new ArrayList<>(args.length);
                boolean changed = false;
                for (Expr<?> arg : args) {
                    BoolExpr next = (BoolExpr) rewriteExpr(arg, memo);
                    if (next.getId() != arg.getId()) changed = true;
                    out.add(next);
                }
                BoolExpr res = changed ? encoder.any(out) : b;
                memo.put(id, res);
                return res;
            }
            if (b.isNot()) {
                Expr<?> arg = b.getArgs()[0];
                BoolExpr next = (BoolExpr) rewriteExpr(arg, memo);
                BoolExpr res = next.getId() == arg.getId() ? b : encoder.not1(next);
                memo.put(id, res);
                return res;
            }
            if (b.isImplies()) {
                Expr<?>[] args = b.getArgs();
                BoolExpr lhs = (BoolExpr) rewriteExpr(args[0], memo);
                if (lhs.isFalse()) { memo.put(id, ctx.mkTrue()); return ctx.mkTrue(); }
                BoolExpr rhs = (BoolExpr) rewriteExpr(args[1], memo);
                BoolExpr res = lhs.isTrue() ? rhs : rhs.isTrue() ? ctx.mkTrue() : rhs.isFalse() ? encoder.not1(lhs)
                        : (lhs.getId() == args[0].getId() && rhs.getId() == args[1].getId()) ? b : ctx.mkImplies(lhs, rhs);
                memo.put(id, res);
                return res;
            }
            if (b.isIff() || b.isEq()) {
                Expr<?>[] args = b.getArgs();
                if (args.length == 2 && args[0] instanceof BoolExpr) {
                    BoolExpr lhs = (BoolExpr) rewriteExpr(args[0], memo);
                    BoolExpr rhs = (BoolExpr) rewriteExpr(args[1], memo);
                    BoolExpr res = lhs.isTrue() ? rhs : rhs.isTrue() ? lhs
                            : lhs.isFalse() ? encoder.not1(rhs) : rhs.isFalse() ? encoder.not1(lhs)
                            : (lhs.getId() == args[0].getId() && rhs.getId() == args[1].getId()) ? b : ctx.mkIff(lhs, rhs);
                    memo.put(id, res);
                    return res;
                }
            }
            if (b.isXor()) {
                Expr<?>[] args = b.getArgs();
                BoolExpr lhs = (BoolExpr) rewriteExpr(args[0], memo);
                BoolExpr rhs = (BoolExpr) rewriteExpr(args[1], memo);
                BoolExpr res = lhs.isFalse() ? rhs : rhs.isFalse() ? lhs
                        : lhs.isTrue() ? encoder.not1(rhs) : rhs.isTrue() ? encoder.not1(lhs)
                        : (lhs.getId() == args[0].getId() && rhs.getId() == args[1].getId()) ? b : ctx.mkXor(lhs, rhs);
                memo.put(id, res);
                return res;
            }
            if (b.isITE()) {
                Expr<?>[] args = b.getArgs();
                BoolExpr cond = (BoolExpr) rewriteExpr(args[0], memo);
                if (cond.isTrue()) { Expr<?> t = rewriteExpr(args[1], memo); memo.put(id, t); return t; }
                if (cond.isFalse()) { Expr<?> f = rewriteExpr(args[2], memo); memo.put(id, f); return f; }
                BoolExpr t = (BoolExpr) rewriteExpr(args[1], memo);
                BoolExpr f = (BoolExpr) rewriteExpr(args[2], memo);
                BoolExpr res = t.getId() == f.getId() ? t
                        : (cond.getId() == args[0].getId() && t.getId() == args[1].getId() && f.getId() == args[2].getId())
                        ? b : (BoolExpr) ctx.mkITE(cond, t, f);
                memo.put(id, res);
                return res;
            }
        }
        memo.put(id, expr);
        return expr;
    }
}
