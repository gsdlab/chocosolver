package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import java.math.BigInteger;
import org.clafer.frontend.BitVec;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Scopes;

/** Candidate identities have a fixed parent. Scopes bound the entire declaration extent. */
final class SlotAllocator {
    enum Kind { OBJECT, INTEGER, DECIMAL, REAL, DOUBLE, STRING, BITVEC, BOOLEAN }
    record Slot(int id, Ir.ClaferDecl declaration, Slot parent, BoolExpr alive, Expr<?> reference, Kind kind, int bitWidth) {
        Slot(int id, Ir.ClaferDecl declaration, Slot parent, BoolExpr alive, Expr<?> reference, Kind kind) {
            this(id, declaration, parent, alive, reference, kind, 0);
        }
    }

    final Map<String, Ir.ClaferDecl> declarations = new LinkedHashMap<>();
    final Map<String, String> parents = new LinkedHashMap<>();
    final List<Slot> slots = new ArrayList<>();
    final Map<String, Long> scopes;
    final Slot root;
    final boolean temporal;
    final boolean fixedIdentities;
    final Set<Integer> staticIds = new HashSet<>();
    private final Map<Ir.ClaferDecl, List<Ir.ClaferDecl>> hierarchies = new IdentityHashMap<>();
    private final Map<Ir.ClaferDecl, List<Slot>> extents = new IdentityHashMap<>();
    private final Map<Ir.ClaferDecl, Integer> declOrder = new IdentityHashMap<>();
    private final Map<String, List<Ir.ClaferDecl>> declaredChildren = new HashMap<>();
    private final Map<Ir.ClaferDecl, List<Ir.ClaferDecl>> concreteChildrenCache = new IdentityHashMap<>();
    private final List<List<Slot>> childrenById = new ArrayList<>();
    private final Map<Ir.ClaferDecl, Long> capacities = new IdentityHashMap<>();
    private final Map<Ir.ClaferDecl, Boolean> referenceLeaves = new IdentityHashMap<>();
    private final Context ctx;
    private final int maxSlots;
    private final int state;
    private final SlotAllocator first;
    private final Set<String> staticNames;

    SlotAllocator(Context ctx, Ir.Model model, Scopes scopes, Z3Options options) {
        this(ctx, model, scopes, options, false, 0, null, Set.of());
    }

    SlotAllocator(Context ctx, Ir.Model model, Scopes scopes, Z3Options options, boolean temporal,
            int state, SlotAllocator first, Set<String> staticNames) {
        this.ctx = ctx;
        this.temporal = temporal; this.state = state; this.first = first; this.staticNames = staticNames;
        this.fixedIdentities = first == null ? SymmetryBreaking.fixedIdentities(model) : first.fixedIdentities;
        this.maxSlots = options.maxSlots();
        this.scopes = new LinkedHashMap<>(scopes.clafers());
        this.scopes.putAll(options.scopes());
        collect(model.elements(), null);
        // Check inheritance cycles even when there are no candidate parents.
        for (Ir.ClaferDecl d : declarations.values()) {
            Ir.RefDecl selected = reference(d);
            if (selected == null) continue;
            for (Ir.ClaferDecl ancestor : hierarchy(d)) if (ancestor.ref().isPresent()) {
                String child = selected.target().text(), parent = ancestor.ref().get().target().text();
                Kind c = kind(child), p = kind(parent);
                boolean compatible = child.equals(parent) || c == p && c != Kind.OBJECT && c != Kind.BITVEC
                        || c == Kind.INTEGER && (p == Kind.DECIMAL || p == Kind.DOUBLE || p == Kind.REAL)
                        || (c == Kind.DECIMAL || c == Kind.DOUBLE) && p == Kind.REAL
                        || c == Kind.OBJECT && p == Kind.OBJECT && declarations.containsKey(child)
                            && declarations.containsKey(parent) && isA(declarations.get(child), declarations.get(parent));
                if (!compatible) throw new UnsupportedModel(d.span(), "incompatible reference refinement from " + parent + " to " + child);
            }
        }
        root = new Slot(0, null, null, ctx.mkTrue(), null, Kind.OBJECT);
        childrenById.add(new ArrayList<>());
        checkAllocationSize();
        allocate(root, new HashMap<>());
    }

    private void collect(List<Ir.Element> elements, String parent) {
        for (Ir.Element element : elements) {
            if (element instanceof Ir.ClaferDecl d) {
                declarations.put(d.name().text(), d);
                parents.put(d.name().text(), parent);
                declOrder.put(d, declOrder.size());
                declaredChildren.computeIfAbsent(parent == null ? "" : parent, k -> new ArrayList<>()).add(d);
                collect(d.elements(), d.name().text());
            }
        }
    }

    boolean isA(Ir.ClaferDecl concrete, Ir.ClaferDecl type) {
        if (concrete == type) return true;
        for (Ir.ClaferDecl ancestor : hierarchy(concrete)) if (ancestor == type) return true;
        return false;
    }

    List<Ir.ClaferDecl> hierarchy(Ir.ClaferDecl d) {
        return hierarchies.computeIfAbsent(d, this::buildHierarchy);
    }
    private List<Ir.ClaferDecl> buildHierarchy(Ir.ClaferDecl d) {
        if (d.superName().isEmpty()) return List.of(d);
        List<Ir.ClaferDecl> out = new ArrayList<>();
        Set<String> seen = new HashSet<>();
        while (d != null) {
            if (!seen.add(d.name().text())) throw new UnsupportedModel(d.span(), "cyclic inheritance");
            out.add(d);
            d = d.superName().map(n -> declarations.get(n.text())).orElse(null);
        }
        return out;
    }

    Ir.RefDecl reference(Ir.ClaferDecl d) {
        for (Ir.ClaferDecl type : hierarchy(d)) if (type.ref().isPresent()) return type.ref().get();
        return null;
    }

    /** Sibling reference heads whose only observable data are presence and target. */
    boolean interchangeableReferenceLeaves(Ir.ClaferDecl d) {
        return referenceLeaves.computeIfAbsent(d, declaration -> {
            if (temporal || fixedIdentities || declaration.isAbstract()) return false;
            Ir.RefDecl ref = reference(declaration);
            if (ref == null || kind(ref.target().text()) != Kind.OBJECT || !concreteChildren(declaration).isEmpty())
                return false;
            for (Ir.ClaferDecl source : declarations.values()) {
                // An extent mixing declaration types cannot be freely reordered.
                if (source != declaration && isA(source, declaration)) return false;
                Ir.RefDecl incoming = reference(source);
                if (incoming == null || kind(incoming.target().text()) != Kind.OBJECT) continue;
                Ir.ClaferDecl target = declarations.get(incoming.target().text());
                if (target != null && isA(declaration, target)) return false;
            }
            return true;
        });
    }

    static Kind kind(String target) {
        return switch (target) {
            case "int", "integer" -> Kind.INTEGER;
            case "decimal" -> Kind.DECIMAL;
            case "real" -> Kind.REAL;
            case "double" -> Kind.DOUBLE;
            case "string" -> Kind.STRING;
            default -> BitVec.isTypeName(target) ? Kind.BITVEC : Kind.OBJECT;
        };
    }

    static int bitWidth(String target) {
        return BitVec.parseWidth(target).orElse(0);
    }

    boolean under(Ir.ClaferDecl child, Slot parent) {
        String declared = parents.get(child.name().text());
        return declared == null ? parent == root
                : parent != root && isA(parent.declaration(), declarations.get(declared));
    }

    private List<Ir.ClaferDecl> concreteChildren(Slot parent) {
        return concreteChildren(parent.declaration());
    }

    private List<Ir.ClaferDecl> concreteChildren(Ir.ClaferDecl parent) {
        if (parent == null) {
            List<Ir.ClaferDecl> top = declaredChildren.getOrDefault("", List.of());
            List<Ir.ClaferDecl> out = new ArrayList<>();
            for (Ir.ClaferDecl d : top) if (!d.isAbstract()) out.add(d);
            return out;
        }
        return concreteChildrenCache.computeIfAbsent(parent, decl -> {
            List<Ir.ClaferDecl> h = hierarchy(decl);
            if (h.size() == 1) {
                List<Ir.ClaferDecl> direct = declaredChildren.get(decl.name().text());
                if (direct == null) return List.of();
                List<Ir.ClaferDecl> out = new ArrayList<>(direct.size());
                for (Ir.ClaferDecl d : direct) if (!d.isAbstract()) out.add(d);
                return out;
            }
            List<Ir.ClaferDecl> out = new ArrayList<>();
            for (Ir.ClaferDecl ancestor : h) {
                List<Ir.ClaferDecl> direct = declaredChildren.get(ancestor.name().text());
                if (direct != null) for (Ir.ClaferDecl d : direct) if (!d.isAbstract()) out.add(d);
            }
            if (out.size() > 1) out.sort(Comparator.comparingInt(declOrder::get));
            return out;
        });
    }

    /** Exact preflight for acyclic effective containment, without materializing candidates. */
    private void checkAllocationSize() {
        Map<Ir.ClaferDecl, Integer> incoming = new IdentityHashMap<>();
        Map<Ir.ClaferDecl, BigInteger> counts = new IdentityHashMap<>();
        Deque<Ir.ClaferDecl> pending = new ArrayDeque<>();
        for (Ir.ClaferDecl d : concreteChildren(root)) if (capacity(d) > 0) {
            incoming.put(d, 0);
            counts.put(d, BigInteger.valueOf(capacity(d)));
            pending.add(d);
        }
        while (!pending.isEmpty()) {
            EncodingBudget.check();
            Ir.ClaferDecl d = pending.remove();
            for (Ir.ClaferDecl child : concreteChildren(d)) if (capacity(child) > 0) {
                if (!incoming.containsKey(child)) { incoming.put(child, 0); pending.add(child); }
                incoming.merge(child, 1, Integer::sum);
            }
        }
        // Preserve declaration order for deterministic diagnostics.
        for (Ir.ClaferDecl d : declarations.values())
            if (incoming.getOrDefault(d, -1) == 0) pending.add(d);
        int visited = 0;
        while (!pending.isEmpty()) {
            EncodingBudget.check();
            Ir.ClaferDecl d = pending.remove();
            ++visited;
            BigInteger count = counts.getOrDefault(d, BigInteger.ZERO);
            for (Ir.ClaferDecl child : concreteChildren(d)) if (capacity(child) > 0) {
                counts.merge(child, count.multiply(BigInteger.valueOf(capacity(child))), BigInteger::add);
                if (incoming.merge(child, -1, Integer::sum) == 0) pending.add(child);
            }
        }
        // Recursive containment is unfolded to the identity scopes by allocate().
        // Its incremental guard remains a lower bound, not a misleading exact total.
        if (visited != incoming.size()) return;
        BigInteger total = counts.values().stream().reduce(BigInteger.ZERO, BigInteger::add);
        if (total.compareTo(BigInteger.valueOf(maxSlots)) <= 0) return;
        List<Ir.ClaferDecl> largest = new ArrayList<>();
        for (Ir.ClaferDecl d : declarations.values()) if (counts.containsKey(d)) largest.add(d);
        largest.sort(Comparator.comparing((Ir.ClaferDecl d) -> counts.get(d)).reversed());
        String contributors = largest.stream().limit(3)
                .map(d -> d.name().text() + "=" + counts.get(d)).collect(java.util.stream.Collectors.joining(", "));
        throw new IllegalArgumentException("Z3 allocation needs " + total + " candidate slots (maxSlots=" + maxSlots
                + "). Largest contributors: " + contributors + ". Raise --z3-max-slots to at least " + total
                + " or lower the scopes.");
    }

    private void allocate(Slot parent, Map<String, Integer> path) {
        EncodingBudget.check();
        List<Slot> parentChildren = childrenById.get(parent.id());
        for (Ir.ClaferDecl d : concreteChildren(parent)) {
            String uid = d.name().text();
            int depthCount = path.getOrDefault(uid, 0);
            long scope = scopes.getOrDefault(uid, 1L);
            if (depthCount >= scope) continue;
            long size = capacity(d);
            if (size > maxSlots - slots.size()) throw slotLimit(d, size);
            Ir.RefDecl ref = reference(d);
            Kind kind = ref == null ? Kind.OBJECT : kind(ref.target().text());
            int bitWidth = ref == null ? 0 : bitWidth(ref.target().text());
            for (int i = 0; i < size; i++) {
                if (slots.size() >= maxSlots) throw slotLimit(d, size - i);
                int id = slots.size() + 1;
                boolean shared = temporal && staticNames.contains(uid) && (parent == root || staticIds.contains(parent.id()));
                if (shared) staticIds.add(id);
                String suffix = temporal ? "@" + state : "";
                Expr<?> value = ref == null ? null : switch (kind) {
                    case INTEGER, DECIMAL, OBJECT -> ctx.mkIntConst("ref!" + id + suffix);
                    case REAL -> ctx.mkRealConst("ref!" + id + suffix);
                    case DOUBLE -> ctx.mkConst("ref!" + id + suffix, ctx.mkFPSort64());
                    case STRING -> ctx.mkConst("ref!" + id + suffix, ctx.mkStringSort());
                    case BITVEC -> ctx.mkBVConst("ref!" + id + suffix, bitWidth);
                    case BOOLEAN -> throw new IllegalStateException();
                };
                Slot original = shared && first != null ? first.slots.get(id - 1) : null;
                Slot slot = new Slot(id, d, parent, original == null ? ctx.mkBoolConst("alive!" + id + suffix) : original.alive(),
                        original == null ? value : original.reference(), kind, bitWidth);
                slots.add(slot);
                childrenById.add(new ArrayList<>());
                parentChildren.add(slot);
                for (Ir.ClaferDecl ancestor : hierarchy(d))
                    extents.computeIfAbsent(ancestor, k -> new ArrayList<>(1)).add(slot);
                path.put(uid, depthCount + 1);
                allocate(slot, path);
                if (depthCount == 0) path.remove(uid);
                else path.put(uid, depthCount);
            }
        }
    }

    private long capacity(Ir.ClaferDecl d) {
        return capacities.computeIfAbsent(d, declaration -> {
            long size = scopes.getOrDefault(declaration.name().text(), 1L);
            // Temporal bounds constrain simultaneous population, not all identities
            // that can appear during a trace. Keep their existing allocation domain.
            if (temporal) return size;
            if (!declaration.card().isUnbounded()) size = Math.min(size, declaration.card().high());
            // Constant tables address positions in the allocated extent. Preserve
            // their original slot layout, including currently absent candidates.
            if (fixedIdentities) return size;
            for (Ir.ClaferDecl type : hierarchy(declaration)) {
                size = Math.min(size, scopes.getOrDefault(type.name().text(), 1L));
                if (type.ref().isEmpty()) continue;
                Ir.RefDecl ref = type.ref().get();
                if (kind(ref.target().text()) != Kind.OBJECT) continue;
                Ir.ClaferDecl target = declarations.get(ref.target().text());
                if (target == null) continue; // The structural encoder reports the unsupported target.
                long targetScope = scopes.getOrDefault(target.name().text(), 1L);
                // A set reference is injective among siblings. An empty target also
                // rules out bag references. These bounds already follow from the
                // global target scope and the existing live-reference constraints.
                if (ref.isSet() || targetScope == 0) size = Math.min(size, targetScope);
            }
            return size;
        });
    }

    private IllegalArgumentException slotLimit(Ir.ClaferDecl declaration, long additional) {
        var required = java.math.BigInteger.valueOf(additional).add(java.math.BigInteger.valueOf(slots.size()));
        return new IllegalArgumentException(declaration.span().line() + ":" + declaration.span().column()
                + ": Z3 allocation for " + declaration.name().text() + " needs at least " + required
                + " candidate slots (maxSlots=" + maxSlots + "). Raise --z3-max-slots or lower the scopes.");
    }

    List<Slot> childrenOf(Slot parent) {
        return childrenById.get(parent.id());
    }

    List<Slot> validParents(Ir.ClaferDecl d) {
        String declared = parents.get(d.name().text());
        return declared == null ? List.of(root) : extent(declarations.get(declared));
    }

    List<Slot> extent(Ir.ClaferDecl d) {
        return extents.getOrDefault(d, List.of());
    }
}
