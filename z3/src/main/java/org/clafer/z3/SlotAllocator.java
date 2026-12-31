package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import java.util.function.ToLongFunction;
import java.math.BigInteger;
import org.clafer.frontend.BitVec;
import org.clafer.frontend.Diagnostic;
import org.clafer.frontend.ExplicitParser;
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

    /**
     * Pure-Java declaration, inheritance, reference, and scope metadata extracted from {@link Ir.Model}
     * without allocating any native Z3 objects or candidate slots.
     */
    static final class Metadata {
        final Map<String, Ir.ClaferDecl> declarations = new LinkedHashMap<>();
        final Map<String, String> parents = new LinkedHashMap<>();
        final Map<String, Long> scopes;
        final boolean fixedIdentities;
        private final Ir.Model model;
        private final Map<Ir.ClaferDecl, List<Ir.ClaferDecl>> hierarchies = new IdentityHashMap<>();
        private final Map<Ir.ClaferDecl, Integer> declOrder = new IdentityHashMap<>();
        private final Map<String, List<Ir.ClaferDecl>> declaredChildren = new HashMap<>();
        private final Map<Ir.ClaferDecl, List<Ir.ClaferDecl>> concreteChildrenCache = new IdentityHashMap<>();
        private final Map<Ir.ClaferDecl, BigInteger> minInitLive = new IdentityHashMap<>();
        private final Set<String> initialNames = new HashSet<>();
        private final Map<Ir.ClaferDecl, Long> temporalBaseCapacities = new IdentityHashMap<>();
        private boolean temporalBoundsComputed;

        Metadata(Ir.Model model, Scopes scopes, Z3Options options) {
            this.model = model;
            List<Diagnostic> nameDiagnostics = ExplicitParser.validateDeclarationNames(model);
            if (!nameDiagnostics.isEmpty()) {
                throw new IllegalArgumentException(String.join("\n",
                        nameDiagnostics.stream().map(Diagnostic::toString).toList()));
            }
            this.fixedIdentities = SymmetryBreaking.fixedIdentities(model);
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
        }

        private void ensureTemporalBounds() {
            if (temporalBoundsComputed) return;
            temporalBoundsComputed = true;
            if (!fixedIdentities) {
                collectInitials(model.elements(), null);
                computeMinInitLive();
            }
        }

        /** Only the generated, parent-attached initial-presence constraint supplies a bound. */
        private void collectInitials(List<Ir.Element> elements, String parent) {
            for (Ir.Element element : elements) {
                if (element instanceof Ir.ClaferDecl d) collectInitials(d.elements(), d.name().text());
                if (!(element instanceof Ir.Constraint c)
                        || c.origin().isEmpty() || !c.origin().get().construct().equals("initial")
                        || !(c.exp() instanceof Ir.Anchor a) || !a.initially()
                        || !(a.body() instanceof Ir.QuantifiedSet q) || q.quantifier() != Ir.Quantifier.SOME) continue;
                Ir.Exp set = q.set();
                if (parent != null && set instanceof Ir.Join j && j.left() instanceof Ir.This) set = j.right();
                else if (parent != null) continue;
                if (set instanceof Ir.NameExp n && declarations.containsKey(n.name())
                        && Objects.equals(parents.get(n.name()), parent)) initialNames.add(n.name());
            }
        }

        private long initialLower(Ir.ClaferDecl d) {
            return Math.max(d.card().low(), initialNames.contains(d.name().text()) ? 1 : 0);
        }

        /**
         * Conservative t=0 population bounds, following minInitLiveTable in
         * clafer-compiler-lean's Backend/Alloy/Behavioral/Full/StaticFinality.lean.
         * Synchronous, bounded iteration cannot assume a cyclic obligation is live.
         * Direct subtype extents are disjoint; take their sum, not all descendants.
         */
        private void computeMinInitLive() {
            BigInteger cap = BigInteger.valueOf(scopes.values().stream().mapToLong(Long::longValue)
                    .max().orElse(1L)).add(BigInteger.ONE);
            for (int round = 0; round < declarations.size(); round++) {
                EncodingBudget.check();
                Map<Ir.ClaferDecl, BigInteger> subtypeCounts = new IdentityHashMap<>();
                for (Ir.ClaferDecl d : declarations.values()) d.superName().ifPresent(name -> {
                    Ir.ClaferDecl type = declarations.get(name.text());
                    if (type != null) subtypeCounts.merge(type, minInitLive.getOrDefault(d, BigInteger.ZERO), BigInteger::add);
                });
                Map<Ir.ClaferDecl, BigInteger> next = new IdentityHashMap<>();
                boolean changed = false;
                for (Ir.ClaferDecl d : declarations.values()) {
                    String parent = parents.get(d.name().text());
                    BigInteger parentCount = parent == null ? BigInteger.ONE
                            : minInitLive.getOrDefault(declarations.get(parent), BigInteger.ZERO);
                    BigInteger old = minInitLive.getOrDefault(d, BigInteger.ZERO);
                    BigInteger lower = old.max(parentCount.multiply(BigInteger.valueOf(initialLower(d))))
                            .max(subtypeCounts.getOrDefault(d, BigInteger.ZERO)).min(cap);
                    next.put(d, lower);
                    changed |= !lower.equals(old);
                }
                minInitLive.putAll(next);
                if (!changed) break;
            }
        }

        long temporalBaseCapacity(Ir.ClaferDecl declaration) {
            ensureTemporalBounds();
            return temporalBaseCapacities.computeIfAbsent(declaration, d -> {
                long size = scopes.getOrDefault(d.name().text(), 1L);
                // Explicit atom positions require the original extent layout.
                if (fixedIdentities) return size;
                String parent = parents.get(d.name().text());
                BigInteger parentsLive = parent == null ? BigInteger.ONE
                        : minInitLive.getOrDefault(declarations.get(parent), BigInteger.ZERO);
                long lower = initialLower(d);
                BigInteger required = parentsLive.multiply(BigInteger.valueOf(lower));
                // T1 reserves at least lower identities for each other initial parent,
                // even after it dies. This also bounds parents first born later.
                // See pigeonhole_capacity_le in clafer-semantics/Clafer/Behavioral/CapacityBounds.lean.
                if (lower > 0 && parentsLive.compareTo(BigInteger.ONE) > 0
                        && required.compareTo(BigInteger.valueOf(size)) <= 0)
                    size -= parentsLive.subtract(BigInteger.ONE).multiply(BigInteger.valueOf(lower)).longValueExact();
                return size;
            });
        }

        long temporalCapacity(AllocationType type) {
            Ir.ClaferDecl d = declarations.get(type.uid());
            long size = temporalBaseCapacity(d);
            // final_staticParent_capacity_le (clafer-semantics/Clafer/Behavioral/CapacityBounds.lean).
            if (type.shared() && !fixedIdentities && !d.card().isUnbounded()) size = Math.min(size, d.card().high());
            return size;
        }

        private void collect(List<Ir.Element> elements, String parent) {
            for (Ir.Element element : elements) {
                if (element instanceof Ir.ClaferDecl d) {
                    if (declarations.containsKey(d.name().text())) {
                        throw new IllegalArgumentException(d.name().span().format(
                                "A clafer named " + d.name().text() + " is already declared"));
                    }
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

        List<Ir.ClaferDecl> concreteChildren(Ir.ClaferDecl parent) {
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

        /**
         * Exact preflight for acyclic effective containment, without materializing candidates.
         * Returns {@code true} if the effective containment graph is acyclic and fits within
         * {@code maxSlots}, or {@code false} if recursive containment is present.
         */
        boolean checkAllocationSize(int maxSlots, ToLongFunction<Ir.ClaferDecl> capacity) {
            Map<Ir.ClaferDecl, Integer> incoming = new IdentityHashMap<>();
            Map<Ir.ClaferDecl, BigInteger> counts = new IdentityHashMap<>();
            Deque<Ir.ClaferDecl> pending = new ArrayDeque<>();
            for (Ir.ClaferDecl d : concreteChildren(null)) {
                long cap = capacity.applyAsLong(d);
                if (cap > 0) {
                    incoming.put(d, 0);
                    counts.put(d, BigInteger.valueOf(cap));
                    pending.add(d);
                }
            }
            while (!pending.isEmpty()) {
                EncodingBudget.check();
                Ir.ClaferDecl d = pending.remove();
                for (Ir.ClaferDecl child : concreteChildren(d)) if (capacity.applyAsLong(child) > 0) {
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
                for (Ir.ClaferDecl child : concreteChildren(d)) {
                    long cap = capacity.applyAsLong(child);
                    if (cap > 0) {
                        counts.merge(child, count.multiply(BigInteger.valueOf(cap)), BigInteger::add);
                        if (incoming.merge(child, -1, Integer::sum) == 0) pending.add(child);
                    }
                }
            }
            // Recursive containment is unfolded to the identity scopes incrementally.
            if (visited != incoming.size()) return false;
            BigInteger total = counts.values().stream().reduce(BigInteger.ZERO, BigInteger::add);
            if (total.compareTo(BigInteger.valueOf(maxSlots)) <= 0) return true;
            List<Ir.ClaferDecl> largest = new ArrayList<>();
            for (Ir.ClaferDecl d : declarations.values()) if (counts.containsKey(d)) largest.add(d);
            largest.sort(Comparator.comparing((Ir.ClaferDecl d) -> counts.get(d)).reversed());
            String contributors = largest.stream().limit(3)
                    .map(d -> d.name().text() + "=" + counts.get(d)).collect(java.util.stream.Collectors.joining(", "));
            throw new IllegalArgumentException("Z3 allocation needs " + total + " candidate slots (maxSlots=" + maxSlots
                    + "). Largest contributors: " + contributors + ". Raise --z3-max-slots to at least " + total
                    + " or lower the scopes.");
        }

        boolean checkTemporalAllocationSize(int maxSlots, Set<String> staticNames) {
            ensureTemporalBounds();
            Map<AllocationType, Integer> incoming = new LinkedHashMap<>();
            Map<AllocationType, BigInteger> counts = new HashMap<>();
            Deque<AllocationType> pending = new ArrayDeque<>();
            for (Ir.ClaferDecl d : concreteChildren(null)) {
                AllocationType type = new AllocationType(d.name().text(), staticNames.contains(d.name().text()));
                long cap = temporalCapacity(type);
                if (cap == 0) continue;
                incoming.put(type, 0);
                counts.put(type, BigInteger.valueOf(cap));
                pending.add(type);
            }
            while (!pending.isEmpty()) {
                EncodingBudget.check();
                AllocationType type = pending.remove();
                for (Ir.ClaferDecl child : concreteChildren(declarations.get(type.uid()))) {
                    AllocationType next = new AllocationType(child.name().text(),
                            type.shared() && staticNames.contains(child.name().text()));
                    if (temporalCapacity(next) == 0) continue;
                    if (!incoming.containsKey(next)) { incoming.put(next, 0); pending.add(next); }
                    incoming.merge(next, 1, Integer::sum);
                }
            }
            // Preserve declaration order for deterministic diagnostics.
            for (Ir.ClaferDecl d : declarations.values()) for (boolean shared : new boolean[]{false, true}) {
                AllocationType type = new AllocationType(d.name().text(), shared);
                if (incoming.getOrDefault(type, -1) == 0) pending.add(type);
            }
            int visited = 0;
            while (!pending.isEmpty()) {
                EncodingBudget.check();
                AllocationType type = pending.remove();
                ++visited;
                BigInteger count = counts.getOrDefault(type, BigInteger.ZERO);
                for (Ir.ClaferDecl child : concreteChildren(declarations.get(type.uid()))) {
                    AllocationType next = new AllocationType(child.name().text(),
                            type.shared() && staticNames.contains(child.name().text()));
                    long cap = temporalCapacity(next);
                    if (cap == 0) continue;
                    counts.merge(next, count.multiply(BigInteger.valueOf(cap)), BigInteger::add);
                    if (incoming.merge(next, -1, Integer::sum) == 0) pending.add(next);
                }
            }
            if (visited != incoming.size()) {
                checkRecursiveTemporalAllocationSize(null, true, new HashMap<>(), new int[1], maxSlots, staticNames);
                return false;
            }
            BigInteger total = counts.values().stream().reduce(BigInteger.ZERO, BigInteger::add);
            if (total.compareTo(BigInteger.valueOf(maxSlots)) <= 0) return true;
            Map<String, BigInteger> totals = new HashMap<>();
            counts.forEach((type, count) -> totals.merge(type.uid(), count, BigInteger::add));
            List<Ir.ClaferDecl> largest = new ArrayList<>();
            for (Ir.ClaferDecl d : declarations.values()) if (totals.containsKey(d.name().text())) largest.add(d);
            largest.sort(Comparator.comparing((Ir.ClaferDecl d) -> totals.get(d.name().text())).reversed());
            String contributors = largest.stream().limit(3)
                    .map(d -> d.name().text() + "=" + totals.get(d.name().text())).collect(java.util.stream.Collectors.joining(", "));
            throw new IllegalArgumentException("Z3 allocation needs " + total + " candidate slots (maxSlots=" + maxSlots
                    + "). Largest contributors: " + contributors + ". Raise --z3-max-slots to at least " + total
                    + " or lower the scopes.");
        }

        private void checkRecursiveTemporalAllocationSize(Ir.ClaferDecl parent, boolean staticParent,
                Map<String, Integer> path, int[] allocated, int maxSlots, Set<String> staticNames) {
            EncodingBudget.check();
            for (Ir.ClaferDecl d : concreteChildren(parent)) {
                String uid = d.name().text();
                int depthCount = path.getOrDefault(uid, 0);
                long scope = scopes.getOrDefault(uid, 1L);
                if (depthCount >= scope) continue;
                AllocationType type = new AllocationType(uid, staticParent && staticNames.contains(uid));
                long size = temporalCapacity(type);
                if (size > maxSlots - allocated[0]) throw slotLimit(d, size, allocated[0], maxSlots);
                for (long i = 0; i < size; i++) {
                    if (allocated[0] >= maxSlots) throw slotLimit(d, size - i, allocated[0], maxSlots);
                    allocated[0]++;
                    path.put(uid, depthCount + 1);
                    checkRecursiveTemporalAllocationSize(d, type.shared(), path, allocated, maxSlots, staticNames);
                    if (depthCount == 0) path.remove(uid);
                    else path.put(uid, depthCount);
                }
            }
        }

        static IllegalArgumentException slotLimit(Ir.ClaferDecl declaration, long additional, int currentSlots, int maxSlots) {
            var required = BigInteger.valueOf(additional).add(BigInteger.valueOf(currentSlots));
            return new IllegalArgumentException(declaration.span().line() + ":" + declaration.span().column()
                    + ": Z3 allocation for " + declaration.name().text() + " needs at least " + required
                    + " candidate slots (maxSlots=" + maxSlots + "). Raise --z3-max-slots or lower the scopes.");
        }

        /**
         * Exact equivalence to {@code slots.slots.stream().anyMatch(...)} for temporal allocation:
         * a concrete declaration receives at least one candidate slot iff it is reachable from
         * {@code root} through concrete declarations with positive effective capacity.
         */
        boolean hasUnboundedTemporalReference(boolean boundedIntegers, Set<String> staticNames) {
            ensureTemporalBounds();
            Set<AllocationType> visited = new HashSet<>();
            Deque<AllocationType> queue = new ArrayDeque<>();
            for (Ir.ClaferDecl d : concreteChildren(null)) {
                AllocationType type = new AllocationType(d.name().text(), staticNames.contains(d.name().text()));
                if (temporalCapacity(type) > 0 && visited.add(type)) queue.add(type);
            }
            while (!queue.isEmpty()) {
                AllocationType type = queue.remove();
                Ir.ClaferDecl d = declarations.get(type.uid());
                Ir.RefDecl ref = reference(d);
                if (ref != null) {
                    boolean unbounded = switch (kind(ref.target().text())) {
                        case INTEGER -> !boundedIntegers;
                        case DECIMAL, REAL, STRING, DOUBLE -> true;
                        case BITVEC -> bitWidth(ref.target().text()) > 8;
                        default -> false;
                    };
                    if (unbounded) return true;
                }
                for (Ir.ClaferDecl child : concreteChildren(d)) {
                    AllocationType next = new AllocationType(child.name().text(),
                            type.shared() && staticNames.contains(child.name().text()));
                    if (temporalCapacity(next) > 0 && visited.add(next)) queue.add(next);
                }
            }
            return false;
        }
    }

    final Metadata metadata;
    final Map<String, Ir.ClaferDecl> declarations;
    final Map<String, String> parents;
    final List<Slot> slots = new ArrayList<>();
    final Map<String, Long> scopes;
    final Slot root;
    final boolean temporal;
    final boolean fixedIdentities;
    final Set<Integer> staticIds = new HashSet<>();
    private final Map<Ir.ClaferDecl, List<Slot>> extents = new IdentityHashMap<>();
    private final List<List<Slot>> childrenById = new ArrayList<>();
    private final Map<Ir.ClaferDecl, Long> capacities = new IdentityHashMap<>();
    private final Map<Ir.ClaferDecl, Boolean> referenceLeaves = new IdentityHashMap<>();
    private final Context ctx;
    private final int maxSlots;
    private final int state;
    private final SlotAllocator first;
    private final Set<String> staticNames;

    SlotAllocator(Context ctx, Ir.Model model, Scopes scopes, Z3Options options) {
        this(ctx, model, scopes, options, false, 0, null, Set.of(), null);
    }

    SlotAllocator(Context ctx, Ir.Model model, Scopes scopes, Z3Options options, boolean temporal,
            int state, SlotAllocator first, Set<String> staticNames) {
        this(ctx, model, scopes, options, temporal, state, first, staticNames, null);
    }

    SlotAllocator(Context ctx, Ir.Model model, Scopes scopes, Z3Options options, boolean temporal,
            int state, SlotAllocator first, Set<String> staticNames, Metadata sharedMetadata) {
        this.ctx = ctx;
        this.temporal = temporal; this.state = state; this.first = first; this.staticNames = staticNames;
        this.maxSlots = options.maxSlots();
        this.metadata = sharedMetadata != null ? sharedMetadata
                : first != null ? first.metadata : new Metadata(model, scopes, options);
        this.fixedIdentities = metadata.fixedIdentities;
        this.declarations = metadata.declarations;
        this.parents = metadata.parents;
        this.scopes = metadata.scopes;
        root = new Slot(0, null, null, ctx.mkTrue(), null, Kind.OBJECT);
        childrenById.add(new ArrayList<>());
        if (first == null) {
            if (temporal) metadata.checkTemporalAllocationSize(maxSlots, staticNames);
            else metadata.checkAllocationSize(maxSlots, this::capacity);
        }
        allocate(root, new HashMap<>());
    }
    boolean isA(Ir.ClaferDecl concrete, Ir.ClaferDecl type) {
        return metadata.isA(concrete, type);
    }

    List<Ir.ClaferDecl> hierarchy(Ir.ClaferDecl d) {
        return metadata.hierarchy(d);
    }

    Ir.RefDecl reference(Ir.ClaferDecl d) {
        return metadata.reference(d);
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
        return metadata.concreteChildren(parent.declaration());
    }

    private List<Ir.ClaferDecl> concreteChildren(Ir.ClaferDecl parent) {
        return metadata.concreteChildren(parent);
    }

    record AllocationType(String uid, boolean shared) {}

    private AllocationType allocationType(Ir.ClaferDecl d, boolean staticParent) {
        return new AllocationType(d.name().text(), temporal && staticParent && staticNames.contains(d.name().text()));
    }

    private long capacity(AllocationType type) {
        return temporal ? metadata.temporalCapacity(type) : capacity(declarations.get(type.uid()));
    }

    private void allocate(Slot parent, Map<String, Integer> path) {
        EncodingBudget.check();
        List<Slot> parentChildren = childrenById.get(parent.id());
        for (Ir.ClaferDecl d : concreteChildren(parent)) {
            String uid = d.name().text();
            int depthCount = path.getOrDefault(uid, 0);
            long scope = scopes.getOrDefault(uid, 1L);
            if (depthCount >= scope) continue;
            AllocationType type = allocationType(d, parent == root || staticIds.contains(parent.id()));
            long size = capacity(type);
            if (size > maxSlots - slots.size()) throw slotLimit(d, size);
            Ir.RefDecl ref = reference(d);
            Kind kind = ref == null ? Kind.OBJECT : kind(ref.target().text());
            int bitWidth = ref == null ? 0 : bitWidth(ref.target().text());
            for (int i = 0; i < size; i++) {
                if (slots.size() >= maxSlots) throw slotLimit(d, size - i);
                int id = slots.size() + 1;
                boolean shared = type.shared();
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
        if (temporal) return metadata.temporalBaseCapacity(d);
        return capacities.computeIfAbsent(d, declaration -> {
            long size = scopes.getOrDefault(declaration.name().text(), 1L);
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
        return Metadata.slotLimit(declaration, additional, slots.size(), maxSlots);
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
