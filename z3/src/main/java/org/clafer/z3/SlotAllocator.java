package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.Ir;
import org.clafer.frontend.Scopes;

/** Candidate identities have a fixed parent. Scopes bound the entire declaration extent. */
final class SlotAllocator {
    enum Kind { OBJECT, INTEGER, DECIMAL, REAL, DOUBLE, STRING, BOOLEAN }
    record Slot(int id, Ir.ClaferDecl declaration, Slot parent, BoolExpr alive, Expr<?> reference, Kind kind) {}

    final Map<String, Ir.ClaferDecl> declarations = new LinkedHashMap<>();
    final Map<String, String> parents = new LinkedHashMap<>();
    final List<Slot> slots = new ArrayList<>();
    final Map<String, Long> scopes;
    final Slot root;
    final boolean temporal;
    final Set<Integer> staticIds = new HashSet<>();
    private final Map<Ir.ClaferDecl, List<Ir.ClaferDecl>> hierarchies = new IdentityHashMap<>();
    private final Map<Ir.ClaferDecl, List<Slot>> extents = new IdentityHashMap<>();
    private final Map<Ir.ClaferDecl, Integer> declOrder = new IdentityHashMap<>();
    private final Map<String, List<Ir.ClaferDecl>> declaredChildren = new HashMap<>();
    private final Map<Ir.ClaferDecl, List<Ir.ClaferDecl>> concreteChildrenCache = new IdentityHashMap<>();
    private final List<List<Slot>> childrenById = new ArrayList<>();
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
                boolean compatible = child.equals(parent) || c == p && c != Kind.OBJECT
                        || c == Kind.INTEGER && (p == Kind.DECIMAL || p == Kind.DOUBLE || p == Kind.REAL)
                        || (c == Kind.DECIMAL || c == Kind.DOUBLE) && p == Kind.REAL
                        || c == Kind.OBJECT && p == Kind.OBJECT && declarations.containsKey(child)
                            && declarations.containsKey(parent) && isA(declarations.get(child), declarations.get(parent));
                if (!compatible) throw new UnsupportedModel(d.span(), "incompatible reference refinement from " + parent + " to " + child);
            }
        }
        root = new Slot(0, null, null, ctx.mkTrue(), null, Kind.OBJECT);
        childrenById.add(new ArrayList<>());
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

    static Kind kind(String target) {
        return switch (target) {
            case "int", "integer" -> Kind.INTEGER;
            case "decimal" -> Kind.DECIMAL;
            case "real" -> Kind.REAL;
            case "double" -> Kind.DOUBLE;
            case "string" -> Kind.STRING;
            default -> Kind.OBJECT;
        };
    }

    boolean under(Ir.ClaferDecl child, Slot parent) {
        String declared = parents.get(child.name().text());
        return declared == null ? parent == root
                : parent != root && isA(parent.declaration(), declarations.get(declared));
    }

    private List<Ir.ClaferDecl> concreteChildren(Slot parent) {
        if (parent == root) {
            List<Ir.ClaferDecl> top = declaredChildren.getOrDefault("", List.of());
            List<Ir.ClaferDecl> out = new ArrayList<>();
            for (Ir.ClaferDecl d : top) if (!d.isAbstract()) out.add(d);
            return out;
        }
        return concreteChildrenCache.computeIfAbsent(parent.declaration(), decl -> {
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

    private void allocate(Slot parent, Map<String, Integer> path) {
        EncodingBudget.check();
        List<Slot> parentChildren = childrenById.get(parent.id());
        for (Ir.ClaferDecl d : concreteChildren(parent)) {
            String uid = d.name().text();
            int depthCount = path.getOrDefault(uid, 0);
            long scope = scopes.getOrDefault(uid, 1L);
            if (depthCount >= scope) continue;
            long size = scope;
            // Temporal multiplicities bound simultaneous population, not identities over the trace.
            if (!temporal && !d.card().isUnbounded()) size = Math.min(size, d.card().high());
            if (size > maxSlots - slots.size()) throw slotLimit(d, size);
            Ir.RefDecl ref = reference(d);
            Kind kind = ref == null ? Kind.OBJECT : kind(ref.target().text());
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
                    case BOOLEAN -> throw new IllegalStateException();
                };
                Slot original = shared && first != null ? first.slots.get(id - 1) : null;
                Slot slot = new Slot(id, d, parent, original == null ? ctx.mkBoolConst("alive!" + id + suffix) : original.alive(),
                        original == null ? value : original.reference(), kind);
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
