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
    private final Context ctx;
    private final int maxSlots;

    SlotAllocator(Context ctx, Ir.Model model, Scopes scopes, Z3Options options) {
        this.ctx = ctx;
        this.maxSlots = options.maxSlots();
        this.scopes = new LinkedHashMap<>(scopes.clafers());
        this.scopes.putAll(options.scopes());
        collect(model.elements(), null);
        // Reject unsupported refinement even when its declaration has no candidate parents.
        declarations.values().forEach(this::reference);
        root = new Slot(0, null, null, ctx.mkTrue(), null, Kind.OBJECT);
        allocate(root, new HashSet<>());
    }

    private void collect(List<Ir.Element> elements, String parent) {
        for (Ir.Element element : elements) {
            if (element instanceof Ir.ClaferDecl d) {
                declarations.put(d.name().text(), d);
                parents.put(d.name().text(), parent);
                collect(d.elements(), d.name().text());
            }
        }
    }

    boolean isA(Ir.ClaferDecl concrete, Ir.ClaferDecl type) {
        return hierarchy(concrete).contains(type);
    }

    List<Ir.ClaferDecl> hierarchy(Ir.ClaferDecl d) {
        List<Ir.ClaferDecl> out = new ArrayList<>();
        while (d != null) {
            if (out.contains(d)) throw new UnsupportedModel(d.span(), "cyclic inheritance");
            out.add(d);
            d = d.superName().map(n -> declarations.get(n.text())).orElse(null);
        }
        return out;
    }

    Ir.RefDecl reference(Ir.ClaferDecl d) {
        Ir.RefDecl found = null;
        for (Ir.ClaferDecl type : hierarchy(d)) {
            if (type.ref().isPresent()) {
                Ir.RefDecl r = type.ref().get();
                if (found != null && !found.target().text().equals(r.target().text()))
                    throw new UnsupportedModel(d.span(), "refined reference targets (phase 2)");
                found = r;
            }
        }
        return found;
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

    private void allocate(Slot parent, Set<String> path) {
        for (Ir.ClaferDecl d : declarations.values()) {
            if (d.isAbstract() || !under(d, parent)) continue;
            String uid = d.name().text();
            if (path.contains(uid)) throw new UnsupportedModel(d.span(), "recursive containment");
            long size = scopes.getOrDefault(uid, 1L);
            if (!d.card().isUnbounded()) size = Math.min(size, d.card().high());
            if (size > maxSlots - slots.size()) throw new UnsupportedModel(d.span(), "slot allocation beyond maxSlots");
            Ir.RefDecl ref = reference(d);
            Kind kind = ref == null ? Kind.OBJECT : kind(ref.target().text());
            for (int i = 0; i < size; i++) {
                if (slots.size() >= maxSlots) throw new UnsupportedModel(d.span(), "slot allocation beyond maxSlots");
                int id = slots.size() + 1;
                Expr<?> value = ref == null ? null : switch (kind) {
                    case INTEGER, DECIMAL, OBJECT -> ctx.mkIntConst("ref!" + id);
                    case REAL -> ctx.mkRealConst("ref!" + id);
                    case DOUBLE -> ctx.mkConst("ref!" + id, ctx.mkFPSort64());
                    case STRING -> ctx.mkConst("ref!" + id, ctx.mkStringSort());
                    case BOOLEAN -> throw new IllegalStateException();
                };
                Slot slot = new Slot(id, d, parent, ctx.mkBoolConst("alive!" + id), value, kind);
                slots.add(slot);
                Set<String> next = new HashSet<>(path);
                next.add(uid);
                allocate(slot, next);
            }
        }
    }

    List<Slot> extent(Ir.ClaferDecl d) {
        return slots.stream().filter(s -> isA(s.declaration(), d)).toList();
    }
}
