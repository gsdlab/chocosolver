package org.clafer.ig;

import java.nio.charset.StandardCharsets;
import java.util.*;
import org.clafer.frontend.Symbols;
import org.clafer.ig.ClaferModel.*;

/** Presentation names; never used to identify solver objects or resolve declarations. */
public final class InstanceNames {
    private InstanceNames() {}

    public record Declaration(String uid, String ident, String parent, String superUid,
            boolean isAbstract, int high, boolean isFinal) {}

    /** A finite containment graph, including inherited children and recursive containment. */
    public static final class Schema {
        private final Map<String, Declaration> declarations = new LinkedHashMap<>();
        private final Map<String, Set<String>> parents = new HashMap<>();
        private final Map<String, String> labels = new HashMap<>();
        private final Map<String, Integer> staticCounts = new HashMap<>();
        private final Map<String, Integer> temporalCounts = new HashMap<>();
        private static final String ROOT = "";

        public Schema(Collection<Declaration> declarations) {
            for (Declaration d : declarations) this.declarations.put(d.uid(), d);
            for (Declaration d : declarations) {
                if (d.isAbstract()) continue;
                Set<String> owners = new LinkedHashSet<>();
                if (d.parent() == null) owners.add(ROOT);
                else for (Declaration p : declarations)
                    if (!p.isAbstract() && supers(p.uid()).contains(d.parent())) owners.add(p.uid());
                parents.put(d.uid(), owners);
                labels.put(d.uid(), escape(d.ident()));
            }
            // Distinct declarations with the same local spelling can be inherited together.
            Set<String> ambiguous = new HashSet<>();
            for (String a : parents.keySet()) for (String b : parents.keySet())
                if (!a.equals(b) && labels.get(a).equals(labels.get(b))
                        && !Collections.disjoint(parents.get(a), parents.get(b))) {
                    ambiguous.add(a); ambiguous.add(b);
                }
            for (String uid : ambiguous) labels.put(uid, labels.get(uid) + "@" + escape(uid));
        }

        public static Schema of(Collection<Symbols.ClaferSymbol> symbols) {
            return new Schema(symbols.stream().map(c -> new Declaration(c.uid(), c.name(),
                    c.parent().map(Symbols.ClaferSymbol::uid).orElse(null),
                    c.superClafer().map(Symbols.ClaferSymbol::uid).orElse(null),
                    c.isAbstract(), c.card().high(), c.isFinal())).toList());
        }

        private Set<String> supers(String uid) {
            Set<String> out = new LinkedHashSet<>();
            while (uid != null && out.add(uid)) {
                Declaration d = declarations.get(uid);
                uid = d == null ? null : d.superUid();
            }
            return out;
        }

        private boolean fixed(String uid, Set<String> visiting) {
            if (uid.equals(ROOT)) return true;
            if (!visiting.add(uid)) return false;
            Declaration d = declarations.get(uid);
            boolean result = d != null && d.isFinal() && !parents.getOrDefault(uid, Set.of()).isEmpty()
                    && parents.get(uid).stream().allMatch(p -> fixed(p, new HashSet<>(visiting)));
            return result;
        }

        private boolean numbered(String uid, boolean temporal) {
            Declaration d = declarations.get(uid);
            return d == null || d.high() != 1 || (temporal && !fixed(uid, new HashSet<>()));
        }

        private String label(String uid) { return labels.getOrDefault(uid, escape(uid)); }

        // Count possible prefix contexts, saturating at two; no expansion of recursive paths.
        private int occurrences(String uid, boolean temporal, Set<String> visiting) {
            if (uid.equals(ROOT)) return 1;
            if (!visiting.add(uid)) return 2;
            Map<String, Integer> cache = temporal ? temporalCounts : staticCounts;
            if (cache.containsKey(uid)) return cache.get(uid);
            int prefix = prefixes(uid, temporal, visiting);
            int count = Math.min(2, prefix * (numbered(uid, temporal) ? 2 : 1));
            cache.put(uid, count);
            return count;
        }

        private int prefixes(String uid, boolean temporal, Set<String> visiting) {
            int count = 0;
            for (String p : parents.getOrDefault(uid, Set.of())) {
                count = Math.min(2, count + occurrences(p, temporal, new HashSet<>(visiting)));
                if (count == 2) break;
            }
            return count;
        }

        private String qualify(List<Part> path, boolean temporal) {
            Map<String, Integer> matches = new HashMap<>();
            Part leaf = path.getLast();
            for (String uid : parents.keySet())
                if (label(uid).equals(leaf.label()) && numbered(uid, temporal) == leaf.numbered())
                    matches.put(uid, 1);
            for (int start = path.size() - 1; start >= 0; start--) {
                if (start < path.size() - 1) {
                    Part part = path.get(start);
                    Map<String, Integer> previous = new HashMap<>();
                    matches.forEach((child, count) -> {
                        for (String parent : parents.getOrDefault(child, Set.of()))
                            if (!parent.equals(ROOT) && label(parent).equals(part.label())
                                    && numbered(parent, temporal) == part.numbered())
                                previous.merge(parent, count, (a, b) -> Math.min(2, a + b));
                    });
                    matches = previous;
                }
                int contexts = 0;
                for (var match : matches.entrySet()) {
                    contexts = Math.min(2, contexts + match.getValue()
                            * prefixes(match.getKey(), temporal, new HashSet<>()));
                    if (contexts == 2) break;
                }
                if (contexts == 1) return join(path.subList(start, path.size()));
            }
            // An explicit root anchor distinguishes recursive paths and unknown legacy schemas.
            return "@root__" + join(path);
        }
    }

    private record Part(String label, Integer ordinal) {
        boolean numbered() { return ordinal != null; }
        String text() { return label + (ordinal == null ? "" : "$" + ordinal); }
    }
    private record Family(Id parent, String uid) {}
    private record Node(Id parent, String uid, List<Part> path, String full, String local) {}

    /** A fresh mapping per solution; trace prefixes are processed before any suffix identities. */
    static List<ClaferModel> name(Sugarer.Naming naming, List<ClaferModel> states, boolean temporal) {
        Map<Id, Node> nodes = new LinkedHashMap<>();
        Map<Family, Integer> counts = new HashMap<>();
        for (ClaferModel state : states) collect(naming, state.topLevel(), null, List.of(), temporal, nodes, counts);
        Set<String> unique = new HashSet<>();
        for (Node n : nodes.values())
            if (!unique.add(n.full())) throw new IllegalStateException("Duplicate instance name: " + n.full());
        return states.stream().map(s -> new ClaferModel(s.topLevel().stream()
                .map(c -> rename(naming, c, nodes)).toList())).toList();
    }

    private static void collect(Sugarer.Naming naming, List<Clafer> siblings, Id parent, List<Part> path,
            boolean temporal, Map<Id, Node> nodes, Map<Family, Integer> counts) {
        // Values never influence numbering. Ties at first appearance use backend identity only.
        for (Clafer c : siblings.stream().sorted(Comparator.comparing(Clafer::id)).toList()) {
            String uid = naming.toUid().apply(c.uid());
            Node node = nodes.get(c.id());
            if (node == null) {
                String label = naming.schema().label(uid);
                Integer ordinal = naming.schema().numbered(uid, temporal)
                        ? counts.merge(new Family(parent, uid), 1, Integer::sum) : null;
                List<Part> parts = new ArrayList<>(path);
                Part part = new Part(label, ordinal);
                parts.add(part);
                node = new Node(parent, uid, List.copyOf(parts), naming.schema().qualify(parts, temporal), part.text());
                nodes.put(c.id(), node);
            } else if (!Objects.equals(node.parent(), parent) || !node.uid().equals(uid)) {
                throw new IllegalStateException("An instance changed its parent or declaration: " + c.id());
            }
            collect(naming, c.children(), c.id(), node.path(), temporal, nodes, counts);
        }
    }

    private static Clafer rename(Sugarer.Naming naming, Clafer c, Map<Id, Node> nodes) {
        Node node = nodes.get(c.id());
        Value value = c.value();
        if (value instanceof AliasValue alias) {
            Node target = nodes.get(alias.alias());
            if (target == null) throw new IllegalStateException("Reference target has no instance: " + alias.alias());
            value = new AliasValue(new Id(target.full(), 0));
        } else {
            Sugarer.ClaferInfo info = naming.clafers().get(c.id().name());
            if (info != null && "string".equals(info.reference()) && value instanceof IntValue i)
                value = new StringValue(naming.strings().getOrDefault(i.value(), "\"<text " + i.value() + ">\""));
        }
        String annotation = "";
        Sugarer.ClaferInfo info = naming.clafers().get(c.id().name());
        if (naming.addTypes() && info != null && info.superName() != null)
            annotation = " : " + (naming.useUids() ? naming.toUid().apply(info.superName())
                    : Sugarer.claferName(naming, info.superName()));
        return new Clafer(new Id(node.full(), 0), node.uid(), value,
                c.children().stream().map(child -> rename(naming, child, nodes)).toList(),
                naming.useUids() ? node.full() : node.local(), annotation, c.id());
    }

    private static String join(List<Part> path) {
        return String.join("__", path.stream().map(Part::text).toList());
    }

    /** Escape delimiters and boundary underscores, preserving ordinary Unicode identifiers. */
    static String escape(String text) {
        StringBuilder out = new StringBuilder();
        for (int i = 0; i < text.length();) {
            int cp = text.codePointAt(i), next = i + Character.charCount(cp);
            boolean safe = Character.isLetterOrDigit(cp) || cp == '_' && i > 0 && next < text.length()
                    && text.charAt(i - 1) != '_' && text.charAt(next) != '_';
            if (safe) out.appendCodePoint(cp);
            else for (byte b : new String(Character.toChars(cp)).getBytes(StandardCharsets.UTF_8))
                out.append('%').append(String.format(Locale.ROOT, "%02X", b & 255));
            i = next;
        }
        return out.toString();
    }
}
