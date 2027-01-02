package org.clafer.ig;

import java.nio.charset.StandardCharsets;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;
import org.clafer.frontend.Symbols;
import org.clafer.ig.ClaferModel.*;

/** Presentation names; never used to identify solver objects or resolve declarations. */
public final class InstanceNames {
    private InstanceNames() {}

    public record Declaration(String uid, String ident, String parent, String superUid,
            boolean isAbstract, int high, boolean isFinal) {}

    private record LabelKey(String label, boolean numbered) {}
    private record ShapePart(String label, boolean numbered) {}

    /** A finite containment graph, including inherited children and recursive containment. */
    public static final class Schema {
        private final Map<String, Declaration> declarations = new LinkedHashMap<>();
        private final Map<String, Set<String>> parents = new HashMap<>();
        private final Map<String, String> labels = new HashMap<>();
        private final Map<String, Boolean> fixedCache = new HashMap<>();
        private final Map<String, Boolean> numberedStatic = new HashMap<>();
        private final Map<String, Boolean> numberedTemporal = new HashMap<>();
        private final Map<String, Integer> staticCounts = new HashMap<>();
        private final Map<String, Integer> temporalCounts = new HashMap<>();
        private final Map<String, Integer> staticPrefixes = new HashMap<>();
        private final Map<String, Integer> temporalPrefixes = new HashMap<>();
        private final Map<LabelKey, List<String>> staticByLeaf = new HashMap<>();
        private final Map<LabelKey, List<String>> temporalByLeaf = new HashMap<>();
        private final Map<List<ShapePart>, Integer> staticQualifyStart = new ConcurrentHashMap<>();
        private final Map<List<ShapePart>, Integer> temporalQualifyStart = new ConcurrentHashMap<>();
        private final AtomicInteger qualifyComputations = new AtomicInteger();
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
            Map<String, List<String>> byInitialLabel = new HashMap<>();
            for (String uid : parents.keySet()) {
                byInitialLabel.computeIfAbsent(labels.get(uid), ignored -> new ArrayList<>()).add(uid);
            }
            Set<String> ambiguous = new HashSet<>();
            for (List<String> group : byInitialLabel.values()) {
                if (group.size() < 2) continue;
                for (int i = 0; i < group.size(); i++) {
                    String a = group.get(i);
                    Set<String> pa = parents.get(a);
                    for (int j = i + 1; j < group.size(); j++) {
                        String b = group.get(j);
                        if (!Collections.disjoint(pa, parents.get(b))) {
                            ambiguous.add(a);
                            ambiguous.add(b);
                        }
                    }
                }
            }
            for (String uid : ambiguous) labels.put(uid, labels.get(uid) + "@" + escape(uid));

            // Precompute numbered flags, saturated prefix counts, and leaf-label indexes once.
            for (String uid : parents.keySet()) {
                boolean isFixed = fixed(uid, new HashSet<>());
                fixedCache.put(uid, isFixed);
                Declaration d = this.declarations.get(uid);
                boolean numStatic = d == null || d.high() != 1;
                boolean numTemporal = numStatic || !isFixed;
                numberedStatic.put(uid, numStatic);
                numberedTemporal.put(uid, numTemporal);
                String lbl = labels.get(uid);
                staticByLeaf.computeIfAbsent(new LabelKey(lbl, numStatic), ignored -> new ArrayList<>()).add(uid);
                temporalByLeaf.computeIfAbsent(new LabelKey(lbl, numTemporal), ignored -> new ArrayList<>()).add(uid);
            }
            for (String uid : parents.keySet()) {
                staticPrefixes.put(uid, prefixes(uid, false, new HashSet<>()));
                temporalPrefixes.put(uid, prefixes(uid, true, new HashSet<>()));
            }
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
            Boolean cached = fixedCache.get(uid);
            if (cached != null) return cached;
            if (!visiting.add(uid)) return false;
            Declaration d = declarations.get(uid);
            Set<String> owners = parents.getOrDefault(uid, Set.of());
            boolean result = d != null && d.isFinal() && !owners.isEmpty();
            if (result) {
                for (String p : owners) {
                    if (!fixed(p, new HashSet<>(visiting))) {
                        result = false;
                        break;
                    }
                }
            }
            return result;
        }

        private boolean numbered(String uid, boolean temporal) {
            Boolean cached = (temporal ? numberedTemporal : numberedStatic).get(uid);
            if (cached != null) return cached;
            Declaration d = declarations.get(uid);
            return d == null || d.high() != 1 || (temporal && !fixed(uid, new HashSet<>()));
        }

        private String label(String uid) { return labels.getOrDefault(uid, escape(uid)); }

        // Count possible prefix contexts, saturating at two; no expansion of recursive paths.
        private int occurrences(String uid, boolean temporal, Set<String> visiting) {
            if (uid.equals(ROOT)) return 1;
            if (!visiting.add(uid)) return 2;
            Map<String, Integer> cache = temporal ? temporalCounts : staticCounts;
            Integer existing = cache.get(uid);
            if (existing != null) return existing;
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

        private int cachedPrefixes(String uid, boolean temporal) {
            Integer cached = (temporal ? temporalPrefixes : staticPrefixes).get(uid);
            return cached != null ? cached : prefixes(uid, temporal, new HashSet<>());
        }

        // Package-private diagnostics for deterministic cache regression tests.
        int qualifyComputations() { return qualifyComputations.get(); }

        private int computeQualifyStart(List<ShapePart> shape, boolean temporal) {
            qualifyComputations.incrementAndGet();
            ShapePart leaf = shape.getLast();
            List<String> leafUids = (temporal ? temporalByLeaf : staticByLeaf)
                    .getOrDefault(new LabelKey(leaf.label(), leaf.numbered()), List.of());
            if (leafUids.isEmpty()) return -1;
            Map<String, Integer> matches = new HashMap<>(leafUids.size() * 2);
            for (String uid : leafUids) matches.put(uid, 1);
            for (int start = shape.size() - 1; start >= 0; start--) {
                if (start < shape.size() - 1) {
                    ShapePart part = shape.get(start);
                    Map<String, Integer> previous = new HashMap<>();
                    for (var entry : matches.entrySet()) {
                        int count = entry.getValue();
                        for (String parent : parents.getOrDefault(entry.getKey(), Set.of())) {
                            if (!parent.equals(ROOT) && label(parent).equals(part.label())
                                    && numbered(parent, temporal) == part.numbered()) {
                                previous.merge(parent, count, (a, b) -> Math.min(2, a + b));
                            }
                        }
                    }
                    matches = previous;
                }
                int contexts = 0;
                for (var match : matches.entrySet()) {
                    contexts = Math.min(2, contexts + match.getValue()
                            * cachedPrefixes(match.getKey(), temporal));
                    if (contexts == 2) break;
                }
                if (contexts == 1) return start;
            }
            // An explicit root anchor distinguishes recursive paths and unknown legacy schemas.
            return -1;
        }

        private String qualify(List<Part> path, List<ShapePart> shape, boolean temporal) {
            Map<List<ShapePart>, Integer> cache = temporal ? temporalQualifyStart : staticQualifyStart;
            Integer start = cache.get(shape);
            if (start == null) {
                List<ShapePart> key = List.copyOf(shape);
                start = computeQualifyStart(key, temporal);
                cache.putIfAbsent(key, start);
            }
            if (start < 0) return "@root__" + join(path, 0);
            return join(path, start);
        }
    }

    private record Part(String label, Integer ordinal) {
        boolean numbered() { return ordinal != null; }
        String text() { return label + (ordinal == null ? "" : "$" + ordinal); }
    }
    private record Family(Id parent, String uid) {}
    private record Node(Id parent, String uid, List<Part> path, List<ShapePart> shape,
            Integer ordinal, String full, String local) {}

    /** A fresh mapping per solution; trace prefixes are processed before any suffix identities. */
    static List<ClaferModel> name(Sugarer.Naming naming, List<ClaferModel> states, boolean temporal) {
        Map<Id, Node> nodes = new LinkedHashMap<>();
        Map<Family, Integer> counts = new HashMap<>();
        for (ClaferModel state : states) {
            collect(naming, state.topLevel(), null, List.of(), List.of(), temporal, nodes, counts);
        }
        Set<String> unique = new HashSet<>(nodes.size() * 2);
        for (Node n : nodes.values()) {
            if (!unique.add(n.full())) throw new IllegalStateException("Duplicate instance name: " + n.full());
        }
        List<ClaferModel> out = new ArrayList<>(states.size());
        for (ClaferModel state : states) {
            out.add(new ClaferModel(renameSiblings(naming, state.topLevel(), nodes)));
        }
        return out;
    }

    private static void collect(Sugarer.Naming naming, List<Clafer> siblings, Id parent,
            List<Part> path, List<ShapePart> shape, boolean temporal,
            Map<Id, Node> nodes, Map<Family, Integer> counts) {
        if (siblings.isEmpty()) return;
        // Values never influence numbering. Ties at first appearance use backend identity only.
        List<Clafer> ordered = siblings;
        if (siblings.size() > 1) {
            boolean sorted = true;
            for (int i = 1; i < siblings.size(); i++) {
                if (siblings.get(i - 1).id().compareTo(siblings.get(i).id()) > 0) {
                    sorted = false;
                    break;
                }
            }
            if (!sorted) {
                ordered = new ArrayList<>(siblings);
                ordered.sort(Comparator.comparing(Clafer::id));
            }
        }
        Schema schema = naming.schema();
        for (Clafer c : ordered) {
            String uid = naming.toUid().apply(c.uid());
            Node node = nodes.get(c.id());
            if (node == null) {
                String label = schema.label(uid);
                boolean isNumbered = schema.numbered(uid, temporal);
                Integer ordinal = isNumbered ? counts.merge(new Family(parent, uid), 1, Integer::sum) : null;
                List<Part> parts = new ArrayList<>(path.size() + 1);
                parts.addAll(path);
                Part part = new Part(label, ordinal);
                parts.add(part);
                List<ShapePart> nextShape = new ArrayList<>(shape.size() + 1);
                nextShape.addAll(shape);
                nextShape.add(new ShapePart(label, isNumbered));
                String full = schema.qualify(parts, nextShape, temporal);
                node = new Node(parent, uid, parts, nextShape, ordinal, full, part.text());
                nodes.put(c.id(), node);
            } else if (!Objects.equals(node.parent(), parent) || !node.uid().equals(uid)) {
                throw new IllegalStateException("An instance changed its parent or declaration: " + c.id());
            }
            if (!c.children().isEmpty()) {
                collect(naming, c.children(), c.id(), node.path(), node.shape(), temporal, nodes, counts);
            }
        }
    }

    private static List<Clafer> renameSiblings(Sugarer.Naming naming, List<Clafer> siblings, Map<Id, Node> nodes) {
        if (siblings.isEmpty()) return List.of();
        List<Clafer> display = siblings;
        if (siblings.size() > 1) {
            // Keep distinct declarations in their original order, while presenting numbered
            // siblings of the same declaration in ascending $1..$n ordinal order (e.g. Alloy).
            boolean needsSort = false;
            Map<String, Integer> lastOrdinal = null;
            for (Clafer c : siblings) {
                Node n = nodes.get(c.id());
                if (n.ordinal() == null) continue;
                if (lastOrdinal == null) lastOrdinal = new HashMap<>();
                Integer prev = lastOrdinal.put(n.uid(), n.ordinal());
                if (prev != null && prev > n.ordinal()) {
                    needsSort = true;
                    break;
                }
            }
            if (needsSort) {
                Map<String, List<Clafer>> byUid = new HashMap<>();
                for (Clafer c : siblings) {
                    Node n = nodes.get(c.id());
                    if (n.ordinal() != null) {
                        byUid.computeIfAbsent(n.uid(), ignored -> new ArrayList<>()).add(c);
                    }
                }
                Map<String, Iterator<Clafer>> iterators = new HashMap<>(byUid.size() * 2);
                for (var entry : byUid.entrySet()) {
                    List<Clafer> group = entry.getValue();
                    if (group.size() > 1) {
                        group.sort(Comparator.comparingInt(c -> nodes.get(c.id()).ordinal()));
                    }
                    iterators.put(entry.getKey(), group.iterator());
                }
                List<Clafer> reordered = new ArrayList<>(siblings.size());
                for (Clafer c : siblings) {
                    Node n = nodes.get(c.id());
                    reordered.add(n.ordinal() != null ? iterators.get(n.uid()).next() : c);
                }
                display = reordered;
            }
        }
        List<Clafer> out = new ArrayList<>(display.size());
        for (Clafer c : display) out.add(rename(naming, c, nodes));
        return out;
    }

    private static Clafer rename(Sugarer.Naming naming, Clafer c, Map<Id, Node> nodes) {
        Node node = nodes.get(c.id());
        Value value = c.value();
        Sugarer.ClaferInfo info = naming.clafers().get(c.id().name());
        if (value instanceof AliasValue alias) {
            Node target = nodes.get(alias.alias());
            if (target == null) throw new IllegalStateException("Reference target has no instance: " + alias.alias());
            value = new AliasValue(new Id(target.full(), 0));
        } else if (info != null && "string".equals(info.reference()) && value instanceof IntValue i) {
            value = new StringValue(naming.strings().getOrDefault(i.value(), "\"<text " + i.value() + ">\""));
        }
        String annotation = "";
        if (naming.addTypes() && info != null && info.superName() != null)
            annotation = " : " + (naming.useUids() ? naming.toUid().apply(info.superName())
                    : Sugarer.claferName(naming, info.superName()));
        return new Clafer(new Id(node.full(), 0), node.uid(), value,
                renameSiblings(naming, c.children(), nodes),
                naming.useUids() ? node.full() : node.local(), annotation, c.id());
    }

    private static String join(List<Part> path, int start) {
        if (start == path.size() - 1) return path.get(start).text();
        StringBuilder out = new StringBuilder();
        for (int i = start; i < path.size(); i++) {
            if (i > start) out.append("__");
            out.append(path.get(i).text());
        }
        return out.toString();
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
