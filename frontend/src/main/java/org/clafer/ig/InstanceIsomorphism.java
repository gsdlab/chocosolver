package org.clafer.ig;

import java.util.*;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;

/** Exact comparison of typed containment/reference graphs, independent of allocated slot names. */
public final class InstanceIsomorphism {
    private final Map<List<String>, List<Graph>> seen = new HashMap<>();
    private final boolean fixedIdentities;
    private final Runnable checkCancelled;

    public InstanceIsomorphism(boolean fixedIdentities) { this(fixedIdentities, () -> {}); }

    /** The callback may throw to interrupt expensive graph comparisons. */
    public InstanceIsomorphism(boolean fixedIdentities, Runnable checkCancelled) {
        this.fixedIdentities = fixedIdentities;
        this.checkCancelled = Objects.requireNonNull(checkCancelled);
    }

    public void clear() { seen.clear(); }

    public boolean add(ClaferModel model) { return add(List.of(model)); }

    // A temporal comparison uses one identity bijection shared by all frames.
    public boolean add(List<ClaferModel> states) {
        Graph graph = new Graph(states, fixedIdentities, checkCancelled);
        List<Graph> bucket = seen.computeIfAbsent(graph.fingerprint, ignored -> new ArrayList<>());
        for (Graph previous : bucket) if (graph.same(previous)) return false;
        bucket.add(graph);
        return true;
    }

    private static final class Graph {
        final Runnable checkCancelled;
        final List<String> labels = new ArrayList<>();
        final List<Map<String, List<Integer>>> edges = new ArrayList<>();
        final int[] colors;
        final List<String> fingerprint;

        Graph(List<ClaferModel> states, boolean fixedIdentities, Runnable checkCancelled) {
            this.checkCancelled = checkCancelled;
            checkCancelled.run();
            Map<Id, Integer> ids = new LinkedHashMap<>();
            for (ClaferModel state : states) for (Clafer c : state.traverse())
                ids.computeIfAbsent(c.id(), ignored -> ids.size());
            List<Map<Id, Clafer>> frames = new ArrayList<>();
            for (ClaferModel state : states) {
                Map<Id, Clafer> frame = new HashMap<>();
                state.traverse().forEach(c -> frame.put(c.id(), c));
                frames.add(frame);
            }
            for (Id id : ids.keySet()) {
                checkCancelled.run();
                StringBuilder label = new StringBuilder();
                if (fixedIdentities) label.append(id).append(':');
                for (Map<Id, Clafer> frame : frames) {
                    Clafer c = frame.get(id);
                    String value = c == null ? "absent" : c.uid() + ":" +
                            (c.value() instanceof AliasValue ? "reference" : String.valueOf(c.value()));
                    label.append(value.length()).append(':').append(value);
                }
                labels.add(label.toString()); edges.add(new TreeMap<>());
            }
            for (int t = 0; t < states.size(); t++)
                for (Clafer c : states.get(t).topLevel()) connect(c, null, t, ids);
            int[] partition = partition(labels);
            for (int round = 0; round < ids.size(); round++) {
                checkCancelled.run();
                List<String> signatures = new ArrayList<>();
                for (int i = 0; i < ids.size(); i++) {
                    checkCancelled.run();
                    StringBuilder signature = new StringBuilder().append(partition[i]);
                    for (var edge : edges.get(i).entrySet()) {
                        List<Integer> neighbors = new ArrayList<>();
                        for (int neighbor : edge.getValue()) neighbors.add(partition[neighbor]);
                        Collections.sort(neighbors);
                        signature.append('|').append(edge.getKey()).append(':').append(neighbors);
                    }
                    signatures.add(signature.toString());
                }
                int[] next = partition(signatures);
                boolean stable = Arrays.stream(next).distinct().count() == Arrays.stream(partition).distinct().count();
                partition = next;
                if (stable) break;
            }
            colors = partition;
            List<String> key = new ArrayList<>();
            for (int i = 0; i < labels.size(); i++) key.add(colors[i] + ":" + labels.get(i));
            Collections.sort(key);
            // Include the frame count even for an empty graph.
            key.add("frames=" + states.size());
            fingerprint = List.copyOf(key);
        }

        private void connect(Clafer c, Id parent, int state, Map<Id, Integer> ids) {
            int from = ids.get(c.id());
            if (parent != null) edge(from, ids.get(parent), "parent" + state);
            if (c.value() instanceof AliasValue reference) edge(from, ids.get(reference.alias()), "reference" + state);
            for (Clafer child : c.children()) connect(child, c.id(), state, ids);
        }

        private void edge(int from, int to, String name) {
            edges.get(from).computeIfAbsent("out:" + name, ignored -> new ArrayList<>()).add(to);
            edges.get(to).computeIfAbsent("in:" + name, ignored -> new ArrayList<>()).add(from);
        }

        private static int[] partition(List<String> signatures) {
            Map<String, Integer> names = new TreeMap<>();
            signatures.forEach(s -> names.put(s, 0));
            int next = 0;
            for (var entry : names.entrySet()) entry.setValue(next++);
            return signatures.stream().mapToInt(names::get).toArray();
        }

        boolean same(Graph other) {
            checkCancelled.run();
            int[] mapping = new int[labels.size()];
            boolean[] used = new boolean[labels.size()];
            // Large identical feature trees usually already have the same traversal order.
            for (int i = 0; i < mapping.length; i++) mapping[i] = i;
            boolean identical = true;
            for (int i = 0; i < mapping.length && identical; i++) identical = compatible(i, i, mapping, other);
            if (identical) return true;
            Arrays.fill(mapping, -1);
            return match(mapping, used, 0, other);
        }

        private boolean match(int[] mapping, boolean[] used, int count, Graph other) {
            checkCancelled.run();
            if (count == mapping.length) return true;
            int selected = -1;
            List<Integer> choices = null;
            for (int i = 0; i < mapping.length; i++) if (mapping[i] < 0) {
                List<Integer> candidates = new ArrayList<>();
                for (int j = 0; j < mapping.length; j++)
                    if (!used[j] && compatible(i, j, mapping, other)) candidates.add(j);
                if (candidates.isEmpty()) return false;
                if (choices == null || candidates.size() < choices.size()) {
                    selected = i; choices = candidates;
                    if (choices.size() == 1) break;
                }
            }
            for (int candidate : choices) {
                mapping[selected] = candidate; used[candidate] = true;
                if (match(mapping, used, count + 1, other)) return true;
                mapping[selected] = -1; used[candidate] = false;
            }
            return false;
        }

        private boolean compatible(int from, int to, int[] mapping, Graph other) {
            checkCancelled.run();
            if (colors[from] != other.colors[to] || !labels.get(from).equals(other.labels.get(to))) return false;
            if (!edges.get(from).keySet().equals(other.edges.get(to).keySet())) return false;
            for (var edge : edges.get(from).entrySet()) {
                List<Integer> targets = other.edges.get(to).get(edge.getKey());
                if (edge.getValue().size() != targets.size()) return false;
                for (int neighbor : edge.getValue()) {
                    int mapped = neighbor == from ? to : mapping[neighbor];
                    if (mapped >= 0 && !targets.contains(mapped)) return false;
                }
            }
            return true;
        }
    }
}
