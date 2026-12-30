package org.clafer;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import static org.junit.Assert.*;

/** Exhaustive matrix/function oracles; independent of the production graph matcher. */
final class CyclicRelationOracle {
    private CyclicRelationOracle() {}

    static Set<String> equalRelations() {
        Set<String> expected = new HashSet<>();
        for (int n = 0; n <= 3; n++) {
            List<int[]> matrices = new ArrayList<>();
            matrices(new int[n * n], 0, 3, matrices);
            for (int[] left : matrices) for (int[] right : matrices) {
                boolean equal = true;
                for (int i = 0; i < left.length; i++) equal &= (left[i] > 0) == (right[i] > 0);
                if (equal) expected.add(matrixKey(left, right, n));
            }
        }
        return expected;
    }

    // All directed multigraphs with at most three edges, including parallel edges.
    private static void matrices(int[] matrix, int from, int remaining, List<int[]> result) {
        result.add(matrix.clone());
        if (remaining == 0) return;
        for (int i = from; i < matrix.length; i++) {
            matrix[i]++;
            matrices(matrix, i, remaining - 1, result);
            matrix[i]--;
        }
    }

    static String equalRelationsKey(InstanceModel instance, AstConcreteClafer a,
            AstConcreteClafer b, AstConcreteClafer c) {
        InstanceClafer[] roots = instance.getTopClafers(a);
        int n = roots.length;
        int[] left = new int[n * n], right = new int[n * n];
        for (int from = 0; from < n; from++) {
            for (InstanceClafer child : roots[from].getChildren(b)) left[from * n + index(roots, child.getRef())]++;
            for (InstanceClafer child : roots[from].getChildren(c)) right[from * n + index(roots, child.getRef())]++;
        }
        for (int i = 0; i < left.length; i++) assertEquals(left[i] > 0, right[i] > 0);
        return matrixKey(left, right, n);
    }

    private static String matrixKey(int[] left, int[] right, int n) {
        String best = null;
        for (int[] p : permutations(n)) {
            int[] renamed = new int[2 * n * n];
            for (int i = 0; i < n; i++) for (int j = 0; j < n; j++) {
                renamed[p[i] * n + p[j]] = left[i * n + j];
                renamed[n * n + p[i] * n + p[j]] = right[i * n + j];
            }
            String key = n + ":" + Arrays.toString(renamed);
            if (best == null || key.compareTo(best) < 0) best = key;
        }
        return best;
    }

    static Set<String> inverseBipartite() {
        Set<String> expected = new HashSet<>();
        for (int edges = 0; edges < 1 << 12; edges++) {
            boolean covered = true;
            for (int book = 0; book < 4; book++) covered &= (edges & (7 << (3 * book))) != 0;
            for (int author = 0; author < 3; author++) covered &= (edges & (585 << author)) != 0;
            if (covered) expected.add(bipartiteKey(edges));
        }
        return expected;
    }

    static String inverseBipartiteKey(InstanceModel instance, AstConcreteClafer book,
            AstConcreteClafer author, AstConcreteClafer authorChild, AstConcreteClafer bookChild) {
        InstanceClafer[] books = instance.getTopClafers(book), authors = instance.getTopClafers(author);
        assertEquals(4, books.length);
        assertEquals(3, authors.length);
        int forward = 0, reverse = 0;
        for (int b = 0; b < books.length; b++) {
            assertTrue(books[b].getChildren(authorChild).length > 0);
            for (var child : books[b].getChildren(authorChild)) {
                int edge = 1 << (b * 3 + index(authors, child.getRef()));
                assertEquals("A book's author references must be unique", 0, forward & edge);
                forward |= edge;
            }
        }
        for (int a = 0; a < authors.length; a++) {
            assertTrue(authors[a].getChildren(bookChild).length > 0);
            for (var child : authors[a].getChildren(bookChild)) {
                int edge = 1 << (index(books, child.getRef()) * 3 + a);
                assertEquals("An author's book references must be unique", 0, reverse & edge);
                reverse |= edge;
            }
        }
        assertEquals("The two relations must be mutual inverses", forward, reverse);
        return bipartiteKey(forward);
    }

    private static String bipartiteKey(int edges) {
        int best = Integer.MAX_VALUE;
        for (int[] books : permutations(4)) for (int[] authors : permutations(3)) {
            int renamed = 0;
            for (int b = 0; b < 4; b++) for (int a = 0; a < 3; a++) {
                if ((edges & (1 << (b * 3 + a))) != 0) renamed |= 1 << (books[b] * 3 + authors[a]);
            }
            best = Math.min(best, renamed);
        }
        return Integer.toString(best);
    }

    static Set<String> pairedFunctions() {
        Set<String> expected = new HashSet<>();
        for (int code = 0; code < 729; code++) {
            int value = code;
            int[] targets = new int[6];
            for (int i = 0; i < targets.length; i++) { targets[i] = value % 3; value /= 3; }
            expected.add(functionKey(targets));
        }
        return expected;
    }

    static String pairedFunctionsKey(InstanceModel instance, AstConcreteClafer a, AstConcreteClafer b) {
        InstanceClafer[] left = instance.getTopClafers(a), right = instance.getTopClafers(b);
        assertEquals(3, left.length);
        assertEquals(3, right.length);
        int[] targets = new int[6];
        for (int i = 0; i < 3; i++) {
            targets[i] = index(right, left[i].getRef());
            targets[i + 3] = index(left, right[i].getRef());
        }
        return functionKey(targets);
    }

    private static String functionKey(int[] targets) {
        String best = null;
        for (int[] left : permutations(3)) for (int[] right : permutations(3)) {
            int[] renamed = new int[6];
            for (int i = 0; i < 3; i++) {
                renamed[left[i]] = right[targets[i]];
                renamed[3 + right[i]] = left[targets[3 + i]];
            }
            String key = Arrays.toString(renamed);
            if (best == null || key.compareTo(best) < 0) best = key;
        }
        return best;
    }

    static Set<String> closureFunctions(boolean nested) {
        Set<String> expected = new HashSet<>();
        for (int n = nested ? 4 : 0; n <= 4; n++) {
            int count = (int) Math.pow(n, n);
            for (int code = 0; code < count; code++) {
                int[] targets = new int[n];
                int value = code;
                for (int i = 0; i < n; i++) { targets[i] = value % n; value /= n; }
                boolean valid = true;
                if (nested) valid = reachable(targets, 0, 2).size() + reachable(targets, 2, 4).size() == 2;
                else {
                    Set<Integer> image = new HashSet<>();
                    for (int i = 0; i < n; i++) {
                        image.add(targets[i]);
                        valid &= reachable(targets, i, i + 1).size() == 2;
                    }
                    valid &= image.size() == n;
                }
                if (valid) expected.add(closureKey(targets, nested));
            }
        }
        return expected;
    }

    static String closureInstanceKey(InstanceModel instance, AstConcreteClafer root, AstConcreteClafer child) {
        InstanceClafer[] roots = instance.getTopClafers(root);
        if (child == null) {
            int[] targets = new int[roots.length];
            Set<Integer> image = new HashSet<>();
            for (int i = 0; i < roots.length; i++) {
                targets[i] = index(roots, roots[i].getRef());
                image.add(targets[i]);
            }
            assertEquals(roots.length, image.size());
            for (int i = 0; i < roots.length; i++) assertEquals(2, reachable(targets, i, i + 1).size());
            return closureKey(targets, false);
        }
        assertEquals(2, roots.length);
        InstanceClafer[] nodes = new InstanceClafer[4];
        for (int i = 0; i < 2; i++) {
            InstanceClafer[] children = roots[i].getChildren(child);
            assertEquals(2, children.length);
            System.arraycopy(children, 0, nodes, i * 2, 2);
        }
        int[] targets = new int[4];
        for (int i = 0; i < 4; i++) targets[i] = index(nodes, nodes[i].getRef());
        assertEquals(2, reachable(targets, 0, 2).size() + reachable(targets, 2, 4).size());
        return closureKey(targets, true);
    }

    private static Set<Integer> reachable(int[] targets, int start, int end) {
        Set<Integer> reached = new HashSet<>();
        for (int i = start; i < end; i++) {
            int at = targets[i];
            Set<Integer> path = new HashSet<>();
            while (path.add(at)) { reached.add(at); at = targets[at]; }
        }
        return reached;
    }

    private static String closureKey(int[] targets, boolean nested) {
        String best = null;
        for (int[] p : permutations(targets.length)) {
            // Preserve containment: the two children of each parent move together.
            if (nested && (p[0] / 2 != p[1] / 2 || p[2] / 2 != p[3] / 2)) continue;
            int[] renamed = new int[targets.length];
            for (int i = 0; i < targets.length; i++) renamed[p[i]] = p[targets[i]];
            String key = Arrays.toString(renamed);
            if (best == null || key.compareTo(best) < 0) best = key;
        }
        return best;
    }

    private static int index(InstanceClafer[] nodes, Object target) {
        assertTrue(target instanceof InstanceClafer);
        InstanceClafer node = (InstanceClafer) target;
        for (int i = 0; i < nodes.length; i++) {
            if (nodes[i].getType() == node.getType() && nodes[i].getId() == node.getId()) return i;
        }
        throw new AssertionError("Reference target is outside the expected declaration");
    }

    private static List<int[]> permutations(int n) {
        List<int[]> result = new ArrayList<>();
        permute(new int[n], new boolean[n], 0, result);
        return result;
    }

    private static void permute(int[] permutation, boolean[] used, int at, List<int[]> result) {
        if (at == permutation.length) { result.add(permutation.clone()); return; }
        for (int i = 0; i < used.length; i++) if (!used[i]) {
            used[i] = true;
            permutation[at] = i;
            permute(permutation, used, at + 1, result);
            used[i] = false;
        }
    }
}
