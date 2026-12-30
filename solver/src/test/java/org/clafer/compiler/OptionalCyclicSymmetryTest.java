package org.clafer.compiler;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.clafer.ast.Asts;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.junit.Test;
import static org.junit.Assert.*;

/** Independent finite graph oracles for #327. */
public class OptionalCyclicSymmetryTest {
    private static final List<ClaferOption> MODES = List.of(ClaferOption.Default,
            ClaferOption.Default.basicOptimizations(), ClaferOption.Basic,
            ClaferOption.Default.basicSymmetryBreaking());

    @Test(timeout = 60000)
    public void singletonRecursiveChildDistinguishesItsParents() {
        var model = Asts.newModel();
        var p = model.addAbstract("P");
        var d = p.addChild("D").extending(p).withCard(Asts.Optional);
        var b = model.addChild("B").extending(p).withCard(Asts.Any);
        var scope = Scope.defaultScope(1).setScope(p, 3).setScope(b, 2).setScope(d, 1);
        Set<String> expected = Set.of("[]", "[B[]]", "[B[D[]]]", "[B[], B[]]", "[B[D[]], B[]]");
        for (var mode : MODES) {
            var solver = ClaferCompiler.compile(model, scope, mode);
            Set<String> actual = new HashSet<>();
            int count = 0;
            while (solver.find()) {
                actual.add(forest(solver.instance().getTopClafers()));
                count++;
            }
            assertEquals(mode.toString(), expected, actual);
            if (mode.isFullSymmetryBreaking()) {
                assertEquals("No duplicate singleton-child placements", expected.size(), count);
            }
        }
    }

    private static String forest(InstanceClafer[] nodes) {
        List<String> result = new ArrayList<>();
        for (var node : nodes) {
            result.add(node.getType().getName() + forest(node.getChildren()));
        }
        Collections.sort(result);
        return result.toString();
    }

    @Test(timeout = 60000)
    public void cyclicReferencesPreserveAllThirtyGraphs() {
        checkGraphs(2, 30, 30, false);
    }

    @Test(timeout = 120000)
    public void cyclicReferencesPreserveAll240Graphs() {
        checkGraphs(3, 240, 240, false);
    }

    @Test(timeout = 120000)
    public void cyclicReferencesPreserveAll2115Graphs() {
        checkGraphs(4, 2115, 2115, false);
    }

    @Test(timeout = 60000)
    public void referenceToParentDisablesLocalKeysWithoutLosingGraphs() {
        checkGraphs(2, -1, -1, true);
    }

    @Test(timeout = 60000)
    public void individuallyNamedPeopleRemainDistinct() {
        // The model in the original issue body has named roots, not interchangeable
        // Fan/Star instances. Each fan independently has five reference choices.
        var model = Asts.newModel();
        var celebrity = model.addAbstract("Celebrity");
        var star = model.addAbstract("Star").extending(celebrity);
        var fan = model.addAbstract("Fan").extending(celebrity);
        var likes = fan.addChild("likes").refTo(celebrity).withCard(Asts.Optional);
        var a = model.addChild("a").extending(star).withCard(Asts.Mandatory);
        var b = model.addChild("b").extending(star).withCard(Asts.Mandatory);
        var c = model.addChild("c").extending(fan).withCard(Asts.Mandatory);
        var d = model.addChild("d").extending(fan).withCard(Asts.Mandatory);
        var scope = Scope.defaultScope(1).setScope(celebrity, 4)
                .setScope(star, 2).setScope(fan, 2).setScope(likes, 2);
        Set<String> expected = new HashSet<>();
        for (String left : List.of("-", "a", "b", "c", "d")) {
            for (String right : List.of("-", "a", "b", "c", "d")) {
                expected.add(left + ":" + right);
            }
        }
        for (var mode : MODES) {
            var solver = ClaferCompiler.compile(model, scope, mode);
            Set<String> actual = new HashSet<>();
            int count = 0;
            while (solver.find()) {
                var instance = solver.instance();
                actual.add(namedTarget(instance.getTopClafer(c)) + ":" + namedTarget(instance.getTopClafer(d)));
                count++;
            }
            assertEquals(expected, actual);
            if (mode.isFullSymmetryBreaking()) {
                assertEquals(25, count);
            }
        }
    }

    private static String namedTarget(InstanceClafer source) {
        return source.getChildren().length == 0 ? "-"
                : ((InstanceClafer) source.getChildren()[0].getRef()).getType().getName();
    }

    @Test(timeout = 60000)
    public void referenceToLeafDisablesLocalKeysWithoutLosingGraphs() {
        checkGraphs(2, -1, -1, false, true);
    }

    private static void checkGraphs(int n, int expectedSize, int expectedRaw, boolean targetPerson) {
        checkGraphs(n, expectedSize, expectedRaw, targetPerson, false);
    }

    private static void checkGraphs(int n, int expectedSize, int expectedRaw,
            boolean targetPerson, boolean observeLeaf) {
        var model = Asts.newModel();
        var person = model.addAbstract("Person");
        var celebrity = model.addAbstract("Celebrity").extending(person);
        var likes = person.addChild("likes").refTo(targetPerson ? person : celebrity).withCard(Asts.Optional);
        var fan = model.addChild("Fan").extending(person).withCard(n, n);
        var star = model.addChild("Star").extending(celebrity).withCard(n, n);
        var observer = observeLeaf ? model.addChild("observer").refTo(likes).withCard(Asts.Mandatory) : null;
        var scope = Scope.defaultScope(n).setScope(person, 2 * n).setScope(celebrity, n)
                .setScope(likes, 2 * n).setScope(fan, n).setScope(star, n);
        Set<String> expected = oracle(n, targetPerson, observeLeaf);
        if (expectedSize >= 0) {
            assertEquals(expectedSize, expected.size());
        }
        for (var mode : n > 3 ? MODES.subList(0, 2) : MODES) {
            var solver = ClaferCompiler.compile(model, scope, mode);
            Set<String> actual = new HashSet<>();
            int count = 0;
            while (solver.find()) {
                InstanceModel instance = solver.instance();
                InstanceClafer[] fans = instance.getTopClafers(fan);
                InstanceClafer[] stars = instance.getTopClafers(star);
                List<InstanceClafer> possibleTargets = new ArrayList<>(Arrays.asList(fans));
                possibleTargets.addAll(Arrays.asList(stars));
                int[] targets = new int[2 * n];
                for (int i = 0; i < targets.length; i++) {
                    InstanceClafer source = i < n ? fans[i] : stars[i - n];
                    assertTrue(source.getChildren().length <= 1);
                    targets[i] = source.getChildren().length == 0 ? -1
                            : possibleTargets.indexOf(source.getChildren()[0].getRef());
                    if (source.getChildren().length != 0) {
                        assertTrue("Every live reference has an eligible target", targets[i] >= (targetPerson ? 0 : n));
                    }
                }
                int observed = -1;
                if (observeLeaf) {
                    Object target = instance.getTopClafer(observer).getRef();
                    for (int i = 0; i < possibleTargets.size(); i++) {
                        if (Arrays.asList(possibleTargets.get(i).getChildren()).contains(target)) {
                            observed = i;
                        }
                    }
                    assertTrue("Observer targets a live likes child", observed >= 0);
                }
                actual.add(canonical(targets, n, observed));
                count++;
            }
            assertEquals(mode.toString(), expected, actual);
            if (mode.isFullSymmetryBreaking() && expectedRaw >= 0) {
                // Full symmetry also removes residual cyclic graph duplicates.
                assertEquals("Every graph is emitted once", expectedRaw, count);
            }
        }
    }

    static Set<String> oracle(int n, boolean targetPerson, boolean observeLeaf) {
        Set<String> graphs = new HashSet<>();
        if (n >= 4 && !targetPerson && !observeLeaf) {
            // Fans have no incoming references, so their outgoing choices form
            // a multiset. Enumerate it directly; enumerate every Star function.
            enumerateMultiset(new int[2 * n], n, 0, -1, graphs);
            return graphs;
        }
        int choices = (targetPerson ? 2 * n : n) + 1;
        int assignments = (int) Math.pow(choices, 2 * n);
        for (int encoding = 0; encoding < assignments; encoding++) {
            int[] targets = new int[2 * n];
            int value = encoding;
            for (int i = 0; i < targets.length; i++) {
                int choice = value % choices;
                targets[i] = choice == 0 ? -1 : choice - 1 + (targetPerson ? 0 : n);
                value /= choices;
            }
            if (observeLeaf) {
                for (int observed = 0; observed < targets.length; observed++) {
                    if (targets[observed] >= 0) {
                        graphs.add(canonical(targets, n, observed));
                    }
                }
            } else {
                graphs.add(canonical(targets, n, -1));
            }
        }
        return graphs;
    }

    private static void enumerateMultiset(int[] targets, int n, int at, int low, Set<String> graphs) {
        if (at == targets.length) {
            graphs.add(canonical(targets, n, -1));
            return;
        }
        for (int to = at < n ? low : -1; to < 2 * n; to++) {
            if (to >= 0 && to < n) continue;
            targets[at] = to;
            enumerateMultiset(targets, n, at + 1, at + 1 < n ? to : -1, graphs);
        }
    }

    static String canonical(int[] targets, int n, int observed) {
        String best = null;
        if (observed < 0 && Arrays.stream(targets).allMatch(x -> x < 0 || x >= n)) {
            for (int[] stars : permutations(n)) {
                int[] renamed = new int[2 * n];
                for (int i = 0; i < n; i++) renamed[i] = targets[i] < 0 ? -1 : n + stars[targets[i] - n];
                Arrays.sort(renamed, 0, n);
                for (int i = n; i < 2 * n; i++) {
                    renamed[n + stars[i - n]] = targets[i] < 0 ? -1 : n + stars[targets[i] - n];
                }
                String key = Arrays.toString(renamed) + ":-1";
                if (best == null || key.compareTo(best) < 0) best = key;
            }
            return best;
        }
        for (int[] fans : permutations(n)) {
            for (int[] stars : permutations(n)) {
                int[] renamed = new int[2 * n];
                for (int i = 0; i < targets.length; i++) {
                    int from = i < n ? fans[i] : n + stars[i - n];
                    renamed[from] = targets[i] < 0 ? -1
                            : targets[i] < n ? fans[targets[i]] : n + stars[targets[i] - n];
                }
                String key = Arrays.toString(renamed) + ":" + (observed < 0 ? -1
                        : observed < n ? fans[observed] : n + stars[observed - n]);
                if (best == null || key.compareTo(best) < 0) {
                    best = key;
                }
            }
        }
        return best;
    }

    private static List<int[]> permutations(int n) {
        List<int[]> result = new ArrayList<>();
        permute(new int[n], new boolean[n], 0, result);
        return result;
    }

    private static void permute(int[] permutation, boolean[] used, int i, List<int[]> result) {
        if (i == permutation.length) {
            result.add(permutation.clone());
        } else {
            for (int j = 0; j < used.length; j++) {
                if (!used[j]) {
                    used[j] = true;
                    permutation[i] = j;
                    permute(permutation, used, i + 1, result);
                    used[j] = false;
                }
            }
        }
    }
}
