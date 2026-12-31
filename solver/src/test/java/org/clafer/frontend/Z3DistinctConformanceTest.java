package org.clafer.frontend;

import java.util.*;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.instance.InstanceClafer;
import org.junit.Test;
import static org.junit.Assert.*;

/** Exhaustive small domains: satisfiability alone cannot detect duplicate enumeration. */
public class Z3DistinctConformanceTest {
    @Test(timeout = 60000) public void distinctInstanceSetsAndWitnessesAgreeWithChoco() throws Exception {
        for (String source : List.of("A 2\n  B ?\n", "A 2\n  B 0..2\n",
                "A 3\n  v -> integer\n[ A.v = 1, 2, 3 ]\n",
                "A 2\n  y -> integer\n  x -> integer = y + 1\n[ A.y = 1, 5 ]\n",
                "A 2\n  v -> integer\n  [ v >= 0 && v <= 1 ]\n",
                "A 3\n  v -> integer\n  [ v >= 0 && v <= 1 ]\n",
                "enum T = a | b | c\nR -> T 0..3\n",
                "enum T = a | b | c\nR ->> T 2\n",
                "abstract T\nA : T\ngap 2\nB : T\nR -> T 0..2\n",
                "enum T = a | b\nP 2\n  R -> T 0..2\n",
                "enum T = a | b\nR -> T 1..2\nselector -> R\n",
                "enum T = a | b\nR -> T 2\n  child ?\n",
                "enum T = a | b | c\nR -> T 2\n  child ?\n",
                "enum T = a | b | c\nR -> T 3\n  child ?\n",
                "enum T = a | b | c | d\nR -> T 3\n  child ?\n",
                "T 3\nR -> T 2\n  child ?\n",
                "enum T = a | b | c\nR -> T 0..3\n  child ?\n",
                "enum T = a | b | c\nR ->> T 2\n  child ?\n",
                "enum T = a | b\nP 2\n  R -> T 2\n    child ?\n",
                "enum T = a | b | c\nabstract Base -> T\n  child ?\nR : Base 2\n",
                "enum T = a | b | c\nabstract Base -> T\n  child ?\nR : Base 3\n",
                "enum T = a | b | c\nP ?\n  R -> T 3\n    child ?\n",
                "enum T = a | b\nabstract Base -> T\n  child ?\nA : Base\nB : Base\n",
                "enum T = a | b | c\nR -> T 2\n  child ?\nselector -> R\n[ selector.dref.dref = a ]\n",
                "enum T = a | b | c\nR -> T 2\nselector ->> R 2\n",
                "R -> integer 2\n  child ?\n[ R in 1, 2, 3 ]\n",
                "R -> string 2\n  child ?\n[ R in \"\", \"a\", \"b\" ]\n",
                "enum T = a | b\nabstract R -> T\nA : R ?\nB : R ?\n",
                "Target ?\nR -> Target ?\n[ no Target ]\n",
                "Target 2\nR -> Target 0..3\n", "Target 2\nR ->> Target 0..3\n",
                "Target 2\nP 2\n  R -> Target 0..2\n",
                "N ->> N 2\n", "N ->> N 3\n", "N ->> N 4\n", "A 2\n  r -> A\n",
                "r ->> A 2\nA 0..2\n  B ?\n",
                "A 2\n  s -> string\n  [ s = \"a\" || s = \"b\" ]\n",
                "A 2\n  s -> string\n  v -> integer\n  [ s = \"aa\" || s = \"ab\" ]\n  [ v = 0 || v = 1 ]\n",
                "A 2\n  s -> string\n  [ s = \"\\\"a\\\"\" || s = \"\\\"b\\\"\" ]\n",
                "A 2\n  s -> string\n  [ s = \"\" || s = \"x\" ]\n",
                "abstract T\n  B ?\nA : T 2\n",
                "enum T = a | b | c | d\nA -> T 2\nB -> T 2\n[ #(A.dref ** B.dref) <= 1 ]\n",
                "enum T = a | b | c | d\nA -> T 2\nB -> T 2\n[ no (A.dref ** B.dref) ]\n",
                "enum T = a | b | c\nA -> T 0..2\nB -> T 0..2\n[ lone (A.dref ** B.dref) ]\n",
                "enum T = a | b | c\nA ->> T 2\nB ->> T 2\n[ #(A.dref ** B.dref) <= 1 ]\n")) {
            var input = ToIr.toIr(source);
            assertEquals(input.messages().toString(), List.of(), input.messages());
            var ast = ToAst.toAst(input.model());
            assertEquals(ast.diagnostics().toString(), List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "counts.cfr-scope")
                    .applyTo(Scope.builder().toScope(), ast.model());
            var choco = ClaferCompiler.compile(ast.model(), scope);
            choco.limitTime(10000);
            Set<String> expected = new HashSet<>();
            int rawCount = 0;
            while (choco.find()) {
                assertTrue(++rawCount < 1000);
                expected.add(canonical(new ClaferModel(Arrays.stream(choco.instance().getTopClafers())
                        .map(Z3DistinctConformanceTest::raw).toList())));
            }
            try (var z3 = new Z3Backend(input)) {
                Set<String> actual = new HashSet<>();
                org.clafer.ig.Solution.Instance instance;
                while ((instance = z3.nextInstance()) != null) {
                    assertTrue("Duplicate Z3 instance: " + source, actual.add(canonical(instance.model())));
                    assertTrue(source, actual.size() <= expected.size());
                    var pinned = ToAst.toAst(Z3StaticConformanceTest.pin(input.model(), instance.model()));
                    var witnessScope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "witness.cfr-scope")
                            .applyTo(Scope.builder().toScope(), pinned.model());
                    assertTrue("Invalid Z3 witness: " + source,
                            Z3StaticConformanceTest.validWitness(pinned.model(), witnessScope));
                }
                assertEquals(source, expected, actual);
            }
        }
    }

    static Clafer raw(InstanceClafer c) {
        Value value = !c.hasRef() ? null : c.getRef() instanceof InstanceClafer r
                ? new AliasValue(new Id(r.getType().getName(), r.getId()))
                : c.getRef() instanceof Integer i ? new IntValue(i)
                : new StringValue(c.getRef().toString());
        return new Clafer(new Id(c.getType().getName(), c.getId()), c.getType().getName(), value,
                Arrays.stream(c.getChildren()).map(Z3DistinctConformanceTest::raw).toList());
    }

    // Deliberately independent of the production graph matcher: brute-force every
    // label-preserving renaming of these small graphs, then compare their serializations.
    static String canonical(ClaferModel model) {
        List<Clafer> nodes = model.traverse();
        Map<Id, Id> parents = new HashMap<>();
        nodes.forEach(c -> c.children().forEach(child -> parents.put(child.id(), c.id())));
        Map<String, List<Clafer>> groups = new TreeMap<>();
        for (Clafer c : nodes) {
            Object value = c.value() instanceof IntValue i ? java.math.BigInteger.valueOf(i.value())
                    : c.value() instanceof BigIntValue i ? i.value()
                    : c.value() instanceof AliasValue ? "reference" : c.value();
            groups.computeIfAbsent(c.uid() + ":" + value, ignored -> new ArrayList<>()).add(c);
        }
        List<List<Clafer>> ordered = new ArrayList<>(groups.values());
        String[] best = {null};
        rename(ordered, 0, new ArrayList<>(), parents, best);
        // Group sizes preserve primitive-value multiplicities as well as labels.
        return groups.entrySet().stream()
                .map(e -> Map.entry(e.getKey(), e.getValue().size())).toList() + ":" + best[0];
    }

    private static void rename(List<List<Clafer>> groups, int group, List<Clafer> order,
                               Map<Id, Id> parents, String[] best) {
        if (group == groups.size()) {
            Map<Id, Integer> indexes = new HashMap<>();
            for (int i = 0; i < order.size(); i++) indexes.put(order.get(i).id(), i);
            StringBuilder out = new StringBuilder();
            for (Clafer c : order) out.append(indexes.getOrDefault(parents.get(c.id()), -1)).append('/')
                    .append(c.value() instanceof AliasValue a ? indexes.get(a.alias()) : -1).append(';');
            String value = out.toString();
            if (best[0] == null || value.compareTo(best[0]) < 0) best[0] = value;
            return;
        }
        permute(groups, group, 0, order, parents, best);
    }

    private static void permute(List<List<Clafer>> groups, int group, int at, List<Clafer> order,
                                Map<Id, Id> parents, String[] best) {
        List<Clafer> items = groups.get(group);
        if (at == items.size()) {
            order.addAll(items);
            rename(groups, group + 1, order, parents, best);
            order.subList(order.size() - items.size(), order.size()).clear();
            return;
        }
        for (int i = at; i < items.size(); i++) {
            Collections.swap(items, at, i);
            permute(groups, group, at + 1, order, parents, best);
            Collections.swap(items, at, i);
        }
    }
}
