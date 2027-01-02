package org.clafer.frontend;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/** Exact structural oracles for #370, independent of backend identity numbering. */
public class MutualRecursiveScopeTest {
    private static final String SIMPLE = "abstract P\n  D : Q ?\nabstract Q : P\nB : Q\n";
    private static final String RICH = """
            abstract P
              D : Q ?
                r -> P 0..2
            abstract Q : P
              e ?
            B : Q ?
            """;
    private static final Repl.Io QUIET = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    // One Boolean per chain node records its e child. Targets are depths of B/D,
    // so no backend-specific slot or atom identity enters the expected result.
    private record Witness(List<Boolean> flags, Set<Integer> targets) {
        Witness {
            flags = List.copyOf(flags);
            targets = Set.copyOf(targets);
        }
    }

    private record Node(String name, Object id, Object target, List<Node> children) { }

    private static String name(String uid) {
        return uid.replaceFirst("^c[0-9]+_", "");
    }

    private static String id(InstanceClafer node) {
        return node.getType().getName() + "#" + node.getId();
    }

    private static Node node(InstanceClafer value) {
        return new Node(name(value.getType().getName()), id(value),
                value.hasRef() ? id((InstanceClafer) value.getRef()) : null,
                Arrays.stream(value.getChildren()).map(MutualRecursiveScopeTest::node).toList());
    }

    private static Node node(ClaferModel.Clafer value) {
        return new Node(name(value.uid()), value.id(),
                value.value() instanceof ClaferModel.AliasValue ref ? ref.alias() : null,
                value.children().stream().map(MutualRecursiveScopeTest::node).toList());
    }

    private static Witness witness(List<Node> tops) {
        if (tops.isEmpty()) return new Witness(List.of(), Set.of());
        assertEquals(1, tops.size());
        assertEquals("B", tops.getFirst().name());
        List<Boolean> flags = new ArrayList<>();
        List<Object> targets = new ArrayList<>();
        Map<Object, Integer> depths = new HashMap<>();
        Node current = tops.getFirst();
        while (current != null) {
            assertNull("Containment must be acyclic", depths.put(current.id(), flags.size()));
            Node next = null;
            boolean flag = false;
            for (Node child : current.children()) {
                switch (child.name()) {
                    case "D" -> { assertNull(next); next = child; }
                    case "e" -> {
                        assertFalse(flag);
                        flag = true;
                        assertTrue(child.children().isEmpty());
                    }
                    case "r" -> {
                        assertFalse("B has no reference child", flags.isEmpty());
                        assertNotNull(child.target());
                        assertTrue(child.children().isEmpty());
                        targets.add(child.target());
                    }
                    default -> fail("Unexpected child " + child.name());
                }
            }
            flags.add(flag);
            current = next;
        }
        assertTrue("Concrete default scope permits at most one D", flags.size() <= 2);
        Set<Integer> targetDepths = new HashSet<>();
        for (Object target : targets) {
            assertTrue("Reference target belongs to the chain", depths.containsKey(target));
            assertTrue("Set reference targets are unique", targetDepths.add(depths.get(target)));
        }
        return new Witness(flags, targetDepths);
    }

    private static void agrees(String source, Set<Witness> expected) throws Exception {
        agrees(source, expected, MutualRecursiveScopeTest::witness);
    }

    private static <T> void agrees(String source, Set<T> expected, Function<List<Node>, T> canonical)
            throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "mutual.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        var choco = ClaferCompiler.compile(ast.model(), scope);
        Set<T> actual = new HashSet<>();
        while (choco.find()) {
            actual.add(canonical.apply(Arrays.stream(choco.instance().getTopClafers())
                    .map(MutualRecursiveScopeTest::node).toList()));
        }
        assertEquals("Choco-solver\n" + source, expected, actual);
        actual.clear();
        try (var z3 = new Z3Backend(input)) {
            for (var shown = z3.next(QUIET); shown != null; shown = z3.next(QUIET)) {
                assertEquals(1, shown.solution().models().size());
                actual.add(canonical.apply(shown.solution().models().getFirst().topLevel().stream()
                        .map(MutualRecursiveScopeTest::node).toList()));
            }
        }
        assertEquals("Z3\n" + source, expected, actual);
        actual.clear();
        var alloy = new AlloyBackend(() -> input, "mutual.cfr", new AlloyBackend.Options(4, true, false));
        try {
            alloy.prepare();
            for (var shown = alloy.next(QUIET); shown != null; shown = alloy.next(QUIET)) {
                assertEquals(1, shown.solution().models().size());
                actual.add(canonical.apply(shown.solution().models().getFirst().topLevel().stream()
                        .map(MutualRecursiveScopeTest::node).toList()));
            }
        } finally {
            alloy.quit();
        }
        assertEquals("Alloy\n" + source, expected, actual);
    }

    @Test(timeout = 60000)
    public void mandatoryMutualRecursionAndDirectControlHaveBothChains() throws Exception {
        Set<Witness> both = Set.of(new Witness(List.of(false), Set.of()),
                new Witness(List.of(false, false), Set.of()));
        agrees(SIMPLE, both);
        agrees("abstract Q\n  D : Q ?\nB : Q\n", both);
        agrees(SIMPLE + "[ some B.D ]\n", Set.of(new Witness(List.of(false, false), Set.of())));
        agrees(SIMPLE.replace("abstract P\n", "abstract P 1\n"),
                Set.of(new Witness(List.of(false), Set.of())));
        agrees(SIMPLE.replace("abstract P\n", "abstract P 1\n") + "[ some B.D ]\n", Set.of());
    }

    @Test(timeout = 60000)
    public void optionalMutualRecursionMatchesNineteenWitnessOracle() throws Exception {
        Set<Witness> expected = new HashSet<>();
        expected.add(new Witness(List.of(), Set.of()));
        for (boolean rootFlag : List.of(false, true)) {
            expected.add(new Witness(List.of(rootFlag), Set.of()));
            for (boolean childFlag : List.of(false, true)) {
                for (Set<Integer> targets : List.of(Set.<Integer>of(), Set.of(0), Set.of(1), Set.of(0, 1))) {
                    expected.add(new Witness(List.of(rootFlag, childFlag), targets));
                }
            }
        }
        assertEquals(19, expected.size());
        agrees(RICH, expected);
    }

    private static List<String> chain(List<Node> roots) {
        assertEquals(1, roots.size());
        Node current = roots.getFirst();
        assertEquals("B", current.name());
        List<String> names = new ArrayList<>();
        while (current != null) {
            assertNull(current.target());
            assertTrue("Each concrete type has scope one", !names.contains(current.name()));
            names.add(current.name());
            assertTrue("Nested Q has multiplicity at most one", current.children().size() <= 1);
            current = current.children().isEmpty() ? null : current.children().getFirst();
        }
        return List.copyOf(names);
    }

    private static void chainOracle(List<String> prefix, int maxLength, Set<List<String>> out) {
        out.add(List.copyOf(prefix));
        if (prefix.size() < maxLength) {
            for (String next : List.of("D0", "D1", "D2")) {
                if (!prefix.contains(next)) {
                    prefix.add(next);
                    chainOracle(prefix, maxLength, out);
                    prefix.removeLast();
                }
            }
        }
    }

    @Test(timeout = 60000)
    public void nestedAbstractCapUsesCompletedParentScope() throws Exception {
        String source = """
                abstract P
                  abstract Q : P 0..1
                  D0 : Q ?
                  D1 : Q ?
                  D2 : Q ?
                B : P
                """;
        Set<List<String>> allChains = new HashSet<>();
        chainOracle(new ArrayList<>(List.of("B")), 4, allChains);
        assertEquals(16, allChains.size());
        agrees(source, allChains, MutualRecursiveScopeTest::chain);
        String forcedChain = "[ some B.D0.D1.D2 ]\n";
        agrees(source + forcedChain, Set.of(List.of("B", "D0", "D1", "D2")),
                MutualRecursiveScopeTest::chain);

        Set<List<String>> cappedChains = new HashSet<>();
        chainOracle(new ArrayList<>(List.of("B")), 3, cappedChains);
        assertEquals(10, cappedChains.size());
        String capped = source.replace("abstract P\n", "abstract P 0..3\n");
        agrees(capped, cappedChains, MutualRecursiveScopeTest::chain);
        agrees(capped + forcedChain, Set.of(), MutualRecursiveScopeTest::chain);
    }
}
