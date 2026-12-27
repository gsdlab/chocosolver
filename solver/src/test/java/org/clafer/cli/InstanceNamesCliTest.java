package org.clafer.cli;

import java.nio.file.*;
import java.util.*;
import java.util.concurrent.TimeUnit;
import org.junit.*;
import org.junit.rules.TemporaryFolder;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import org.mozilla.javascript.Context;
import org.mozilla.javascript.json.JsonParser;
import static org.junit.Assert.*;

/** The naming contract is identical at the three actual CLI/backend boundaries. */
@RunWith(Parameterized.class)
public class InstanceNamesCliTest {
    @Parameterized.Parameters(name = "{0}") public static List<String> backends() {
        return List.of("choco", "z3", "alloy");
    }
    @Parameterized.Parameter public String backend;
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private static final String BIKE = "abstract Feature\n  cost -> integer\n"
            + "Rack : Feature\n  [ cost = 34 ]\nBell : Feature ?\n  [ cost = 4 ]\n"
            + "r -> Feature.cost\n[ r.dref = Rack.cost ]\n";

    @Test public void optionalInheritedPropertyKeepsQualifiedIdAndResolvableReference() throws Exception {
        for (String choice : List.of("no Bell", "some Bell")) {
            List<Map<?, ?>> nodes = nodes(run(BIKE + "[ " + choice + " ]\n", "--json", "--addtypes"));
            Map<?, ?> cost = nodes.stream().filter(n -> "Rack__cost".equals(n.get("uid"))).findFirst().orElseThrow();
            assertEquals("cost", cost.get("declarationUid"));
            assertEquals(34, ((Number) cost.get("value")).intValue());
            Map<?, ?> reference = nodes.stream().filter(n -> "r".equals(n.get("declarationUid"))).findFirst().orElseThrow();
            assertEquals("Rack__cost", reference.get("value"));
            assertResolvable(nodes);
        }
    }

    @Test public void repeatedParentsKeepDistinctChildrenAndCrossParentReferences() throws Exception {
        String source = "Box 2\n  value -> integer = 1\n  target -> Box\n"
                + "  [ target != this ]\n";
        List<Map<?, ?>> nodes = nodes(run(source, "--json"));
        Set<String> ids = new HashSet<>();
        nodes.forEach(n -> ids.add((String) n.get("uid")));
        assertTrue(ids.toString(), ids.containsAll(Set.of("Box$1", "Box$2", "Box$1__value", "Box$2__value",
                "Box$1__target", "Box$2__target")));
        assertResolvable(nodes);
    }

    @Test public void fullTreeUsesLocalLabelsAndStandaloneReferencesUseQualifiedNames() throws Exception {
        String text = run(BIKE + "[ some Bell ]\n", "--prettify", "--addtypes");
        assertTrue(text, text.contains("Rack : Feature\n  cost -> 34"));
        assertTrue(text, text.contains("r -> Rack__cost"));
        assertFalse(text, text.contains("cost$"));
    }

    @Test public void nativeChocoMutationsUseActualCardinalityAndReferenceMetadata() throws Exception {
        Assume.assumeTrue(backend.equals("choco"));
        List<Map<?, ?>> result = nodes(run("A\nB\n[choco|$A.withCard(2,2); $B.refTo($A); scope({$A:2});|]\n", "--json"));
        Set<Object> ids = new HashSet<>();
        for (Map<?, ?> node : result) ids.add(node.get("uid"));
        assertTrue(ids.toString(), ids.containsAll(Set.of("A$1", "A$2", "B")));
        for (Map<?, ?> node : result) if (node.get("declarationUid").equals("A")) {
            assertEquals(2, ((Number) node.get("cardMin")).intValue());
            assertEquals(2, ((Number) node.get("cardMax")).intValue());
        }
        assertEquals("A", result.stream().filter(n -> n.get("uid").equals("B")).findFirst().orElseThrow().get("reference"));
        assertResolvable(result);
    }

    @Test public void decimalValuesEmitJsonNumbersAcrossChocoAndZ3() throws Exception {
        Assume.assumeFalse("Alloy does not support decimal values", backend.equals("alloy"));
        String json = run("A\n  d -> decimal\n  [ d = 2.50 ]\n", "--json");
        assertTrue(json, json.contains("\"value\":2.5"));
        assertFalse(json, json.contains("\"value\":\"2.5\""));
        List<Map<?, ?>> nodes = nodes(json);
        Map<?, ?> d = nodes.stream().filter(n -> "d".equals(n.get("declarationUid"))).findFirst().orElseThrow();
        assertTrue("Expected numeric JSON value for decimal, got " + d.get("value"), d.get("value") instanceof Number);
        assertEquals(2.5, ((Number) d.get("value")).doubleValue(), 1e-9);
    }

    @Test public void repeatedSiblingsDisplayInAscendingOrdinalOrder() throws Exception {
        String text = run("w 4\n", "--prettify");
        int i1 = text.indexOf("w$1");
        int i2 = text.indexOf("w$2");
        int i3 = text.indexOf("w$3");
        int i4 = text.indexOf("w$4");
        assertTrue(text, i1 >= 0 && i1 < i2 && i2 < i3 && i3 < i4);
    }

    private static void assertResolvable(List<Map<?, ?>> nodes) {
        Set<Object> ids = new HashSet<>();
        for (Map<?, ?> n : nodes) assertTrue("Duplicate ID " + n, ids.add(n.get("uid")));
        for (Map<?, ?> n : nodes)
            if (n.containsKey("reference") && !Set.of("integer", "int", "string", "decimal", "real", "double")
                    .contains(n.get("reference"))) assertTrue("Dangling reference " + n, ids.contains(n.get("value")));
    }

    private static List<Map<?, ?>> nodes(String json) throws Exception {
        try (Context context = Context.enter()) {
            Map<?, ?> model = (Map<?, ?>) new JsonParser(context, context.initStandardObjects()).parseValue(json.strip());
            assertEquals(2, ((Number) model.get("formatVersion")).intValue());
            List<Map<?, ?>> nodes = new ArrayList<>();
            collect(model, nodes);
            return nodes;
        }
    }
    private static void collect(Map<?, ?> node, List<Map<?, ?>> out) {
        for (Object child : (List<?>) node.get("elements")) {
            out.add((Map<?, ?>) child); collect((Map<?, ?>) child, out);
        }
    }
    private String run(String source, String... options) throws Exception {
        Path dir = temporary.newFolder().toPath(), output = dir.resolve("output"), log = dir.resolve("log");
        Files.writeString(dir.resolve("model.cfr"), source);
        List<String> command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", "model.cfr", "--backend", backend, "-n", "1", "--scope", "4", "--maxint", "63",
                "--output", output.toString()));
        command.addAll(List.of(options));
        Process process = new ProcessBuilder(command).directory(dir.toFile()).redirectErrorStream(true).redirectOutput(log.toFile()).start();
        try {
            process.getOutputStream().close();
            assertTrue("Solver did not finish", process.waitFor(45, TimeUnit.SECONDS));
            assertEquals(Files.readString(log), 0, process.exitValue());
            return Files.readString(output);
        } finally { process.destroyForcibly(); }
    }
}
