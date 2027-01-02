package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import org.mozilla.javascript.Context;
import org.mozilla.javascript.json.JsonParser;
import static org.junit.Assert.*;
import static org.junit.Assume.assumeFalse;

@RunWith(Parameterized.class)
public class JsonTypeAnnotationsCliTest {
    @Parameterized.Parameters(name = "{0}") public static List<String> backends() {
        return List.of("choco", "z3", "alloy");
    }

    @Parameterized.Parameter public String backend;
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private static final String MODEL = "abstract P\nY : P\nbox\n  r -> P\n";

    @Test public void jsonKeepsReferenceTargetsResolvableAndTypesInMetadata() throws Exception {
        Run run = run(MODEL, "--json", "--addtypes");
        checkJson(run.output());
    }

    @Test public void savedJsonUsesTheSameIdentifiers() throws Exception {
        Run run = run(MODEL, "--json", "--addtypes", "--all", "--savedir", "saved");
        checkJson(Files.readString(run.directory().resolve("saved/model.cfr.1.data")));
    }

    @Test public void jsonTracesKeepReferenceTargetsResolvableInEachState() throws Exception {
        assumeFalse("Choco-solver handles static models", backend.equals("choco"));
        Run run = run(MODEL + "flag ?\n[ initially flag ]\n[ flag <=> X (no flag) ]\n",
                "--json", "--addtypes", "--tl", "2");
        try (Context context = Context.enter()) {
            Map<?, ?> trace = object(new JsonParser(context, context.initStandardObjects()).parseValue(run.output().strip()));
            List<?> states = (List<?>) trace.get("states");
            assertEquals(2, states.size());
            for (Object state : states) checkModel(object(state), true);
        }
    }

    @Test public void textStillIncludesRequestedTypeAnnotations() throws Exception {
        Run run = run(MODEL, "--useuids", "--addtypes");
        assertTrue(run.output(), run.output().contains("Y : P"));
        assertTrue(run.output(), run.output().contains("r -> Y"));
    }

    private static Map<?, ?> object(Object value) {
        assertTrue("Expected a JSON object: " + value, value instanceof Map<?, ?>);
        return (Map<?, ?>) value;
    }

    private static void checkJson(String text) throws Exception {
        assertEquals(text, 1, text.lines().count());
        try (Context context = Context.enter()) {
            checkModel(object(new JsonParser(context, context.initStandardObjects()).parseValue(text.strip())), false);
        }
    }

    private static void checkModel(Map<?, ?> model, boolean temporal) {
        List<Map<?, ?>> elements = new ArrayList<>();
        collect(model, elements);
        Set<String> ids = new HashSet<>();
        Set<String> targets = new HashSet<>();
        boolean typed = false, reference = false;
        for (Map<?, ?> element : elements) {
            String uid = (String) element.get("uid");
            assertFalse(uid, uid.contains(" : "));
            assertTrue("Duplicate instance ID: " + uid, ids.add(uid));
            if (element.get("ident").equals("Y")) {
                assertEquals(temporal ? "Y$1" : "Y", uid);
                assertEquals("Y", element.get("declarationUid"));
                assertEquals("P", element.get("super"));
                typed = true;
            }
            if (element.get("ident").equals("r")) {
                assertEquals("P", element.get("reference"));
                targets.add((String) element.get("value"));
                reference = true;
            }
        }
        assertTrue("Missing subtype metadata", typed);
        assertTrue("Missing reference", reference);
        assertTrue("Unresolved references: " + targets + " in " + ids, ids.containsAll(targets));
    }

    private static void collect(Map<?, ?> parent, List<Map<?, ?>> result) {
        for (Object child : (List<?>) parent.get("elements")) {
            Map<?, ?> element = object(child);
            result.add(element);
            collect(element, result);
        }
    }

    private record Run(Path directory, String output) {}

    private Run run(String source, String... options) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Files.writeString(dir.resolve("model.cfr"), source);
        Path stdout = dir.resolve("stdout.txt"), stderr = dir.resolve("stderr.txt"), output = dir.resolve("solutions.txt");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", "model.cfr", "--backend", backend, "-n", "1", "--output", output.toString()));
        command.addAll(List.of(options));
        Process process = new ProcessBuilder(command).directory(dir.toFile())
                .redirectOutput(stdout.toFile()).redirectError(stderr.toFile()).start();
        try {
            process.getOutputStream().close();
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            String errors = Files.readString(stderr);
            assertEquals(Files.readString(stdout) + errors, 0, process.exitValue());
            assertEquals("", errors);
            return new Run(dir, Files.readString(output));
        } finally {
            process.destroyForcibly();
        }
    }
}
