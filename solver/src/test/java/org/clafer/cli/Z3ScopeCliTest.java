package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class Z3ScopeCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private Path model(String source) throws Exception {
        return Files.writeString(temporary.newFolder().toPath().resolve("model.cfr"), source);
    }

    private Map<String, Long> scopes(Path file, String... args) throws Exception {
        return Z3Cli.read(file.toFile(), Main.optionParser().parse(args)).scopes().orElseThrow().clafers();
    }

    @Test public void globalDefaultsRetainAllInferredDeclarationScopes() throws Exception {
        for (String source : List.of("A 3\n", "A 2..3\n", "A 3\nB *\n", "A 2\n  B 3\n",
                "abstract T\n  c 2\nA : T 2\n", "enum E = a | b | c\nR -> E\n",
                "A *\n[ #A = 3 ]\n", "abstract Unused\nA\n")) {
            Path file = model(source);
            Map<String, Long> inferred = scopes(file);
            for (String n : List.of("1", "2", "5")) {
                assertEquals(source, inferred, scopes(file, "--scope", n));
                assertEquals(source, inferred, scopes(file, "--all=" + n));
            }
            Path scope = Path.of(file + "-scope");
            Files.writeString(scope, "[{\"defaultScope\":1}]");
            assertEquals(source, inferred, scopes(file));
            assertEquals(source, inferred, scopes(file, "--scope", "2", "--all=3"));
            assertEquals(source, inferred, Z3Cli.readFallback(file.toFile(),
                    Main.optionParser().parse("--scope", "1")).scopes().orElseThrow().clafers());
        }
    }

    @Test public void reportedModelsMatchChocoWithSmallGlobalDefaults() throws Exception {
        record Example(String source, int count) {}
        for (Example example : List.of(new Example("A 3\n", 1), new Example("A 2..3\n", 2),
                new Example("A 3\nB *\n", 2), new Example("A 2\n  B 3\n", 1),
                new Example("abstract T\n  c 2\nA : T 2\n", 1),
                new Example("enum E = a | b | c\nR -> E\n", 3))) {
            Path file = model(example.source());
            for (String n : List.of("1", "2")) {
                for (String backend : List.of("choco", "z3")) {
                    Run run = run(file, backend, "--scope", n, "--noprint");
                    assertTrue(run.toString(), run.output().contains("Generated " + example.count() + " instance(s)"));
                }
            }
        }
    }

    @Test public void allSavesTheCompleteCardinalityRange() throws Exception {
        for (String backend : List.of("choco", "z3")) {
            Path file = model("A 2..3\n");
            Run run = run(file, backend, "--all=1", "--json");
            try (var files = Files.list(file.getParent())) {
                assertEquals(run.toString(), 2, files.filter(p -> p.toString().endsWith(".data")).count());
            }
        }
    }

    @Test public void explicitModelsStillUseGlobalDefaultsAndNamedScopesWin() throws Exception {
        Path file = model("//# OPTIONS --explicit\n0..* A 0..* {}\n");
        assertEquals(Map.of("A", 1L), scopes(file));
        assertEquals(Map.of("A", 2L), scopes(file, "--scope", "2"));
        assertEquals(Map.of("A", 3L), scopes(file, "--all=3"));
        Path scope = Path.of(file + "-scope");
        Files.writeString(scope, "[{\"defaultScope\":3}]");
        assertEquals(Map.of("A", 3L), scopes(file, "--all=4"));
        assertEquals(Map.of("A", 2L), scopes(file, "--scope", "2", "--all=4"));
        assertTrue(run(file, "z3", "--scope", "2").output().contains("Generated 3 instance(s)"));
        // A scope file without a default still suppresses --all's fallback default.
        Files.writeString(scope, "[{\"int\":[0,1]}]");
        assertEquals(Map.of("A", 1L), scopes(file, "--all=4"));
        Files.writeString(scope, "[{\"defaultScope\":3},{\"lpqName\":\"A\",\"scope\":2}]");
        assertEquals(Map.of("A", 2L), scopes(file, "--scope", "1"));

        file = model("A 2..3\n");
        scope = Path.of(file + "-scope");
        Files.writeString(scope, "[{\"lpqName\":\"A\",\"scope\":2}]");
        assertEquals(Map.of("A", 2L), scopes(file, "--scope", "1"));
        assertTrue(run(file, "z3", "--scope", "1").output().contains("Generated 1 instance(s)"));
        Files.writeString(scope, "[{\"lpqName\":\"A\",\"scope\":1}]");
        assertTrue(run(file, "z3", "--scope", "5").output().contains("Generated 0 instance(s)"));
    }

    @Test public void temporalAndOptimizationModesRetainTheInferredBounds() throws Exception {
        Path file = model("A 3\n[ always (#A = 3) ]\n");
        assertTrue(run(file, "z3", "--scope", "1", "--tl", "2", "-n", "1")
                .output().contains("Generated 1 trace(s)"));
        file = model("A 2..3\n<< minimize #A >>\n");
        assertTrue(run(file, "z3", "--scope", "1", "--moo")
                .output().contains("Generated 1 Pareto-optimal instance(s)"));
    }

    private record Run(String output, String error) {}

    private Run run(Path file, String backend, String... args) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Path out = dir.resolve("stdout"), err = dir.resolve("stderr");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", file.toString(), "--backend", backend));
        command.addAll(List.of(args));
        Process process = new ProcessBuilder(command).redirectOutput(out.toFile()).redirectError(err.toFile()).start();
        try {
            process.getOutputStream().close();
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            Run run = new Run(Files.readString(out), Files.readString(err));
            assertEquals(run.toString(), 0, process.exitValue());
            return run;
        } finally { process.destroyForcibly(); }
    }
}
