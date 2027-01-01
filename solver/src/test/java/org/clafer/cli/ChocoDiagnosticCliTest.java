package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class ChocoDiagnosticCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    @Test public void compileErrorsPrintTheirMessageWithoutAStackTrace() throws Exception {
        String source = "s -> string\n[ s = \"a\" + (\"x\", \"b\") ]\n";
        for (String backend : List.of("auto", "choco")) {
            for (List<String> mode : List.of(List.<String>of(), List.of("--moo"), List.of("--all"))) {
                Run run = run(source, backend, mode);
                assertEquals(run.stdout() + run.stderr(), 1, run.status());
                assertTrue(run.stderr(), run.stderr().startsWith("clafersg: Choco-solver supports unions of strings"));
                assertTrue(run.stderr(), run.stderr().contains("this operation requires a single string"));
                assertEquals(run.stderr(), 1, run.stderr().lines().count());
                assertFalse(run.stderr(), run.stderr().contains("Exception"));
                assertFalse(run.stderr(), run.stderr().contains("\tat "));
                assertFalse(run.stdout(), run.stdout().contains("supports unions of strings"));
                assertFalse(run.stdout(), run.stdout().contains("Generated"));
                assertEquals("", run.instances());
            }
        }
    }

    @Test public void typeErrorsKeepTheirPositionWithoutAStackTrace() throws Exception {
        String source = "s -> string\n[ #(s.dref, s.dref) = 1 ]\n";
        for (String backend : List.of("auto", "choco")) {
            for (List<String> mode : List.of(List.<String>of(), List.of("--moo"),
                    List.of("--all"), List.of("--repl"), List.of("-v"))) {
                String model = source + (mode.contains("--moo") ? "<< minimize #s >>\n"
                        : mode.contains("-v") ? "assert [ some s ]\n" : "");
                Run run = run(model, backend, mode);
                assertEquals(run.stdout() + run.stderr(), 1, run.status());
                assertEquals(List.of("clafersg: 2:3: Cannot |string|"), run.stderr().lines().toList());
                assertFalse(run.stdout(), run.stdout().contains("Cannot |string|"));
                assertFalse(run.stdout(), run.stdout().contains("Generated"));
                assertEquals("", run.instances());
            }
        }
    }

    @Test public void successfulAndUnsatisfiableModelsRetainTheirOutcomes() throws Exception {
        Run sat = run("s -> string\n[ s = \"a\" + \"x\" ]\n", "choco", List.of());
        assertEquals(sat.stdout() + sat.stderr(), 0, sat.status());
        assertEquals("", sat.stderr());
        assertTrue(sat.stdout(), sat.stdout().contains("Generated 1 instance(s)"));
        assertTrue(sat.instances(), sat.instances().startsWith("{"));
        Run unsat = run("A\n[ no A ]\n", "choco", List.of());
        assertEquals(unsat.stdout() + unsat.stderr(), 0, unsat.status());
        assertEquals("", unsat.stderr());
        assertTrue(unsat.stdout(), unsat.stdout().contains("Generated 0 instance(s)"));
        assertEquals("", unsat.instances());
    }

    private record Run(int status, String stdout, String stderr, String instances) {}

    private Run run(String source, String backend, List<String> mode) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Path model = Files.writeString(dir.resolve("model.cfr"), source);
        Path stdout = dir.resolve("stdout.txt"), stderr = dir.resolve("stderr.txt"), instances = dir.resolve("instances.json");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", model.toString(), "--backend", backend, "--json", "--output", instances.toString(),
                "--savedir", dir.toString(), "-n", "1"));
        command.addAll(mode);
        Process process = new ProcessBuilder(command).redirectOutput(stdout.toFile()).redirectError(stderr.toFile()).start();
        try {
            process.getOutputStream().close();
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(stdout), Files.readString(stderr), Files.readString(instances));
        } finally { process.destroyForcibly(); }
    }
}
