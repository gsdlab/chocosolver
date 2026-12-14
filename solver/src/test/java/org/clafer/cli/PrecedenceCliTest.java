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

public class PrecedenceCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    @Test public void allBackendsWarnOnceOnStderrAndStillSolve() throws Exception {
        for (String backend : List.of("auto", "choco", "z3", "alloy")) {
            boolean temporal = backend.equals("alloy");
            run("A\n[ " + (temporal ? "G " : "") + "1+1,3 = 5 ]\n", backend, 1);
        }
        run("A\n[ G 1+1,3 = 5 ]\n", "auto", 1);
        run("A\n[ 1+(1,3) = 5 ]\n", "choco", 0);
        run("A\n[ 1+(1,3) = 5 ]\n", "z3", 0);
    }

    @Test public void importsAreDiagnosedOnceAndOutputFilesStayClean() throws Exception {
        Files.writeString(temporary.getRoot().toPath().resolve("part.cfr"), "[ 1+1,3 = 5 ]\n");
        run("//# OPTIONS --import=part.cfr\nA\n", "z3", 1);
    }

    private void run(String source, String backend, int warnings) throws Exception {
        Path dir = temporary.getRoot().toPath();
        Path model = Files.writeString(dir.resolve("model.cfr"), source);
        Path stdout = dir.resolve("stdout.txt"), stderr = dir.resolve("stderr.txt"), json = dir.resolve("instances.json");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", model.toString(), "--backend", backend, "--json", "--output", json.toString(), "-n", "1"));
        Process process = new ProcessBuilder(command).redirectOutput(stdout.toFile()).redirectError(stderr.toFile()).start();
        try {
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            String error = Files.readString(stderr), output = Files.readString(stdout);
            assertEquals(output + error, 0, process.exitValue());
            assertEquals(error, warnings, error.lines().filter(s -> s.contains("binds tighter")).count());
            assertFalse(output, output.contains("binds tighter"));
            String instances = Files.readString(json);
            assertTrue(instances, instances.startsWith("{"));
            assertFalse(instances, instances.contains("binds tighter"));
        } finally {
            process.destroyForcibly();
        }
    }
}
