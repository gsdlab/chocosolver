package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class StringLiteralCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    @Test public void chocoAndZ3EmitTheSameActualStringValues() throws Exception {
        for (String backend : List.of("choco", "z3")) {
            assertValue(backend, "s -> string = \"a\"+\"x\"\n[ s = \"ax\" ]\n", "\"ax\"");
            assertValue(backend, "s -> string = \"\"\n", "\"\"");
            assertValue(backend, "s -> string = \"\\\"quoted\\\"\"\n", "\"\\\"quoted\\\"\"");
            assertValue(backend, "s -> string = \"a\\nb\"\n", "\"a\\nb\"");
        }
    }

    private void assertValue(String backend, String source, String valueJson) throws Exception {
        Path dir = temporary.getRoot().toPath();
        Path model = Files.writeString(dir.resolve("model.cfr"), source);
        // Choco-solver's default alphabet is printable ASCII; admit newline for this test.
        Files.writeString(dir.resolve("model.cfr-scope"), "[{\"chars\":[1,255]}]");
        Path json = dir.resolve("instance.json"), log = dir.resolve("log.txt");
        var command = List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--backend", backend, "--file", model.toString(), "--json", "--output", json.toString(), "-n", "1");
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(log.toFile()).start();
        try {
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            assertEquals(Files.readString(log), 0, process.exitValue());
            String output = Files.readString(json);
            assertEquals(output, 1, output.lines().count());
            assertTrue(output, output.contains("\"value\":" + valueJson));
        } finally { process.destroyForcibly(); }
    }
}
