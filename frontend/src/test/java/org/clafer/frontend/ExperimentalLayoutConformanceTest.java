package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;
import static org.junit.Assume.assumeTrue;

/** Successful --nl outputs match the reference; malformed legacy layouts remain rejected. */
public class ExperimentalLayoutConformanceTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    @Test public void positiveCorpusMatchesTheLegacyExperimentalResolver() throws Exception {
        assumeTrue("Live reference checks require -Dclafer.live=true", Boolean.getBoolean("clafer.live"));
        Path positive = Path.of(System.getProperty("clafer.dir", "../../clafer"), "test/positive").toAbsolutePath();
        assumeTrue(Files.isDirectory(positive));
        String compiler = ClaferExecutable.find();
        Process probe;
        try { probe = new ProcessBuilder(compiler, "--numeric-version").redirectOutput(ProcessBuilder.Redirect.DISCARD).start(); }
        catch (java.io.IOException e) { assumeTrue("Reference compiler not installed", false); return; }
        try { assumeTrue(probe.waitFor(30, TimeUnit.SECONDS) && probe.exitValue() == 0); }
        finally { probe.destroyForcibly(); }
        Path output = temporary.newFile().toPath();
        try (var models = Files.list(positive)) {
            for (Path model : models.filter(p -> p.toString().endsWith(".cfr"))
                    .filter(p -> !p.toString().endsWith(".des.cfr") && !p.toString().endsWith(".core.cfr")).sorted().toList()) {
                List<String> args = List.of("--nl", "-m", "clafer", "-so", model.toString());
                var command = new java.util.ArrayList<>(List.of(compiler)); command.addAll(args);
                Process reference = new ProcessBuilder(command).directory(positive.toFile()).redirectErrorStream(true)
                        .redirectOutput(output.toFile()).start();
                int status;
                try {
                    assertTrue(model + ": reference timed out", reference.waitFor(60, TimeUnit.SECONDS));
                    status = reference.exitValue();
                } finally { reference.destroyForcibly(); }
                var bytes = new ByteArrayOutputStream();
                int nativeStatus = new ClaferCommand(new ByteArrayInputStream(new byte[0]),
                        new PrintStream(bytes, true, StandardCharsets.UTF_8), "unavailable-legacy-compiler").run(args);
                String actual = bytes.toString(StandardCharsets.UTF_8).replace("\r\n", "\n");
                if (status == 0) {
                    assertEquals(model + ": " + actual, 0, nativeStatus);
                    assertEquals(model.toString(), Files.readString(output).replace("\r\n", "\n"), actual);
                } else {
                    // Native errors retain original positions; the old resolver reports
                    // rewritten positions or crashes, so diagnostic strings intentionally differ.
                    assertNotEquals(model + ": accepted a legacy layout error", 0, nativeStatus);
                }
            }
        }
    }
}
