package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Properties;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;

/** Successful --nl outputs match the frozen reference; malformed layouts remain rejected. */
@RunWith(Parameterized.class)
public class ExperimentalLayoutConformanceTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    @Parameterized.Parameter public Path model;

    @Parameterized.Parameters(name = "{0}")
    public static List<Object[]> models() throws IOException {
        Path positive = ClaferParserConformanceTest.clafer().toPath().resolve("test/positive");
        assertTrue("Missing reference models: " + positive, Files.isDirectory(positive));
        try (var files = Files.list(positive)) {
            List<Object[]> cases = files.filter(p -> p.toString().endsWith(".cfr"))
                    .filter(p -> !p.toString().endsWith(".des.cfr") && !p.toString().endsWith(".core.cfr"))
                    .sorted().map(p -> new Object[]{p}).toList();
            assertFalse("Empty experimental-layout reference", cases.isEmpty());
            return cases;
        }
    }

    @Test public void matchesFrozenExperimentalResolver() throws Exception {
        Path fixture = ClaferParserConformanceTest.clafer().toPath().resolve("test/cli/nl")
                .resolve(model.getFileName() + ".properties");
        assertTrue("Missing frozen experimental-layout result: " + fixture, Files.isRegularFile(fixture));
        Properties expected = FrozenCommandConformanceTest.read(fixture);
        Path work = temporary.newFolder().toPath();
        // Keep imported models and companion scopes available without writing into the reference.
        try (var files = Files.list(model.getParent())) {
            for (Path input : files.filter(p -> p.toString().endsWith(".cfr")
                    || p.toString().endsWith(".cfr-scope")).toList()) {
                Files.copy(input, work.resolve(input.getFileName()));
            }
        }
        var bytes = new ByteArrayOutputStream();
        int actualStatus = new ClaferCommand(new ByteArrayInputStream(new byte[0]),
                new PrintStream(bytes, true, StandardCharsets.UTF_8),
                work.resolve("unavailable-legacy-compiler").toString()).run(List.of(
                        "--nl", "-m", "clafer", "-so", work.resolve(model.getFileName()).toString()));
        String actual = bytes.toString(StandardCharsets.UTF_8).replace("\r\n", "\n");
        if (Integer.parseInt(expected.getProperty("exit")) == 0) {
            assertEquals(actual, 0, actualStatus);
            assertEquals(expected.getProperty("stdout"), actual);
        } else {
            // These inputs have invalid experimental layouts. Native errors retain source
            // positions; the legacy resolver reports rewritten positions or crashes, so its
            // diagnostic text is an observation, not the required error-reporting contract.
            assertNotEquals("Accepted a malformed experimental layout: " + model, 0, actualStatus);
        }
    }
}
