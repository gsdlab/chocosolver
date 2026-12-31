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
        String name = model.getFileName().toString();
        // Copy only the target model unless it imports others, matching FrozenCommandConformanceTest.
        if (ModelOptions.of(Files.readString(model, StandardCharsets.UTF_8)).imports().isEmpty()) {
            Files.copy(model, work.resolve(name));
            Path scopeFile = model.getParent().resolve(name.substring(0, name.length() - 4) + ".cfr-scope");
            if (Files.exists(scopeFile)) Files.copy(scopeFile, work.resolve(scopeFile.getFileName()));
        } else {
            try (var files = Files.list(model.getParent())) {
                for (Path input : files.filter(p -> p.toString().endsWith(".cfr")
                        || p.toString().endsWith(".cfr-scope")).toList()) {
                    Files.copy(input, work.resolve(input.getFileName()));
                }
            }
        }
        var bytes = new ByteArrayOutputStream();
        int actualStatus = new ClaferCommand(new ByteArrayInputStream(new byte[0]),
                new PrintStream(bytes, true, StandardCharsets.UTF_8),
                work.resolve("unavailable-legacy-compiler").toString()).run(List.of(
                        "--nl", "-m", "clafer", "-so", work.resolve(name).toString()));
        String actual = FrozenCommandConformanceTest.normalize(bytes.toString(StandardCharsets.UTF_8), work);
        if (Integer.parseInt(expected.getProperty("exit")) == 0) {
            assertEquals(actual, 0, actualStatus);
            assertEquals(ParentNavigationTest.correctedReference(name, expected.getProperty("stdout")), actual);
        } else {
            // These inputs have invalid experimental layouts. Native errors retain source
            // positions; the legacy resolver reports rewritten positions or crashes, so its
            // diagnostic text is an observation, not the required error-reporting contract.
            assertNotEquals("Accepted a malformed experimental layout: " + model, 0, actualStatus);
            assertTrue("Expected parse or compile diagnostic for " + model + ", got:\n" + actual,
                    actual.contains("Parse failed") || actual.contains("Compile error"));
        }
        String base = name.substring(0, name.length() - 4);
        for (String suffix : FrozenCommandConformanceTest.Outputs) {
            Path file = work.resolve(base + suffix);
            String written = Files.exists(file)
                    ? FrozenCommandConformanceTest.normalize(Files.readString(file, StandardCharsets.UTF_8), work)
                    : null;
            assertEquals(suffix, expected.getProperty("artifact" + suffix), written);
        }
    }
}
