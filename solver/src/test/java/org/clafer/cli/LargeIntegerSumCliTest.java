package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class LargeIntegerSumCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    @Test public void rangeErrorsAreDistinctFromNoInstancesAndOfferAWorkingAlternative() throws Exception {
        run(12, "choco", false);
        run(22, "choco", true);
        run(22, "z3", false);
    }

    private void run(int terms, String backend, boolean rangeError) throws Exception {
        Path dir = temporary.getRoot().toPath();
        String source = "x -> integer\n[ x in 1, 2 ]\n[ "
                + String.join(" + ", Collections.nCopies(terms, "x.dref")) + " >= 0 ]\n";
        Path model = Files.writeString(dir.resolve("model.cfr"), source);
        Path log = dir.resolve("log.txt");
        var command = List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--backend", backend, "--file", model.toString(), "--maxint", "100000000", "-n", "3", "--noprint");
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(log.toFile()).start();
        try {
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            String output = Files.readString(log);
            assertEquals(output, rangeError ? 1 : 0, process.exitValue());
            if (rangeError) {
                assertTrue(output, output.contains("integer addition requires bounds [-2200000022, 2200000000]"));
                assertTrue(output, output.contains("--backend z3"));
                assertFalse(output, output.contains("Generated"));
                assertFalse(output, output.contains("Exception in thread"));
            } else {
                assertTrue(output, output.contains("Generated 2 instance(s)"));
            }
        } finally { process.destroyForcibly(); }
    }
}
