package org.clafer.cli;

import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class BitVecCliTest {

    @Rule
    public final TemporaryFolder tmp = new TemporaryFolder();

    private record Run(int status, String out, String err) {
        String output() { return out + err; }
        Run success() { assertEquals(output(), 0, status); return this; }
        Run failure() { assertNotEquals(output(), 0, status); return this; }
        Run contains(String text) { assertTrue("Expected '" + text + "' in:\n" + output(), output().contains(text)); return this; }
    }

    private Path model(String source) throws Exception {
        Path file = tmp.newFile("bv_" + System.nanoTime() + ".cfr").toPath();
        Files.writeString(file, source, StandardCharsets.UTF_8);
        return file;
    }

    private Run run(String... args) throws Exception {
        List<String> cmd = new ArrayList<>();
        cmd.add(Path.of(System.getProperty("java.home"), "bin", "java").toString());
        cmd.add("-cp");
        cmd.add(System.getProperty("java.class.path"));
        cmd.add(Main.class.getName());
        cmd.addAll(Arrays.asList(args));
        Process p = new ProcessBuilder(cmd).start();
        assertTrue("CLI timed out", p.waitFor(60, TimeUnit.SECONDS));
        return new Run(p.exitValue(),
                new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8),
                new String(p.getErrorStream().readAllBytes(), StandardCharsets.UTF_8));
    }

    @Test
    public void autoBackendSelectsZ3ForStaticAndTemporalBitVectors() throws Exception {
        Path staticBv = model("m -> bv16\n[ m * 3 = 1 ]\n");
        run("--file", staticBv.toString()).success()
                .contains("Solving with Z3 (the model has bitvector values)...")
                .contains("0xaaab")
                .contains("Generated 1 instance(s)");

        run("--file", staticBv.toString(), "--json").success()
                .contains("\"type\":\"bv\",\"width\":16,\"hex\":\"0xaaab\",\"unsigned\":\"43691\"");

        run("--file", staticBv.toString(), "--moo").success()
                .contains("m -> bv16 = 0xaaab");

        Path temporalBv = model("""
                c -> bv4
                [ initially c = 0 ]
                [ G (let prev = c.dref in X (c = prev + 1)) ]
                assert [ G (c <= 0xF) ]
                """);
        run("--file", temporalBv.toString(), "-v", "--tl", "4").success()
                .contains("Solving with Z3 (the model has bitvector values)...")
                .contains("Assertion holds");
    }

    @Test
    public void chocoAndAlloyReportCleanUnsupportedDiagnostics() throws Exception {
        Path bv = model("x -> bv32\n[ x = 0x1234 ]\n");
        run("--backend", "choco", "--file", bv.toString()).failure()
                .contains("Choco-solver does not solve bv32")
                .contains("For models with bitvector values, use --backend z3.");

        run("--backend", "alloy", "--file", bv.toString()).failure()
                .contains("bv32")
                .contains("--backend z3");
    }
}
