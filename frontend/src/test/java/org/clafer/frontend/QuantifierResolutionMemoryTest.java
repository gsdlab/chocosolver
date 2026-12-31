package org.clafer.frontend;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Test;
import static org.junit.Assert.*;

public class QuantifierResolutionMemoryTest {

    @Test(timeout = 90000)
    public void failedAlternativesReportDiagnosticsWithinABoundedHeap() throws Exception {
        Path output = Files.createTempFile("quantifier-resolution", ".log");
        Process process = null;
        try {
            process = new ProcessBuilder(
                    Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                    "-Xmx128m", "-cp", System.getProperty("surefire.test.class.path",
                            System.getProperty("java.class.path")), Probe.class.getName())
                    .redirectErrorStream(true).redirectOutput(output.toFile()).start();
            assertTrue("Nested invalid quantifiers must finish", process.waitFor(60, TimeUnit.SECONDS));
            assertEquals(Files.readString(output), 0, process.exitValue());
        } finally {
            if (process != null && process.isAlive()) {
                process.destroyForcibly();
                process.waitFor();
            }
            Files.deleteIfExists(output);
        }
    }

    public static class Probe {
        public static void main(String[] args) {
            for (String kind : List.of("plain", "captured-let", "navigation", "outer-casts")) {
                String invalid = kind.equals("navigation") ? "z1.ref + 1" : "z1 + 1";
                String expression = invalid + " = \"s\"";
                for (int i = 0; i < (kind.equals("outer-casts") ? 3 : 16); i++) {
                    String condition = "f && " + expression;
                    if (kind.equals("captured-let")) {
                        condition = "let flag" + i + " = f in flag" + i + " && " + expression;
                    }
                    expression = "(some z" + i + " : Item | " + condition + ")";
                }
                if (kind.equals("outer-casts")) {
                    expression = "(if " + expression + " then 1 else 2)";
                    for (int i = 0; i < 24; i++) expression = "(x ^ bv8(toUInt(" + expression + ")))";
                    expression = "x = " + expression;
                }
                String source = "abstract Item -> integer\nf ?\ni1 : Item\nx -> bv8\n[ " + expression + " ]\n";
                var result = ToIr.toIr(source);
                int at = source.indexOf(invalid);
                int column = at - source.lastIndexOf('\n', at);
                assertEquals(kind, List.of("5:" + column + ": Function '=' cannot be performed on\n"
                        + "TInteger\n=\nTString"), result.messages());
                System.out.println(kind + ": diagnostic preserved");
            }
        }
    }
}
