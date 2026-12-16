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

public class AlloyImportMainTest {
    @Rule public TemporaryFolder tmp = new TemporaryFolder();

    private static final String XML = "<alloy><instance>"
            + "<sig label=\"Int\" ID=\"0\"/><sig label=\"this/A\" ID=\"1\"><atom label=\"A$0\"/></sig>"
            + "</instance></alloy>";
    private record Run(int exit, String output) {}
    private Run run(String... arguments) throws Exception {
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "-Dclafer.executable=missing-haskell-compiler", "-cp", System.getProperty("java.class.path"), Main.class.getName()));
        command.addAll(List.of(arguments));
        Path log = tmp.newFile().toPath();
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(log.toFile()).start();
        try {
            assertTrue("import timed out", process.waitFor(30, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(log).replace("\r\n", "\n"));
        } finally { process.destroyForcibly(); }
    }
    private Path file(String name, String text) throws Exception {
        return Files.writeString(tmp.getRoot().toPath().resolve(name), text);
    }
    @Test public void cliImportsWithBothAliasesAndJavaImports() throws Exception {
        Path model = file("model.cfr", "//# OPTIONS --import=part.cfr\n[ no A ]\n");
        file("part.cfr", "A\n");
        Path xml = file("saved.xml", XML);
        Run json = run("--file", model.toString(), "--alloy-solution", xml.toString(), "--json");
        assertEquals(json.output(), 0, json.exit());
        assertTrue(json.output(), json.output().startsWith("{\"elements\":["));
        assertTrue(json.output(), json.output().contains("\"uid\":\"A$1\""));
        Path output = file("saved.dot", "old contents");
        Run dot = run("--file", model.toString(), "--alloysolution", xml.toString(), "--dot", "--output", output.toString());
        assertEquals(dot.output(), 0, dot.exit());
        assertEquals("", dot.output());
        assertTrue(Files.readString(output).contains("digraph"));
        Run text = run("--file", model.toString(), "--alloysolution", xml.toString());
        assertEquals(text.output(), 0, text.exit());
        assertEquals("A\n", text.output());
    }
    @Test public void failuresLeaveExistingOutputIntact() throws Exception {
        Path model = file("model.cfr", "A\n");
        Path xml = file("saved.xml", "<alloy/>");
        Path output = file("output.json", "keep me");
        Run malformed = run("--file", model.toString(), "--alloysolution", xml.toString(), "--output", output.toString());
        assertEquals(1, malformed.exit());
        assertTrue(malformed.output(), malformed.output().contains("no instance"));
        assertEquals("keep me", Files.readString(output));
        Files.writeString(xml, XML);
        for (String flag : List.of("--repl", "--all", "--haskell-frontend")) {
            Run invalid = run("--file", model.toString(), "--alloysolution", xml.toString(), flag, "--output", output.toString());
            assertEquals(invalid.output(), 1, invalid.exit());
            assertFalse(invalid.output(), invalid.output().contains("\tat "));
            assertEquals("keep me", Files.readString(output));
        }
    }
}
