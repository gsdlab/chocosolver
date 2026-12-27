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
        return runWithJvmArgs(List.of(), arguments);
    }
    private Run runWithJvmArgs(List<String> jvmArgs, String... arguments) throws Exception {
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString()));
        command.addAll(jvmArgs);
        command.addAll(List.of("-Dclafer.executable=missing-haskell-compiler", "-cp",
                System.getProperty("java.class.path"), Main.class.getName()));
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
        assertTrue(json.output(), json.output().startsWith("{\"formatVersion\":2,\"elements\":["));
        assertTrue(json.output(), json.output().contains("\"uid\":\"A\""));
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
        for (String flag : List.of("--repl", "--all", "--haskell-frontend", "--prettify")) {
            Run invalid = run("--file", model.toString(), "--alloysolution", xml.toString(), flag, "--output", output.toString());
            assertEquals(invalid.output(), 1, invalid.exit());
            assertFalse(invalid.output(), invalid.output().contains("\tat "));
            assertEquals("keep me", Files.readString(output));
        }
        Run conflictingFormat = run("--file", model.toString(), "--alloysolution", xml.toString(),
                "--json", "--dot", "--output", output.toString());
        assertEquals(1, conflictingFormat.exit());
        assertTrue(conflictingFormat.output(), conflictingFormat.output().contains("--json and --dot"));
        assertEquals("keep me", Files.readString(output));
        Run missingXml = run("--file", model.toString(), "--alloysolution",
                tmp.getRoot().toPath().resolve("missing.xml").toString(), "--output", output.toString());
        assertEquals(1, missingXml.exit());
        assertTrue(missingXml.output(), missingXml.output().contains("does not exist"));
        assertEquals("keep me", Files.readString(output));
        Run dirXml = run("--file", model.toString(), "--alloysolution", tmp.getRoot().toString());
        assertEquals(1, dirXml.exit());
        assertTrue(dirXml.output(), dirXml.output().contains("directory"));
    }

    @Test public void jsonIgnoresAddTypesOnUidAndUnicodeStdoutIsUtf8() throws Exception {
        Path model = file("typed.cfr", "abstract Base\nSub : Base\n  s -> string\n[ Sub.s = \"café\" ]\n");
        Path xml = file("typed.xml", "<alloy><instance><sig label=\"Int\" ID=\"0\"/>"
                + "<sig label=\"this/Base\" ID=\"1\" abstract=\"yes\"/>"
                + "<sig label=\"this/Sub\" ID=\"2\"><atom label=\"Sub$0\"/></sig>"
                + "<sig label=\"this/s\" ID=\"3\"><atom label=\"s$0\"/></sig>"
                + "<field label=\"r_s\" ID=\"4\"><tuple><atom label=\"Sub$0\"/><atom label=\"s$0\"/></tuple>"
                + "<types><type ID=\"2\"/><type ID=\"3\"/></types></field>"
                + "<field label=\"s_ref\" ID=\"5\"><tuple><atom label=\"s$0\"/><atom label=\"0\"/></tuple>"
                + "<types><type ID=\"3\"/><type ID=\"0\"/></types></field>"
                + "</instance></alloy>");
        Run json = run("--file", model.toString(), "--alloysolution", xml.toString(), "--json", "--addtypes");
        assertEquals(json.output(), 0, json.exit());
        assertTrue(json.output(), json.output().contains("\"uid\":\"Sub\""));
        assertTrue(json.output(), json.output().contains("\"super\":\"Base\""));
        assertTrue(json.output(), json.output().contains("\"value\":\"café\""));
        Run text = runWithJvmArgs(List.of("-Dstdout.encoding=ISO-8859-1", "-Dstderr.encoding=ISO-8859-1"),
                "--file", model.toString(), "--alloysolution", xml.toString());
        assertEquals(text.output(), 0, text.exit());
        assertTrue(text.output(), text.output().contains("s -> café"));
    }
}
