package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;
import javax.tools.ToolProvider;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;
import static org.junit.Assume.assumeTrue;

public class LegacyCompilerCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private record Run(int code, String out) {}

    private Run run(String source, String... args) {
        var bytes = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), "unavailable-legacy-compiler").run(List.of(args));
        return new Run(code, bytes.toString(StandardCharsets.UTF_8).replace("\r\n", "\n"));
    }

    @Test public void helpSelectorsRunWithoutACompilerOrModel() {
        for (String format : List.of("all", "one", "def", "text", "80", "all,40", "0", "ALL,TEXT", "html,40", "999999999999999")) {
            var result = run("", "--help=" + format);
            assertEquals(result.out(), 0, result.code());
            assertTrue(result.out(), result.out().contains("claferc"));
            assertTrue(result.out(), result.out().contains("--ecore2clafer"));
            assertFalse(result.out(), result.out().startsWith("<pre class=\"cmdargs\">"));
        }
        for (String flag : List.of("-?=html", "-s?=html", "--help=HTML", "--help=40,HTML", "--he=html", "--he=40,HTML")) {
            var html = run("", flag);
            assertEquals(html.out(), 0, html.code());
            assertTrue(html.out(), html.out().startsWith("<pre class=\"cmdargs\">"));
        }
        var grouped = run("", "-?s");
        assertEquals(grouped.out(), 0, grouped.code());
        assertTrue(grouped.out(), grouped.out().contains("claferc"));
        var attached = run("", "-?html");
        assertEquals(1, attached.code());
        assertFalse(attached.out(), attached.out().startsWith("<pre class=\"cmdargs\">"));
        assertEquals("<pre class=\"cmdargs\">a &lt; b &amp; c</pre>\n", CompilerHelp.render("a < b & c", "html"));
        for (String bad : List.of("unknown", "-5", "+5", "", "html,")) {
            for (String flag : List.of("--help=" + bad, "--he=" + bad, "-?=" + bad)) {
                var invalid = run("", flag);
                assertEquals(flag + ": " + invalid.out(), 1, invalid.code());
                assertTrue(flag + ": " + invalid.out(), invalid.out().contains("Invalid help format"));
                assertTrue(flag + ": " + invalid.out(), invalid.out().contains("Use --help"));
            }
        }
    }

    @Test public void experimentalLayoutPreservesTheLegacyIndentationRules() {
        var nested = run("A\n  B\n    C\n  D\nE\n", "--nl", "-m", "clafer", "-so");
        assertEquals(nested.out(), 0, nested.code());
        assertEquals(nested.out(), run("A\n  B\n    C\n  D\nE\n", "-m", "clafer", "-so").out());
        // Unlike the ordinary lexer layout, --nl / -n counts spaces only.
        assertEquals(run("A\nB\n", "-m", "clafer", "-so").out(),
                run("A\n\tB\n", "--new-layout", "-m", "clafer", "-so").out());
        assertEquals(run("A\nB\n", "-m", "clafer", "-so").out(),
                run("A\n\tB\n", "-n", "-m", "clafer", "-so").out());
        assertEquals(run("A\nB\n", "-m", "clafer", "-so").out(),
                run("A\n\tB\n", "--nl=on", "-m", "clafer", "-so").out());
        assertEquals(run("A\n  B\n", "-m", "clafer", "-so").out(),
                run("A\n\tB\n", "--nl=off", "-m", "clafer", "-so").out());
        assertEquals(run("A\n  B\n", "-m", "clafer", "-so").out(),
                run("A\n\tB\n", "--nl", "--nl=false", "-m", "clafer", "-so").out());
        assertEquals(run("A\nB\n", "-m", "clafer", "-so").out(),
                run("A\n\tB\n", "--new", "-m", "clafer", "-so").out());
        assertEquals(run("A\n  B\n", "-m", "clafer", "-so").out(),
                run("A\n\n  B\n", "--nl", "-m", "clafer", "-so").out());
        assertEquals(run("A\n  B\n  C\n", "-m", "clafer", "-so").out(),
                run("A\r\n  B\r\n\r\n  C\r\n", "--nl", "-m", "clafer", "-so").out());
        assertEquals(run("A { B }\n", "-l", "-m", "clafer", "-so").out(),
                run("A { B }\n", "--nl", "-l", "-m", "clafer", "-so").out());
        // Core lowering uses the same CLI --nl layout when locating clockless initializers.
        var coreNl = run("A\n  x -> integer := 1\n", "--nl", "--core", "-m", "clafer", "-so");
        assertEquals(coreNl.out(), 0, coreNl.code());
        assertEquals(run("A\n  x -> integer := 1\n", "--core", "-m", "clafer", "-so").out(), coreNl.out());
    }

    @Test public void experimentalLayoutUsesOriginalPositionsAndHonorsFileOptions() throws Exception {
        Path folder = temporary.newFolder().toPath();
        Files.writeString(folder.resolve("lib.cfr"), "//# OPTIONS --nl\n\nBase\n  Child : Missing\n");
        Path model = Files.writeString(folder.resolve("model.cfr"), "//# OPTIONS --nl --import=lib.cfr\nA\n");
        var result = run("", "-m", "clafer", model.toString());
        assertEquals(result.out(), 1, result.code());
        assertTrue(result.out(), result.out().contains("lib.cfr:4:"));
        var normal = ToIr.toIr("//# OPTIONS --nl=false\nA\n\tB\n");
        assertTrue(normal.messages().toString(), normal.messages().isEmpty());
        assertFalse(ModelOptions.of("//# OPTIONS --new-layout=false\nA\n").others().contains("--nl"));
        assertFalse(ModelOptions.of("//# OPTIONS --new=false\nA\n").others().contains("--nl"));
        assertFalse(ModelOptions.of("//# OPTIONS --nl=off\nA\n").others().contains("--nl"));
        assertTrue(ModelOptions.of("//# OPTIONS --nl=on\nA\n").others().contains("--nl"));
        assertTrue(ModelOptions.of("//# OPTIONS -n\nA\n").others().contains("--nl"));
        assertTrue(ModelOptions.of("//# OPTIONS --new\nA\n").others().contains("--nl"));
        // The legacy character pass counts brackets even inside quoted text.
        var bad = run("A\n  s -> string = \"[\"\n", "--nl", "-m", "clafer", "-so");
        assertEquals(bad.out(), 1, bad.code());
        assertTrue(bad.out(), bad.out().contains("Experimental layout"));
        var fragment = run("// heading\n//# FRAGMENT\n", "--nl", "-m", "clafer", "-so");
        assertEquals(fragment.out(), 1, fragment.code());
        var crlfFragment = run("// heading\r\n//# FRAGMENT\r\n", "--nl", "-m", "clafer", "-so");
        assertEquals(crlfFragment.out(), 1, crlfFragment.code());
    }

    @Test public void rawAlloyUsesTheSameExperimentalLayoutAsTheModel() {
        String source = "A\n[alloy|\n  fact Raw { no A }\n|]\n";
        var options = ModelOptions.of("//# OPTIONS --nl\n" + source);
        var escape = org.clafer.alloy.AlloyGenerator.escapes(source, options).getFirst();
        assertEquals("\n  \nfact Raw { no A }\n\n", escape.code());
        assertEquals(2, escape.source().line());
    }

    @Test public void ecoreUsesJavaWithIntactPathsAndReturnsConverterFailures() throws Exception {
        Path tools = temporary.newFolder("tools with spaces").toPath();
        Path input = Files.writeString(temporary.newFolder("models with spaces").toPath().resolve("model.ecore"), "model");
        writeConverter(tools, 0);
        var converted = run("", "-e", "--tooldir", tools.toString(), input.toString());
        assertEquals(converted.out(), 0, converted.code());
        assertTrue(converted.out(), converted.out().contains("ARG=" + input));
        var abbrConverted = run("", "--ec", "--tool=" + tools, input.toString());
        assertEquals(abbrConverted.out(), 0, abbrConverted.code());
        assertTrue(abbrConverted.out(), abbrConverted.out().contains("ARG=" + input));
        writeConverter(tools, 7);
        var failed = run("", "--ecore2clafer", "--tooldir=" + tools, input.toString());
        assertEquals(failed.out(), 7, failed.code());
        assertEquals(1, run("", "-e").code());
        assertTrue(run("", "-e", "missing.ecore").out().contains("ECore model not found"));
        assertEquals(0, run("A\n", "--ecore2clafer=false", "-m", "clafer", "-so").code());
        assertEquals(0, run("A\n", "--ecore2clafer=off", "-m", "clafer", "-so").code());
        assertEquals(0, run("A\n", "--ec=false", "-m", "clafer", "-so").code());
        Path impDir = temporary.newFolder("ecore-import").toPath();
        Files.writeString(impDir.resolve("lib.cfr"), "//# OPTIONS --ecore2clafer=false\nL\n");
        Path impModel = Files.writeString(impDir.resolve("m.cfr"), "//# OPTIONS --import=lib.cfr\nA\n");
        var imported = run("", "-m", "clafer", "-so", impModel.toString());
        assertEquals(imported.out(), 0, imported.code());
        Path badImpDir = temporary.newFolder("ecore-import-bad").toPath();
        Files.writeString(badImpDir.resolve("lib.cfr"), "//# OPTIONS -e\nL\n");
        Path badImpModel = Files.writeString(badImpDir.resolve("m.cfr"), "//# OPTIONS --import=lib.cfr\nA\n");
        var badImported = run("", "-m", "clafer", "-so", badImpModel.toString());
        assertEquals(badImported.out(), 1, badImported.code());
        assertTrue(badImported.out(), badImported.out().contains("not in an imported file"));
    }

    @Test public void ecoreRejectsSilentFailuresEvenWhenTheConverterExitsZero() throws Exception {
        Path tools = temporary.newFolder("failing converter").toPath();
        Path input = Files.writeString(temporary.newFolder().toPath().resolve("model.ecore"), "model");
        for (String stream : List.of("out", "err")) {
            writeConverter(tools, "System.out.println(\"abstract Partial\");"
                    + "new java.io.IOException(\"conversion failed\").printStackTrace(System." + stream + ");");
            var failed = run("", "-e", "--tooldir=" + tools, input.toString());
            assertEquals(failed.out(), 1, failed.code());
            assertTrue(failed.out(), failed.out().contains("conversion failed"));
            assertTrue(failed.out(), failed.out().contains("ECore converter reported an exception"));
        }
        writeConverter(tools, "System.out.println(\"  \"); System.err.println(\"JVM notice\");");
        var empty = run("", "-e", "--tooldir=" + tools, input.toString());
        assertEquals(empty.out(), 1, empty.code());
        assertTrue(empty.out(), empty.out().contains("ECore converter produced no Clafer output"));
    }

    @Test public void shippedEcoreConverterWorksOnModernJava() throws Exception {
        Path reference = Path.of(System.getProperty("clafer.dir", "../../clafer"));
        assumeTrue(Files.isRegularFile(reference.resolve("ecore2clafer.jar")));
        Path directory = Files.createTempDirectory(Path.of("."), "ecore models ");
        Path model = directory.resolve("model with spaces.ecore");
        try {
            Files.writeString(model, """
                    <?xml version="1.0" encoding="UTF-8"?>
                    <ecore:EPackage xmi:version="2.0" xmlns:xmi="http://www.omg.org/XMI"
                      xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:ecore="http://www.eclipse.org/emf/2002/Ecore"
                      name="example" nsURI="http://example.org/test" nsPrefix="example">
                      <eClassifiers xsi:type="ecore:EClass" name="Person"/>
                    </ecore:EPackage>
                    """);
            var result = run("", "-e", "--tooldir=" + reference, model.toString());
            assertEquals(result.out(), 0, result.code());
            assertTrue(result.out(), result.out().contains("abstract Person"));
        } finally {
            Files.deleteIfExists(model);
            Files.deleteIfExists(directory);
        }
    }

    private static void writeConverter(Path tools, int status) throws Exception {
        writeConverter(tools, "System.out.println(\"ARG=\"+a[0]); System.exit(" + status + ");");
    }

    private static void writeConverter(Path tools, String body) throws Exception {
        Path source = Files.writeString(tools.resolve("Converter.java"),
                "public class Converter { public static void main(String[] a) { " + body + " }}");
        assertEquals(0, ToolProvider.getSystemJavaCompiler().run(null, null, null, source.toString()));
        Manifest manifest = new Manifest();
        manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
        manifest.getMainAttributes().put(Attributes.Name.MAIN_CLASS, "Converter");
        try (var jar = new JarOutputStream(Files.newOutputStream(tools.resolve("ecore2clafer.jar")), manifest)) {
            jar.putNextEntry(new JarEntry("Converter.class"));
            Files.copy(tools.resolve("Converter.class"), jar);
            jar.closeEntry();
        }
    }
}
