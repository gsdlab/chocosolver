package org.clafer.frontend;

import java.io.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import java.util.jar.*;
import javax.tools.ToolProvider;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class NativeCompilerCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private record Run(int code, String output) {}
    private Run run(String source, String... args) {
        var output = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(output, true, StandardCharsets.UTF_8),
                temporary.getRoot().toPath().resolve("unavailable-haskell").toString()).run(List.of(args));
        return new Run(code, output.toString(StandardCharsets.UTF_8));
    }
    @Test public void commandLineChecksApplyToWholeImportedModel() throws Exception {
        Run duplicates = run("P\n  child\nQ\n  child\n", "-m", "clafer", "-cso");
        assertEquals(duplicates.output(), 1, duplicates.code());
        assertTrue(duplicates.output(), duplicates.output().contains("Duplicate clafer names"));
        assertFalse(duplicates.output(), duplicates.output().contains("unavailable-haskell"));
        Path library = Files.writeString(temporary.getRoot().toPath().resolve("lib.cfr"), "A 2\n");
        Path model = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), "//# OPTIONS --import=lib.cfr\nB\n");
        Run afm = run("", "-m", "json", "--check-afm", "-so", model.toString());
        assertEquals(afm.output(), 1, afm.code());
        assertFalse(afm.output(), afm.output().contains("unavailable-haskell"));
        Run valid = run("P\n  child ?\n", "-m", "json", "--check-duplicates", "--check-afm", "-so");
        assertEquals(valid.output(), 0, valid.code());
    }
    @Test public void noLayoutUsesBracesAndIgnoresIndentation() {
        Run indented = run("A\n  B\n", "-m", "clafer", "-lso");
        assertEquals(indented.output(), 0, indented.code());
        assertTrue(indented.output(), indented.output().contains("A 1..1 {}\n0..* B 1..1 {}"));
        Run braces = run("A { B ? }\n", "-m", "clafer", "--no-layout", "-vso");
        assertEquals(braces.output(), 0, braces.code());
        assertTrue(braces.output(), braces.output().contains("A 1..1 {\n  0..* B 0..1 {}"));
        Run fileOption = run("//# OPTIONS --no-layout\nA\n  B\n", "-m", "clafer", "-so");
        assertEquals(fileOption.output(), 0, fileOption.code());
        assertEquals(indented.output(), fileOption.output());
    }
    @Test public void richAndCoreExplicitValidationRunsNativelyWithProvenance() {
        String source = "enum T = a | b\nfinalref value -> integer := 1\n";
        for (boolean core : List.of(false, true)) {
            List<String> args = new ArrayList<>(List.of("-m", "clafer", "-m", "json", "--validate", "--record-provenance", "-so"));
            if (core) args.add("--core");
            Run result = run(source, args.toArray(String[]::new));
            assertEquals(result.output(), 0, result.code());
            assertTrue(result.output(), result.output().contains("iModule"));
            if (core) assertTrue(result.output(), result.output().contains("<stdin>"));
        }
        Run standalone = run(source, "-m", "clafer", "--core", "--record-provenance", "-so");
        assertEquals(standalone.output(), 0, standalone.code());
        assertTrue(standalone.output(), standalone.output().contains("<stdin>"));
    }
    @Test public void selectingExplicitOutputDoesNotRequireHtmlOptionsToBeRemoved() {
        Run result = run("//# OPTIONS --add-comments --self-contained --add-graph\nA\n",
                "-m", "clafer", "-vso");
        assertEquals(result.output(), 0, result.code());
        assertTrue(result.output(), result.output().startsWith("//# OPTIONS --explicit"));
    }
    @Test public void invalidExplicitArtifactFailsNativeValidation() throws Exception {
        try {
            CompilerValidation.validate(Map.of("des.cfr", "//# OPTIONS --explicit\n0..* A 1..1 { [ missing ] }\n"), temporary.getRoot().toPath());
            fail("Invalid explicit output passed validation");
        } catch (IOException e) { assertTrue(e.getMessage(), e.getMessage().contains("validation failed")); }
    }
    @Test public void missingValidatorFailsBeforeWritingAnyOutput() throws Exception {
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), "A\n");
        Run result = run("", "-m", "alloy", "-m", "html", "--meta-data", "-v", "--tooldir", temporary.getRoot().toString(), file.toString());
        assertEquals(result.output(), 1, result.code());
        assertTrue(result.output(), result.output().contains("Alloy validator not found"));
        for (String ext : List.of("als", "html", "cfr-map", "cfr-scope"))
            assertFalse(Files.exists(file.resolveSibling("model." + ext)));
    }
    @Test public void externalValidationHandlesSpacesAndReportsToolFailure() throws Exception {
        Path tools = temporary.newFolder("validator with spaces").toPath();
        validator(tools, false);
        Path file = Files.writeString(temporary.getRoot().toPath().resolve("model with spaces.cfr"), "A\n");
        Run success = run("", "-m", "alloy", "-vs", "--tooldir=" + tools, file.toString());
        assertEquals(success.output(), 0, success.code());
        assertTrue(Files.exists(file.resolveSibling("model with spaces.als")));
        validator(tools, true);
        Run failure = run("A\n", "-m", "alloy", "--validate", "-so", "--tooldir=" + tools);
        assertEquals(failure.output(), 1, failure.code());
        assertTrue(failure.output(), failure.output().contains("validator rejected model"));
        assertFalse(failure.output(), failure.output().contains("unavailable-haskell"));
    }
    @Test public void explicitCliDotToolDirIsPreservedAndFileToolDirIsRejected() {
        assertEquals(Optional.empty(), ClaferCommand.parse(List.of(), false).toolDir());
        assertEquals(Optional.of("."), ClaferCommand.parse(List.of("--tooldir=."), false).toolDir());
        Run inFile = run("//# OPTIONS --tooldir=.\nA\n", "-m", "alloy", "-vso");
        assertEquals(1, inFile.code());
        assertTrue(inFile.output(), inFile.output().contains("only be given on the command line"));
    }
    private static void validator(Path directory, boolean reject) throws Exception {
        String source = "public class Validator { public static void main(String[] args) throws Exception {"
                + "if (!args[0].equals(\"exec\") || !args[2].equals(\"*\")) throw new Exception(\"arguments\");"
                + "if (!java.nio.file.Files.readString(java.nio.file.Path.of(args[args.length-1])).contains(\"sig\")) throw new Exception(\"model\");"
                + (reject ? "System.out.println(\"validator rejected model\"); System.exit(2);" : "") + "}}";
        Path java = Files.writeString(directory.resolve("Validator.java"), source);
        assertEquals(0, ToolProvider.getSystemJavaCompiler().run(null, null, null, "-d", directory.toString(), java.toString()));
        Manifest manifest = new Manifest();
        manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
        manifest.getMainAttributes().put(Attributes.Name.MAIN_CLASS, "Validator");
        try (JarOutputStream jar = new JarOutputStream(Files.newOutputStream(directory.resolve("alloy6.2.0.jar")), manifest)) {
            jar.putNextEntry(new JarEntry("Validator.class"));
            Files.copy(directory.resolve("Validator.class"), jar); jar.closeEntry();
        }
    }
}
