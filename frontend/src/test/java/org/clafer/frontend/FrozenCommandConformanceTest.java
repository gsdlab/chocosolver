package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Properties;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;

/** Replay independently captured Haskell results; Java must never invoke the reference compiler. */
@RunWith(Parameterized.class)
public class FrozenCommandConformanceTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    @Parameterized.Parameter(0) public String mode;
    @Parameterized.Parameter(1) public Path fixture;
    static final List<String> Outputs = List.of(".des.cfr", ".core.cfr", ".cfr-map",
            ".des.cfr-scope", ".core.cfr-scope", ".als");

    @Parameterized.Parameters(name = "{0} {1}")
    public static List<Object[]> fixtures() throws IOException {
        Path root = ClaferParserConformanceTest.clafer().toPath().resolve("test/cli");
        assertTrue("Missing frozen CLI reference: " + root, Files.isDirectory(root));
        List<Object[]> result = new ArrayList<>();
        for (String mode : List.of("rich", "core", "provenance", "alloy")) {
            try (var files = Files.list(root.resolve(mode))) {
                List<Path> cases = files.filter(p -> p.toString().endsWith(".properties")).sorted().toList();
                assertFalse("Empty frozen CLI reference: " + mode, cases.isEmpty());
                cases.forEach(p -> result.add(new Object[]{mode, p}));
            }
        }
        return result;
    }

    static Properties read(Path file) throws IOException {
        Properties result = new Properties();
        try (var reader = Files.newBufferedReader(file, StandardCharsets.UTF_8)) { result.load(reader); }
        return result;
    }

    @Test public void matchesFrozenReference() throws Exception {
        Properties expected = read(fixture);
        String name = fixture.getFileName().toString().replaceFirst("\\.properties$", "");
        Path work = temporary.newFolder().toPath();
        Path inputs = ClaferParserConformanceTest.clafer().toPath().resolve("test/positive");
        Path sourceModel = inputs.resolve(name);
        if (ModelOptions.of(Files.readString(sourceModel, StandardCharsets.UTF_8)).imports().isEmpty()) {
            Files.copy(sourceModel, work.resolve(name));
            Path scopeFile = inputs.resolve(name.substring(0, name.length() - 4) + ".cfr-scope");
            if (Files.exists(scopeFile)) Files.copy(scopeFile, work.resolve(scopeFile.getFileName()));
        } else {
            try (var files = Files.list(inputs)) {
                for (Path input : files.filter(p -> p.toString().endsWith(".cfr") || p.toString().endsWith(".cfr-scope")).toList())
                    Files.copy(input, work.resolve(input.getFileName()));
            }
        }
        Path model = work.resolve(name);
        if (mode.equals("alloy") && expected.getProperty("stdout").contains("Alloy output unavailable because the model contains:")) {
            // Legacy exit-success-without-an-artifact is a bug, not the Java CLI contract.
            // Check the backend limitation itself; separate CLI diagnostic regressions cover the improved contract.
            ToIr.Result ir = ToIr.read(model.toString());
            assertEquals(List.of(), ir.messages());
            try {
                int traceLength = ir.files().options().traceLength().orElse(10);
                boolean keepUnused = ir.files().options().others().contains("-k")
                        || ir.files().options().others().contains("--keep-unused");
                AlloyGenerator.generate(ir.model(), ir.scopes().orElseThrow().clafers(), traceLength, keepUnused, false);
                fail("Expected native rejection of the unsupported Alloy construct");
            } catch (AlloyGenerator.UnsupportedModel error) {
                assertTrue(error.getMessage(), expected.getProperty("stdout").contains(error.getMessage()));
                assertNull(expected.getProperty("artifact.als"));
            }
            return;
        }
        List<String> args = new ArrayList<>(List.of("-m", mode.equals("alloy") ? "alloy" : "clafer"));
        if (mode.equals("rich") || mode.equals("core")) args.add("--meta-data");
        if (mode.equals("core") || mode.equals("provenance")) args.add("--core");
        if (mode.equals("provenance")) args.add("--record-provenance");
        args.add(model.toString());
        var bytes = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(new byte[0]),
                new PrintStream(bytes, true, StandardCharsets.UTF_8), work.resolve("unavailable-legacy-compiler").toString()).run(args);
        assertEquals(bytes.toString(StandardCharsets.UTF_8), Integer.parseInt(expected.getProperty("exit")), code);
        assertEquals(expected.getProperty("stdout"), normalize(bytes.toString(StandardCharsets.UTF_8), work));
        String base = name.substring(0, name.length() - 4);
        for (String suffix : Outputs) {
            Path file = work.resolve(base + suffix);
            String actual = Files.exists(file) ? normalize(Files.readString(file), work) : null;
            String reference = expected.getProperty("artifact" + suffix);
            if (mode.equals("alloy") && suffix.equals(".als"))
                reference = StaticFinalityReference.corrected(name, reference);
            if (mode.equals("alloy") && name.equals("parent_of_top_level.cfr") && suffix.equals(".als")) {
                // Parentheses around an atomic relation do not change its Alloy meaning.
                reference = reference.replaceAll("\\((alive_\\w+)\\)", "$1");
                actual = actual.replaceAll("\\((alive_\\w+)\\)", "$1");
            }
            if (mode.equals("alloy") && name.equals("let_binding.cfr") && suffix.equals(".als")) {
                // #201: native Alloy let shares same-state expressions. The original
                // Haskell capture remains intact; this intentional difference has
                // cross-backend semantic coverage in LetBackendConformanceTest.
                try (var golden = getClass().getResourceAsStream("/alloy-let/let_binding.als")) {
                    assertNotNull("Missing optimized let golden", golden);
                    reference = new String(golden.readAllBytes(), StandardCharsets.UTF_8);
                }
            }
            if (mode.equals("alloy") && name.equals("mergeExpAndSetExpAlloy.cfr") && suffix.equals(".als")) {
                reference = ReferenceTargetTest.correctedAlloyReference(reference);
            }
            if (mode.equals("alloy") && suffix.equals(".als")) {
                reference = appendRecursiveContainmentAcyclicity(name, reference);
            }
            assertEquals(suffix, ParentNavigationTest.correctedReference(name, reference), actual);
        }
    }

    /**
     * #349: recursive containment SCCs now emit an acyclicity fact so Alloy
     * cannot satisfy models with disconnected containment cycles.
     */
    private static String appendRecursiveContainmentAcyclicity(String name, String reference) {
        if (reference == null) {
            return null;
        }
        return switch (name) {
            case "mutually_recursive_abstract_clafers.cfr" ->
                    reference + "fact { always (no (iden & ^(@r_b + @r_a))) }\n";
            case "nested_clafer_extends_enclosing_abstract.cfr" ->
                    reference + "fact { always (no (iden & ^@r_p)) }\n";
            case "umlcd_model.cfr" ->
                    reference + "fact { always (no (iden & ^@r_qualifier)) }\n";
            default -> reference;
        };
    }

    static String normalize(String text, Path work) {
        return text.replace("\r\n", "\n").replace(work.toString() + java.io.File.separator, "")
                .replace(work.toString().replace('\\', '/') + "/", "");
    }
}
