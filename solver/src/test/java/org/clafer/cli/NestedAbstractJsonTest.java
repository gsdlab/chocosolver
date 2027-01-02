package org.clafer.cli;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import joptsimple.OptionSet;
import org.clafer.javascript.JavascriptFile;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

/** Regressions for Choco-solver JSON and instance naming with nested abstract clafers (#381). */
public class NestedAbstractJsonTest {

    @Rule
    public final TemporaryFolder tmp = new TemporaryFolder();

    private String runChoco(Path model, String... extraArgs) throws Exception {
        List<String> args = new ArrayList<>();
        args.add("--file=" + model.toAbsolutePath());
        args.addAll(List.of(extraArgs));
        OptionSet options = Main.optionParser().parse(args.toArray(new String[0]));
        JavascriptFile jf = Utils.readModel(model.toFile(), options);
        ByteArrayOutputStream baos = new ByteArrayOutputStream();
        try (PrintStream ps = new PrintStream(baos, true, StandardCharsets.UTF_8)) {
            if (options.has("v")) {
                Validate.runValidateStatus(model.toFile(), jf, options, ps);
            } else {
                Normal.runNormal(model.toFile(), jf, options, ps);
            }
        }
        return baos.toString(StandardCharsets.UTF_8);
    }

    private String runZ3(Path model, String... extraArgs) throws Exception {
        List<String> args = new ArrayList<>();
        args.add("--backend=z3");
        args.add("--file=" + model.toAbsolutePath());
        args.addAll(List.of(extraArgs));
        OptionSet options = Main.optionParser().parse(args.toArray(new String[0]));
        ByteArrayOutputStream baos = new ByteArrayOutputStream();
        try (PrintStream ps = new PrintStream(baos, true, StandardCharsets.UTF_8)) {
            Z3Cli.run(model.toFile(), options, ps);
        }
        return baos.toString(StandardCharsets.UTF_8);
    }

    private static List<String> jsonLines(String output) {
        return output.lines().map(String::trim).filter(l -> l.startsWith("{")).toList();
    }

    @Test(timeout = 60000)
    public void issue381MinimalReproducerMatchesZ3JsonAndFormalText() throws Exception {
        Path model = tmp.newFile("min.cfr").toPath();
        Files.writeString(model, """
                T
                    abstract m
                        k
                    x : m
                """, StandardCharsets.UTF_8);

        String expectedJson = "{\"formatVersion\":2,\"elements\":[{\"ident\":\"T\",\"uid\":\"T\",\"declarationUid\":\"T\",\"cardMin\":1,\"cardMax\":1,\"elements\":[{\"ident\":\"x\",\"uid\":\"x\",\"declarationUid\":\"x\",\"super\":\"m\",\"cardMin\":1,\"cardMax\":1,\"elements\":[{\"ident\":\"k\",\"uid\":\"k\",\"declarationUid\":\"k\",\"cardMin\":1,\"cardMax\":1,\"elements\":[]}]}]}]}";

        List<String> chocoJson = jsonLines(runChoco(model, "--json", "-n", "1"));
        List<String> z3Json = jsonLines(runZ3(model, "--json", "-n", "1"));
        assertEquals(List.of(expectedJson), chocoJson);
        assertEquals(z3Json, chocoJson);

        // Without --json, the unique k must not get a $1 suffix.
        String text = runChoco(model, "-n", "1");
        assertTrue("Expected k without $1 in:\n" + text, text.lines().anyMatch(l -> l.trim().equals("k")));
        assertFalse("Unexpected k$1 in:\n" + text, text.contains("k$1"));

        // --all --json must also emit the exact JSON file without crashing.
        OptionSet allOpts = Main.optionParser().parse(
                "--file=" + model.toAbsolutePath(),
                "--all=1",
                "--json");
        JavascriptFile jf = Utils.readModel(model.toFile(), allOpts);
        All.runStatic(model.toFile(), jf, allOpts);
        Path saved = Path.of(model + ".1.data");
        assertTrue("Expected saved JSON output", Files.exists(saved));
        assertEquals(expectedJson, Files.readString(saved, StandardCharsets.UTF_8).trim());
    }

    @Test(timeout = 60000)
    public void optionalReferenceAndDeeplyNestedAbstractChildrenMatchZ3() throws Exception {
        List<String> models = List.of(
                """
                T
                    abstract m
                        k ?
                    x : m
                    [ some x.k ]
                """,
                """
                T
                    abstract m
                        k -> integer
                        [ k = 1 ]
                    x : m
                """,
                """
                T
                    abstract m
                        k -> T
                    x : m
                """,
                """
                T
                    abstract m
                        abstract n
                            k
                        y : n
                    x : m
                """,
                """
                abstract a
                    abstract m
                        k
                    x : m
                t : a
                """,
                """
                T
                    abstract m
                        k
                    x : m
                    y : m
                """);

        int idx = 0;
        for (String src : models) {
            Path model = tmp.newFile("nested_" + (idx++) + ".cfr").toPath();
            Files.writeString(model, src, StandardCharsets.UTF_8);
            List<String> chocoJson = jsonLines(runChoco(model, "--json", "-n", "5"));
            List<String> z3Json = jsonLines(runZ3(model, "--json", "-n", "5"));
            assertFalse("Expected at least one JSON instance for:\n" + src, chocoJson.isEmpty());
            assertEquals("Choco-solver vs Z3 JSON mismatch for:\n" + src, z3Json, chocoJson);

            String text = runChoco(model, "-n", "1");
            assertFalse("Unexpected k$1 for:\n" + src + "\n" + text, text.contains("k$1"));
        }

        // Parallel parents with nested abstract references keep reference target and short super type names.
        Path parallel = tmp.newFile("parallel_nested_ref.cfr").toPath();
        Files.writeString(parallel, """
                Target
                T1
                    abstract m -> Target
                        k
                    x : m
                T2
                    abstract m -> Target
                        k
                    x : m
                """, StandardCharsets.UTF_8);
        assertEquals(jsonLines(runZ3(parallel, "--json", "-n", "1")),
                jsonLines(runChoco(parallel, "--json", "-n", "1")));
        String formal = runChoco(parallel, "-n", "1");
        assertTrue("Expected reference type '-> Target = Target' in:\n" + formal,
                formal.contains("-> Target = Target"));
        assertFalse("Unexpected fallback '-> clafer' in:\n" + formal, formal.contains("-> clafer"));
        String pretty = runChoco(parallel, "--prettify", "--addtypes", "-n", "1");
        assertTrue("Expected short super type 'x : m' in:\n" + pretty, pretty.contains("x : m"));
        assertFalse("Unexpected qualified super type 'x : T1__m' in:\n" + pretty, pretty.contains("x : T1__m"));
    }

    @Test(timeout = 60000)
    public void explicitModelAndValidateJsonWithNestedAbstractWork() throws Exception {
        Path explicit = tmp.newFile("explicit_nested.cfr").toPath();
        Files.writeString(explicit, """
                //# OPTIONS --explicit --core
                0..* T 1..1 {
                  abstract 0..* m 0..* {
                    0..* k 1..1 {}
                  }
                  0..* x : m 1..1 {}
                }
                """, StandardCharsets.UTF_8);
        List<String> chocoJson = jsonLines(runChoco(explicit, "--json", "-n", "1"));
        assertEquals(List.of(
                "{\"formatVersion\":2,\"elements\":[{\"ident\":\"T\",\"uid\":\"T\",\"declarationUid\":\"T\",\"cardMin\":1,\"cardMax\":1,\"elements\":[{\"ident\":\"x\",\"uid\":\"x\",\"declarationUid\":\"x\",\"super\":\"m\",\"cardMin\":1,\"cardMax\":1,\"elements\":[{\"ident\":\"k\",\"uid\":\"k\",\"declarationUid\":\"k\",\"cardMin\":1,\"cardMax\":1,\"elements\":[]}]}]}]}"),
                chocoJson);

        Path failingAssert = tmp.newFile("assert_nested.cfr").toPath();
        Files.writeString(failingAssert, """
                T
                    abstract m
                        k
                    x : m
                assert [ no T.x.k ]
                """, StandardCharsets.UTF_8);
        List<String> witnessJson = jsonLines(runChoco(failingAssert, "-v", "--json"));
        assertEquals(1, witnessJson.size());
        assertTrue(witnessJson.get(0).contains("\"declarationUid\":\"k\""));
    }
}
