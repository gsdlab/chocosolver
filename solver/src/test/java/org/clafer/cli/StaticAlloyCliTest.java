package org.clafer.cli;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

/** Exercise the public Alloy path without a Haskell executable. */
public class StaticAlloyCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private record Run(int status, String output) {
        Run success() { assertEquals(output, 0, status); return this; }
        Run failure() { assertNotEquals(output, 0, status); return this; }
        Run contains(String text) { assertTrue(output, output.contains(text)); return this; }
        Run excludes(String text) { assertFalse(output, output.contains(text)); return this; }
    }

    private Path model(String source) throws Exception {
        return Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), source);
    }

    private Run run(Path file, String input, String... args) throws Exception {
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED",
                "-Dclafer.executable=" + temporary.getRoot().toPath().resolve("no-haskell-compiler"),
                "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--backend", "alloy", "--file", file.toString()));
        command.addAll(List.of(args));
        Path output = temporary.newFile().toPath();
        Process process = new ProcessBuilder(command).directory(temporary.getRoot())
                .redirectErrorStream(true).redirectOutput(output.toFile()).start();
        try {
            try (var stdin = process.getOutputStream()) { stdin.write(input.getBytes(StandardCharsets.UTF_8)); }
            assertTrue("CLI did not finish", process.waitFor(60, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(output).replace("\r\n", "\n"));
        } finally { process.destroyForcibly(); }
    }

    @Test public void enumeratesStaticInstancesAndHonorsLimit() throws Exception {
        Path file = model("A ?\n");
        Run all = run(file, "", "--useuids").success().contains("Generated 2 instance(s)")
                .contains("=== Instance 1 Begin ===").contains("=== Instance 2 Begin ===").excludes("trace(s)");
        assertEquals(1, all.output().lines().filter(l -> l.equals("A")).count());
        run(file, "", "-n", "1", "--noprint").success().contains("Generated 1 instance(s)").excludes("=== Instance");
    }

    @Test public void globalScopeRaisesDefaultsAndRetainsInferredAndNamedBounds() throws Exception {
        Path file = model("A *\n");
        run(file, "", "--scope", "2", "--noprint").success().contains("Generated 3 instance(s)");
        run(Path.of("model.cfr"), "", "--all=2", "--json", "--savedir", "saved").success();
        try (var files = Files.list(temporary.getRoot().toPath().resolve("saved"))) { assertEquals(3, files.count()); }
        Files.writeString(Path.of(file + "-scope"), "[{\"lpqName\":\"A\",\"scope\":3}]");
        run(Path.of("model.cfr"), "", "--all", "--scope", "2", "--json", "--savedir", "named").success();
        try (var files = Files.list(temporary.getRoot().toPath().resolve("named"))) { assertEquals(4, files.count()); }
        file = model("A 3\n");
        run(file, "", "--scope", "1", "--noprint").success().contains("Generated 1 instance(s)");
        // Abstract supertypes must hold the sum of their concrete subtypes when scopes are raised
        file = model("abstract Item\nA : Item *\nB : Item *\n");
        run(file, "", "--scope", "2", "--noprint").success().contains("Generated 9 instance(s)");
        Files.writeString(Path.of(file + "-scope"), "[{\"lpqName\":\"A\",\"scope\":2},{\"lpqName\":\"B\",\"scope\":2}]");
        run(Path.of("model.cfr"), "", "--all", "--json", "--savedir", "abs-named").success();
        try (var files = Files.list(temporary.getRoot().toPath().resolve("abs-named"))) { assertEquals(9, files.count()); }
        // One-sig enum literals must stay at scope 1 even under a higher global scope
        file = model("enum Color = Red | Blue\nx -> Color *\n");
        run(file, "scope\nq\n", "--scope", "5", "--repl").success()
                .contains("Red scope = 1").contains("Blue scope = 1").contains("Color scope = 2").contains("x scope = 5");
    }

    @Test public void nestedInheritanceReferencesStringsAndIntegersReachJson() throws Exception {
        Path file = model("abstract Thing\n  label -> string = \"café\"\n"
                + "Item : Thing\n  count -> integer = -3\nSelected -> Thing = Item\n");
        Path json = temporary.getRoot().toPath().resolve("instance.json");
        run(file, "", "--json", "--output", json.toString(), "-n", "1")
                .success().contains("Generated 1 instance(s)");
        String text = Files.readString(json);
        assertTrue(text, text.startsWith("{\"formatVersion\":2,\"elements\":"));
        assertFalse(text, text.contains("\"states\""));
        assertTrue(text, text.contains("\"value\":\"café\""));
        assertTrue(text, text.contains("\"value\":-3"));
        assertTrue(text, text.contains("\"uid\":\"Item\""));
        assertTrue(text, text.contains("\"reference\":\"Thing\""));
        assertEquals(1, text.lines().count());
        run(file, "", "--dot", "-n", "1").success().contains("digraph").excludes("=== Instance");
        run(file, "", "--useuids", "--addtypes", "-n", "1").success().contains("Item : Thing");
    }

    @Test public void allReadsScopesBesideModelAndSavesJsonOrDot() throws Exception {
        Path directory = Files.createDirectory(temporary.getRoot().toPath().resolve("models with spaces"));
        Path file = Files.writeString(directory.resolve("example.cfr"), "A *\n[ #A = 2 ]\n");
        Files.writeString(Path.of(file + "-scope"), "[{\"lpqName\":\"A\",\"scope\":2}]");
        Path relative = temporary.getRoot().toPath().relativize(file);
        run(relative, "", "--all", "--json", "--savedir", "json", "-n", "1").success();
        String json = Files.readString(temporary.getRoot().toPath().resolve("json").resolve(relative + ".1.data"));
        assertTrue(json, json.contains("\"uid\":\"A$2\""));
        assertFalse(json, json.contains("\"states\""));
        run(relative, "", "--all", "--dot", "--savedir", "dot", "-n", "1").success();
        assertTrue(Files.readString(temporary.getRoot().toPath().resolve("dot").resolve(relative + ".1.dot"))
                .contains("digraph"));
    }

    @Test public void replChangesScopesEnumeratesConfigurationsAndSavesBesideModel() throws Exception {
        Path directory = Files.createDirectory(temporary.getRoot().toPath().resolve("nested"));
        Path file = Files.writeString(directory.resolve("example.cfr"), "A *\n");
        run(file, "s A 2\nn\nconfig\nsaveScopes\nloadScopes\nr\nn\ntl 2\nq\n", "--repl", "--json")
                .success().contains("A scope = 2").contains("\"elements\"")
                .contains("The model is static: its instances are not traces.");
        String scopes = Files.readString(Path.of(file + "-scope"));
        assertTrue(scopes, scopes.contains("\"A\", \"scope\": 2"));
        assertFalse(scopes, scopes.contains("root"));
        assertFalse(Files.exists(temporary.getRoot().toPath().resolve("example.cfr-scope")));
        // S <n> in the REPL must also raise materialized concrete scopes
        run(file, "S 3\nscope\nn\nn\nn\nn\nq\n", "--repl").success()
                .contains("Global scope set to 3").contains("A scope = 3").contains("A$3");
    }

    @Test public void validatesStaticAssertionsAndReportsUnsatisfiableModels() throws Exception {
        Path file = model("A ?\nassert [ some A ]\nassert [ #A <= 1 ]\n");
        run(file, "", "-v", "--json").success().contains("Counterexample of:")
                .contains("No counterexample:").contains("\"elements\"").excludes("maximum trace length");
        run(file, "check\nq\n", "--repl").success().contains("Counterexample of:").contains("No counterexample:");
        file = model("A\n[ no A ]\n");
        Path emptyJson = temporary.getRoot().toPath().resolve("unsat.json");
        run(file, "", "--json", "--output", emptyJson.toString()).success().contains("Generated 0 instance(s)");
        assertEquals("", Files.readString(emptyJson));
        run(file, "", "--noprint").success().contains("Generated 0 instance(s)").excludes("=== Instance");
    }

    @Test public void alloyEscapesAreEnforcedAndChocoEscapesAreRejectedIncludingImports() throws Exception {
        Path file = model("A\n[alloy|fact { no A }|]\n");
        run(file, "", "--noprint").success().contains("Generated 0 instance(s)");
        file = model("A\n[choco|throw 'must not be ignored';|]\n");
        run(file, "", "-n", "1").failure().contains("cannot execute Choco-solver escapes").excludes("Generated");
        Files.writeString(temporary.getRoot().toPath().resolve("part.cfr"), "[choco|throw 'import';|]\n");
        file = model("//# OPTIONS --import=part.cfr\nA\n");
        run(file, "", "-n", "1").failure().contains("part.cfr:1:1").contains("cannot execute Choco-solver escapes");
        file = model("// [choco|not an escape|]\nA -> string = \"[choco|literal|]\"\n");
        run(file, "", "-n", "1").success().contains("Generated 1 instance(s)");
    }

    @Test public void rejectsUnsupportedRequestsInsteadOfChangingTheirMeaning() throws Exception {
        Path file = model("A ?\n<< maximize #A >>\n");
        run(file, "", "-n", "1").failure().contains("Alloy does not optimize objectives");
        file = model("//# OPTIONS --explicit\n0..* A 1..1 {}\n");
        run(file, "", "-n", "1").failure().contains("requires a rich .cfr model");
        file = model("A\n");
        run(file, "", "--haskell-frontend", "-n", "1").failure()
                .contains("--haskell-frontend has been retired").contains("Remove it to compile .cfr with Java");
        // Auto-routed temporal models must report Alloy load errors cleanly without a stack trace
        // and must not misclassify [choco| in comments/strings as a Choco-solver escape.
        file = model("A ?\n[ G some A ]\n<< maximize #A >>\n");
        runAuto(file, "-n", "1").failure().contains("clafersg: Alloy does not optimize objectives")
                .contains("--z3-temporal-objectives")
                .excludes("Exception in thread");
        file = model("// [choco|not an escape|]\nA ?\n[ G some A ]\n");
        runAuto(file, "-n", "1").success().contains("Generated 1 trace(s)");
    }

    private Run runAuto(Path file, String... args) throws Exception {
        List<String> command = new ArrayList<>(List.of(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED",
                "-Dclafer.executable=" + temporary.getRoot().toPath().resolve("no-haskell-compiler"),
                "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", file.toString()));
        command.addAll(List.of(args));
        Path output = temporary.newFile().toPath();
        Process process = new ProcessBuilder(command).directory(temporary.getRoot())
                .redirectErrorStream(true).redirectOutput(output.toFile()).start();
        try {
            assertTrue("CLI did not finish", process.waitFor(60, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(output).replace("\r\n", "\n"));
        } finally { process.destroyForcibly(); }
    }
}
