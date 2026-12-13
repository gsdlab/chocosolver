package org.clafer.cli;

import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

/** Launch the public CLI, including its failure status and interactive input. */
public class Z3MainTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private record Run(int status, String output) {
        Run success() { assertEquals(output, 0, status); return this; }
        Run contains(String text) { assertTrue(output, output.contains(text)); return this; }
    }
    private Path model(String source) throws Exception {
        return Files.writeString(temporary.getRoot().toPath().resolve("model.cfr"), source);
    }
    private Run run(String input, String... args) throws Exception {
        List<String> command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName()));
        command.addAll(List.of(args));
        Path output = temporary.newFile().toPath();
        Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(output.toFile()).start();
        try {
            try (var stdin = process.getOutputStream()) { stdin.write(input.getBytes(StandardCharsets.UTF_8)); }
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            return new Run(process.exitValue(), Files.readString(output));
        } finally { process.destroyForcibly(); }
    }
    private Run z3(Path model, String... args) throws Exception {
        List<String> all = new ArrayList<>(List.of("--backend", "z3", "--file", model.toString()));
        all.addAll(List.of(args));
        return run("", all.toArray(String[]::new));
    }

    @Test public void normalJsonPreservesExactPrimitiveValuesAndOutputFile() throws Exception {
        Path file = model("i -> integer = 4294967296\nd -> decimal = 0.15\nr -> real\n[ r * 3 = 1 ]\n"
                + "f -> double = 0.5e0\ns -> string = \"hello\"\n");
        Path output = temporary.getRoot().toPath().resolve("instances.json");
        z3(file, "--json", "-n", "1", "--output", output.toString()).success().contains("Generated 1 instance(s)");
        String json = Files.readString(output);
        assertTrue(json, json.contains("\"value\":4294967296"));
        assertTrue(json, json.contains("\"value\":0.15"));
        assertTrue(json, json.contains("\"type\":\"real\",\"exact\":\"1/3\""));
        assertTrue(json, json.contains("\"value\":0.5"));
        assertEquals(1, json.lines().count());
        z3(file, "--dot", "-n", "1").success().contains("digraph");
    }

    @Test public void mooNormalAndAllEnumerateFrontAndTies() throws Exception {
        Path file = model("x -> integer\ny -> integer\nA ?\n[ x >= 0 && x <= 1 && y >= 0 && y <= x ]\n"
                + "<< minimize x >>\n<< maximize y >>\n");
        z3(file, "--moo", "--noprint").success().contains("Generated 4 Pareto-optimal instance(s)");
        Path saved = temporary.getRoot().toPath().resolve("saved");
        z3(file, "--all", "--json", "--savedir", saved.toString()).success();
        try (var files = Files.list(saved)) { assertEquals(4, files.count()); }
        for (int i = 1; i <= 4; i++) {
            String json = Files.readString(saved.resolve("model.cfr." + i + ".data"));
            assertTrue(json, json.startsWith("{\"elements\":"));
            assertTrue(json, json.contains("\"uid\":\"x$1\""));
        }
        Path dots = temporary.getRoot().toPath().resolve("dots");
        z3(file, "--all", "--dot", "--savedir", dots.toString(), "-n", "1").success();
        assertTrue(Files.readString(dots.resolve("model.cfr.1.dot")).contains("digraph"));
    }

    @Test public void validationIsIndependentOfObjectiveAndReportsUndefined() throws Exception {
        Path file = model("x -> integer\n[ x >= 0 && x <= 1 ]\n<< maximize x >>\n"
                + "assert [ x = 1 ]\nassert [ x >= 0 ]\nassert [ 1 / x = 1 ]\n");
        z3(file, "-v", "--json").success().contains("counterexample").contains("Assertion holds")
                .contains("Assertion is undefined").contains("\"value\":0");
    }

    @Test public void replScopesReloadChecksAndViewsUseZ3() throws Exception {
        Path file = model("A *\nassert [ no A ]\n<< maximize #A >>\n");
        run("scope A 2\nn\ncheck\nr\nn\nq\n", "--backend", "z3", "--file", file.toString(),
                "--repl", "--json", "--diff").success().contains("ClaferZ3IG>")
                .contains("\"uid\":\"A$2\"").contains("counterexample").contains("Reloaded.");
        file = model("A\n[ no A ]\n");
        run("unsatCore\nq\n", "--backend", "z3", "--file", file.toString(), "--repl")
                .success().contains("constraint");
    }

    @Test public void scopesImportsAndIndividualIntegerEndpointsAreHonored() throws Exception {
        Path dir = temporary.getRoot().toPath();
        Files.writeString(dir.resolve("part.cfr"), "abstract T\n  r -> integer\n");
        Path file = model("//# OPTIONS --import=part.cfr --minint=0\nA : T *\n[ #A = 2 && A.r = 7 ]\n");
        Path scope = Files.writeString(dir.resolve("custom.cfr-scope"),
                "[{\"defaultScope\":2},{\"lpqName\":\"T::r\",\"scope\":2},{\"int\":[0,6]}]");
        z3(file, "--scope-file", scope.toString(), "-n", "1").success().contains("Generated 0 instance(s)");
        z3(file, "--scope-file", scope.toString(), "--maxint", "7", "-n", "1").success().contains("Generated 1 instance(s)");
        file = model("x -> integer = -1000\n");
        z3(file, "--maxint", "0", "-n", "1").success().contains("Generated 1 instance(s)");
        file = model("x -> integer = 4294967296\n");
        z3(file, "--minint", "0", "-n", "1").success().contains("4294967296");
        z3(file, "--minint", "2", "--maxint", "1").contains("lower bound exceeds");
    }

    @Test public void explicitInputAndDecimalScaleUseSharedParser() throws Exception {
        Path file = model("//# OPTIONS --explicit\n0..* x -> decimal 1..1 {}\n[x.dref = 0.15]\n<< min x.dref >>\n");
        z3(file, "--json").success().contains("\"value\":0.15").contains("Pareto-optimal");
        Run rejected = z3(file, "--decimal-digits", "1");
        assertNotEquals(rejected.output(), 0, rejected.status());
        z3(file, "--decimal-digits", "3", "-n", "1").success().contains("0.15");
        file = model("//# OPTIONS --explicit\n0..* P 1..1 { 0..* P__x 0..* {} }\n[(#(P.P__x)) = 2]\n");
        Files.writeString(temporary.getRoot().toPath().resolve("model.cfr-scope"),
                "[{\"lpqName\":\"::P::x\",\"scope\":2}]");
        z3(file, "-n", "1").success().contains("Generated 1 instance(s)");
    }

    @Test public void defaultsMatchExplicitAutoAndChocoAndTemporalUsesAlloy() throws Exception {
        Path file = model("A\n");
        String original = run("", "--file", file.toString(), "-n", "1").success().output();
        assertEquals(original, run("", "--file", file.toString(), "-n", "1", "--backend", "auto").success().output());
        assertEquals(original, run("", "--file", file.toString(), "-n", "1", "--backend", "choco").success().output());
        run("", "--file", file.toString(), "-n", "1", "--backend", "alloy").contains("requires a temporal model");
        file = model("//# OPTIONS --tl=3\nA ?\n[always some A]\n");
        original = run("", "--file", file.toString(), "-n", "1").success().output();
        assertEquals(original, run("", "--file", file.toString(), "-n", "1", "--backend", "auto").success().output());
        run("", "--file", file.toString(), "-n", "1", "--backend", "alloy").success().contains("Generated 1 trace(s)");
        Run rejected = z3(file, "-n", "1");
        assertNotEquals(rejected.output(), 0, rejected.status());
        rejected.contains("phase 4");
        assertFalse(rejected.output(), rejected.output().contains("Generated"));
        run("", "--file", file.toString(), "--backend", "choco").contains("Choco does not solve temporal");
    }

    @Test public void numericDefaultFailuresSuggestZ3AndUnknownIsNotExhaustion() throws Exception {
        Path file = model("x -> real\n[ x * x = 2 ]\n");
        Run hint = run("", "--file", file.toString(), "-n", "1");
        assertNotEquals(hint.output(), 0, hint.status());
        hint.contains("use --backend z3");
        file = model("x -> real\n[ x > 0 ]\n<< minimize x >>\n");
        Run inconclusive = z3(file, "--timeout", "100", "--z3-improvement-limit", "2");
        assertNotEquals(inconclusive.output(), 0, inconclusive.status());
        inconclusive.contains("inconclusive");
        assertFalse(inconclusive.output(), inconclusive.output().contains("Generated"));
        z3(file, "-n", "0").success().contains("Generated 0 Pareto-optimal instance(s)");
        run("", "--file", file.toString(), "--backend", "other").contains("unknown backend");
    }
}
