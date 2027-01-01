package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class StringAlphabetCliTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();
    private static final String TAB = "s -> string\n[ s.dref = \"tab\\there\" ]\n";
    private static final String WIDE = "[{\"chars\": [1, 255]}]";

    @Test public void warnsWithoutChangingUnsatAndUsesTheEffectiveScopeFile() throws Exception {
        for (String backend : List.of("auto", "choco")) {
            Run run = run("model.cfr", TAB, backend, Map.of(), List.of(), "");
            check(run, 1);
            assertTrue(run.stderr(), run.stderr().contains("\"tab\\there\""));
            assertTrue(run.stderr(), run.stderr().contains("chars [32, 126]"));
            assertTrue(run.stdout(), run.stdout().contains("Generated 0 instance(s)"));
            assertEquals("", run.instances());
        }
        Run wide = run("model.cfr", TAB, "choco", Map.of("model.cfr-scope", WIDE), List.of(), "");
        check(wide, 0);
        assertTrue(wide.stdout(), wide.stdout().contains("Generated 1 instance(s)"));
        assertTrue(wide.instances(), wide.instances().contains("tab\\there"));
        Run override = run("model.cfr", TAB, "choco",
                Map.of("model.cfr-scope", "[{\"chars\": [32, 126]}]", "chosen.scope", WIDE),
                List.of("--scope-file", "chosen.scope"), "");
        check(override, 0);
        assertTrue(override.instances(), override.instances().contains("tab\\there"));
        Run narrow = run("model.cfr", "s -> string = \"A\"\n", "choco",
                Map.of("model.cfr-scope", "[{\"chars\": [97, 122]}]"), List.of(), "");
        check(narrow, 1);
        assertTrue(narrow.stderr(), narrow.stderr().contains("\"A\""));
        assertTrue(narrow.stderr(), narrow.stderr().contains("chars [97, 122]"));
        assertTrue(narrow.stdout(), narrow.stdout().contains("Generated 0 instance(s)"));
    }

    @Test public void unicodeLiteralsRespectChocoBoundsAndSurviveAlloySolving() throws Exception {
        for (String value : List.of("żż", "😀😀")) {
            String source = "s -> string\n[ s = \"" + value + "\" && s != \"c\" ]\n";
            Run narrow = run("model.cfr", source, "choco", Map.of(), List.of(), "");
            check(narrow, 1);
            assertTrue(narrow.stderr(), narrow.stderr().contains("chars [32, 126]"));
            assertTrue(narrow.stdout(), narrow.stdout().contains("Generated 0 instance(s)"));
            assertEquals("", narrow.instances());

            Run wide = run("model.cfr", source, "choco",
                    Map.of("model.cfr-scope", "[{\"chars\": [1, 65535]}]"), List.of(), "");
            check(wide, 0);
            assertTrue(wide.stdout(), wide.stdout().contains("Generated 1 instance(s)"));
            assertTrue(wide.instances(), wide.instances().contains(value));

            Run alloy = run("model.cfr", "s -> string\n[ G (s = \"" + value + "\" && s != \"c\") ]\n",
                    "alloy", Map.of(), List.of(), "");
            check(alloy, 0);
            assertTrue(alloy.stdout(), alloy.stdout().contains("Generated 1 trace(s)"));
            assertTrue(alloy.instances(), alloy.instances().contains(value));
        }
    }

    @Test public void coversImportedExplicitAndJavascriptModels() throws Exception {
        check(run("model.cfr", "//# OPTIONS --import=part.cfr\n", "choco",
                Map.of("part.cfr", TAB), List.of(), ""), 1);
        var ast = org.clafer.ast.ToAst.toAst(org.clafer.frontend.ToIr.toIr(TAB).model());
        assertEquals(List.of(), ast.diagnostics());
        String explicit = org.clafer.ast.AstPrinter.print(ast.model(), ast.objectives(), ast.assertions());
        check(run("model.cfr", explicit, "choco", Map.of(), List.of("--explicit"), ""), 1);
        String js = "defaultScope(1); stringLength(16);\n"
                + "var s = Clafer('s').withCard(1, 1).refTo(string);\n"
                + "Constraint(equal(joinRef(global(s)), constant('tab\\there')));\n";
        check(run("model.js", js, "choco", Map.of(), List.of(), ""), 1);
        Run ownRange = run("model.js", "charRange(1, 255);\n" + js, "choco", Map.of(), List.of(), "");
        check(ownRange, 0);
        assertTrue(ownRange.stdout(), ownRange.stdout().contains("Generated 1 instance(s)"));
    }

    @Test public void warningIsAdvisoryAndDoesNotPolluteInstanceOutput() throws Exception {
        String source = "A\n[ \"tab\\there\" = \"tab\\there\" ]\n";
        for (List<String> mode : List.of(List.<String>of(), List.of("--all"), List.of("--moo"))) {
            Run run = run("model.cfr", source, "choco", Map.of(), mode, "");
            check(run, 1);
            assertTrue(run.instances(), run.instances().startsWith("{"));
        }
        Run allowed = run("model.cfr", "s -> string = \" ~\\\\t\"\n", "choco", Map.of(), List.of(), "");
        check(allowed, 0);
        assertTrue(allowed.instances(), allowed.instances().startsWith("{"));
        check(run("model.cfr", "A\nassert [ \"\\t\" = \"\\t\" ]\n", "choco",
                Map.of(), List.of("-v"), ""), 1);
        check(run("model.js", "Clafer('A').withCard(1, 1); min(length(constant('\\t')));\n", "choco",
                Map.of(), List.of("--moo"), ""), 1);
    }

    @Test public void replReportsOncePerLoadNotPerInstance() throws Exception {
        String source = "A ?\n[ \"\\t\" = \"\\t\" ]\n";
        check(run("model.cfr", source, "choco", Map.of(), List.of("--repl"), "n\nn\nn\nq\n"), 1);
        check(run("model.cfr", source, "choco", Map.of(), List.of("--repl"), "r\nq\n"), 2);
    }

    @Test public void otherBackendsDoNotWarnAboutChocosAlphabet() throws Exception {
        Run z3 = run("model.cfr", TAB, "z3", Map.of(), List.of(), "");
        check(z3, 0);
        assertTrue(z3.instances(), z3.instances().contains("tab\\there"));
        check(run("model.cfr", "A\n[ G (\"\\t\" = \"\\t\") ]\n", "auto", Map.of(), List.of(), ""), 0);
    }

    private static void check(Run run, int warnings) {
        assertEquals(run.stdout() + run.stderr(), 0, run.status());
        assertEquals(run.stderr(), warnings, run.stderr().lines().filter(s -> s.startsWith("Warning: Choco-solver string literal")).count());
        assertFalse(run.stdout(), run.stdout().contains("Warning: Choco-solver string literal"));
        assertFalse(run.instances(), run.instances().contains("Warning: Choco-solver string literal"));
        assertFalse(run.stderr(), run.stderr().contains("Exception"));
    }

    private record Run(int status, String stdout, String stderr, String instances) {}

    private Run run(String name, String source, String backend, Map<String, String> files,
            List<String> extra, String input) throws Exception {
        Path dir = temporary.newFolder().toPath();
        Path model = Files.writeString(dir.resolve(name), source);
        for (var file : files.entrySet()) Files.writeString(dir.resolve(file.getKey()), file.getValue());
        Path stdout = dir.resolve("stdout.txt"), stderr = dir.resolve("stderr.txt"), instances = dir.resolve("instances.json");
        var command = new ArrayList<>(List.of(Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"), Main.class.getName(),
                "--file", model.toString(), "--backend", backend, "--json", "--output", instances.toString(), "-n", "1"));
        for (String option : extra) command.add(option.equals("chosen.scope") ? dir.resolve(option).toString() : option);
        Process process = new ProcessBuilder(command).redirectOutput(stdout.toFile()).redirectError(stderr.toFile()).start();
        try {
            try (var stdin = process.getOutputStream()) { stdin.write(input.getBytes(java.nio.charset.StandardCharsets.UTF_8)); }
            assertTrue("CLI did not finish", process.waitFor(45, TimeUnit.SECONDS));
            Path data = extra.contains("--all") ? dir.resolve(name + ".1.data") : instances;
            return new Run(process.exitValue(), Files.readString(stdout), Files.readString(stderr),
                    Files.exists(data) ? Files.readString(data) : "");
        } finally { process.destroyForcibly(); }
    }
}
