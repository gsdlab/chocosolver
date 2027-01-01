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
    @Test public void kInductionCliAndReplFlags() throws Exception {
        Path counter = model("""
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ G (x >= 0) ]
                assert [ x < 3 ]
                """);
        z3(counter, "--z3-k-induction", "10", "-v").success()
                .contains("Assertion proved for all infinite traces within the scopes (k=1")
                .contains("it was not established that the model has an infinite trace.")
                .contains("Assertion failed at step 3 (unconfirmed:");
        z3(counter, "--z3-k-induction", "-v").success()
                .contains("Assertion proved for all infinite traces within the scopes (k=1")
                .contains("it was not established that the model has an infinite trace.");
        run("ki 5\nq\n", "--backend", "z3", "--file", counter.toString(), "--repl").success()
                .contains("Assertion proved for all infinite traces within the scopes (k=1")
                .contains("it was not established that the model has an infinite trace.");
        Run wrongBackend = run("", "--backend", "alloy", "--z3-k-induction", "5", "--file", counter.toString(), "-v");
        assertNotEquals(0, wrongBackend.status());
        wrongBackend.contains("require the Z3 backend");
        Run badDepth = z3(counter, "--z3-k-induction", "0", "-v");
        assertNotEquals(0, badDepth.status());
        badDepth.contains("--z3-k-induction depth must be positive");
        Run missingV = z3(counter, "--z3-k-induction", "5");
        assertNotEquals(0, missingV.status());
        missingV.contains("--z3-k-induction requires -v");
        Path vacuous = model("A ?\n[ initially some A ]\n[ G (some A => X (1 = 0)) ]\nassert [ 1 = 0 ]\n");
        z3(vacuous, "--z3-k-induction", "5", "-v").success()
                .contains("Assertion holds vacuously: the model has no infinite traces");

        // Issue #185: undecided emptiness warns on infinite-state fair model, reports vacuous when
        // bounded, and keeps the unqualified message when a certified lasso of the model exists.
        Path vacuousFair = model("""
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ x >= 0 ]
                """);
        z3(vacuousFair, "--z3-k-induction", "10", "-v", "--exit-code").success()
                .contains("Assertion proved for all infinite traces within the scopes (k=1; definedness k=1, truth k=1); it was not established that the model has an infinite trace.");
        z3(vacuousFair, "--z3-k-induction", "10", "--minint", "0", "--maxint", "10", "-v", "--exit-code").success()
                .contains("Assertion holds vacuously: the model has no infinite traces (model has no fair infinite trace (proved by finite-state l2s)).");
        Path loneVacuous = model("""
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                [ x <= 5 ]
                assert [ x != 5 ]
                """);
        z3(loneVacuous, "--z3-k-induction", "2", "-v", "--exit-code").success()
                .contains("Assertion holds vacuously: the model has no infinite traces (model has no infinite trace (NoInitPath at horizon 6)).");
        Path fairWithLasso = model("""
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in (X (x = old) || X (x = old + 1)) ]
                b ?
                [ initially (sometime b) ]
                assert [ x >= 0 ]
                """);
        Run fairProved = z3(fairWithLasso, "--z3-k-induction", "10", "-v").success()
                .contains("Assertion proved for all infinite traces within the scopes (k=1; definedness k=1, truth k=1).");
        assertFalse(fairProved.output(), fairProved.output().contains("it was not established"));
        assertFalse(fairProved.output(), fairProved.output().contains("Updated result:"));
    }

    @Test public void kInductionPrintsProofWhileAnotherAssertionIsStillRunning() throws Exception {
        Path file = model("""
                x -> integer
                [ initially x = 0 ]
                [ G (let old = x.dref in X (x = old + 1)) ]
                assert [ x < 2000 ]
                assert [ G (x >= 0) ]
                """);
        Process process = new ProcessBuilder(
                Path.of(System.getProperty("java.home"), "bin", "java").toString(),
                "--enable-native-access=ALL-UNNAMED", "-cp", System.getProperty("java.class.path"),
                Main.class.getName(), "--backend", "z3", "--file", file.toString(),
                "-v", "--z3-k-induction", "2000", "--timeout", "1000")
                .redirectErrorStream(true).start();
        var firstProof = new java.util.concurrent.CompletableFuture<String>();
        Thread reader = Thread.ofVirtual().start(() -> {
            try (var output = process.inputReader(StandardCharsets.UTF_8)) {
                String line;
                while ((line = output.readLine()) != null) {
                    if (line.contains("Assertion proved for all infinite traces")) {
                        firstProof.complete(line);
                        return;
                    }
                }
                firstProof.completeExceptionally(new AssertionError("CLI ended without a proof"));
            } catch (Exception e) {
                firstProof.completeExceptionally(e);
            }
        });
        try {
            String proof = firstProof.get(30, TimeUnit.SECONDS);
            assertTrue(proof, proof.contains("k=1"));
            assertTrue(proof, proof.contains("it was not established that the model has an infinite trace"));
            assertTrue("Proof must be observable before the slow assertion finishes", process.isAlive());
        } finally {
            process.destroyForcibly();
            process.waitFor(5, TimeUnit.SECONDS);
            reader.join(5000);
        }
    }

    @Test public void kInductionEncodingBudgetHelpAndVacuityUpdate() throws Exception {
        String help = run("", "--help").success().output().replaceAll("\\s+", " ");
        assertTrue(help, help.contains("Cooperative Z3 encoding timeout in milliseconds"));
        assertTrue(help, help.contains("total encoding/checking budget that preserves decided results"));
        assertTrue(help, help.contains("Does not interrupt an active solver query"));
        Path file = model("""
                a ?
                b ?
                [ initially (sometime b) ]
                [ no b ]
                assert [ some a || no a ]
                """);
        z3(file, "-v", "--z3-k-induction", "3", "--exit-code").success()
                .contains("it was not established that the model has an infinite trace.")
                .contains("Updated result: Assertion holds vacuously");
    }

    @Test public void kInductionTogglePrintsOnceAndHonorsModelFileTraceLength() throws Exception {
        Path toggle = model("""
                a ?
                [ G (some a => X no a) ]
                [ G (no a => X some a) ]
                assert [ G (some a || no a) ]
                assert [ G F (some a) ]
                assert [ G (some a => X no a) ]
                """);
        Run toggleOut = z3(toggle, "-v", "--z3-k-induction", "5", "--exit-code").success();
        long proofLines = toggleOut.output().lines()
                .filter(l -> l.contains("Assertion proved for all infinite traces")).count();
        assertEquals(toggleOut.output(), 3, proofLines);
        assertFalse(toggleOut.output(), toggleOut.output().contains("it was not established"));
        assertFalse(toggleOut.output(), toggleOut.output().contains("Updated result:"));

        StringBuilder cycle = new StringBuilder("//# OPTIONS --tl 14\nxor Phase\n");
        for (int i = 0; i < 12; i++) cycle.append("    s").append(i).append('\n');
        cycle.append("[ initially some Phase.s0 ]\n");
        for (int i = 0; i < 12; i++) {
            cycle.append("[ some Phase.s").append(i).append(" => X some Phase.s").append((i + 1) % 12).append(" ]\n");
        }
        cycle.append("[ some Phase.s0 -->> some Phase.s1 ]\n");
        cycle.append("r -> real\n[ r = 0.0 ]\nassert [ no Phase.s0 ]\n");
        Path fileTl = model(cycle.toString());
        Run fileTlRun = z3(fileTl, "-v", "--z3-k-induction", "3", "--exit-code");
        assertEquals(fileTlRun.output(), 2, fileTlRun.status());
        fileTlRun.contains("certified infinite-trace counterexample");
    }

    @Test public void kInductionUpfrontProbePreservesBudgetSmallerThanPerQueryTimeout() throws Exception {
        Path hardSafety = model("""
                abstract Engine
                gas : Engine
                electric : Engine
                abstract Car
                    abstract engine -> Engine
                    xor gear
                        initial park --> drive
                        drive
                tesla : Car
                    final motor : engine
                leaf : Car
                    finalref motor2 : engine
                bolt : Car
                    finaltarget motor3 : engine
                mini : Car
                    motor4 : engine
                volt : Car
                    finalref finaltarget motor5 : engine
                prius : Car
                    finaltarget finalref motor6 -> Engine
                garage
                    spare : Engine
                corolla : Car
                    finalref motor7 -> garage.spare ++ gas

                assert [ tesla.motor = gas => G tesla.motor = gas ]
                assert [ leaf.motor2 = gas => G leaf.motor2 = gas ]
                assert [ bolt.motor3 = gas => G bolt.motor3 = gas ]
                assert [ volt.motor5 = gas => G volt.motor5 = gas ]
                assert [ prius.motor6 = gas => G prius.motor6 = gas ]
                assert [ corolla.motor7.dref = gas => G corolla.motor7.dref = gas ]
                """);
        Run run = z3(hardSafety, "--tl", "2", "-v", "--z3-k-induction", "5",
                "--timeout", "10000", "--z3-encoding-timeout", "8000", "--exit-code").success();
        long proved = run.output().lines()
                .filter(l -> l.contains("Assertion proved for all infinite traces")).count();
        assertEquals(run.output(), 6, proved);
    }

    @Test public void kInductionIssue186ModelsAndValidationExitCodes() throws Exception {
        // --exit-code requires -v.
        Path next = model("""
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                assert [ X (x > 0) => X (x >= 0) ]
                assert [ X (x > 0 => x >= 0) ]
                """);
        Run missingV = z3(next, "--exit-code");
        assertEquals(missingV.output(), 1, missingV.status());
        missingV.contains("--exit-code requires -v");

        // Issue #186 model 1: both `X p => X q` and `X (p => q)` are proved -> exit code 0 with --exit-code.
        Run nextRun = z3(next, "--z3-k-induction", "10", "-v", "--exit-code").success();
        assertEquals(nextRun.output(), 2, nextRun.output().split("Assertion proved for all infinite traces", -1).length - 1);

        // Issue #186 model 2: true `F (count = 3)` is proved alongside false `F (count = 7)` -> exit code 2 with --exit-code, 0 without.
        Path two = model("""
                count -> integer := 0
                  [ let old = this.dref in X (this.dref = (if old = 3 then 0 else old + 1)) ]
                assert [ F (count = 3) ]
                assert [ F (count = 7) ]
                """);
        z3(two, "--z3-k-induction", "10", "-v").success()
                .contains("Assertion proved for all infinite traces")
                .contains("Assertion has a certified infinite-trace counterexample");
        Run twoFail = z3(two, "--z3-k-induction", "10", "-v", "--exit-code");
        assertEquals(twoFail.output(), 2, twoFail.status());
        twoFail.contains("Assertion proved for all infinite traces")
                .contains("Assertion has a certified infinite-trace counterexample");

        // Inconclusive only -> exit code 3 with --exit-code (and 0 without).
        Path inconclusive = model("""
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                assert [ F (x < 0) ]
                """);
        z3(inconclusive, "--z3-k-induction", "5", "-v").success().contains("Assertion is inconclusive");
        Run incExit = z3(inconclusive, "--z3-k-induction", "5", "-v", "--exit-code");
        assertEquals(incExit.output(), 3, incExit.status());
        incExit.contains("Assertion is inconclusive");

        // Failure takes precedence over inconclusive -> exit code 2.
        Path mixedFailAndInc = model("""
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                assert [ F (x < 0) ]
                assert [ x < 2 ]
                """);
        Run mixedExit = z3(mixedFailAndInc, "--z3-k-induction", "5", "-v", "--exit-code");
        assertEquals(mixedExit.output(), 2, mixedExit.status());

        // --exit-code across static Z3, Choco-solver, and Alloy backends (0 when all hold, 2 on failure/undefined).
        Path passingStatic = Files.writeString(temporary.getRoot().toPath().resolve("passing.cfr"),
                "x -> integer = 1\nassert [ x = 1 ]\n");
        Path failingStatic = Files.writeString(temporary.getRoot().toPath().resolve("failing.cfr"),
                "x -> integer = 1\nassert [ x = 2 ]\n");
        for (String backend : List.of("z3", "choco", "alloy")) {
            run("", "--backend", backend, "--file", passingStatic.toString(), "-v", "--exit-code").success();
            Run fail = run("", "--backend", backend, "--file", failingStatic.toString(), "-v", "--exit-code");
            assertEquals(backend + ": " + fail.output(), 2, fail.status());
        }
        Path undefStatic = Files.writeString(temporary.getRoot().toPath().resolve("undef.cfr"),
                "x -> integer = 0\nassert [ 1 / x = 1 ]\n");
        Run undefExit = z3(undefStatic, "-v", "--exit-code");
        assertEquals(undefExit.output(), 2, undefExit.status());
        undefExit.contains("Assertion is undefined");
    }

    @Test public void explicitTemporalPoliciesAndFloatingAggregatesReachTheCli() throws Exception {
        Path file = model("x -> integer\n[ initially x = 1 ]\n[ X G x = 2 ]\n<< minimize x >>\n");
        for (String policy : List.of("initial", "worst"))
            z3(file, "--tl", "2", "--z3-temporal-objectives", policy, "--json", "-n", "1")
                    .success().contains("Generated 1 Pareto-optimal trace(s)").contains("\"states\"");
        Run invalid = z3(file, "--z3-temporal-objectives", "average");
        assertNotEquals(0, invalid.status()); invalid.contains("initial or worst");
        file = model("a -> double = -1.0e16\nb -> double = 1.0e16\nc -> double = 1.0e0\n[ sum (a ++ b ++ c) = 0.0e0 ]\n");
        z3(file, "--z3-encoding-timeout", "10000", "-n", "1").success().contains("Generated 1 instance(s)");
        Run timeout = z3(file, "--z3-encoding-timeout", "1", "-n", "1");
        assertNotEquals(0, timeout.status()); timeout.contains("inconclusive").contains("encoding timeout");
    }
    @Test public void alloyAndAutoCaptureTemporalValues() throws Exception {
        Path file = model("v -> integer\n[ initially (v = 1 && X (v = 2)) ]\n"
                + "[ initially (let old = v.dref in X (old = 1)) ]\n");
        z3(file, "--tl", "2", "-n", "1").success().contains("Generated 1 trace(s)");
        for (String backend : List.of("alloy", "auto"))
            run("", "--backend", backend, "--file", file.toString(), "-n", "1")
                    .success().contains("Generated 1 trace(s)");
        file = model("A\n[ let old = 1 in X (old = 1) ]\n");
        run("", "--backend", "alloy", "--file", file.toString(), "-n", "1").success();
    }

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
            assertTrue(json, json.startsWith("{\"formatVersion\":2,\"elements\":"));
            assertTrue(json, json.contains("\"uid\":\"x\""));
        }
        Path dots = temporary.getRoot().toPath().resolve("dots");
        z3(file, "--all", "--dot", "--savedir", dots.toString(), "-n", "1").success();
        assertTrue(Files.readString(dots.resolve("model.cfr.1.dot")).contains("digraph"));
    }

    // The Pareto instances as the web tools (ClaferMooVisualizer) read them: their text without the
    // $n numbers of the instances, which tell apart the instances of a clafer in either order
    private static List<String> mooInstances(String output) {
        var matcher = java.util.regex.Pattern.compile("=== Instance \\d+ Begin ===\n(.*?)--- Instance", java.util.regex.Pattern.DOTALL).matcher(output);
        List<String> out = new ArrayList<>();
        while (matcher.find()) out.add(matcher.group(1).replaceAll("\\$\\d+", "").strip());
        Collections.sort(out);
        return out;
    }

    @Test public void mooPrintsInstancesAsChocoDoesForTheWebTools() throws Exception {
        String bike = """
                abstract Feature
                    cost -> decimal
                    weight -> decimal
                abstract Bike
                    Light : Feature ?
                        [ cost = 19.99 ]
                        [ weight = 0.25 ]
                    Rack : Feature ?
                        [ cost = 34.5 ]
                        [ weight = 1.2 ]
                    Frame : Feature
                        [ cost = 250 ]
                        [ weight = 9.8 ]
                    total -> decimal = sum Feature.cost
                    weight -> decimal = sum Feature.weight
                aBike : Bike
                << max aBike.total >>
                << min aBike.weight >>
                """;
        Path file = model(bike);
        List<String> choco = mooInstances(run("", "--backend", "choco", "--file", file.toString(), "--moo").success().output());
        Run z3 = z3(file, "--moo").success().contains("weight -> decimal = 10.05 ");
        assertEquals(4, choco.size());
        assertEquals(choco, mooInstances(z3.output()));
        // auto chooses Z3 for reals; their values are decimal expansions, or exact fractions
        file = model(bike.replace("decimal", "real").replace("sum Feature.cost", "Frame.cost / 3")
                .replace("sum Feature.weight", "Frame.weight + (if some Light then Light.weight else 0)"
                        + " + (if some Rack then Rack.weight else 0)"));
        Run auto = run("", "--file", file.toString(), "--moo").success().contains("Solving with Z3")
                .contains("aBike : Bike \n  Frame : Feature \n    cost -> real = 250.0 \n    weight -> real = 9.8 \n"
                        + "  total -> real = 250/3 \n  weight -> real = 9.8 \n");
        assertEquals(1, mooInstances(auto.output()).size());
        // claferIG's names when they are asked for
        run("", "--file", file.toString(), "--moo", "--useuids").success().contains("aBike\n").contains("total -> 250/3\n");
    }

    // as the other backends show them: reals as decimals when they can be, and Alloy's last messages
    @Test public void replShowsValuesAndLastMessagesAsTheOtherBackends() throws Exception {
        Path file = model("x -> real\n[ x * 5 = 49 ]\ny -> real\n[ y * 3 = 1 ]\n");
        z3(file, "-n", "1").success().contains("x -> 9.8\n").contains("y -> 1/3\n");
        run("n\nn\nq\n", "--backend", "z3", "--file", file.toString(), "--repl")
                .success().contains("No more instances found. Try increasing the scopes to get more instances (type 'h' for help).");
        run("n\nn\nq\n", "--backend", "z3", "--file", model("A ?\n[ G no A ]\n").toString(), "--repl", "--tl", "1")
                .success().contains("No more traces found. Try increasing the scopes or the maximum trace length ('tl')");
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
                "--repl", "--json", "--diff").success().contains("Z3>")
                .contains("\"uid\":\"A$2\"").contains("counterexample").contains("Reloaded.");
        file = model("A\n[ no A ]\n");
        run("unsatCore\nq\n", "--backend", "z3", "--file", file.toString(), "--repl")
                .success().contains("constraint");
    }

    @Test public void replAcceptsTheScopeCommandsOfChocoAndAlloy() throws Exception {
        // the web tools send them whichever backend --backend auto chooses
        Path file = model("A *\n  r -> real\n[ #A >= 1 && A.r > 0.5 ]\nx -> integer\n");
        Run run = run("s A 3\ni A\nS 2\nI\nmaxint 7\nsaveScopes\nscope\ns B 1\nS -1\nh\nq\n",
                "--file", file.toString(), "--repl", "--scope=1");
        run.success().contains("Z3>").contains("A scope = 3").contains("A scope = 4")
                .contains("Global scope = 2").contains("Global scope = 3").contains("Max Integer: 7")
                .contains("A = 4").contains("The model has no clafer B")
                .contains("The format of the command is: 'S <integer>'").contains("SetGlobalScope");
        String saved = Files.readString(file.resolveSibling("model.cfr-scope"));
        assertTrue(saved, saved.contains("{\"lpqName\": \"\", \"scope\": 3}"));
        assertTrue(saved, saved.contains("{\"lpqName\": \"A\", \"scope\": 4}"));
    }

    @Test public void realsSumAndMixWithDecimalsAndDoubles() throws Exception {
        Path file = model("abstract Part\n  c -> real\na : Part\n  [ c = 1.5 ]\nb : Part\n  [ c = 2 ]\n"
                + "t -> real = sum Part.c\np -> real = product Part.c\n"
                + "y -> decimal = 1.25\nz -> double = 1.5e0\n[ y < z ]\nm -> real = y + z\n"
                + "s -> 1, 2.5e0\n  [ this != 1 ]\n");
        z3(file, "-n", "1").success().contains("t -> 3.5").contains("p -> 3").contains("m -> 2.75")
                .contains("s -> 2.5").contains("Generated 1 instance(s)");
    }

    @Test public void scopesImportsAndIndividualIntegerEndpointsAreHonored() throws Exception {
        Path dir = temporary.getRoot().toPath();
        Files.writeString(dir.resolve("part.cfr"), "abstract T\n  r -> integer\n");
        Path file = model("//# OPTIONS --import=part.cfr --minint=0\nA : T *\n[ #A = 2 && A.r = 7 ]\n");
        Path scope = Files.writeString(dir.resolve("custom.cfr-scope"),
                "[{\"defaultScope\":2},{\"lpqName\":\"T::r\",\"scope\":2},{\"int\":[0,6]}]");
        z3(file, "--scope-file", scope.toString(), "-n", "1").success().contains("Generated 0 instance(s)");
        z3(file, "--scope-file", scope.toString(), "--maxint", "7", "-n", "1").success().contains("Generated 1 instance(s)");
        // the scopes that the Alloy REPL saved, with the root
        Path alloyScopes = Files.writeString(dir.resolve("alloy.cfr-scope"),
                "[{\"lpqName\": \"\", \"scope\": 2},{\"lpqName\": \"root\", \"scope\": 1},{\"lpqName\": \"root__A\", \"scope\": 2}]");
        z3(file, "--scope-file", alloyScopes.toString(), "--maxint", "7", "-n", "1").success().contains("Generated 1 instance(s)");
        file = model("x -> integer = -1000\n");
        z3(file, "--maxint", "0", "-n", "1").success().contains("Generated 1 instance(s)");
        file = model("x -> integer = 4294967296\n");
        z3(file, "--minint", "0", "-n", "1").success().contains("4294967296");
        z3(file, "--minint", "2", "--maxint", "1").contains("lower bound exceeds");
    }

    @Test public void globalScopeKeepsCompilerInferredBoundsLikeChoco() throws Exception {
        String[] sources = {"A 3\n", "A 2..3\n", "A 3\nB *\n",
                "P 2\n  child 3\n", "abstract T\n  child 2\nA : T 3\n"};
        int[] counts = {1, 2, 2, 1, 1};
        for (int i = 0; i < sources.length; i++) {
            Path file = model(sources[i]);
            for (String global : List.of("1", "2")) {
                for (String backend : List.of("choco", "z3")) {
                    run("", "--backend", backend, "--file", file.toString(), "--scope", global, "--noprint")
                            .success().contains("Generated " + counts[i] + " instance(s)");
                }
            }
        }
    }

    @Test public void allAndScopeFileDefaultsKeepInferredCardinalities() throws Exception {
        Path file = model("A 3\nB *\n");
        Path saved = temporary.getRoot().toPath().resolve("cardinality-saved");
        z3(file, "--all=2", "--json", "--savedir", saved.toString()).success();
        try (var files = Files.list(saved)) { assertEquals(2, files.count()); }
        for (int i = 1; i <= 2; i++) {
            String json = Files.readString(saved.resolve("model.cfr." + i + ".data"));
            assertTrue(json, json.contains("\"uid\":\"A$3\""));
        }
        Path scope = temporary.getRoot().toPath().resolve("custom.cfr-scope");
        Files.writeString(scope, "[{\"defaultScope\":1}]");
        z3(file, "--scope-file", scope.toString(), "--noprint").success().contains("Generated 2 instance(s)");
        // Named bounds still intentionally restrict the search.
        Files.writeString(scope, "[{\"defaultScope\":5},{\"lpqName\":\"A\",\"scope\":2}]");
        z3(file, "--scope-file", scope.toString(), "--scope", "6", "--noprint")
                .success().contains("Generated 0 instance(s)");
    }

    @Test public void explicitDeclarationsUseDefaultsUntilGivenTheirOwnScope() throws Exception {
        Path file = model("//# OPTIONS --explicit\n0..* A 0..* {}\n");
        z3(file, "--scope", "2", "--noprint").success().contains("Generated 3 instance(s)");
        z3(file, "--scope", "0", "--noprint").success().contains("Generated 1 instance(s)");
        Path scope = temporary.getRoot().toPath().resolve("custom.cfr-scope");
        Files.writeString(scope, "[{\"defaultScope\":3}]");
        z3(file, "--scope-file", scope.toString(), "--noprint").success().contains("Generated 4 instance(s)");
        z3(file, "--scope-file", scope.toString(), "--scope", "1", "--noprint")
                .success().contains("Generated 2 instance(s)");
        Files.writeString(scope, "[{\"defaultScope\":3},{\"lpqName\":\"A\",\"scope\":1}]");
        z3(file, "--scope-file", scope.toString(), "--scope", "4", "--noprint")
                .success().contains("Generated 2 instance(s)");
    }

    @Test public void temporalScopesKeepInferredCardinalities() throws Exception {
        Path file = model("A 3\n[ G some A ]\n");
        z3(file, "--scope", "1", "--tl", "2", "--json", "-n", "1")
                .success().contains("Generated 1 trace(s)").contains("\"uid\":\"A$3\"");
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
        // auto says which backend it chose; otherwise Choco-solver's output is the same
        assertEquals(original, "Solving with Choco-solver (the static model has no real or double values)..."
                + System.lineSeparator()
                + run("", "--file", file.toString(), "-n", "1", "--backend", "choco").success().output());
        run("", "--file", file.toString(), "-n", "1", "--backend", "alloy").success().contains("Generated 1 instance(s)");
        file = model("//# OPTIONS --tl=3\nA ?\n[always some A]\n");
        original = run("", "--file", file.toString(), "-n", "1").success().output();
        assertEquals(original, run("", "--file", file.toString(), "-n", "1", "--backend", "auto").success().output());
        run("", "--file", file.toString(), "-n", "1", "--backend", "alloy").success().contains("Generated 1 trace(s)");
        z3(file, "-n", "1").success().contains("Generated 1 trace(s)");
        run("", "--file", file.toString(), "--backend", "choco").contains("Choco-solver does not solve temporal");
    }

    @Test public void numericAutoSelectionAndUnknownIsNotExhaustion() throws Exception {
        Path file = model("x -> real\n[ x * x = 2 ]\n");
        run("", "--file", file.toString(), "-n", "1").success().contains("Solving with Z3")
                .contains("Generated 1 instance(s)");
        Run hint = run("", "--backend", "choco", "--file", file.toString(), "-n", "1");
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

    @Test public void unboundedEnumerationHasAnExplicitOutputBudget() throws Exception {
        Path file = model("x -> integer\n[ x > 0 ]\n");
        z3(file, "--noprint").success().contains("limiting output to 100").contains("Generated 100 instance(s)");
        z3(file, "-n", "3", "--noprint").success().contains("Generated 3 instance(s)");
        Path saved = temporary.getRoot().toPath().resolve("bounded-output");
        z3(file, "--all", "--savedir", saved.toString()).success().contains("limiting output to 100");
        try (var files = Files.list(saved)) { assertEquals(100, files.count()); }
        file = model("x -> integer\n[ x >= 0 && x <= 2 ]\n");
        Run explicit = z3(file, "--z3-enumerate-all").success().contains("Generated 3 instance(s)");
        assertFalse(explicit.output(), explicit.output().contains("limiting output"));
        z3(file, "--minint", "0", "--maxint", "2").success().contains("Generated 3 instance(s)");
        z3(file, "-n", "-1").contains("must be nonnegative");
        file = model("x -> real\n[ x > 0 && x < 1 ]\n");
        z3(file, "--noprint").success().contains("Generated 100 instance(s)");
        file = model("s -> string\n");
        z3(file, "--noprint").success().contains("Generated 100 instance(s)");
    }

    @Test public void autoNumericRoutingIncludesImportedDeclarations() throws Exception {
        Path imported = Files.writeString(temporary.getRoot().toPath().resolve("numbers.cfr"), "r -> real = 0.5\n");
        Path file = model("A\n");
        run("", "--file", file.toString(), "--import", imported.toString(), "-n", "1")
                .success().contains("Solving with Z3").contains("Generated 1 instance(s)");
    }

    @Test public void autoNumericRoutingCoversDoubleObjectivesAndMixedNumbers() throws Exception {
        for (String source : List.of("A\n[ 0.5e0 > 0.0e0 ]\n", "d -> double = 0.5e0\n", "r -> real\n[ r * 3 = 1 ]\n<< minimize r >>\n",
                "d -> decimal = 0.15\nr -> real\n[ r = d ]\n")) {
            Path file = model(source);
            run("", "--file", file.toString(), "-n", "1", "--json").success().contains("Solving with Z3");
            run("", "--file", file.toString(), "-n", "1", "--search", "PreferSmallerInstances")
                    .contains("--search configures Choco-solver");
            run("", "--file", file.toString(), "-n", "1", "--timeout", "1000", "--z3-max-slots", "100")
                    .success().contains("Solving with Z3");
        }
        Path file = model("r -> real = 1\nassert [ r = 1 ]\n");
        run("", "--file", file.toString(), "-v").success().contains("Assertion holds");
        run("q\n", "--file", file.toString(), "--repl").success().contains("Z3>");
    }

    @Test public void allocationErrorsExplainTheDeclarationAndUserLimit() throws Exception {
        Path file = model("A 2\n  B\n");
        Run small = z3(file, "--z3-max-slots", "2", "-n", "1");
        assertNotEquals(0, small.status());
        small.contains("Z3 allocation needs").contains("Largest contributors").contains("maxSlots=2").contains("--z3-max-slots");
        assertFalse(small.output(), small.output().contains("milestone"));
        z3(file, "--z3-max-slots", "4", "-n", "1").success().contains("Generated 1 instance(s)");
        z3(file, "--z3-max-slots", "0").contains("must be positive");
    }

    @Test public void strictDefinednessExplainsOptionalDoubleAndStringExtraction() throws Exception {
        for (String attribute : List.of("d -> double", "s -> string")) {
            String expression = attribute.startsWith("d") ? "A.d > 0.5e0" : "A.s + \"x\" = \"yx\"";
            Path file = model("A ?\n  " + attribute + "\n[ some A => " + expression + " ]\n[ no A ]\n");
            z3(file, "-n", "1").success().contains("Generated 0 instance(s)")
                    .contains("definedness of constraint").contains("extraction at")
                    .contains("requires exactly one distinct value").contains("attach the constraint inside");
        }
        Path file = model("A ?\n  d -> double\n  [ d > 0.5e0 ]\n[ no A ]\n");
        z3(file, "-n", "1").success().contains("Generated 1 instance(s)");
        file = model("A ?\n  n -> integer\n[ some A => A.n > 3 ]\n[ no A ]\n");
        z3(file, "-n", "1").success().contains("Generated 1 instance(s)");
    }
    @Test public void temporalBatchValidationAndReplUseTraceViews() throws Exception {
        Path file = model("final A ?\nB ?\n[ G F B ]\nassert [ G B ]\n");
        z3(file, "--tl", "2", "--json", "-n", "1").success().contains("Generated 1 trace(s)")
                .contains("\"states\":").contains("\"loop\":");
        z3(file, "--tl", "2", "-v", "--json").success().contains("counterexample").contains("\"states\":");
        Path saved = temporary.getRoot().toPath().resolve("traces");
        z3(file, "--tl", "2", "--all", "--json", "--savedir", saved.toString(), "-n", "1").success();
        assertTrue(Files.readString(saved.resolve("model.cfr.1.data")).contains("\"states\":"));
        z3(file, "--tl", "2", "--dot", "-n", "1").success().contains("label=\"loop\"");
        run("n\nfork 1\nconfig\ntl 1\nn\ncheck\nscope B 2\nr\nn\nq\n", "--backend", "z3", "--file", file.toString(),
                "--tl", "2", "--repl", "--diff").success().contains("Z3 temporal backend")
                .contains("Maximum trace length = 1").contains("Assertion holds within the scopes and maximum trace length")
                .contains("Loop back to state").contains("Reloaded.");
        Run invalid = z3(file, "--tl", "0");
        assertNotEquals(invalid.output(), 0, invalid.status()); invalid.contains("Trace length must be positive");
        file = model("x -> integer\n[ G x >= 0 ]\n<< minimize x >>\n");
        Run objective = z3(file, "-n", "1");
        assertNotEquals(objective.output(), 0, objective.status()); objective.contains("temporal objectives");
    }

    @Test public void allBackendsCaptureLetsAndKeepStrictBindingDefinedness() throws Exception {
        Path file = model("//# OPTIONS --tl=2\nv -> integer\n[ initially (v = 1 && X (v = 2)) ]\n"
                + "[ initially (let old = v.dref in X (old = 1)) ]\n");
        z3(file, "-n", "1").success().contains("Generated 1 trace(s)");
        for (String backend : List.of("auto", "alloy")) {
            run("", "--backend", backend, "--file", file.toString(), "-n", "1")
                    .success().contains("Generated 1 trace(s)");
        }
        run("n\nr\nn\nq\n", "--backend", "z3", "--file", file.toString(), "--repl")
                .success().contains("Loop back to state").contains("Reloaded.");
        file = model("[ let bad = 1 / 0 in 1 = 1 ]\n");
        z3(file, "-n", "1").success().contains("Generated 0 instance(s)");
        run("", "--file", file.toString(), "-n", "1").success().contains("Generated 0 instance(s)");
    }

    @Test public void explicitLetWorksInZ3AndChoco() throws Exception {
        Path file = model("//# OPTIONS --explicit\n[let(old, 2, old = 2)]\n");
        z3(file, "-n", "1").success().contains("Generated 1 instance(s)");
        run("", "--backend", "choco", "--file", file.toString(), "-n", "1")
                .success().contains("Generated 1 instance(s)");
    }


    @Test public void temporalSavingAndReplDoNotRepeatEquivalentLassos() throws Exception {
        Path file = model("A\n[ G some A ]\n");
        z3(file, "--tl", "5", "-n", "2").success().contains("Generated 1 trace(s)");
        Path saved = temporary.getRoot().toPath().resolve("distinct-traces");
        z3(file, "--tl", "3", "--all", "--savedir", saved.toString()).success();
        try (var files = Files.list(saved)) { assertEquals(1, files.count()); }
        Run repl = run("n\nn\nq\n", "--backend", "z3", "--file", file.toString(), "--tl", "3", "--repl").success();
        assertEquals(repl.output(), 1, repl.output().split("Loop back to state", -1).length - 1);
        repl.contains("No more traces");
    }
    @Test public void automaticValidationAndSavingKeepCapture() throws Exception {
        Path file = model("//# OPTIONS --tl=2\nv -> integer\n"
                + "[ initially (v = 1 && X v = 2) ]\n"
                + "[ initially (let old = v.dref in X old = 1) ]\n"
                + "assert [ initially (let old = v.dref in X old = 1) ]\n");
        Run checked = run("", "--backend", "auto", "--file", file.toString(), "-v").success();
        assertFalse(checked.output(), checked.output().contains("Haskell"));
        checked.contains("0 with a counterexample");
        run("", "--backend", "auto", "--file", file.toString(), "--all", "-n", "1").success();
        assertTrue(Files.exists(Path.of(file + ".1.data")));
    }

    @Test public void unusedInvalidBindingCannotDisappearThroughFallback() throws Exception {
        Path file = model("[ let unused = missing in 1 = 1 ]\n");
        Run rejected = run("", "--backend", "choco", "--file", file.toString(), "-n", "1");
        assertNotEquals(rejected.output(), 0, rejected.status());
        rejected.contains("Name resolver: 'missing' not found");
    }

    @Test public void optimizationTimeoutSurfacedInCliHelpStartupAndErrors() throws Exception {
        String help = run("", "--help").success().output().replaceAll("\\s+", " ");
        assertTrue(help, help.contains("default: unlimited for bounded solving, 10000 for optimization, k-induction, and unbounded feasibility; 0 uses defaults"));

        Path opt = model("x -> integer\n[ x >= 0 && x <= 2 ]\n<< maximize x >>\nassert [ x >= 0 ]\n");
        z3(opt, "--moo", "--noprint").success()
                .contains("Optimizing with Z3 (default solver-check timeout: 10000 ms; pass --timeout <ms> to change)...")
                .contains("Generated 1 Pareto-optimal instance(s)");
        z3(opt, "--moo", "--noprint", "--timeout", "0").success()
                .contains("Optimizing with Z3 (default solver-check timeout: 10000 ms; pass --timeout <ms> to change)...")
                .contains("Generated 1 Pareto-optimal instance(s)");
        Run explicit = z3(opt, "--moo", "--noprint", "--timeout", "5000").success()
                .contains("Optimizing with Z3 (solver-check timeout: 5000 ms)...")
                .contains("Generated 1 Pareto-optimal instance(s)");
        assertFalse(explicit.output(), explicit.output().contains("default solver-check timeout"));

        Path saved = temporary.getRoot().toPath().resolve("opt-timeout-all");
        z3(opt, "--all", "--savedir", saved.toString()).success()
                .contains("Z3 optimization defaults to a 10000 ms timeout per solver check. Pass --timeout <ms> to change it.");
        run("q\n", "--backend", "z3", "--file", opt.toString(), "--repl").success()
                .contains("Z3 optimization defaults to a 10000 ms timeout per solver check. Pass --timeout <ms> to change it.");
        Run validation = z3(opt, "-v").success().contains("Assertion holds");
        assertFalse(validation.output(), validation.output().contains("10000 ms"));

        // Hard 0-1 subset-sum optimization timing out with UNKNOWN: canceled surfaces the effective
        // timeout and --timeout hint on both guided timeout and native-timeout improvement-limit paths.
        int[] primes = {
            1009, 1013, 1019, 1021, 1031, 1033, 1039, 1049, 1051, 1061,
            1063, 1069, 1087, 1091, 1093, 1097, 1103, 1109, 1117, 1123,
            1129, 1151, 1153, 1163, 1171, 1181, 1187, 1193, 1201, 1213
        };
        StringBuilder hard = new StringBuilder();
        List<String> terms = new ArrayList<>();
        for (int i = 0; i < primes.length; i++) {
            hard.append("x").append(i).append(" -> integer\n[ x").append(i).append(" >= 0 && x").append(i).append(" <= 1 ]\n");
            terms.add(primes[i] + " * x" + i);
        }
        String sum = String.join(" + ", terms);
        hard.append("[ ").append(sum).append(" <= 16500 ]\n");
        hard.append("<< maximize ").append(sum).append(" >>\n");
        Path hardFile = model(hard.toString());
        Run timedOut = z3(hardFile, "--timeout", "150", "-n", "1");
        assertNotEquals(timedOut.output(), 0, timedOut.status());
        timedOut.contains("Optimizing with Z3 (solver-check timeout: 150 ms)...")
                .contains("UNKNOWN: canceled")
                .contains("solver-check timeout=150 ms")
                .contains("--timeout");
        Run nativeFallback = z3(hardFile, "--timeout", "150", "--z3-improvement-limit", "0", "-n", "1");
        assertNotEquals(nativeFallback.output(), 0, nativeFallback.status());
        nativeFallback.contains("Pareto improvement limit reached; no attained optimum was certified (the objective may be unbounded or have an unattained bound)");
        String fallbackOut = nativeFallback.output();
        boolean hasTimeout = fallbackOut.contains("native optimization earlier timed out");
        boolean hasFallback = fallbackOut.contains("native optimization returned ")
                || fallbackOut.contains("native optimization failed with Z3Exception");
        assertTrue("Expected explicit native timeout or fallback diagnostic context: " + fallbackOut,
                hasTimeout || hasFallback);
        if (hasTimeout) {
            nativeFallback.contains("UNKNOWN:")
                    .contains("solver-check timeout=150 ms")
                    .contains("--timeout");
        }
    }

    @Test public void directFeasibilityCliExitCodesViewsAndRepl() throws Exception {
        String help = run("", "--help").success().output().replaceAll("\\s+", " ");
        assertTrue(help, help.contains("--z3-check-feasibility"));
        assertTrue(help, help.contains("HAS_RUN"));
        assertTrue(help, help.contains("NO_RUN"));
        assertTrue(help, help.contains("UNKNOWN"));

        // 1. Feasible temporal model with failing & unsupported assertions: HAS_RUN, witness trace
        //    shown by default, hidden with --noprint, formatted with --json/--dot/--output, exit 0.
        Path feasible = Files.writeString(temporary.getRoot().toPath().resolve("feasible.cfr"), """
                xor Phase
                    s0
                    s1
                [ initially some Phase.s0 ]
                [ G (some Phase.s0 => X some Phase.s1) ]
                [ G (some Phase.s1 => X some Phase.s0) ]
                assert [ 1 = 0 ]
                assert [ let p = Phase in G (some p) ]
                """);
        Run feasibleDefault = z3(feasible, "--z3-check-feasibility", "5", "--exit-code").success()
                .contains("HAS_RUN: Model has a certified infinite trace within the scopes")
                .contains("Loop back to state");
        assertFalse(feasibleDefault.output(), feasibleDefault.output().contains("Assertion"));

        Run feasibleNoPrint = z3(feasible, "--z3-check-feasibility", "--noprint", "--exit-code").success()
                .contains("HAS_RUN: Model has a certified infinite trace within the scopes");
        assertFalse(feasibleNoPrint.output(), feasibleNoPrint.output().contains("Loop back to state"));
        assertFalse(feasibleNoPrint.output(), feasibleNoPrint.output().contains("=== Trace"));

        z3(feasible, "--z3-check-feasibility", "5", "--json", "--exit-code").success()
                .contains("HAS_RUN:")
                .contains("\"states\":")
                .contains("\"loop\":");
        Run jsonNoPrint = z3(feasible, "--z3-check-feasibility", "5", "--json", "--noprint", "--exit-code").success()
                .contains("HAS_RUN:");
        assertFalse(jsonNoPrint.output(), jsonNoPrint.output().contains("\"states\":"));
        z3(feasible, "--z3-check-feasibility", "5", "--dot", "--exit-code").success()
                .contains("HAS_RUN:")
                .contains("digraph")
                .contains("label=\"loop\"");
        z3(feasible, "--z3-check-feasibility", "5", "--useuids", "--exit-code").success()
                .contains("HAS_RUN:")
                .contains("Phase$1")
                .contains("s0$1");
        Path typedFeasible = Files.writeString(temporary.getRoot().toPath().resolve("typed-feasible.cfr"),
                "abstract Base\n  a ?\nP : Base\n[ G some P ]\n");
        z3(typedFeasible, "--z3-check-feasibility", "5", "--useuids", "--addtypes", "--exit-code").success()
                .contains("HAS_RUN:")
                .contains("P$1 : Base");
        Path outFile = temporary.getRoot().toPath().resolve("feasibility.out");
        z3(feasible, "--z3-check-feasibility", "5", "--output", outFile.toString(), "--exit-code").success();
        String savedOut = Files.readString(outFile);
        assertTrue(savedOut, savedOut.contains("HAS_RUN:"));
        assertTrue(savedOut, savedOut.contains("Loop back to state"));

        // Temporal model with objectives (no --z3-temporal-objectives) and model with --tl=2000 both succeed.
        Path tempWithObj = Files.writeString(temporary.getRoot().toPath().resolve("temp-obj.cfr"),
                "x -> integer\n[ G (x >= 0 && x <= 2) ]\n<< minimize x >>\n");
        z3(tempWithObj, "--z3-check-feasibility", "5", "--noprint", "--exit-code").success()
                .contains("HAS_RUN:");
        Path largeTlFile = Files.writeString(temporary.getRoot().toPath().resolve("large-tl.cfr"),
                "//# OPTIONS --tl=2000\nA\n[ G some A ]\n");
        z3(largeTlFile, "--z3-check-feasibility", "5", "--noprint", "--exit-code").success()
                .contains("HAS_RUN:");

        // 2. Empty models: NO_RUN -> exit 0 without --exit-code, exit 2 with --exit-code.
        Path initContradiction = Files.writeString(temporary.getRoot().toPath().resolve("init-contradiction.cfr"),
                "A ?\n[ initially (1 = 0) ]\n");
        z3(initContradiction, "--z3-check-feasibility", "5").success()
                .contains("NO_RUN: Model has no infinite trace within the scopes (NoInitPath at horizon 0).");
        Run initExit = z3(initContradiction, "--z3-check-feasibility", "5", "--exit-code");
        assertEquals(initExit.output(), 2, initExit.status());
        initExit.contains("NO_RUN:");

        Path delayedDeadEnd = Files.writeString(temporary.getRoot().toPath().resolve("delayed-dead-end.cfr"), """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                [ x <= 5 ]
                """);
        Run delayedExit = z3(delayedDeadEnd, "--z3-check-feasibility", "10", "--exit-code");
        assertEquals(delayedExit.output(), 2, delayedExit.status());
        delayedExit.contains("NO_RUN:")
                .contains("NoInitPath at horizon 6");
        assertFalse(delayedExit.output(), delayedExit.output().contains("limiting output to 100"));

        // Issue #215 counters model WITHOUT any dummy assert [ 1 = 0 ].
        Path counters = Files.writeString(temporary.getRoot().toPath().resolve("counters.cfr"), """
                x -> integer
                y -> integer
                [ x >= 0 && x <= 8 ]
                [ y >= 0 && y <= 8 ]
                [ initially x = 0 ]
                [ initially y = 0 ]
                [ let old = x.dref in X (x = old || (x = old + 1 && old < 7)) ]
                [ let old = y.dref in X (y = old || y = old + 1) ]
                [ initially (sometime (x = 8 && y = 8)) ]
                """);
        Run countersExit = z3(counters, "--z3-check-feasibility", "3", "--exit-code");
        assertEquals(countersExit.output(), 2, countersExit.status());
        countersExit.contains("NO_RUN:")
                .contains("no fair infinite trace");

        // Finite-state countdown proved empty beyond MAX_K via Spacer CHC.
        Path boundedCountdown = Files.writeString(temporary.getRoot().toPath().resolve("bounded-countdown.cfr"), """
                x -> integer
                [ x >= 0 ]
                [ initially x = 100 ]
                [ let old = x.dref in X (x = old - 1) ]
                """);
        Run countdownExit = z3(boundedCountdown, "--z3-check-feasibility", "5", "--exit-code");
        assertEquals(countdownExit.output(), 2, countdownExit.status());
        countdownExit.contains("NO_RUN:")
                .contains("finite-state l2s");

        // 3. Inconclusive models: UNKNOWN -> exit 0 without --exit-code, exit 3 with --exit-code.
        Path diverging = Files.writeString(temporary.getRoot().toPath().resolve("diverging.cfr"), """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                """);
        Run divergingNoExit = z3(diverging, "--z3-check-feasibility", "5").success()
                .contains("UNKNOWN: Model feasibility is inconclusive");
        assertFalse(divergingNoExit.output(), divergingNoExit.output().contains("limiting output to 100"));
        Run divergingExit = z3(diverging, "--z3-check-feasibility", "5", "--exit-code");
        assertEquals(divergingExit.output(), 3, divergingExit.status());
        divergingExit.contains("UNKNOWN: Model feasibility is inconclusive");

        Path vacuousFair = Files.writeString(temporary.getRoot().toPath().resolve("vacuous-fair.cfr"), """
                x -> integer
                [ initially x = 0 ]
                [ let old = x.dref in X (x = old + 1) ]
                b ?
                [ initially (sometime b) ]
                [ no b ]
                """);
        Run vacuousUnbounded = z3(vacuousFair, "--z3-check-feasibility", "6", "--exit-code");
        assertEquals(vacuousUnbounded.output(), 3, vacuousUnbounded.status());
        vacuousUnbounded.contains("UNKNOWN:").contains("finite-state");
        Run vacuousBounded = z3(vacuousFair, "--z3-check-feasibility", "6", "--minint", "0", "--maxint", "10", "--exit-code");
        assertEquals(vacuousBounded.output(), 2, vacuousBounded.status());
        vacuousBounded.contains("NO_RUN:").contains("no fair infinite trace");

        Path unsupportedModel = Files.writeString(temporary.getRoot().toPath().resolve("unsupported-capture.cfr"), """
                x -> integer
                [ x = 0 || x = 1 || x = 2 ]
                [ initially x = 0 ]
                [ let now = x.dref in X (x = (if X (x = now) then 1 else 2)) ]
                """);
        Run unsupportedExit = z3(unsupportedModel, "--z3-check-feasibility", "5", "--exit-code");
        assertEquals(unsupportedExit.output(), 3, unsupportedExit.status());
        unsupportedExit.contains("UNKNOWN:").contains("unsupported");

        // 4. CLI option validation and errors (exit 1).
        Run wrongBackend = run("", "--backend", "alloy", "--z3-check-feasibility", "5", "--file", feasible.toString());
        assertEquals(wrongBackend.output(), 1, wrongBackend.status());
        wrongBackend.contains("require the Z3 backend");

        Run autoBackend = run("", "--backend", "auto", "--z3-check-feasibility", "5", "--file", feasible.toString());
        assertEquals(autoBackend.output(), 1, autoBackend.status());
        autoBackend.contains("require the Z3 backend");

        Run badDepth = z3(feasible, "--z3-check-feasibility", "0");
        assertEquals(badDepth.output(), 1, badDepth.status());
        badDepth.contains("--z3-check-feasibility depth must be positive");

        for (String conflicting : List.of("-v", "--all", "--repl", "--moo")) {
            Run conflict = z3(feasible, "--z3-check-feasibility", "5", conflicting);
            assertEquals(conflicting + ": " + conflict.output(), 1, conflict.status());
            conflict.contains("--z3-check-feasibility cannot be combined");
        }
        Run kiConflict = z3(feasible, "--z3-check-feasibility", "5", "--z3-k-induction", "5");
        assertEquals(kiConflict.output(), 1, kiConflict.status());
        kiConflict.contains("--z3-check-feasibility cannot be combined");

        Path staticModel = Files.writeString(temporary.getRoot().toPath().resolve("static.cfr"), "A\n");
        Run staticErr = z3(staticModel, "--z3-check-feasibility", "5");
        assertEquals(staticErr.output(), 1, staticErr.status());
        staticErr.contains("requires a temporal model");

        // 5. REPL `feasible` / `feas` command on temporal and static models, including
        //    safe interaction with `fork`, `config`, `r`, and `ScopedRepl` commands.
        run("h\nfeasible 5\nfeas\nfeasible 0\nfeasible bad\nfork 99\nr\nfeasible 5\nfork 0\nconfig\nq\n",
                "--backend", "z3", "--file", feasible.toString(), "--tl", "2", "--repl").success()
                .contains("feasible [MAX_K]")
                .contains("HAS_RUN: Model has a certified infinite trace within the scopes")
                .contains("Loop back to state")
                .contains("feasibility depth must be positive")
                .contains("Usage: feasible [MAX_K]")
                .contains("Fork state must be between 0 and 1.")
                .contains("No current bounded trace to fork; type 'n' first.")
                .contains("No current bounded trace for config; type 'n' first.");

        // Three-cycle started at --tl 2 (no bounded trace at startup): `feasible 5` succeeds
        // without crashing subsequent `fork 0` or `config`.
        Path threeCycle = Files.writeString(temporary.getRoot().toPath().resolve("three-cycle.cfr"), """
                xor Phase
                    s0
                    s1
                    s2
                [ initially some Phase.s0 ]
                [ G (some Phase.s0 => X some Phase.s1) ]
                [ G (some Phase.s1 => X some Phase.s2) ]
                [ G (some Phase.s2 => X some Phase.s0) ]
                """);
        run("feasible 5\nfork 0\nconfig\nq\n",
                "--backend", "z3", "--file", threeCycle.toString(), "--tl", "2", "--repl").success()
                .contains("No more traces found.")
                .contains("HAS_RUN: Model has a certified infinite trace within the scopes")
                .contains("No solution yet: type 'n' for the first one.");

        run("feasible 3\nq\n", "--backend", "z3", "--file", counters.toString(), "--repl").success()
                .contains("NO_RUN: Model has no fair infinite trace within the scopes (proved by finite-state l2s).");

        // ScopedRepl `m` (maxint) changes feasibility from UNKNOWN (unbounded) to NO_RUN (bounded).
        run("feasible 6\nm 10\nfeasible 6\nq\n", "--backend", "z3", "--file", vacuousFair.toString(), "--repl").success()
                .contains("UNKNOWN: Model feasibility is inconclusive")
                .contains("Max Integer: 10")
                .contains("NO_RUN: Model has no fair infinite trace within the scopes");

        run("feasible\nq\n", "--backend", "z3", "--file", staticModel.toString(), "--repl").success()
                .contains("feasible requires a temporal model.");
    }

}
