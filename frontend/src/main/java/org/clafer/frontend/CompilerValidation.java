package org.clafer.frontend;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
import java.util.concurrent.TimeUnit;

/** Validates prepared output artifacts, including console output, without invoking Haskell. */
final class CompilerValidation {
    private CompilerValidation() {}

    static void validate(Map<String, String> outputs, Path toolDir) throws IOException {
        for (var artifact : outputs.entrySet()) {
            String extension = artifact.getKey(), code = artifact.getValue();
            if (extension.equals("des.cfr") || extension.equals("core.cfr")) explicit(code, extension);
            else if (extension.equals("dot") || extension.equals("cvl.dot")) Graphviz.svg(code);
            else if (extension.equals("als")) alloy(code, toolDir);
        }
    }

    private static void explicit(String code, String extension) throws IOException {
        ToIr.Result compiled = ToIr.toIr(ModelFiles.of("model." + extension, code));
        if (!compiled.messages().isEmpty()) throw new IOException("Explicit output validation failed: " + String.join("\n", compiled.messages()));
        Ir.Model model = compiled.model();
        if (extension.equals("core.cfr")) model = ToCore.toCore(model);
        ExplicitParser.Result parsed = ExplicitParser.parse(code);
        Ir.Model expected = parsed.model();
        // Lowering can introduce temporal formulas into a model whose header did not
        // need --tl before. Re-reading that core makes the implicit default explicit.
        if (expected.options().traceLength().isEmpty() && model.options().traceLength().orElse(0) == 10)
            expected = new Ir.Model(expected.span(), new Ir.Options(expected.options().core(), model.options().traceLength()),
                    expected.elements(), expected.objectives(), expected.assertions());
        if (!parsed.diagnostics().isEmpty()
                || !ExplicitPrinter.print(model, false).stripTrailing().equals(ExplicitPrinter.print(expected, false).stripTrailing()))
            throw new IOException("Explicit output does not compile to itself");
    }

    private static void alloy(String code, Path toolDir) throws IOException {
        Path jar = toolDir.resolve("alloy6.2.0.jar").toAbsolutePath();
        if (!Files.isRegularFile(jar)) throw new IOException("Alloy validator not found: " + jar + "; select its directory with --tooldir");
        Path directory = Files.createTempDirectory("clafer-validate");
        Process process = null;
        try {
            Path input = directory.resolve("model.als"), output = directory.resolve("validator.log");
            Files.writeString(input, code, StandardCharsets.UTF_8);
            boolean windows = System.getProperty("os.name").startsWith("Windows");
            String executable = windows ? "java.exe" : "java";
            // java.exe expands unquoted wildcard arguments even without a shell.
            String allCommands = windows ? "\"*\"" : "*";
            String java = Path.of(System.getProperty("java.home"), "bin", executable).toString();
            process = new ProcessBuilder(java, "--enable-native-access=ALL-UNNAMED", "-jar", jar.toString(),
                    "exec", "-c", allCommands, "-t", "table", "-o", "-", input.toString())
                    .redirectErrorStream(true).redirectOutput(output.toFile()).start();
            if (!process.waitFor(300, TimeUnit.SECONDS)) throw new IOException("Alloy validation timed out");
            if (process.exitValue() != 0) {
                String message = Files.readString(output, StandardCharsets.UTF_8);
                if (message.length() > 16000) message = message.substring(message.length() - 16000);
                throw new IOException("Alloy validation failed: " + message.strip());
            }
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IOException("Alloy validation interrupted", e);
        } finally {
            if (process != null && process.isAlive()) {
                process.destroyForcibly();
                try { process.waitFor(5, TimeUnit.SECONDS); }
                catch (InterruptedException e) { Thread.currentThread().interrupt(); }
            }
            try (var paths = Files.walk(directory)) {
                for (Path path : paths.sorted(Comparator.reverseOrder()).toList()) Files.deleteIfExists(path);
            }
        }
    }
}
