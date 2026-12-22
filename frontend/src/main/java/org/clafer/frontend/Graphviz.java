package org.clafer.frontend;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/** Graphviz rendering shared by standalone HTML and presentation clients. */
public final class Graphviz {
    private Graphviz() { }

    public static String svg(String dot) throws IOException {
        return svg(dot, List.of("dot"));
    }

    static String svg(String dot, List<String> command) throws IOException {
        Path directory = Files.createTempDirectory("clafer-graph");
        Process process = null;
        try {
            Path input = directory.resolve("model.dot"), output = directory.resolve("model.svg"), errors = directory.resolve("errors");
            Files.writeString(input, dot, StandardCharsets.UTF_8);
            List<String> args = new ArrayList<>(command);
            args.addAll(List.of("-Tsvg", input.toString(), "-o", output.toString()));
            process = new ProcessBuilder(args)
                    .redirectError(errors.toFile()).redirectOutput(ProcessBuilder.Redirect.DISCARD).start();
            if (!process.waitFor(60, TimeUnit.SECONDS)) throw new IOException("Graphviz timed out");
            if (process.exitValue() != 0) throw new IOException("Graphviz failed: " + Files.readString(errors));
            String svg = Files.readString(output, StandardCharsets.UTF_8);
            int start = svg.indexOf("<svg");
            if (start < 0) throw new IOException("Graphviz did not produce SVG");
            return svg.substring(start);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IOException("Graphviz interrupted", e);
        } finally {
            if (process != null && process.isAlive()) process.destroyForcibly();
            try (var paths = Files.walk(directory)) {
                for (Path p : paths.sorted(Comparator.reverseOrder()).toList()) Files.deleteIfExists(p);
            }
        }
    }
}
