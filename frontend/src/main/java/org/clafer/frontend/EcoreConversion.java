package org.clafer.frontend;

import java.io.IOException;
import java.io.File;
import java.util.ArrayList;
import java.util.List;
import java.util.jar.JarFile;
import java.io.PrintStream;
import java.nio.file.Files;
import java.nio.file.Path;

/** The legacy Ecore command invokes a Java converter; no Haskell wrapper is needed. */
final class EcoreConversion {
    private EcoreConversion() {}

    static int run(Path input, Path toolDir, PrintStream out) {
        Path jar = toolDir.resolve("ecore2clafer.jar").toAbsolutePath();
        if (!Files.isRegularFile(input)) return error(out, "ECore model not found: " + input);
        if (!Files.isRegularFile(jar)) return error(out, "ECore converter not found: " + jar + "; select its directory with --tooldir");
        String javaExecutable = Path.of(System.getProperty("java.home"), "bin",
                System.getProperty("os.name").startsWith("Windows") ? "java.exe" : "java").toString();
        Process process = null;
        Path libraries = null;
        try {
            libraries = Files.createTempDirectory("clafer-ecore");
            List<String> command = command(javaExecutable, jar, libraries);
            // EMF 2.x misresolves escaped characters in relative file URIs.
            command.add(input.toAbsolutePath().normalize().toString());
            out.println("Converting " + input + " into Clafer");
            process = new ProcessBuilder(command).redirectErrorStream(true).start();
            process.getOutputStream().close();
            process.getInputStream().transferTo(out);
            out.flush();
            return process.waitFor();
        } catch (IOException e) {
            return error(out, "Cannot run the ECore converter: " + e.getMessage());
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return error(out, "ECore conversion interrupted");
        } finally {
            if (process != null && process.isAlive()) {
                process.destroyForcibly();
                try { process.waitFor(5, java.util.concurrent.TimeUnit.SECONDS); }
                catch (InterruptedException e) { Thread.currentThread().interrupt(); }
            }
            if (libraries != null) {
                try (var paths = Files.walk(libraries)) {
                    for (Path path : paths.sorted(java.util.Comparator.reverseOrder()).toList()) Files.deleteIfExists(path);
                } catch (IOException e) { out.println("Warning: could not remove extracted ECore libraries: " + e.getMessage()); }
            }
        }
    }

    private static List<String> command(String java, Path jar, Path libraries) throws IOException {
        try (JarFile archive = new JarFile(jar.toFile())) {
            var manifest = archive.getManifest();
            String main = manifest == null ? null : manifest.getMainAttributes().getValue("Rsrc-Main-Class");
            if (main == null) return new ArrayList<>(List.of(java, "-jar", jar.toString()));
            // The shipped Eclipse jar-in-jar launcher cannot load EMF on modern Java.
            // Use its declared main class and nested libraries on an ordinary classpath.
            String nested = manifest.getMainAttributes().getValue("Rsrc-Class-Path");
            List<String> classPath = new ArrayList<>(List.of(jar.toString()));
            for (String name : (nested == null ? "" : nested).split(" +")) {
                if (name.isEmpty() || name.equals("./") || name.equals(".")) continue;
                var entry = archive.getJarEntry(name);
                if (entry == null || !name.endsWith(".jar")) throw new IOException("Missing embedded ECore library: " + name);
                Path target = libraries.resolve("dependency-" + classPath.size() + ".jar");
                try (var stream = archive.getInputStream(entry)) { Files.copy(stream, target); }
                classPath.add(target.toString());
            }
            return new ArrayList<>(List.of(java, "-cp", String.join(File.pathSeparator, classPath), main));
        }
    }

    private static int error(PrintStream out, String message) {
        out.print("\nError...\n" + message + "\n");
        out.flush();
        return 1;
    }
}
