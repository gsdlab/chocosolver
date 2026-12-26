package org.clafer.alloy.solve;

import java.io.IOException;
import java.io.PrintStream;
import java.net.URISyntaxException;
import java.net.URL;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.CodeSource;
import java.util.List;
import java.util.Locale;
import java.util.Optional;
import java.util.function.BiConsumer;
import java.util.function.Consumer;
import java.util.function.UnaryOperator;

/**
 * Auto-discovers optimized native MiniSat libraries bundled beside the jar or classes directory
 * that holds {@link AlloySession} in {@code lib/<os>-<arch>/} (as assembled by
 * {@code release/package.py --add lib=...}) and exposes them to Alloy/Kodkod via
 * {@code alloy.native.lib.<solver>} when those properties are not already set. Each candidate is
 * probed with {@link System#load(String)} first so an incompatible or corrupt bundled library
 * (for example, a newer glibc/libstdc++ requirement) leaves the property unset and lets Kodkod
 * fall back to Alloy's built-in MiniSat instead of silently dropping to SAT4J.
 */
final class AlloyNativeLibs {

    private static final List<String> SOLVERS = List.of("minisat", "minisatprover");

    private AlloyNativeLibs() {
    }

    static void configure() {
        codeSourcePath(AlloySession.class).ifPresent(location -> configureForLocation(
                location,
                System.getProperty("os.name"),
                System.getProperty("os.arch"),
                System::getProperty,
                System::setProperty,
                System::load,
                System.err));
    }

    static void configureForLocation(
            Path codeLocation,
            String osName,
            String osArch,
            UnaryOperator<String> propertyGetter,
            BiConsumer<String, String> propertySetter) {
        configureForLocation(
                codeLocation, osName, osArch, propertyGetter, propertySetter, System::load, System.err);
    }

    static void configureForLocation(
            Path codeLocation,
            String osName,
            String osArch,
            UnaryOperator<String> propertyGetter,
            BiConsumer<String, String> propertySetter,
            Consumer<String> libraryLoader,
            PrintStream warningOut) {
        Optional<Platform> platform = Platform.detect(osName, osArch);
        if (platform.isEmpty() || codeLocation == null) {
            return;
        }
        Path baseDir = resolveBaseDirectory(codeLocation);
        if (baseDir == null) {
            return;
        }
        Path libDir = baseDir.resolve("lib").resolve(platform.get().directory());
        if (!Files.isDirectory(libDir)) {
            return;
        }
        for (String solver : SOLVERS) {
            String property = "alloy.native.lib." + solver;
            if (propertyGetter.apply(property) != null) {
                continue;
            }
            String fileName = platform.get().libraryFileName(solver);
            Path candidate = libDir.resolve(fileName);
            if (Files.isRegularFile(candidate)) {
                Path resolved = resolveCanonical(candidate);
                String path = resolved.toString();
                try {
                    libraryLoader.accept(path);
                    propertySetter.accept(property, path);
                } catch (UnsatisfiedLinkError e) {
                    if (warningOut != null) {
                        String relPath = "lib/" + platform.get().directory() + "/" + fileName;
                        String rawMessage = e.getMessage();
                        String detail = rawMessage != null && !rawMessage.isBlank()
                                ? rawMessage.replace('\r', ' ').replace('\n', ' ').trim()
                                : e.getClass().getSimpleName();
                        warningOut.println("clafersg: not using bundled " + relPath
                                + " (" + detail + "); using Alloy's built-in MiniSat");
                    }
                }
            }
        }
    }

    private static Path resolveCanonical(Path path) {
        try {
            return path.toRealPath();
        } catch (IOException e) {
            return path.toAbsolutePath().normalize();
        }
    }

    static Optional<Path> codeSourcePath(Class<?> anchor) {
        try {
            CodeSource source = anchor.getProtectionDomain().getCodeSource();
            URL url = source == null ? null : source.getLocation();
            if (url == null || !"file".equalsIgnoreCase(url.getProtocol())) {
                return Optional.empty();
            }
            return Optional.of(Path.of(url.toURI()));
        } catch (URISyntaxException | IllegalArgumentException | SecurityException e) {
            return Optional.empty();
        }
    }

    private static Path resolveBaseDirectory(Path location) {
        Path resolved = resolveCanonical(location);
        if (Files.isRegularFile(resolved)) {
            return resolved.getParent();
        }
        return Files.isDirectory(resolved) ? resolved : null;
    }

    record Platform(String directory, String prefix, String extension) {

        String libraryFileName(String solver) {
            return prefix + solver + extension;
        }

        static Optional<Platform> detect(String osName, String osArch) {
            if (osName == null || osArch == null) {
                return Optional.empty();
            }
            String os = osName.toLowerCase(Locale.ROOT);
            String arch = osArch.toLowerCase(Locale.ROOT);
            boolean isX64 = arch.equals("amd64") || arch.equals("x86_64") || arch.equals("x64");
            boolean isArm64 = arch.equals("aarch64") || arch.equals("arm64");
            if (os.startsWith("linux")) {
                if (isX64) return Optional.of(new Platform("linux-x86_64", "lib", ".so"));
                if (isArm64) return Optional.of(new Platform("linux-aarch64", "lib", ".so"));
            } else if (os.contains("mac") || os.contains("darwin")) {
                if (isArm64) return Optional.of(new Platform("macos-arm64", "lib", ".dylib"));
                if (isX64) return Optional.of(new Platform("macos-x86_64", "lib", ".dylib"));
            } else if (os.startsWith("win")) {
                if (isX64) return Optional.of(new Platform("windows-x86_64", "", ".dll"));
                if (isArm64) return Optional.of(new Platform("windows-arm64", "", ".dll"));
            }
            return Optional.empty();
        }
    }
}
