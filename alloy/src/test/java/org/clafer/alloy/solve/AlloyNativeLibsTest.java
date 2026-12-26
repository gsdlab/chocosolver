package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.function.Consumer;
import kodkod.solvers.api.NativeCode;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;
import static org.junit.Assume.*;

public class AlloyNativeLibsTest {

    private static final Consumer<String> ACCEPT_ALL = path -> { };

    @Rule
    public final TemporaryFolder tmp = new TemporaryFolder();

    @Test
    public void detectsAllSixBundlePlatforms() {
        assertPlatform("Linux", "amd64", "linux-x86_64", "libminisat.so", "libminisatprover.so");
        assertPlatform("Linux", "x86_64", "linux-x86_64", "libminisat.so", "libminisatprover.so");
        assertPlatform("Linux", "aarch64", "linux-aarch64", "libminisat.so", "libminisatprover.so");
        assertPlatform("Mac OS X", "aarch64", "macos-arm64", "libminisat.dylib", "libminisatprover.dylib");
        assertPlatform("Mac OS X", "x86_64", "macos-x86_64", "libminisat.dylib", "libminisatprover.dylib");
        assertPlatform("Windows 11", "amd64", "windows-x86_64", "minisat.dll", "minisatprover.dll");
        assertPlatform("Windows 11", "aarch64", "windows-arm64", "minisat.dll", "minisatprover.dll");
        assertEquals(Optional.empty(), AlloyNativeLibs.Platform.detect("FreeBSD", "amd64"));
        assertEquals(Optional.empty(), AlloyNativeLibs.Platform.detect("Linux", "riscv64"));
        assertEquals(Optional.empty(), AlloyNativeLibs.Platform.detect(null, "amd64"));
    }

    private static void assertPlatform(String os, String arch, String dir, String minisat, String prover) {
        var platform = AlloyNativeLibs.Platform.detect(os, arch).orElseThrow();
        assertEquals(dir, platform.directory());
        assertEquals(minisat, platform.libraryFileName("minisat"));
        assertEquals(prover, platform.libraryFileName("minisatprover"));
    }

    @Test
    public void discoversLibrariesBesideJarAndSkipsMissingOnes() throws Exception {
        Path bundle = tmp.newFolder("bundle").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path linuxLib = Files.createDirectories(bundle.resolve("lib/linux-x86_64"));
        Path minisat = Files.createFile(linuxLib.resolve("libminisat.so"));
        Path prover = Files.createFile(linuxLib.resolve("libminisatprover.so"));

        Map<String, String> props = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(jar, "Linux", "amd64", props::get, props::put, ACCEPT_ALL, null);
        assertEquals(minisat.toRealPath().toString(), props.get("alloy.native.lib.minisat"));
        assertEquals(prover.toRealPath().toString(), props.get("alloy.native.lib.minisatprover"));

        // Windows arm64 ships only minisatprover.dll; missing minisat.dll must not set a property.
        Path winArmLib = Files.createDirectories(bundle.resolve("lib/windows-arm64"));
        Path winProver = Files.createFile(winArmLib.resolve("minisatprover.dll"));
        Map<String, String> winProps = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(jar, "Windows 11", "aarch64", winProps::get, winProps::put, ACCEPT_ALL, null);
        assertNull(winProps.get("alloy.native.lib.minisat"));
        assertEquals(winProver.toRealPath().toString(), winProps.get("alloy.native.lib.minisatprover"));
    }

    @Test
    public void preservesExplicitOverridesAndDisabledMarker() throws Exception {
        Path bundle = tmp.newFolder("bundle-override").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path linuxLib = Files.createDirectories(bundle.resolve("lib/linux-x86_64"));
        Files.createFile(linuxLib.resolve("libminisat.so"));
        Files.createFile(linuxLib.resolve("libminisatprover.so"));

        List<String> loaded = new ArrayList<>();
        Map<String, String> props = new LinkedHashMap<>();
        props.put("alloy.native.lib.minisat", "/custom/libminisat.so");
        props.put("alloy.native.lib.minisatprover", "NO");
        AlloyNativeLibs.configureForLocation(jar, "Linux", "amd64", props::get, props::put, loaded::add, null);
        assertEquals("/custom/libminisat.so", props.get("alloy.native.lib.minisat"));
        assertEquals("NO", props.get("alloy.native.lib.minisatprover"));
        assertTrue("Overridden solvers must not probe bundled libraries", loaded.isEmpty());
    }

    @Test
    public void followsSymlinkedJarToBundleDirectory() throws Exception {
        Path bundle = tmp.newFolder("real-bundle").toPath();
        Path realJar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path linuxLib = Files.createDirectories(bundle.resolve("lib/linux-x86_64"));
        Path minisat = Files.createFile(linuxLib.resolve("libminisat.so"));

        Path linkDir = tmp.newFolder("bin").toPath();
        Path symlinkJar = linkDir.resolve("clafersg.jar");
        try {
            Files.createSymbolicLink(symlinkJar, realJar);
        } catch (UnsupportedOperationException | java.io.IOException e) {
            assumeNoException("Symlinks unavailable on this platform", e);
        }

        Map<String, String> props = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(symlinkJar, "Linux", "amd64", props::get, props::put, ACCEPT_ALL, null);
        assertEquals(minisat.toRealPath().toString(), props.get("alloy.native.lib.minisat"));
    }

    @Test
    public void noOpWhenLibDirectoryAbsent() throws Exception {
        Path bundle = tmp.newFolder("no-lib").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Map<String, String> props = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(jar, "Linux", "amd64", props::get, props::put, ACCEPT_ALL, null);
        assertTrue(props.isEmpty());
    }

    @Test
    public void handlesBundleDirectoriesWithSpaces() throws Exception {
        Path bundle = tmp.newFolder("clafer tools 0.6.2").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path lib = Files.createDirectories(bundle.resolve("lib/macos-arm64"));
        Path minisat = Files.createFile(lib.resolve("libminisat.dylib"));

        Map<String, String> props = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(jar, "Mac OS X", "aarch64", props::get, props::put, ACCEPT_ALL, null);
        assertEquals(minisat.toRealPath().toString(), props.get("alloy.native.lib.minisat"));
        assertNull(props.get("alloy.native.lib.minisatprover"));
    }

    @Test
    public void unloadableBundledLibraryStaysUnsetAndLogsFallback() throws Exception {
        String osName = System.getProperty("os.name");
        String osArch = System.getProperty("os.arch");
        Optional<AlloyNativeLibs.Platform> detected = AlloyNativeLibs.Platform.detect(osName, osArch);
        assumeTrue("Host platform not in bundle matrix", detected.isPresent());
        AlloyNativeLibs.Platform platform = detected.get();

        Path bundle = tmp.newFolder("broken-bundle").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path libDir = Files.createDirectories(bundle.resolve("lib").resolve(platform.directory()));
        Files.createFile(libDir.resolve(platform.libraryFileName("minisat")));
        Files.createFile(libDir.resolve(platform.libraryFileName("minisatprover")));

        Map<String, String> props = new LinkedHashMap<>();
        ByteArrayOutputStream warnings = new ByteArrayOutputStream();
        try (PrintStream err = new PrintStream(warnings, true, StandardCharsets.UTF_8)) {
            AlloyNativeLibs.configureForLocation(
                    jar, osName, osArch, props::get, props::put, System::load, err);
        }

        assertTrue("Unreadable bundled libraries must leave alloy.native.lib.* unset: " + props,
                props.isEmpty());
        String output = warnings.toString(StandardCharsets.UTF_8);
        assertTrue("Expected stderr fallback notice for minisat, got: " + output,
                output.contains("clafersg: not using bundled lib/" + platform.directory()
                        + "/" + platform.libraryFileName("minisat"))
                        && output.contains("using Alloy's built-in MiniSat"));
        assertTrue("Expected stderr fallback notice for minisatprover, got: " + output,
                output.contains("clafersg: not using bundled lib/" + platform.directory()
                        + "/" + platform.libraryFileName("minisatprover")));
    }

    @Test
    public void keepsLoadableLibraryWhenSiblingFailsToLoad() throws Exception {
        Path bundle = tmp.newFolder("partial-load").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path linuxLib = Files.createDirectories(bundle.resolve("lib/linux-x86_64"));
        Files.createFile(linuxLib.resolve("libminisat.so"));
        Path prover = Files.createFile(linuxLib.resolve("libminisatprover.so"));

        Map<String, String> props = new LinkedHashMap<>();
        ByteArrayOutputStream warnings = new ByteArrayOutputStream();
        Consumer<String> partialLoader = path -> {
            if (path.endsWith("libminisat.so")) {
                throw new UnsatisfiedLinkError("version GLIBCXX_3.4.32 not found");
            }
        };
        try (PrintStream err = new PrintStream(warnings, true, StandardCharsets.UTF_8)) {
            AlloyNativeLibs.configureForLocation(
                    jar, "Linux", "amd64", props::get, props::put, partialLoader, err);
        }

        assertNull(props.get("alloy.native.lib.minisat"));
        assertEquals(prover.toRealPath().toString(), props.get("alloy.native.lib.minisatprover"));
        String output = warnings.toString(StandardCharsets.UTF_8);
        assertTrue("Expected warning naming missing symbol, got: " + output,
                output.contains("lib/linux-x86_64/libminisat.so")
                        && output.contains("GLIBCXX_3.4.32"));
    }

    @Test
    public void kodkodNativeCodeResolvesAutoDiscoveredProperties() throws Exception {
        String osName = System.getProperty("os.name");
        String osArch = System.getProperty("os.arch");
        Optional<AlloyNativeLibs.Platform> detected = AlloyNativeLibs.Platform.detect(osName, osArch);
        assumeTrue("Host platform not in bundle matrix", detected.isPresent());
        AlloyNativeLibs.Platform platform = detected.get();

        Path bundle = tmp.newFolder("kodkod bundle").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path libDir = Files.createDirectories(bundle.resolve("lib").resolve(platform.directory()));
        Path minisat = Files.createFile(libDir.resolve(platform.libraryFileName("minisat")));
        Path prover = Files.createFile(libDir.resolve(platform.libraryFileName("minisatprover")));

        String prevMinisat = System.getProperty("alloy.native.lib.minisat");
        String prevProver = System.getProperty("alloy.native.lib.minisatprover");
        try {
            System.clearProperty("alloy.native.lib.minisat");
            System.clearProperty("alloy.native.lib.minisatprover");

            // Stub System.load since the temp files are empty placeholders; only path lookup is tested.
            AlloyNativeLibs.configureForLocation(
                    jar, osName, osArch, System::getProperty, System::setProperty, ACCEPT_ALL, null);

            assertEquals(Optional.of(minisat.toRealPath().toFile()),
                    NativeCode.platform.getLibrary("minisat").map(File::getAbsoluteFile));
            assertEquals(Optional.of(prover.toRealPath().toFile()),
                    NativeCode.platform.getLibrary("minisatprover").map(File::getAbsoluteFile));
        } finally {
            restoreProperty("alloy.native.lib.minisat", prevMinisat);
            restoreProperty("alloy.native.lib.minisatprover", prevProver);
        }
    }

    private static void restoreProperty(String key, String value) {
        if (value == null) {
            System.clearProperty(key);
        } else {
            System.setProperty(key, value);
        }
    }
}
