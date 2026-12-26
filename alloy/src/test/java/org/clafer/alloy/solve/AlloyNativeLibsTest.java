package org.clafer.alloy.solve;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Optional;
import kodkod.solvers.api.NativeCode;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;
import static org.junit.Assume.*;

public class AlloyNativeLibsTest {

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
        AlloyNativeLibs.configureForLocation(jar, "Linux", "amd64", props::get, props::put);
        assertEquals(minisat.toAbsolutePath().normalize().toString(), props.get("alloy.native.lib.minisat"));
        assertEquals(prover.toAbsolutePath().normalize().toString(), props.get("alloy.native.lib.minisatprover"));

        // Windows arm64 ships only minisatprover.dll; missing minisat.dll must not set a property.
        Path winArmLib = Files.createDirectories(bundle.resolve("lib/windows-arm64"));
        Path winProver = Files.createFile(winArmLib.resolve("minisatprover.dll"));
        Map<String, String> winProps = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(jar, "Windows 11", "aarch64", winProps::get, winProps::put);
        assertNull(winProps.get("alloy.native.lib.minisat"));
        assertEquals(winProver.toAbsolutePath().normalize().toString(), winProps.get("alloy.native.lib.minisatprover"));
    }

    @Test
    public void preservesExplicitOverridesAndDisabledMarker() throws Exception {
        Path bundle = tmp.newFolder("bundle-override").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path linuxLib = Files.createDirectories(bundle.resolve("lib/linux-x86_64"));
        Files.createFile(linuxLib.resolve("libminisat.so"));
        Files.createFile(linuxLib.resolve("libminisatprover.so"));

        Map<String, String> props = new LinkedHashMap<>();
        props.put("alloy.native.lib.minisat", "/custom/libminisat.so");
        props.put("alloy.native.lib.minisatprover", "NO");
        AlloyNativeLibs.configureForLocation(jar, "Linux", "amd64", props::get, props::put);
        assertEquals("/custom/libminisat.so", props.get("alloy.native.lib.minisat"));
        assertEquals("NO", props.get("alloy.native.lib.minisatprover"));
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
        AlloyNativeLibs.configureForLocation(symlinkJar, "Linux", "amd64", props::get, props::put);
        assertEquals(minisat.toRealPath().toString(), props.get("alloy.native.lib.minisat"));
    }

    @Test
    public void noOpWhenLibDirectoryAbsent() throws Exception {
        Path bundle = tmp.newFolder("no-lib").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Map<String, String> props = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(jar, "Linux", "amd64", props::get, props::put);
        assertTrue(props.isEmpty());
    }

    @Test
    public void handlesBundleDirectoriesWithSpaces() throws Exception {
        Path bundle = tmp.newFolder("clafer tools 0.6.2").toPath();
        Path jar = Files.createFile(bundle.resolve("clafersg.jar"));
        Path lib = Files.createDirectories(bundle.resolve("lib/macos-arm64"));
        Path minisat = Files.createFile(lib.resolve("libminisat.dylib"));

        Map<String, String> props = new LinkedHashMap<>();
        AlloyNativeLibs.configureForLocation(jar, "Mac OS X", "aarch64", props::get, props::put);
        assertEquals(minisat.toRealPath().toString(), props.get("alloy.native.lib.minisat"));
        assertNull(props.get("alloy.native.lib.minisatprover"));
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

            AlloyNativeLibs.configureForLocation(
                    jar, osName, osArch, System::getProperty, System::setProperty);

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
