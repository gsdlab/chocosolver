package org.clafer.alloy.solve;

import java.io.OutputStream;
import java.io.PrintStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class AlloyScopeChangesTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private final Repl.Io quiet = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private AlloyBackend backend(String source, Path model) throws Exception {
        var ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        return new AlloyBackend(() -> ir, model.toString(), new AlloyBackend.Options(4, true, false));
    }

    private void command(AlloyBackend backend, String... words) throws Exception {
        backend.command(quiet, String.join(" ", words), List.of(words), new Repl.Context());
    }

    private void assertThreeChildInstances(AlloyBackend backend) throws Exception {
        int count = 0;
        for (var shown = backend.next(quiet); shown != null; shown = backend.next(quiet)) {
            assertTrue("The combined child scope 16 requires six bits", shown.xml().contains("bitwidth=\"6\""));
            assertEquals(3, shown.solution().models().getFirst().topLevel().getFirst().children().size());
            assertTrue(++count <= 4);
        }
        assertEquals(4, count);
    }

    @Test(timeout = 60000) public void individualScopeCommandsWidenForTheCombinedGroup() throws Exception {
        for (String change : List.of("setScope", "incScope")) {
            AlloyBackend backend = backend("3..3 cover\n  a *\n  b *\n",
                    temporary.getRoot().toPath().resolve(change + ".cfr"));
            try {
                backend.prepare();
                command(backend, "setScope", "cover::a", "4");
                command(backend, "setScope", "cover::b", "4");
                command(backend, "b", "5");
                command(backend, change, "cover::a", change.equals("incScope") ? "4" : "8");
                command(backend, change, "cover::b", change.equals("incScope") ? "4" : "8");
                assertThreeChildInstances(backend);
            } finally { backend.quit(); }
        }
    }

    @Test(timeout = 60000) public void loadedScopesWidenGroupsAndRestartEnumeration() throws Exception {
        Path model = temporary.getRoot().toPath().resolve("groups.cfr");
        Path scopes = Path.of(model + "-scope");
        AlloyBackend backend = backend("3..3 cover\n  a *\n  b *\n", model);
        try {
            backend.prepare();
            command(backend, "setScope", "cover::a", "1");
            command(backend, "setScope", "cover::b", "1");
            assertNull(backend.next(quiet));
            Files.writeString(scopes, """
                    [{"lpqName":"cover::a","scope":8}, {"lpqName":"cover::b","scope":8}]
                    """);
            command(backend, "loadScopes");
            assertThreeChildInstances(backend);
            command(backend, "loadScopes");
            assertThreeChildInstances(backend);
            Files.writeString(scopes, """
                    [{"lpqName":"cover::a","scope":1}, {"lpqName":"cover::b","scope":1}]
                    """);
            command(backend, "loadScopes");
            assertNull(backend.next(quiet));
        } finally { backend.quit(); }
    }

    @Test(timeout = 60000) public void loadedScopesRecompileCapturedSets() throws Exception {
        Path model = temporary.getRoot().toPath().resolve("captures.cfr");
        AlloyBackend backend = backend("A *\n[ let chosen = A in #chosen = 2 ]\n", model);
        try {
            backend.prepare();
            command(backend, "setScope", "A", "1");
            assertNull(backend.next(quiet));
            Files.writeString(Path.of(model + "-scope"), "[{\"lpqName\":\"A\",\"scope\":2}]");
            command(backend, "loadScopes");
            assertNotNull(backend.next(quiet));
            assertNull(backend.next(quiet));
        } finally { backend.quit(); }
    }
}
