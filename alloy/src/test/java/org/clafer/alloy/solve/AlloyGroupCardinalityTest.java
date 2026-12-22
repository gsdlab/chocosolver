package org.clafer.alloy.solve;

import java.io.ByteArrayOutputStream;
import java.io.OutputStream;
import java.io.PrintStream;
import java.util.List;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloyGroupCardinalityTest {
    private final Repl.Io quiet = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private AlloyBackend backend(String source) throws Exception {
        var ir = ToIr.toIr(source);
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        return new AlloyBackend(() -> ir, "groups.cfr", new AlloyBackend.Options(4, true, false));
    }

    private String options(String prefix, int count) {
        var text = new StringBuilder(prefix);
        for (int i = 0; i < count; i++) text.append("  t").append(i).append(" ?\n");
        return text.toString();
    }

    private String force(String parent, int count) {
        var text = new StringBuilder();
        for (int i = 0; i < count; i++) text.append("[ ").append(parent).append(".t").append(i).append(" ]\n");
        return text.toString();
    }

    @Test(timeout = 60000) public void tenSelectedFeaturesCannotWrapToFortyTwo() throws Exception {
        AlloyBackend b = backend(options("//# OPTIONS --minint=0 --maxint=10\n10..10 cover\n", 42)
                + force("cover", 10));
        try {
            b.prepare();
            assertNotNull(b.next(quiet));
            assertNull("The only legal instance has exactly the ten forced children", b.next(quiet));
        } finally { b.quit(); }
    }

    @Test(timeout = 60000) public void zeroUpperBoundCannotWrapAtSixteenChildren() throws Exception {
        AlloyBackend b = backend(options("0..0 cover\n", 16) + force("cover", 16));
        try {
            b.prepare();
            assertNull(b.next(quiet));
        } finally { b.quit(); }
    }

    @Test(timeout = 60000) public void inheritedRangeCountsAllInheritedAndOwnChildren() throws Exception {
        String source = options("abstract 2..3 Base\n", 17)
                + "cover : Base\n  own ?\n" + force("cover", 2);
        AlloyBackend b = backend(source);
        try {
            b.prepare();
            int count = 0;
            for (var shown = b.next(quiet); shown != null; shown = b.next(quiet)) {
                int children = shown.solution().models().getFirst().topLevel().getFirst().children().size();
                assertTrue("The group contains " + children + " children", children >= 2 && children <= 3);
                assertTrue(++count <= 17);
            }
            assertEquals(17, count); // the forced pair, or one of sixteen other children
        } finally { b.quit(); }
    }

    @Test(timeout = 60000) public void ordinaryIntegerArithmeticKeepsItsDocumentedBitwidthSemantics() throws Exception {
        AlloyBackend b = backend("[ 5 + 5 = -6 ]\n");
        try {
            b.prepare();
            assertNotNull(b.next(quiet));
            assertNull(b.next(quiet));
        } finally { b.quit(); }
    }

    @Test(timeout = 60000) public void groupBoundsFollowScopeAndBitwidthChanges() throws Exception {
        AlloyBackend b = backend("3..3 cover\n  a *\n  b *\n  c *\n  d *\n");
        try {
            b.prepare();
            for (String child : List.of("a", "b", "c", "d")) {
                String name = "cover::" + child;
                b.command(quiet, "s " + name + " 20", List.of("s", name, "20"), new Repl.Context());
            }
            for (int pass = 0; pass < 3; pass++) {
                if (pass > 0) {
                    var output = new ByteArrayOutputStream();
                    var io = new Repl.Io(null, new PrintStream(output), new PrintStream(output));
                    var words = pass == 1 ? List.of("b", "4") : List.of("m", "7");
                    b.command(io, String.join(" ", words), words, new Repl.Context());
                    assertTrue(output.toString(), output.toString().contains("(bitwidth = 8)"));
                }
                int count = 0;
                for (var shown = b.next(quiet); shown != null; shown = b.next(quiet)) {
                    assertEquals(3, shown.solution().models().getFirst().topLevel().getFirst().children().size());
                    assertTrue(++count <= 20);
                }
                assertEquals(20, count); // distributions of three children among four declarations
            }
        } finally { b.quit(); }
    }

    @Test(timeout = 60000) public void explicitBitwidthStillControlsOrdinaryArithmeticWithoutNumericGroups() throws Exception {
        AlloyBackend b = backend("A *\n[ 5 + 5 = -6 ]\n");
        try {
            b.setInitialGlobalScope(20);
            b.prepare();
            assertNull(b.next(quiet));
            b.command(quiet, "b 4", List.of("b", "4"), new Repl.Context());
            assertNotNull(b.next(quiet));
        } finally { b.quit(); }
    }

    @Test(timeout = 60000) public void temporalGroupsCannotWrapTheirUpperBound() throws Exception {
        String source = options("//# OPTIONS --trace-length=2\n0..0 cover\n", 16)
                + force("cover", 16) + "[ initially cover.t0 ]\n";
        AlloyBackend b = backend(source);
        try {
            b.setInitialMaxTraceLength(1);
            b.prepare();
            assertTrue(b.isDynamic());
            assertNull(b.next(quiet));
        } finally { b.quit(); }
    }
}
