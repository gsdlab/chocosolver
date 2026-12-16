package org.clafer.frontend;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.List;
import static org.junit.Assert.*;
import org.junit.Test;

public class FlattenInheritanceTest {
    private ToIr.Result compile(String source) {
        ToIr.Result result = ToIr.toIr("//# OPTIONS --flatten-inheritance\n" + source);
        assertTrue(result.messages().toString(), result.messages().isEmpty());
        return result;
    }

    @Test public void copiesConstraintsAndDescendantsWithFreshUids() {
        String source = "abstract A\n  child ?\n    grandchild\n  [some child]\nB : A\nC : A\nchild__2 ?\n";
        ToIr.Result result = compile(source);
        String text = ExplicitPrinter.print(result.model(), false);
        assertFalse(text, text.contains(" : A"));
        assertTrue(text, text.contains("child__3"));
        assertTrue(text, text.contains("child__4"));
        assertTrue(text, text.contains("some this.child__3"));
        assertTrue(text, text.contains("some this.child__4"));
        assertTrue(text, ToIr.toIr(text).messages().isEmpty());
        var copies = result.names().clafers().stream().filter(c -> c.name().equals("child")).toList();
        assertEquals(3, copies.size());
        assertEquals(copies.get(0).nameSpan(), copies.get(1).nameSpan());
        assertTrue(result.scopes().orElseThrow().clafers().containsKey("child__3"));
    }

    @Test public void preservesRecursiveAndObservableTypes() {
        for (String source : List.of(
                "abstract A\n  link : A ?\nB : A\n",
                "abstract A -> int\nB : A\n[B = 1]\n",
                "abstract A\n  child ?\nB : A\n[ some A.child ]\n",
                "abstract A\nB : A\nr -> A\n",
                "abstract A -> int := 1\nB : A\n",
                "enum Color = Red | Blue\nx -> Color\n",
                "abstract Outer\n  container\n    abstract Inner\n    use : Inner\nFirst : Outer\nSecond : Outer\n")) {
            assertEquals(ExplicitPrinter.print(ToIr.toIr(source).model(), false),
                    ExplicitPrinter.print(compile(source).model(), false));
        }
    }

    @Test public void nativeCliCombinedOutputsRetainTypedCopies() {
        String source = "abstract A\n  child ?\n  [some child]\nB : A\nC : A\n";
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        int code = new ClaferCommand(new ByteArrayInputStream(source.getBytes(StandardCharsets.UTF_8)),
                new PrintStream(out, true, StandardCharsets.UTF_8), "missing-legacy-compiler")
                .run(List.of("-i", "-m", "alloy", "-m", "json", "-m", "clafer", "-so"));
        String text = out.toString(StandardCharsets.UTF_8);
        assertEquals(text, 0, code);
        assertTrue(text, text.contains("child__2"));
        assertTrue(text, text.contains("child__3"));
        assertTrue(text, text.contains("iModule"));
        assertTrue(text, text.contains("pred show"));
    }

    @Test public void preservesInheritedKeywordCardsAndMultiLevelOrder() {
        String source = "abstract xor A\n  x\nabstract B : A\n  y ?\nC : B\n";
        String text = ExplicitPrinter.print(compile(source).model(), false);
        assertTrue(text, text.contains("1..1 C"));
        assertTrue(text, text.contains("x__2 0..1"));
        assertTrue(text, text.indexOf("y__2") < text.indexOf("x__2"));
        assertFalse(text, text.contains("C : B"));
    }
    @Test public void matchesLegacyExpansionForOrdinaryHierarchies() throws Exception {
        Process probe;
        try { probe = new ProcessBuilder("clafer", "--numeric-version").start(); }
        catch (java.io.IOException e) { org.junit.Assume.assumeNoException("Haskell compiler on PATH", e); return; }
        assertTrue(probe.waitFor(30, java.util.concurrent.TimeUnit.SECONDS));
        assertEquals(0, probe.exitValue());
        for (String source : List.of("abstract A\n  child ?\nB : A\nC : A\n",
                "abstract A\n  child ?\n    nested\nB : A\nC : A\nchild__2 ?\n")) {
            Process p = new ProcessBuilder("clafer", "-i", "-m", "clafer", "-so").redirectErrorStream(true).start();
            try {
                p.getOutputStream().write(source.getBytes(StandardCharsets.UTF_8));
                p.getOutputStream().close();
                assertTrue(p.waitFor(30, java.util.concurrent.TimeUnit.SECONDS));
                String expected = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
                assertEquals(expected, 0, p.exitValue());
                assertEquals(expected.stripTrailing(), ExplicitPrinter.print(compile(source).model(), false).stripTrailing());
            } finally { p.destroyForcibly(); }
        }
    }

}
