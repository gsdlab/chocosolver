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
                "abstract Outer\n  container\n    abstract Inner\n    use : Inner\nFirst : Outer\nSecond : Outer\n",
                "abstract A\n  Target\n  r -> Target\nB : A\n",
                "abstract A\n  box\n    Target\n  r -> box.Target\nB : A\n",
                "abstract Item\nabstract A\n  P : Item\n  Q : Item\n  r -> P ++ Q\nB : A\n",
                "abstract A\n  x -> int\n  << minimize x >>\nB : A\nC : A\n",
                "abstract A\n  x ?\n  assert [ some x ]\nB : A\nC : A\n")) {
            assertEquals(ExplicitPrinter.print(ToIr.toIr(source).model(), false),
                    ExplicitPrinter.print(compile(source).model(), false));
        }
    }

    @Test public void preservesPrimitiveSupersOnConcreteDeclarations() {
        String top = "x : integer\n[ x = 1 ]\n";
        assertEquals(ExplicitPrinter.print(ToIr.toIr(top).model(), false),
                ExplicitPrinter.print(compile(top).model(), false));
        String inherited = "abstract A\n  x : integer\n  s : string\n  [ x = 1 ]\nB : A\n";
        String text = ExplicitPrinter.print(compile(inherited).model(), false);
        assertFalse(text, text.contains(" : A"));
        assertTrue(text, text.contains("x__2 -> int 1..1"));
        assertTrue(text, text.contains("s__2 -> string 1..1"));
        assertTrue(text, text.contains("this.x__2.dref = 1"));
    }

    @Test public void retainsInheritanceWhenExternalNameWouldBeCaptured() {
        for (String source : List.of(
                "abstract Lib\n  v -> int\nK : Lib\nabstract A\n  [ v = 1 ]\nOuter\n  v -> string\n  B : A\n",
                "abstract Lib\n  v -> int\nK : Lib\nabstract A\n  [ v = 1 ]\nB : A\n  v -> string\n",
                "abstract Lib\n  v -> int\nK : Lib\nTarget\n  v -> string\nabstract A\n  [ v = 1 ]\nB : A -> Target\n",
                "abstract Lib\n  v ?\nK : Lib\nabstract A\n  [ some v ]\nB : A\n  v ?\n",
                "abstract Lib\n  v -> int\nK : Lib\nabstract A\n  sub\n    [ some v ]\nB : A\n  v -> string\n",
                "abstract A\n  sub\n    [ #B = 2 ]\nB : A 2\n")) {
            assertEquals(source, ExplicitPrinter.print(ToIr.toIr(source).model(), false),
                    ExplicitPrinter.print(compile(source).model(), false));
        }
    }

    @Test public void retainsClaferUseSourceSpanWhenSuperIsRetained() {
        String source = "abstract A -> int\nBox\n  `A\n";
        ToIr.Result flat = compile(source);
        // Line 1 is //# OPTIONS --flatten-inheritance, line 2 is abstract A, line 4 is `A.
        assertTrue(flat.names().uses().toString(),
                flat.names().uses().keySet().stream().anyMatch(s -> s.line() == 4));
        assertFalse(flat.names().uses().toString(),
                flat.names().uses().keySet().stream().anyMatch(s -> s.line() == 2));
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

    @Test public void flattensTwoLevelHierarchyWithInheritedMemberConstraints() {
        String source = """
                abstract Req
                  impl
                  proof ?
                abstract ProofReq : Req
                  [ some proof ]
                abstract Spec
                  r1 : ProofReq
                  r2 : ProofReq
                  [ some r1 => some r2 ]
                m : Spec
                  assert [ some r1 => some r2 ]
                """;
        String text = ExplicitPrinter.print(compile(source).model(), false);
        assertFalse(text, text.contains("m : Spec"));
        assertTrue(text, text.contains("0..* m 1..1 {"));
        assertTrue(text, text.contains("0..* r1__2 1..1 {"));
        assertTrue(text, text.contains("0..* r2__2 1..1 {"));
        assertTrue(text, text.contains("[some this.proof__2]"));
        assertTrue(text, text.contains("assert [all this_ : m | (some this_.r1__2) => (some this_.r2__2)]"));
        assertTrue(text, ToIr.toIr(text).messages().isEmpty());
    }

    @Test public void flattensConcreteChildrenInsideRetainedAbstract() {
        String source = """
                abstract Req
                  impl
                  proof ?
                abstract ProofReq : Req
                  [ some proof ]
                abstract Spec
                  r1 : ProofReq
                  r2 : ProofReq
                  assert [ some r1.proof ]
                m : Spec
                """;
        String text = ExplicitPrinter.print(compile(source).model(), false);
        assertTrue(text, text.contains("m : Spec"));
        assertFalse(text, text.contains("r1 : ProofReq"));
        assertFalse(text, text.contains("r2 : ProofReq"));
        assertTrue(text, text.contains("0..* r1 1..1 {"));
        assertTrue(text, text.contains("0..* r2 1..1 {"));
        assertTrue(text, text.contains("assert [all this_ : Spec | some this_.r1.proof__2]"));
        assertTrue(text, ToIr.toIr(text).messages().isEmpty());
    }

    @Test public void retainsAbstractForLocalAndReferenceJoinsButFlattensConcreteNav() {
        for (String retainCase : List.of(
                "abstract A\n  child ?\nB : A\n  [ all v : B | some v.child ]\n",
                "abstract A\n  child ?\nB : A\nC : A\nr -> B ++ C\n[ some r.child ]\n")) {
            assertEquals(retainCase,
                    ExplicitPrinter.print(ToIr.toIr(retainCase).model(), false),
                    ExplicitPrinter.print(compile(retainCase).model(), false));
        }
        String concreteNav = "abstract A\n  child ?\nB : A\n[ some B.child ]\n";
        String text = ExplicitPrinter.print(compile(concreteNav).model(), false);
        assertFalse(text, text.contains("B : A"));
        assertTrue(text, text.contains("0..* B 1..1 {"));
        assertTrue(text, ToIr.toIr(text).messages().isEmpty());
    }
    @Test public void retainsNestedUnqualifiedSiblingReferences() {
        String source = """
                abstract Svc
                abstract Server
                  m : Svc ?
                    [this in services]
                  services -> Svc *
                Task
                  a : Server
                  b : Server
                """;
        for (String suffix : List.of("", "  [#a.services = 1]\n")) {
            assertEquals(ExplicitPrinter.print(ToIr.toIr(source + suffix).model(), false),
                    ExplicitPrinter.print(compile(source + suffix).model(), false));
        }
    }

    @Test public void matchesLegacyExpansionForOrdinaryHierarchies() throws Exception {
        Process probe;
        try { probe = new ProcessBuilder("clafer", "--numeric-version").start(); }
        catch (java.io.IOException e) { org.junit.Assume.assumeNoException("Haskell compiler on PATH", e); return; }
        assertTrue(probe.waitFor(30, java.util.concurrent.TimeUnit.SECONDS));
        assertEquals(0, probe.exitValue());
        for (String source : List.of("abstract A\n  child ?\nB : A\nC : A\n",
                "abstract A\n  child ?\n    nested\nB : A\nC : A\nchild__2 ?\n",
                "abstract A\n  x : integer\nB : A\n")) {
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
