package org.clafer.frontend;

import java.util.List;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.z3.Z3Options;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

public class LetBackendConformanceTest {
    private static ToIr.Result read(String source) {
        if (!source.startsWith("//# OPTIONS --explicit")) return ToIr.toIr(source);
        var parsed = ExplicitParser.parse(source);
        assertEquals(source, List.of(), parsed.diagnostics());
        // Infer bounds from the canonical source, but solve the explicit parser's IR.
        var bounds = ToIr.toIr(ExplicitPrinter.print(parsed.model(), false));
        assertEquals(source, List.of(), bounds.messages());
        return new ToIr.Result(parsed.model(), List.of(), List.of(), bounds.scopes(),
                ModelFiles.of("model.cfr", source), Names.None);
    }

    private static void staticSat(String source, boolean expected) throws Exception {
        var input = read(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        assertEquals(source, expected, ClaferCompiler.compile(ast.model(), scope).find());
        try (var z3 = new Z3Backend(input)) { assertEquals(source, expected, z3.nextInstance() != null); }
        // Pardinus 6.2.0 can crash on a trivially UNSAT one-state bound even without
        // let (A followed by [no A]). Static models admit a two-state stutter.
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
        assertEquals(source + "\n" + translation.code(), expected,
                Z3TemporalConformanceTest.alloy(translation.code(), 4, 2).next().isPresent());
    }

    private static void temporalSat(String source, int length, boolean expected) throws Exception {
        var input = read(source);
        assertEquals(source, List.of(), input.messages());
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), length);
        assertEquals(source + "\n" + translation.code(), expected,
                Z3TemporalConformanceTest.alloy(translation.code(), 4, length).next().isPresent());
        try (var z3 = new Z3Backend(input, new Z3Options(Map.of(), null, null, 10000, 0, 10000,
                true, false, 256, length))) {
            var trace = z3.nextTrace();
            assertEquals(source, expected, trace != null);
            if (trace != null) assertTrue(source + "\n" + translation.code(), Z3TemporalConformanceTest.alloy(
                    translation.code() + Z3TemporalConformanceTest.pin(input.model(), translation, trace),
                    4, length).next().isPresent());
        }
    }

    @Test public void explicitLetSpellingsKeepStaticDefinednessAndTemporalCapture() throws Exception {
        String header = "//# OPTIONS --explicit\n";
        for (String expression : List.of("let x = 1 in let x = (x + 1) in x = 2",
                "let(x, 1, let(x, x + 1, x = 2))")) {
            staticSat(header + "[" + expression + "]\n", true);
        }
        for (String expression : List.of("let unused = (1 / 0) in 1 = 1", "let(unused, 1 / 0, 1 = 1)")) {
            staticSat(header + "[" + expression + "]\n", false);
        }
        String transition = header + "0..* v -> int 1..1 {}\n"
                + "[initially ((v.dref = 1) && (X (v.dref = 2)))]\n";
        for (String expression : List.of("let old = v.dref in X (old = 1)",
                "let(old, v.dref, X (old = 1))")) {
            temporalSat(transition + "[initially (" + expression + ")]\n", 2, true);
        }
        temporalSat(transition + "[initially (let old = v.dref in X (old = 2))]\n", 2, false);
    }

    @Test public void temporalValuesAndIdentitiesAreCapturedAtTheBindingState() throws Exception {
        temporalSat("v -> integer\n[ initially (v = 1 && X (v = 2)) ]\n"
                + "[ initially (let old = v.dref in X (old = 1)) ]\n"
                + "[ initially (let head = v in X (head.dref = 2)) ]\n", 2, true);
        temporalSat("A ?\n[ initially (no A && X some A) ]\n[ initially (let old = A in X no old) ]\n", 2, true);
        temporalSat("A 2\n[ initially (let old = A in X (#old = 2)) ]\n", 2, true);
        temporalSat("A ?\n[ initially (some A && X (no A && X some A)) ]\n"
                + "[ initially (let old = A in X (some old && no (old ** A) && X (old = A))) ]\n", 3, true);
        temporalSat("v -> integer\n[ initially (v = 1 && X (v = 2)) ]\n"
                + "[ initially X (let old = v.dref in previous (old = 2)) ]\n", 2, true);
        temporalSat("A ?\n[ initially (some A && X no A) ]\n"
                + "[ initially (let yes = (some A) in X yes) ]\n", 2, true);
        temporalSat("A ?\n[ initially (some A && X no A) ]\n"
                + "[ initially !(let old = A in X no old) ]\n", 2, true);
    }

    @Test public void temporalDefinednessRespectsAttachmentAndCancellation() throws Exception {
        temporalSat("P ?\n  C ?\n    [ let bad = 1 / 0 in X (1 = 1) ]\n"
                + "[ initially (some P.C && X no P) ]\n", 2, false);
        temporalSat("P ?\n  C ?\n    [ X (let bad = 1 / 0 in 1 = 1) ]\n"
                + "[ initially (some P.C && X no P) ]\n[ X G no P ]\n", 2, true);
        temporalSat("P ?\n  C ?\n    [ !(let old = this in F (no old)) ]\n"
                + "[ initially (some P.C && X no P) ]\n", 2, true);
    }

    @Test public void staticCaptureSupportsSetsEmptyValuesAndLexicalShadowing() throws Exception {
        for (String source : List.of("A *\n[ let old = A in #old = 2 ]\n",
                "[ let old = noclafer in no old ]\n",
                "[ let x = 3 in let x = x + 1 in x = 4 ]\n",
                "a -> integer = 1\nb -> integer = 2\n[ let old = a.dref in all a : b | old = 1 && a.dref = 2 ]\n",
                "A\n[ let yes = (some A) in yes && !(!yes) ]\n",
                "x -> integer = let old = 2 in old + 1\n[ x = 3 ]\n")) staticSat(source, true);
    }

    @Test public void undefinedRhsCannotBeErasedByBooleanOperators() throws Exception {
        for (String body : List.of("let bad = 1 / 0 in 1 = 1",
                "!(let bad = 1 / 0 in 1 = 0)",
                "(let bad = 1 / 0 in 1 = 1) || 1 = 1",
                "1 = 0 => (let bad = 1 / 0 in 1 = 1)",
                "if 1 = 1 then 1 = 1 else (let bad = 1 / 0 in 1 = 1)"))
            staticSat("[ " + body + " ]\n", false);
    }

    @Test public void quantificationAndDeclarationGuardsControlDefinedness() throws Exception {
        staticSat("A ?\n[ no A ]\n[ all a : A | let bad = 1 / 0 in 1 = 1 ]\n", true);
        staticSat("A\n[ all a : A | let bad = 1 / 0 in 1 = 1 ]\n", false);
        staticSat("x -> integer ? = let bad = 1 / 0 in 2\n[ no x ]\n", true);
        staticSat("x -> integer = let bad = 1 / 0 in 2\n", false);
    }
    @Test public void primitiveSetsAndNestedBindingsKeepTheirValues() throws Exception {
        staticSat("v -> integer = 2\nx -> integer = let old = v.dref in old + 1\n[ x = 3 ]\n", true);
        staticSat("v ->> integer 2\n[ v = 1 ]\n[ let old = v.dref in #old = 1 ]\n", true);
        staticSat("v -> integer ?\n[ no v ]\n[ let old = v.dref in no old ]\n", true);
        temporalSat("v -> integer\n[ initially (v = 1 && X v = 2) ]\n"
                + "[ initially (let old = v.dref in X (let old = old + 1 in old = 2)) ]\n", 2, true);
        temporalSat("v -> integer\n[ initially (v = 1 && X v = 2) ]\n"
                + "[ initially (let old = v.dref in X old = 2) ]\n", 2, false);
        temporalSat("abstract A\nB : A\nC : A\n"
                + "[ initially (let old = A in X #old = 2) ]\n", 2, true);
        temporalSat("A ?\n[ initially (some A && X no A) ]\n"
                + "[ initially !(let yes = (F some A) in X !yes) ]\n", 2, true);
        temporalSat("A 2\n[ initially (all a : A | let old = a in X some old) ]\n", 2, true);
        // Alloy exposes a bounded Int universe; Z3 intentionally does not expose an unbounded set.
        var universe = ToIr.toIr("v -> integer\n[ initially (v = 1 && X v = 2) ]\n"
                + "[ initially (let old = integer -- v.dref in X (1 not in old && 2 in old)) ]\n");
        assertEquals(List.of(), universe.messages());
        var translation = AlloyGenerator.translate(universe.model(), universe.scopes().orElseThrow().clafers(), 2);
        assertTrue(Z3TemporalConformanceTest.alloy(translation.code(), 4, 2).next().isPresent());
    }

    @Test public void alloyRebuildsCaptureAfterInteractiveScopeChanges() throws Exception {
        var input = ToIr.toIr("A *\n[ initially (let old = A in X #old = 2) ]\n");
        assertEquals(List.of(), input.messages());
        var backend = new org.clafer.alloy.solve.AlloyBackend(() -> input, "model.cfr",
                org.clafer.alloy.solve.AlloyBackend.Options.Default);
        var sink = new java.io.PrintStream(java.io.OutputStream.nullOutputStream());
        var io = new org.clafer.ig.Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")), sink, sink);
        var context = new org.clafer.ig.Repl.Context();
        backend.prepare();
        assertNull(backend.next(io));
        backend.command(io, "s A 2", List.of("s", "A", "2"), context);
        assertNotNull(backend.next(io));
        backend.command(io, "s A 1", List.of("s", "A", "1"), context);
        assertNull(backend.next(io));
    }

    @Test public void alloyRebuildsCaptureForAnInitialScopeFile() throws Exception {
        var directory = java.nio.file.Files.createTempDirectory("let-capture-scope");
        try {
            var path = directory.resolve("model.cfr");
            java.nio.file.Files.writeString(path, "A *\n[ initially (let old = A in X #old = 2) ]\n");
            java.nio.file.Files.writeString(directory.resolve("model.cfr-scope"),
                    "[{\"lpqName\":\"A\",\"scope\":2},{\"defaultScope\":1}]");
            var backend = new org.clafer.alloy.solve.AlloyBackend(() -> ToIr.read(path.toString()),
                    path.toString(), org.clafer.alloy.solve.AlloyBackend.Options.Default);
            var sink = new java.io.PrintStream(java.io.OutputStream.nullOutputStream());
            var io = new org.clafer.ig.Repl.Io(new java.io.BufferedReader(new java.io.StringReader("")), sink, sink);
            backend.allScopes(io, 1);
            backend.prepare();
            assertNotNull(backend.next(io));
        } finally {
            java.nio.file.Files.deleteIfExists(directory.resolve("model.cfr-scope"));
            java.nio.file.Files.deleteIfExists(directory.resolve("model.cfr"));
            java.nio.file.Files.delete(directory);
        }
    }

}
