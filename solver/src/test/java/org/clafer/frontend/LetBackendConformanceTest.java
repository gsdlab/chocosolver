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
        // Static Alloy uses immutable relations and no trace bound. The shared
        // session helper applies a trace length only to temporal translations.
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

    /** The aggregate of a bound name is that of the expression: equal values count each time. */
    @Test public void aggregatesOfBoundValuesKeepRepetitions() throws Exception {
        String ones = "v ->> integer 2\n[ v = 1 ]\n";
        for (String constraint : List.of("sum v.dref = %d", "let old = v.dref in sum old = %d",
                "(let old = v.dref in sum old) = %d", "sum (let old = v.dref in old) = %d",
                "let old = v.dref in let again = old in sum again = %d",
                "let old = v.dref in sum (if some v then old else 0) = %d")) {
            staticSat(ones + "[ " + constraint.formatted(2) + " ]\n", true);
            staticSat(ones + "[ " + constraint.formatted(1) + " ]\n", false);
            temporalSat(ones + "[ initially (" + constraint.formatted(2) + ") ]\n", 2, true);
            temporalSat(ones + "[ initially (" + constraint.formatted(1) + ") ]\n", 2, false);
        }
        staticSat(ones + "[ let old = v.dref in sum (old ++ v.dref ++ 1) = 5 ]\n", true);
        staticSat(ones + "[ let old = v.dref in old = 1 && #old = 1 && sum old = 2 ]\n", true);
        staticSat(ones + "[ let old = v.dref in let old = 1 in sum old = 1 ]\n", true);
        staticSat(ones + "[ let old = v.dref in all old : v.dref | sum old = 1 ]\n", true);
        staticSat("A\n[ let s = (1 ++ 1 ++ 2) in sum s = 4 ]\n", true);
        // the names that the lowering adds do not capture the model's
        staticSat(ones + "old_sum -> integer = 5\n[ let old = v.dref in sum old = 2 && old_sum = 5 ]\n", true);
    }

    @Test public void aggregatesOfBoundValuesAreThoseOfTheirState() throws Exception {
        String steps = "v ->> integer 2\n[ initially (v = 1 && X (v = 3)) ]\n";
        temporalSat(steps + "[ initially (let old = v.dref in X (sum old = 2 && sum v.dref = 6 && old = 1)) ]\n", 2, true);
        temporalSat(steps + "[ initially (let old = v.dref in X (sum old = 1)) ]\n", 2, false);
        temporalSat(steps + "[ initially (let old = v.dref in X (sum old = 6)) ]\n", 2, false);
        // a bound clafer: its reference is read in the later state
        temporalSat(steps + "[ initially (let old = v in X (sum old.dref = 6)) ]\n", 2, true);
    }

    @Test public void productsOfBoundValuesKeepRepetitions() throws Exception {
        String source = "v ->> integer 2\n[ v = 3 ]\n[ let old = v.dref in product old = %d ]\n";
        for (int product : List.of(9, 3)) {
            var input = read(source.formatted(product));
            var ast = ToAst.toAst(input.model());
            assertEquals(List.of(), ast.diagnostics());
            var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "model.cfr-scope")
                    .applyTo(Scope.defaultScope(1).toScope(), ast.model());
            assertEquals(product == 9, ClaferCompiler.compile(ast.model(), scope).find());
            try (var z3 = new Z3Backend(input)) { assertEquals(product == 9, z3.nextInstance() != null); }
        }
    }

    private static void z3Sat(String source, boolean expected) throws Exception {
        var input = read(source);
        assertEquals(source, List.of(), input.messages());
        try (var z3 = new Z3Backend(input)) {
            assertEquals(source, expected, z3.nextSolution() != null);
        }
    }

    /** The aggregate as written, and of the expression bound by let, in the same and in a later state. */
    private static void z3Aggregate(String model, String aggregate, String expression, String value, boolean expected) throws Exception {
        z3Sat(model + "[ " + aggregate + " (" + expression + ") = " + value + " ]\n", expected);
        z3Sat(model + "[ let old = (" + expression + ") in " + aggregate + " old = " + value + " ]\n", expected);
        z3Sat(model + "[ initially (let old = (" + expression + ") in X (" + aggregate + " old = " + value + ")) ]\n", expected);
        z3Sat(model + "[ let old = (" + expression + ") in let again = old in " + aggregate + " again = " + value + " ]\n", expected);
    }

    @Test public void aggregatesOfBoundDoublesKeepRepetitions() throws Exception {
        String model = "v ->> double 2\n[ v.dref = 1.5e0 ]\nw -> double = 2.0e0\n";
        z3Aggregate(model, "sum", "v.dref", "3.0e0", true);
        z3Aggregate(model, "sum", "v.dref", "1.5e0", false);
        z3Aggregate(model, "product", "v.dref", "2.25e0", true);
        z3Aggregate(model, "sum", "v.dref ++ w.dref", "5.0e0", true);
        z3Aggregate(model, "sum", "v.dref ++ w.dref ++ v.dref", "8.0e0", true);
        z3Sat(model + "[ let old = v.dref in sum (old ++ w.dref) = 5.0e0 ]\n", true);
        z3Sat(model + "[ let old = v.dref in sum (old ++ w.dref) = 3.5e0 ]\n", false);
        z3Sat(model + "[ initially (let old = v.dref in X (sum (old ++ w.dref) = 5.0e0)) ]\n", true);
        z3Sat(model + "[ let old = v.dref in sum (if some w then old else w.dref) = 3.0e0 ]\n", true);
        // a variable of a quantifier hides the bound name
        z3Sat(model + "[ let old = v.dref in all old : v.dref | sum old = 1.5e0 ]\n", true);
        z3Sat(model + "[ let old = v.dref in let old = w.dref in sum old = 2.0e0 ]\n", true);
    }

    /** All the doubles are sorted before the first is rounded, also those of a bound union. */
    @Test public void aggregatesOfBoundDoublesAreRoundedAsOne() throws Exception {
        String model = "a -> double = -1.0e16\nb -> double = 1.0e16\nc -> double = 1.0e0\n";
        z3Aggregate(model, "sum", "a.dref ++ b.dref ++ c.dref", "0.0e0", true);
        z3Aggregate(model, "sum", "a.dref ++ b.dref ++ c.dref", "1.0e0", false);
        z3Sat(model + "[ let old = (a.dref ++ b.dref) in sum (old ++ c.dref) = 0.0e0 ]\n", true);
        z3Sat(model + "[ let old = (a.dref ++ b.dref) in sum (old ++ c.dref) = 1.0e0 ]\n", false);
        z3Sat(model + "[ initially (let old = (a.dref ++ b.dref) in X (sum (old ++ c.dref) = 0.0e0)) ]\n", true);
    }

    /** An intersection and a difference are sets: equal values count once, and several are added. */
    @Test public void aggregatesOfBoundSetOperationsAddDistinctValues() throws Exception {
        String doubles = "a -> double = 1.0e0\nb -> double = 2.0e0\nc -> double = 2.0e0\n";
        z3Aggregate(doubles, "sum", "(a.dref ++ b.dref) ** (a.dref ++ b.dref)", "3.0e0", true);
        z3Aggregate(doubles, "sum", "(a.dref ++ b.dref ++ c.dref) ** (a.dref ++ b.dref)", "3.0e0", true);
        z3Aggregate(doubles, "sum", "(a.dref ++ b.dref ++ c.dref) -- 7.0e0", "3.0e0", true);
        z3Aggregate(doubles, "sum", "(a.dref ++ b.dref ++ c.dref) -- 7.0e0", "5.0e0", false);
        z3Aggregate(doubles, "product", "(a.dref ++ b.dref) ** (a.dref ++ b.dref)", "2.0e0", true);
        String integers = "a -> integer = 1\nb -> integer = 2\nc -> integer = 2\n";
        for (String set : List.of("(a.dref ++ b.dref ++ c.dref) ** (a.dref ++ b.dref)", "(a.dref ++ b.dref ++ c.dref) -- 7")) {
            for (String form : List.of("sum (%s) = %d", "let old = (%s) in sum old = %d")) {
                staticSat(integers + "[ " + form.formatted(set, 3) + " ]\n", true);
                staticSat(integers + "[ " + form.formatted(set, 5) + " ]\n", false);
            }
        }
    }

    @Test public void aggregatesOfBoundRealsAndDecimalsKeepRepetitions() throws Exception {
        for (String type : List.of("real", "decimal")) {
            String model = "v ->> " + type + " 2\n[ v.dref = 1.5 ]\nw -> " + type + " = 2.5\n";
            z3Aggregate(model, "sum", "v.dref", "3.0", true);
            z3Aggregate(model, "sum", "v.dref", "1.5", false);
            z3Aggregate(model, "sum", "v.dref ++ w.dref", "5.5", true);
            z3Aggregate(model, "sum", "(v.dref ++ w.dref) ** (v.dref ++ w.dref)", "4.0", true);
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

    @Test public void optimizedAlloyCapturesPreserveValuesAndNativeAliasDependencies() throws Exception {
        String steps = "v -> integer\n[ initially (v = 1 && X (v = 2)) ]\n";
        for (String body : List.of(
                "let a = v.dref in let b = a in X (b = %d)",
                "let a = v.dref in X (let b = a + 1 in b = %d + 1)",
                "let a = (if some v then v.dref else 3) in X (a = %d)",
                "let a = v.dref in X (all b : a | b = %d)",
                "let a = v.dref in X (let a = a + 1 in a = %d + 1)")) {
            temporalSat(steps + "[ initially (" + body.formatted(1) + ") ]\n", 2, true);
            temporalSat(steps + "[ initially (" + body.formatted(2) + ") ]\n", 2, false);
        }
        temporalSat(steps + "[ initially (let a = v.dref in "
                + "a = 1 && X (let a = v.dref in a = 2)) ]\n", 2, true);
        temporalSat(steps + "[ initially (let a = v.dref in "
                + "a = 1 && X (all a : v.dref | a = 2)) ]\n", 2, true);
        temporalSat(steps + "[ initially (let a = v.dref in "
                + "let b = a in X (let unused = 1 / (b - 1) in 1 = 1)) ]\n", 2, false);
    }

    @Test public void nativeLetKeepsSignedLifetimeCancellation() throws Exception {
        temporalSat("P ?\n  C ?\n    [ !(let n = 1 in X (n = 1)) ]\n"
                + "[ initially (some P.C && X no P) ]\n[ X G no P ]\n", 2, true);
        temporalSat("v -> integer\n[ v = 0 ]\n"
                + "[ let unused = 1 / v in X (1 = 1) ]\n", 2, false);
    }

    @Test public void singletonAnalysisDoesNotAssumeFrozenObjectsStayAlive() throws Exception {
        String steps = "P ?\n  v -> integer\n[ initially (some P && P.v = 1 && X no P) ]\n";
        temporalSat(steps + "[ initially (let p = P in X (let old = p.v.dref in X no old)) ]\n", 3, true);
        temporalSat(steps + "[ initially (all v : P.v | X (let old = v.dref in X no old)) ]\n", 3, true);
        temporalSat("v -> integer ?\n  [ X (let old = this.dref in X no old) ]\n"
                + "[ initially (some v && X G no v) ]\n", 3, true);
        temporalSat("v -> integer ?\n[ initially (no v && X some v) ]\n"
                + "[ initially (let old = v.dref in X no old) ]\n", 2, true);
        temporalSat("v -> integer 2\n[ v = 1, 2 ]\n[ let old = v.dref in X (#old = 2) ]\n", 2, true);
        String parent = "P ?\n  C ?\n[ initially (some P.C && X no P) ]\n";
        temporalSat(parent + "[ initially (all c : P.C | X (let old = c.parent in X no old)) ]\n", 3, true);
        temporalSat(parent + "[ initially (let c = P.C in X (let old = c.parent in X no old)) ]\n", 3, true);
        temporalSat(parent + "[ initially (all c : P.C | X (let old = c.parent in X no old)) ]\n"
                + "[ initially (all c : P.C | X (let old = c.parent in X some old)) ]\n", 3, false);
    }

}
