package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class ReservedNameDiagnosticTest {
    @Test public void templateParametersNameTheReservedTemporalOperator() {
        for (String[] keyword : List.of(new String[]{"G", "Globally"}, new String[]{"F", "Eventually"},
                new String[]{"X", "Next"}, new String[]{"U", "Until"}, new String[]{"W", "Weak Until"})) {
            var result = ClaferParser.parse("abstract Grid<" + keyword[0] + ", H>\n");
            assertEquals(1, result.diagnostics().size());
            var diagnostic = result.diagnostics().getFirst();
            assertEquals(new SourceSpan(1, 15, 1, 16), diagnostic.span());
            assertTrue(diagnostic.message(), diagnostic.message().contains("reserved LTL temporal operator ("
                    + keyword[1] + ")"));
        }
        assertEquals(List.of(), ToIr.toIr("abstract Grid<Width, H>\n  c[Width][H] ?\ng : Grid<2, 2>\n").messages());
    }

    @Test public void refCollisionIsReportedAtTheDeclaration() {
        var result = ToIr.toIr("Problem\n  ref -> bv32\n  [ ref = 1 ]\n");
        assertEquals(List.of("2:3: 'ref' is reserved for reference dereferencing; choose another clafer name"),
                result.messages());
        assertFalse(Names.isClaferName("ref"));
    }

    @Test public void legacyDereferenceStillWorks() {
        assertEquals(List.of(), ToIr.toIr("x -> integer\n  [ ref = 1 ]\n[ x.ref = 1 ]\n").messages());
    }

    @Test public void reservedLetBindersReportSourcePositionedDiagnostics() {
        for (String name : List.of("clafer", "children", "this", "parent", "dref", "ref", "root", "noclafer",
                "int", "integer", "string", "decimal", "double", "real", "bv32")) {
            String hard = "a\n  b\n    c ?\n[ all q : a.b | let " + name + " = q.c in some " + name + " ]\n";
            var hardRes = ToIr.toIr(hard);
            assertEquals(name, 1, hardRes.diagnostics().size());
            Diagnostic diag = hardRes.diagnostics().getFirst();
            assertEquals(name, new SourceSpan(4, 21, 4, 21 + name.length()), diag.span());
            assertTrue(diag.message(), diag.message().contains("'" + name + "'"));

            String assertion = "a\n  b\n    c ?\nassert [ all q : a.b | let " + name + " = q.c in some " + name + " ]\n";
            var assertRes = ToIr.toIr(assertion);
            assertEquals(name, 1, assertRes.diagnostics().size());
            assertEquals(name, new SourceSpan(4, 28, 4, 28 + name.length()), assertRes.diagnostics().getFirst().span());
        }
        // Ordinary-name control compiles cleanly.
        assertEquals(List.of(), ToIr.toIr(
                "a\n  b\n    c ?\n[ all q : a.b | let captured = q.c in some captured ]\n").messages());
        assertEquals(List.of(), ToIr.toIr(
                "a\n  b\n    c ?\nassert [ all q : a.b | let captured = q.c in some captured ]\n").messages());
    }

    @Test public void reservedQuantifierBindersReportSourcePositionedDiagnostics() {
        for (String quant : List.of("all", "some", "no", "not", "one", "lone")) {
            for (String name : List.of("clafer", "children", "this", "parent", "dref", "ref", "root", "noclafer", "bv8")) {
                String model = "a\n  b\n[ " + quant + " " + name + " : a.b | some " + name + " ]\n";
                var res = ToIr.toIr(model);
                assertEquals(quant + " " + name, 1, res.diagnostics().size());
                Diagnostic diag = res.diagnostics().getFirst();
                int col = 3 + quant.length() + 1;
                assertEquals(quant + " " + name, new SourceSpan(3, col, 3, col + name.length()), diag.span());
                assertTrue(diag.message(), diag.message().contains("'" + name + "'"));
            }
        }
        // Multi-variable and disj quantifier declarations catch reserved names in any position.
        var secondLocal = ToIr.toIr("a 2\n[ all disj x; clafer : a | x != clafer ]\n");
        assertEquals(1, secondLocal.diagnostics().size());
        assertEquals(new SourceSpan(2, 15, 2, 21), secondLocal.diagnostics().getFirst().span());

        var assertQuant = ToIr.toIr("a\nassert [ all children : a | some children ]\n");
        assertEquals(1, assertQuant.diagnostics().size());
        assertEquals(new SourceSpan(2, 14, 2, 22), assertQuant.diagnostics().getFirst().span());

        // Ordinary-name control compiles cleanly.
        assertEquals(List.of(), ToIr.toIr("a 2\n[ all disj x; y : a | x != y ]\n").messages());
    }

    @Test public void reservedAggregateAndLoopBindersReportSourcePositionedDiagnostics() {
        for (String name : List.of("clafer", "children", "decimal", "bv32", "this", "root")) {
            String sumModel = "a 2\n  v -> integer\n[ (sum " + name + " : a where some " + name + " | " + name + ".v.dref) >= 0 ]\n";
            var sumRes = ToIr.toIr(sumModel);
            assertEquals("sum " + name, 1, sumRes.diagnostics().size());
            assertEquals(new SourceSpan(3, 8, 3, 8 + name.length()), sumRes.diagnostics().getFirst().span());

            String prodModel = "a 2\n  v -> integer\nassert [ (product " + name + " : a where some " + name + " | " + name + ".v.dref) >= 0 ]\n";
            var prodRes = ToIr.toIr(prodModel);
            assertEquals("product " + name, 1, prodRes.diagnostics().size());
            assertEquals(new SourceSpan(3, 19, 3, 19 + name.length()), prodRes.diagnostics().getFirst().span());

            String countModel = "a 2\n[ (count " + name + " : a where some " + name + ") >= 0 ]\n";
            var countRes = ToIr.toIr(countModel);
            assertEquals("count " + name, 1, countRes.diagnostics().size());
            assertEquals(new SourceSpan(2, 10, 2, 10 + name.length()), countRes.diagnostics().getFirst().span());

            String forModel = "for " + name + " in 1..2\n  x[2]\n";
            var forParsed = ClaferParser.parse(forModel);
            assertEquals("parse for " + name, 1, forParsed.diagnostics().size());
            assertEquals(new SourceSpan(1, 5, 1, 5 + name.length()), forParsed.diagnostics().getFirst().span());
            var forRes = ToIr.toIr(forModel);
            assertEquals("for " + name, 1, forRes.diagnostics().size());
            assertEquals(new SourceSpan(1, 5, 1, 5 + name.length()), forRes.diagnostics().getFirst().span());

            String foldModel = "x[2] ?\n[ all " + name + " in 0..1 | some x[" + name + "] ]\n";
            var foldRes = ToIr.toIr(foldModel);
            assertEquals("fold " + name, 1, foldRes.diagnostics().size());
            assertEquals(new SourceSpan(2, 7, 2, 7 + name.length()), foldRes.diagnostics().getFirst().span());
        }
        // Reserved loop binders inside untaken static-if and uninstantiated templates are still rejected.
        assertEquals(1, ToIr.toIr("if 1 = 0\n  for clafer in 1..2\n    x\n").diagnostics().size());
        assertEquals(1, ToIr.toIr("abstract T<N>\n  for clafer in 1..N\n    x\n").diagnostics().size());
        // Bitvector type names cannot name indexed clafers.
        var bvIndexed = ToIr.toIr("bv32[2] ?\n");
        assertEquals(1, bvIndexed.diagnostics().size());
        assertEquals(new SourceSpan(1, 1, 1, 5), bvIndexed.diagnostics().getFirst().span());
        // Ordinary-name aggregate, loop, fold, and non-binder keyword controls compile cleanly.
        assertEquals(List.of(), ToIr.toIr(
                "a 2\n  v -> integer\n[ (sum item : a where some item | item.v.dref) >= 0 ]\n"
                        + "assert [ (product item : a where some item | item.v.dref) >= 0 ]\n"
                        + "[ (count item : a where some item) = 2 ]\n"
                        + "[ some clafer ]\n"
                        + "[ all x : clafer | some x ]\n"
                        + "[ let x = clafer in some x ]\n"
                        + "[ some this ]\n"
                        + "[ no noclafer ]\n").messages());
    }

    @Test public void explicitIrRejectsReservedLocalBindersWithFullSpans() {
        String header = "//# OPTIONS --explicit\n0..* c0_a 1..1 { 0..* c0_b 1..1 { 0..* c0_c 0..1 {} } }\n";
        for (String name : List.of("this", "noclafer", "clafer", "bv32")) {
            var letIn = ExplicitParser.parse(header + "assert [all q : (c0_a.c0_b) | let " + name
                    + " = (q.c0_c) in some " + name + "]\n");
            assertEquals("let-in " + name, 1, letIn.diagnostics().size());
            assertEquals(new SourceSpan(3, 35, 3, 35 + name.length()), letIn.diagnostics().getFirst().span());

            var letCall = ExplicitParser.parse(header + "assert [all q : (c0_a.c0_b) | let(" + name
                    + ", (q.c0_c), some " + name + ")]\n");
            assertEquals("let-call " + name, 1, letCall.diagnostics().size());
            assertEquals(new SourceSpan(3, 35, 3, 35 + name.length()), letCall.diagnostics().getFirst().span());

            var quant = ExplicitParser.parse(header + "[all " + name + " : c0_a | some " + name + "]\n");
            assertEquals("quant " + name, 1, quant.diagnostics().size());
            assertEquals(new SourceSpan(3, 6, 3, 6 + name.length()), quant.diagnostics().getFirst().span());

            var agg = ExplicitParser.parse(header + "[sum " + name + " : c0_a where (some " + name + ") | 1 = 0]\n");
            assertEquals("agg " + name, 1, agg.diagnostics().size());
            assertEquals(new SourceSpan(3, 6, 3, 6 + name.length()), agg.diagnostics().getFirst().span());
        }
        // Ordinary explicit binder (and 'root', which resolves locals before root in explicit IR) compiles cleanly.
        assertEquals(List.of(), ExplicitParser.parse(
                header + "assert [all q : (c0_a.c0_b) | let captured = (q.c0_c) in some captured]\n").diagnostics());
        assertEquals(List.of(), ExplicitParser.parse(
                header + "[let root = c0_a in some root]\n").diagnostics());
    }
}
