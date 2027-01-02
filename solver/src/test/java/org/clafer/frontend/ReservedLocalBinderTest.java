package org.clafer.frontend;

import java.io.ByteArrayOutputStream;
import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * End-to-end regression tests for #344: reserved local binders ({@code clafer},
 * {@code children}, etc.) are rejected with source-positioned frontend diagnostics
 * instead of silently resolving to built-in constructs, while ordinary-name controls
 * produce the expected witnesses and assertion counterexamples across Choco-solver, Z3, and Alloy.
 */
public class ReservedLocalBinderTest {

    private static boolean chocoHasC(InstanceModel inst) {
        for (InstanceClafer top : inst.getTopClafers()) {
            if (chocoHasC(top)) return true;
        }
        return false;
    }

    private static boolean chocoHasC(InstanceClafer c) {
        String name = c.getType().getName();
        int idx = name.indexOf('_');
        if ((idx >= 0 ? name.substring(idx + 1) : name).equals("c")) return true;
        for (InstanceClafer child : c.getChildren()) {
            if (chocoHasC(child)) return true;
        }
        return false;
    }

    private static String shortName(String uid) {
        int idx = uid.indexOf('_');
        return idx >= 0 ? uid.substring(idx + 1) : uid;
    }

    private static boolean modelHasC(ClaferModel m) {
        return m.traverse().stream().anyMatch(c -> "c".equals(c.localName()) || "c".equals(shortName(c.uid())));
    }

    @Test(timeout = 60000)
    public void issue344ReservedBindersRejectedAndOrdinaryControlVerifiedAcrossAllBackends() throws Exception {
        // #344 reproducers: clafer and children rejected at declaration span in both hard constraints and assertions.
        for (String binder : List.of("clafer", "children")) {
            var hard = ToIr.toIr("a\n  b\n    c ?\n[ all q : a.b | let " + binder + " = q.c in some " + binder + " ]\n");
            assertFalse("Expected diagnostic for reserved let binder " + binder, hard.diagnostics().isEmpty());
            assertEquals(4, hard.diagnostics().getFirst().span().line());
            assertEquals(21, hard.diagnostics().getFirst().span().column());

            var assertion = ToIr.toIr("a\n  b\n    c ?\nassert [ all q : a.b | let " + binder + " = q.c in some " + binder + " ]\n");
            assertFalse("Expected diagnostic for reserved assertion let binder " + binder, assertion.diagnostics().isEmpty());
            assertEquals(4, assertion.diagnostics().getFirst().span().line());
            assertEquals(28, assertion.diagnostics().getFirst().span().column());
        }

        // Ordinary-name control (hard constraint): all three backends yield exactly 1 instance containing c.
        String controlHard = """
                a
                  b
                    c ?
                [ all q : a.b | let captured = q.c in some captured ]
                """;
        var hardIr = ToIr.toIr(controlHard);
        assertEquals(List.of(), hardIr.messages());

        // Choco-solver
        var ast = ToAst.toAst(hardIr.model());
        assertEquals(List.of(), ast.diagnostics());
        ClaferSolver choco = ClaferCompiler.compile(ast.model(), Scope.defaultScope(1).toScope(), ClaferOption.Default);
        List<Boolean> chocoC = new ArrayList<>();
        while (choco.find()) chocoC.add(chocoHasC(choco.instance()));
        assertEquals(List.of(true), chocoC);

        // Z3
        var z3Opts = new Z3Options(Map.of(), BigInteger.valueOf(-16), BigInteger.valueOf(15),
                0, 0, 10000, false, false, 256, 1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        List<Boolean> z3C = new ArrayList<>();
        try (var z3 = new Z3Backend(hardIr, z3Opts)) {
            while (true) {
                var shown = z3.next(quiet);
                if (shown == null) break;
                z3C.add(modelHasC(shown.solution().models().getFirst()));
            }
        }
        assertEquals(List.of(true), z3C);

        // Alloy
        List<Boolean> alloyC = new ArrayList<>();
        var alloy = new AlloyBackend(() -> hardIr, "control.cfr", AlloyBackend.Options.Default);
        try {
            alloy.prepare();
            while (true) {
                var shown = alloy.next(quiet);
                if (shown == null) break;
                alloyC.add(modelHasC(shown.solution().models().getFirst()));
            }
        } finally {
            alloy.quit();
        }
        assertEquals(List.of(true), alloyC);

        // Ordinary-name control (assertion): all three backends find the counterexample with a.b and no c.
        String controlAssert = """
                a
                  b
                    c ?
                assert [ all q : a.b | let captured = q.c in some captured ]
                """;
        var assertIr = ToIr.toIr(controlAssert);
        assertEquals(List.of(), assertIr.messages());

        // Choco-solver assertion check
        var assertAst = ToAst.toAst(assertIr.model());
        assertEquals(List.of(), assertAst.diagnostics());
        assertEquals(1, assertAst.assertions().length);
        var asserter = ClaferCompiler.compile(assertAst.model(), Scope.defaultScope(1).toScope(),
                assertAst.assertions(), ClaferOption.Default);
        assertTrue("Expected Choco-solver counterexample", asserter.find());
        assertFalse("Expected counterexample without c", chocoHasC(asserter.instance()));

        // Z3 assertion check
        try (var z3 = new Z3Backend(assertIr, z3Opts)) {
            var results = z3.checkAssertions();
            assertEquals(1, results.size());
            assertEquals(Z3Backend.AssertionStatus.COUNTEREXAMPLE, results.getFirst().status());
            assertFalse("Expected Z3 counterexample without c",
                    modelHasC(results.getFirst().witness().models().getFirst()));
        }

        // Alloy assertion check
        var out = new ByteArrayOutputStream();
        var io = new Repl.Io(null, new PrintStream(out), new PrintStream(out));
        List<ClaferModel> alloyWitnesses = new ArrayList<>();
        var alloyAssert = new AlloyBackend(() -> assertIr, "control.cfr", AlloyBackend.Options.Default);
        try {
            alloyAssert.prepare();
            int status = alloyAssert.checkStatus(io, null,
                    shown -> alloyWitnesses.add(shown.solution().models().getFirst()));
            assertEquals(out.toString(StandardCharsets.UTF_8), 2, status);
            assertEquals(1, alloyWitnesses.size());
            assertFalse("Expected Alloy counterexample without c", modelHasC(alloyWitnesses.getFirst()));
        } finally {
            alloyAssert.quit();
        }
    }
}
