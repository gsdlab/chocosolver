package org.clafer.z3;

import java.util.List;
import org.clafer.frontend.ToIr;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3DefinednessDiagnosticsTest {
    private Z3Backend backend(String source) throws Exception {
        var result = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(result.messages().toString(), List.of(), result.messages());
        return new Z3Backend(result);
    }

    @Test public void nestedBitvectorContradictionSkipsDefinednessCore() throws Exception {
        String source = """
                Problem
                  x -> bv32
                  x_hi -> bv32 = x ^ 0x80000000
                  s_lo -> bv32 = ((x * 1103515245 + 12345) >>> 16) & 0x7FFF
                  s_hi -> bv32 = ((x_hi * 1103515245 + 12345) >>> 16) & 0x7FFF
                  [ s_lo != s_hi ]
                """;
        try (var backend = backend(source)) {
            assertFalse(backend.session().hasNonTrivialDefinedness());
            assertNull(backend.nextInstance());
            assertEquals(List.of(), backend.definednessDiagnostics());
        }
    }

    @Test public void optionalParentSuppliesPresenceOnlyInsideItsGuard() throws Exception {
        String source = """
                Problem ?
                  Nested
                    x -> bv32
                    [ x + 1 = x ]
                """;
        try (var backend = backend(source)) {
            assertFalse(backend.session().hasNonTrivialDefinedness());
            assertNotNull(backend.nextInstance()); // The optional parent is absent.
            assertEquals(List.of(), backend.definednessDiagnostics());
        }
        try (var backend = backend(source + "[ Problem.Nested.x + 1 = 0 ]\n")) {
            assertTrue(backend.session().hasNonTrivialDefinedness());
            assertNull(backend.nextInstance());
            assertFalse(backend.definednessDiagnostics().isEmpty());
        }
    }

    @Test public void nestedConstantNonzeroDivisorsRemainTrivial() throws Exception {
        for (String expression : List.of("x % 63", "x / 63", "urem(x, 63)", "udiv(x, 63)",
                "srem(x, 63)", "sdiv(x, 63)")) {
            String source = "Problem\n  Nested\n    x -> bv32\n    [ " + expression + " != " + expression + " ]\n";
            try (var backend = backend(source)) {
                assertFalse(expression, backend.session().hasNonTrivialDefinedness());
                assertNull(backend.nextInstance());
                assertEquals(List.of(), backend.definednessDiagnostics());
            }
        }
    }

    @Test public void nestedZeroDivisorsStillProduceDiagnostics() throws Exception {
        for (String divisor : List.of("0", "zero")) {
            String source = """
                    Problem
                      Nested
                        x -> bv32
                        zero -> bv32 = 0
                        [ urem(x, %s) = 0 ]
                    """.formatted(divisor);
            try (var backend = backend(source)) {
                assertTrue(backend.session().hasNonTrivialDefinedness());
                assertNull(backend.nextInstance());
                var diagnostics = backend.definednessDiagnostics();
                assertTrue(diagnostics.toString(), diagnostics.stream().anyMatch(d -> d.contains("nonzero divisor")));
            }
        }
    }
}
