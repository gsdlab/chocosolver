package org.clafer.z3;

import com.microsoft.z3.Status;
import java.math.BigInteger;
import java.math.BigDecimal;
import java.util.*;
import java.io.BufferedReader;
import java.io.StringReader;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.util.concurrent.atomic.AtomicInteger;
import org.clafer.frontend.ToIr;
import org.clafer.frontend.ExplicitParser;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.Names;
import org.clafer.frontend.Scopes;
import org.clafer.ig.*;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3BackendTest {
    private Z3Backend backend(String source) throws Exception {
        ToIr.Result result = ToIr.toIr(source);
        assertEquals(result.messages().toString(), List.of(), result.messages());
        return new Z3Backend(result);
    }

    private Value value(String source) throws Exception {
        try (Z3Backend backend = backend(source)) {
            Solution.Instance solution = backend.nextInstance();
            assertNotNull(solution);
            return solution.model().traverse().getFirst().value();
        }
    }

    private Z3Backend explicitBackend(String source) throws Exception {
        var parsed = ExplicitParser.parse(source);
        assertEquals(List.of(), parsed.diagnostics());
        return new Z3Backend(new ToIr.Result(parsed.model(), parsed.diagnostics(), List.of(),
                Optional.of(new Scopes(Map.of("s", 1L), -128, 127, 16, 0)), ModelFiles.of("", source), Names.None));
    }

    private void unsat(String source) throws Exception {
        try (Z3Backend backend = backend(source)) { assertNull(backend.nextInstance()); }
    }

    @Test public void emptyModelEnumeratesOnce() throws Exception {
        try (Z3Backend backend = backend("")) {
            assertTrue(backend.nextInstance().model().topLevel().isEmpty());
            assertNull(backend.nextInstance());
        }
    }

    @Test public void integerIsUnboundedAndDecodedExactly() throws Exception {
        assertEquals(new BigIntValue(new BigInteger("100000000000000000000")),
                value("x -> integer\n[ x = 10000000000 * 10000000000 ]\n"));
    }

    @Test public void onlyExplicitIntegerBoundsApply() throws Exception {
        assertEquals(new BigIntValue(BigInteger.valueOf(1000)), value("x -> integer = 1000\n"));
        unsat("//# OPTIONS --maxint=127\nx -> integer = 1000\n");
        // A supplied upper endpoint does not silently introduce the frontend's default lower endpoint.
        assertEquals(new BigIntValue(BigInteger.valueOf(-1000)),
                value("//# OPTIONS --maxint=127\nx -> integer = -1000\n"));
    }

    @Test public void decimalRangeAndHalfAwayFromZero() throws Exception {
        assertEquals(new DecimalValue(new BigDecimal("30000000.0")), value("x -> decimal = 30000000.0\n"));
        assertEquals(new DecimalValue(new BigDecimal("6.3")), value("x -> decimal\n[ x = 12.5 * 0.5 ]\n"));
        assertEquals(new DecimalValue(new BigDecimal("-6.3")), value("x -> decimal\n[ x = -12.5 * 0.5 ]\n"));
        assertEquals(new DecimalValue(new BigDecimal("-0.3")), value("x -> decimal\n[ x = 0.5 / -2 ]\n"));
    }

    @Test public void signedIntegerDivisionAndRemainder() throws Exception {
        assertEquals(new BigIntValue(BigInteger.valueOf(-2)), value("x -> integer\n[ x = -7 / 3 ]\n"));
        assertEquals(new BigIntValue(BigInteger.valueOf(-1)), value("x -> integer\n[ x = -7 % 3 ]\n"));
        assertEquals(new BigIntValue(BigInteger.ONE), value("x -> integer\n[ x = 7 % -3 ]\n"));
    }

    @Test public void exactRationalAndAlgebraicReal() throws Exception {
        assertEquals(new RationalValue(BigInteger.ONE, BigInteger.valueOf(3)),
                value("x -> real\n[ x * 3 = 1 ]\n"));
        Value root = value("x -> real\n[ x * x = 2 && x > 0 ]\n");
        assertTrue(root.toString(), root instanceof AlgebraicValue);
        assertTrue(((AlgebraicValue) root).exact().contains("root-obj"));
    }

    @Test public void binary64RoundingAndSpecialValues() throws Exception {
        assertEquals(new DoubleValue(0.1 + 0.2), value("x -> double\n[ x = 0.1e0 + 0.2e0 ]\n"));
        assertEquals(new DoubleValue(Double.POSITIVE_INFINITY), value("x -> double\n[ x = 1.0e0 / 0.0e0 ]\n"));
        assertEquals(new DoubleValue(Double.NaN), value("x -> double\n[ x != x ]\n"));
        assertEquals(new DoubleValue(-0.0), value("x -> double\n[ 1.0e0 / x < 0.0e0 && x = 0.0e0 ]\n"));
        // IEEE equality permits either signed zero, so use a reciprocal to test a literal's sign.
        unsat("x -> double\n[ x = 1.0e0 / -0.0e0 && x > 0.0e0 ]\n");
    }

    @Test public void conversionToRealRequiresFiniteDouble() throws Exception {
        try (Z3Backend backend = backend("d -> double = 0.5e0\nr -> real\n[ r = d ]\n")) {
            assertNotNull(backend.nextInstance());
        }
        unsat("d -> double\nr -> real\n[ d = 1.0e0 / 0.0e0 && r = d ]\n");
        unsat("d -> double\nr -> real\n[ d != d && r = d ]\n");
    }

    @Test public void stringsAreUnboundedAndConcatenated() throws Exception {
        // These string operators belong to the frontend's explicit IR parser, not its rich source grammar.
        String source = """
                //# OPTIONS --explicit
                0..* s -> string 1..1 {}
                [(length s.dref) = 100]
                [prefix("abc", s.dref)]
                [suffix("xyz", s.dref)]
                """;
        try (Z3Backend backend = explicitBackend(source)) {
            String s = ((StringValue) backend.nextInstance().model().topLevel().getFirst().value()).value();
            assertEquals(100, s.codePointCount(0, s.length()));
            assertTrue(s.startsWith("abc")); assertTrue(s.endsWith("xyz"));
        }
        assertEquals(new StringValue("hello world"), value("s -> string\n[ s = \"hello \" + \"world\" ]\n"));
        assertEquals(new StringValue("quote\" backslash\\ newline\n"),
                value("s -> string = \"quote\\\" backslash\\\\ newline\\n\"\n"));
        try (Z3Backend backend = explicitBackend("0..* s -> string 1..1 {}\n[s.dref = \"é\\uD83D\\uDE42\\\\u{41}\"]\n")) {
            assertEquals(new StringValue("é🙂\\u{41}"), backend.nextInstance().model().topLevel().getFirst().value());
        }
    }

    @Test public void undefinedArithmeticIsStrict() throws Exception {
        unsat("[ 1 / 0 = 0 ]\n");
        unsat("[ (1 = 2) => (1 / 0 = 0) ]\n");
        unsat("[ (1 = 1) || (1 / 0 = 0) ]\n");
        unsat("[ if 1 = 1 then 1 = 1 else 1 / 0 = 0 ]\n");
        unsat("[ !(1 / 0 = 0) ]\n");
    }

    @Test public void inactiveContextsDoNotRequireDefinedOperands() throws Exception {
        try (Z3Backend backend = backend("A ?\n  [ 1 / 0 = 0 ]\n")) {
            assertTrue(backend.nextInstance().model().topLevel().isEmpty());
            assertNull(backend.nextInstance());
        }
    }

    @Test public void optionalReferenceAbsenceIsNotZeroEquality() throws Exception {
        unsat("x -> integer ?\n[ no x && x = 0 ]\n");
        try (Z3Backend backend = backend("x -> integer ?\n[ no x && x + 1 = 1 ]\n")) {
            assertNotNull(backend.nextInstance());
        }
    }

    @Test public void perParentSlotsStillRespectGlobalScope() throws Exception {
        var ir = ToIr.toIr("P 2\n  c ?\n[ #P.c = 2 ]\n");
        assertTrue(ir.messages().toString(), ir.messages().isEmpty());
        String uid = ir.names().clafers().stream().filter(s -> s.name().equals("c")).findFirst().orElseThrow().uid();
        var options = new Z3Options(Map.of(uid, 1L), null, null, 0, 0, 10000, false, false);
        try (Z3Backend backend = new Z3Backend(ir, options)) { assertNull(backend.nextInstance()); }
    }

    @Test public void inheritedChildrenAndGroupBounds() throws Exception {
        try (Z3Backend backend = backend("abstract xor A\n  x ?\nB : A\n  z ?\n[ no B.x && some B.z ]\n")) {
            assertNotNull(backend.nextInstance());
        }
        unsat("xor A\n  x ?\n  y ?\n[ some A.x && some A.y ]\n");
    }

    @Test public void bagHeadsCountSeparatelyAndSetHeadsAreUnique() throws Exception {
        try (Z3Backend backend = backend("r ->> integer 2\n[ r = 7 ]\n")) {
            assertEquals(2, backend.nextInstance().model().topLevel().size());
        }
        unsat("r -> integer 2\n[ r = 7 ]\n");
    }

    @Test public void abstractConstraintHasSourceMappedUnsatCore() throws Exception {
        try (Z3Backend backend = backend("abstract A\n  [ 1 = 2 ]\nB : A\n")) {
            assertNull(backend.nextInstance());
            assertTrue(backend.unsatCore().toString(), backend.unsatCore().stream()
                    .anyMatch(c -> c.span().line() == 2 && c.description().equals("constraint")));
        }
    }

    @Test public void quantifiersAndDistinctBindings() throws Exception {
        try (Z3Backend backend = backend("A 2\n[ all disj a; b : A | a != b ]\n")) { assertNotNull(backend.nextInstance()); }
        unsat("A 2\n[ all a; b : A | a != b ]\n");
    }

    @Test public void assertionsAreIndependentOfEnumeration() throws Exception {
        try (Z3Backend backend = backend("x -> integer\n[ x >= 0 && x <= 1 ]\nassert [ x = 0 ]\nassert [ x >= 0 ]\nassert [ 1 / 0 = 0 ]\n")) {
            assertNotNull(backend.nextInstance()); assertNotNull(backend.nextInstance()); assertNull(backend.nextInstance());
            var results = backend.checkAssertions();
            assertEquals(List.of(Z3Backend.AssertionStatus.COUNTEREXAMPLE, Z3Backend.AssertionStatus.HOLDS,
                    Z3Backend.AssertionStatus.UNDEFINED), results.stream().map(Z3Backend.AssertionResult::status).toList());
            assertNotNull(results.getFirst().witness());
            assertEquals(results.stream().map(Z3Backend.AssertionResult::status).toList(),
                    backend.checkAssertions().stream().map(Z3Backend.AssertionResult::status).toList());
        }
    }

    @Test public void absentReferenceValuesDoNotCreateDuplicateInstances() throws Exception {
        try (Z3Backend backend = backend("x -> integer ?\n[ no x ]\n")) {
            assertNotNull(backend.nextInstance()); assertNull(backend.nextInstance());
        }
    }

    @Test public void unknownNeverMeansUnsat() {
        var error = assertThrows(Z3Backend.Inconclusive.class, () -> Z3Backend.isSat(Status.UNKNOWN, "timeout"));
        assertTrue(error.getMessage().contains("timeout"));
        assertFalse(Z3Backend.isSat(Status.UNSATISFIABLE, ""));
    }

    @Test public void actualResourceExhaustionIsInconclusive() throws Exception {
        var options = new Z3Options(Map.of(), null, null, 0, 1, 10000, false, false);
        try (var backend = new Z3Backend(ToIr.toIr("x -> integer\n[ x * x = 2 ]\nassert [ x = 0 ]\n"), options)) {
            assertThrows(Z3Backend.Inconclusive.class, backend::nextInstance);
            assertThrows(Z3Backend.Inconclusive.class, backend::unsatCore);
            assertThrows(Z3Backend.Inconclusive.class, backend::checkAssertions);
        }
    }

    @Test public void laterMilestonesAreExplicitlyRejected() {
        assertThrows(UnsupportedModel.class, () -> backend("x -> integer\n<< minimize x >>\n"));
        assertThrows(UnsupportedModel.class, () -> backend("A ?\n[ F A ]\n"));
        assertThrows(UnsupportedModel.class, () -> backend("x -> integer ? = 1 / 0\n"));
    }

    @Test public void referenceTargetsMustBeLive() throws Exception {
        unsat("T ?\nr -> T\n[ no T ]\n");
        try (Z3Backend backend = backend("T\nr -> T\n")) {
            var model = backend.nextInstance().model();
            var ref = model.traverse().stream().filter(c -> c.value() instanceof AliasValue).findFirst().orElseThrow();
            assertTrue(model.traverse().stream().anyMatch(c -> c.id().equals(((AliasValue) ref.value()).alias())));
        }
    }

    @Test public void algebraicEnumerationBlocksExactRoots() throws Exception {
        try (Z3Backend backend = backend("x -> real\n[ x * x = 2 ]\n")) {
            var first = backend.nextInstance();
            var second = backend.nextInstance();
            assertNotNull(first); assertNotNull(second); assertNotEquals(first, second);
            assertNull(backend.nextInstance());
        }
    }

    @Test public void replReloadAndSharedViews() throws Exception {
        AtomicInteger loads = new AtomicInteger();
        Z3Backend.Loader loader = () -> ToIr.toIr("x -> integer = " + loads.incrementAndGet() + "\nassert [ x > 0 ]\n");
        try (var backend = new Z3Backend(loader, "example.cfr", Z3Options.DEFAULT)) {
            ByteArrayOutputStream bytes = new ByteArrayOutputStream();
            var io = new Repl.Io(new BufferedReader(new StringReader("check\nr\nnext\nquit\n")),
                    new PrintStream(bytes), new PrintStream(bytes));
            new Repl(backend, io, false, Repl.View.TEXT).run();
            String output = bytes.toString(java.nio.charset.StandardCharsets.UTF_8);
            assertTrue(output, output.contains("Assertion holds"));
            assertTrue(output, output.contains("-> 1"));
            assertTrue(output, output.contains("-> 2"));
        }
    }
}
