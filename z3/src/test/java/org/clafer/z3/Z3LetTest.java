package org.clafer.z3;

import java.util.*;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3LetTest {
    private Z3Backend backend(String source, int length, ToIr.LetMode mode) throws Exception {
        var read = ToIr.toIr(source, mode);
        assertEquals(read.messages().toString(), List.of(), read.messages());
        return new Z3Backend(read, new Z3Options(Map.of(), null, null, 10000, 0, 10000, true, false, 256, length));
    }
    private void sat(String source, int length) throws Exception {
        try (var b = backend(source, length, ToIr.LetMode.CAPTURE)) { assertNotNull(b.nextSolution()); }
    }
    private void unsat(String source, int length) throws Exception {
        try (var b = backend(source, length, ToIr.LetMode.CAPTURE)) { assertNull(b.nextSolution()); }
    }
    @Test public void targetCaptureAndHeadNavigationAreDistinct() throws Exception {
        String source = "v -> integer\n[ initially (v = 1 && X (v = 2)) ]\n"
                + "[ initially (let old = v.dref in X (old = 1)) ]\n"
                + "[ initially (let head = v in X (head.dref = 2)) ]\n";
        sat(source, 2);
        try (var b = backend(source, 2, ToIr.LetMode.SUBSTITUTE)) { assertNull(b.nextTrace()); }
    }
    @Test public void capturesWholeSetsIncludingEmptyAndDuplicatePrimitiveValues() throws Exception {
        sat("A 2\n[ initially (let old = A in X (#old = 2)) ]\n", 2);
        sat("A ?\n[ initially (no A && X some A) ]\n[ initially (let old = A in X no old) ]\n", 2);
        sat("x ->> integer 2\n[ initially (x = 1 && X (x = 2)) ]\n"
                + "[ initially (let old = x.dref in X (#old = 1 && old = 1)) ]\n", 2);
        sat("A *\n[ let old = A in #old = 2 ]\n", 0);
        sat("[ let old = noclafer in no old ]\n", 0);
    }
    @Test public void identitiesSurviveAbsenceAndRebirthButNavigationIsCurrent() throws Exception {
        sat("A ?\n[ initially (some A && X (no A && X some A)) ]\n"
                + "[ initially (let old = A in X (some old && no (old ** A) && X (old = A))) ]\n", 3);
        sat("P ?\n  C ?\n[ initially (some P.C && X (some P && no P.C)) ]\n"
                + "[ initially (let old = P in X no old.C) ]\n", 2);
        sat("A ?\n[ no A ]\n[ let old = A in no old.parent ]\n", 0);
    }
    @Test public void unusedUndefinedRhsRemainsStrictIncludingCancelledNext() throws Exception {
        String unused = "[ let bad = 1 / 0 in 1 = 1 ]\n";
        unsat(unused, 0);
        try (var b = backend(unused, 0, ToIr.LetMode.SUBSTITUTE)) { assertNotNull(b.nextInstance()); }
        unsat("P ?\n  C ?\n    [ let bad = 1 / 0 in X (1 = 1) ]\n"
                + "[ initially (some P.C && X no P) ]\n", 2);
        sat("P ?\n  C ?\n    [ X (let bad = 1 / 0 in 1 = 1) ]\n"
                + "[ initially (some P.C && X no P) ]\n[ X G no P ]\n", 2);
        try (var b = backend("assert [ let bad = 1 / 0 in 1 = 1 ]\n", 1, ToIr.LetMode.CAPTURE)) {
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, b.checkAssertions().getFirst().status());
        }
    }
    @Test public void lexicalShadowingAndNestedArithmeticBindings() throws Exception {
        sat("a -> integer = 1\nb -> integer = 2\n"
                + "[ let old = a.dref in all a : b | old = 1 && a.dref = 2 ]\n"
                + "[ let old = 2 in let old = a.dref in old = 1 ]\n"
                + "[ let x = 3 in let x = x + 1 in x = 4 ]\n"
                + "[ all a : b | let x = a.dref + 1 in x = 3 ]\n", 0);
        sat("A\n[ let old = A in old ]\n[ let yes = (1 = 1) in yes ]\n", 0);
        sat("[ let yes = (1 = 1) in yes && !(!yes) ]\n", 0);
        sat("[ let yes = (1 = 1) in G yes ]\n", 2);
        sat("P\n  C\n[ some (let x = P in x).C ]\n"
                + "[ all a : (let x = P in x) | let y = a.C in some y ]\n", 0);
        sat("abstract T\n  C\nA : T\nB : T\n[ let both = A ++ B in #both.C = 2 ]\n", 0);
        sat("A\nB\n[ let both = A ++ B in all v : both | let old = v in old = v ]\n", 0);
        sat("x ->> integer 2\n[ x = 1 ++ 2 ]\n"
                + "[ all v : x.dref | let old = v in old = v ]\n", 0);
    }
    @Test public void initializersAssertionsAndSignedBodiesRetainTheirAttachment() throws Exception {
        for (int length : new int[]{0, 2}) {
            try (var b = backend("P\n  assert [ let this_ = noclafer in some this ]\n"
                    + "  assert [ let this_ = noclafer in no this_ ]\n", length, ToIr.LetMode.CAPTURE)) {
                for (var assertion : b.checkAssertions()) assertEquals(Z3Backend.AssertionStatus.HOLDS, assertion.status());
            }
        }
        try (var b = backend("P ?\n  C ?\n    assert [ let this_ = this in X (1 = 0) ]\n"
                + "[ initially (some P.C && X no P) ]\n[ X G no P ]\n", 2, ToIr.LetMode.CAPTURE)) {
            assertNotNull(b.nextTrace());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
        }
        sat("P\n  y -> integer = 4\n  x -> integer := let old = this.y.dref in old + 1\n"
                + "[ initially P.x = 5 ]\n", 1);
        try (var b = backend("P ?\n  C ?\n    assert [ let old = this in X (old.parent = P) ]\n"
                + "[ initially (some P.C && X no P) ]\n[ X G no P ]\n", 2, ToIr.LetMode.CAPTURE)) {
            assertNotNull(b.nextTrace());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, b.checkAssertions().getFirst().status());
        }
        sat("P ?\n  C ?\n    [ !(let old = this in F (no old)) ]\n"
                + "[ initially (some P.C && X no P) ]\n", 2);
        sat("P ?\n  C ?\n    [ let yes = (1 = 1) in let nope = (1 = 0) in if F (1 = 0) then nope else yes ]\n"
                + "[ initially (some P.C && X no P) ]\n", 2);
    }
    @Test public void numericInitializersAndStaticObjectivesCanReturnLetValues() throws Exception {
        sat("x -> integer = let v = 2 in v + 1\n[ x = 3 ]\n", 0);
        try (var b = backend("x -> integer\n[ x >= 0 && x <= 2 ]\n<< maximize (let v = x.dref in v) >>\n",
                0, ToIr.LetMode.CAPTURE)) {
            assertNotNull(b.nextInstance());
            assertEquals("2", b.objectiveValues().getFirst() instanceof ClaferModel.BigIntValue i ? i.value().toString() : "wrong type");
        }
    }
}
