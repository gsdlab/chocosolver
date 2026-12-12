package org.clafer.frontend;

import java.math.BigInteger;
import java.util.*;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.ig.Solution;
import org.clafer.z3.*;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.clafer.frontend.Z3TemporalConformanceTest.*;

public class Z3TemporalDifferentialTest {
    @Test public void traceValidatorRejectsWrongValueAndWrongLoop() throws Exception {
        var input = ToIr.toIr("x -> integer ?\n[ initially (x = 1 && X G no x) ]\n");
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 2);
        try (var b = new Z3Backend(input, new Z3Options(Map.of(), BigInteger.valueOf(-8), BigInteger.valueOf(7),
                10000, 0, 10000, true, false, 256, 2))) {
            var trace = b.nextTrace(); assertNotNull(trace);
            assertTrue(alloy(translation.code() + pin(input.model(), translation, trace), 4, 2).next().isPresent());
            Clafer x = trace.states().getFirst().topLevel().getFirst();
            var badValue = new Solution.Trace(List.of(new ClaferModel(List.of(new Clafer(x.id(), x.uid(),
                    new BigIntValue(BigInteger.TWO), x.children()))), trace.states().get(1)), trace.loopState());
            assertFalse(alloy(translation.code() + pin(input.model(), translation, badValue), 4, 2).next().isPresent());
            var badLoop = new Solution.Trace(trace.states(), 0);
            assertFalse(alloy(translation.code() + pin(input.model(), translation, badLoop), 4, 2).next().isPresent());
        }
    }
    @Test public void strictUndefinednessDeliberatelyDiffersFromAlloyTotalizedDivision() throws Exception {
        var input = ToIr.toIr("A\nassert [ initially (1 / 0 = -1) ]\n");
        var translation = AlloyGenerator.translate(input.model(), input.scopes().orElseThrow().clafers(), 1);
        assertTrue(alloy(translation.code(), 4, 1).check(translation.assertions().getFirst().name()).isEmpty());
        try (var b = new Z3Backend(input, new Z3Options(Map.of(), null, null, 10000, 0, 10000, true, false, 256, 1))) {
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, b.checkAssertions().getFirst().status());
        }
    }
}
