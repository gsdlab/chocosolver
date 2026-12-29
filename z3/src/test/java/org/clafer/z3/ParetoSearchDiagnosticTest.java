package org.clafer.z3;

import com.microsoft.z3.Context;
import com.microsoft.z3.Model;
import com.microsoft.z3.Solver;
import com.microsoft.z3.Status;
import java.lang.reflect.Field;
import java.math.BigInteger;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Deterministic regression tests for #345: every non-certifying native Optimize
 * exit path (UNKNOWN timeout, Z3Exception timeout, non-timeout UNKNOWN, non-timeout
 * Z3Exception including null/blank messages, null-model SATISFIABLE, and suboptimal
 * SATISFIABLE with/without timeout reason) must surface explicit native diagnostic
 * context when guided search hits maxImprovementSteps, disable native retry, and
 * preserve exact guided optimality when improvement steps are available.
 */
public class ParetoSearchDiagnosticTest {

    // Unbounded objective guarantees no feasible model can ever be certified maximal at step 0.
    private static final String UNBOUNDED_MODEL = """
            x -> integer
            [ x >= 0 ]
            << maximize x >>
            """;

    private static final String BOUNDED_MODEL = """
            //# OPTIONS --minint=0 --maxint=10
            x -> integer
            [ x >= 0 && x <= 10 ]
            << maximize x >>
            """;

    private static ParetoSearch extractPareto(Z3Backend backend) throws Exception {
        Field f = Z3Backend.class.getDeclaredField("optimization");
        f.setAccessible(true);
        return (ParetoSearch) f.get(backend);
    }

    private static Model grabSuboptimalModel(ParetoSearch pareto, int value) throws Exception {
        Field remField = ParetoSearch.class.getDeclaredField("remaining");
        remField.setAccessible(true);
        Solver remaining = (Solver) remField.get(pareto);
        Field ctxField = ParetoSearch.class.getDeclaredField("ctx");
        ctxField.setAccessible(true);
        Context ctx = (Context) ctxField.get(pareto);
        Field objsField = ParetoSearch.class.getDeclaredField("objectives");
        objsField.setAccessible(true);
        Object firstObj = ((List<?>) objsField.get(pareto)).getFirst();
        var scalarMethod = firstObj.getClass().getDeclaredMethod("scalar");
        scalarMethod.setAccessible(true);
        NumericEncoding.Scalar scalar = (NumericEncoding.Scalar) scalarMethod.invoke(firstObj);
        remaining.push();
        try {
            remaining.add(ctx.mkEq(scalar.value(), ctx.mkInt(value)));
            assertEquals(Status.SATISFIABLE, remaining.check());
            return remaining.getModel();
        } finally {
            remaining.pop();
        }
    }

    private static Z3Backend.Inconclusive runWithNativeOutcome(ParetoSearch.NativeStep step) throws Exception {
        var ir = ToIr.toIr(UNBOUNDED_MODEL);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var opts = new Z3Options(Map.of(), null, null, 100, 0, 10000, false, false, 0);
        try (var backend = new Z3Backend(ir, opts)) {
            ParetoSearch pareto = extractPareto(backend);
            pareto.setNativeStepForTest(step);
            return assertThrows(Z3Backend.Inconclusive.class, backend::nextInstance);
        }
    }

    @Test(timeout = 30000)
    public void unknownTimeoutSurfacesTimeoutContext() throws Exception {
        var err = runWithNativeOutcome(() -> ParetoSearch.NativeOutcome.ofStatus(Status.UNKNOWN, null, "canceled"));
        assertTrue(err.getMessage(), err.getMessage().contains("Pareto improvement limit reached"));
        assertTrue(err.getMessage(), err.getMessage().contains("native optimization earlier timed out"));
        assertTrue(err.getMessage(), err.getMessage().contains("UNKNOWN: canceled"));
        assertTrue(err.getMessage(), err.getMessage().contains("solver-check timeout=100 ms"));
        assertTrue(err.getMessage(), err.getMessage().contains("--timeout"));
    }

    @Test(timeout = 30000)
    public void z3ExceptionTimeoutAndNullMessageAreHandledCleanly() throws Exception {
        var timeoutErr = runWithNativeOutcome(() -> ParetoSearch.NativeOutcome.ofException("canceled"));
        assertTrue(timeoutErr.getMessage(), timeoutErr.getMessage().contains("Pareto improvement limit reached"));
        assertTrue(timeoutErr.getMessage(), timeoutErr.getMessage().contains("native optimization earlier timed out"));
        assertTrue(timeoutErr.getMessage(), timeoutErr.getMessage().contains("solver-check timeout=100 ms"));

        var nonTimeoutErr = runWithNativeOutcome(() -> ParetoSearch.NativeOutcome.ofException("internal optimize failure"));
        assertTrue(nonTimeoutErr.getMessage(), nonTimeoutErr.getMessage().contains("Pareto improvement limit reached"));
        assertTrue(nonTimeoutErr.getMessage(), nonTimeoutErr.getMessage().contains(
                "native optimization failed with Z3Exception: internal optimize failure"));
        assertFalse(nonTimeoutErr.getMessage(), nonTimeoutErr.getMessage().contains("native optimization earlier timed out"));

        // Null/blank Z3Exception message stays classified as Z3Exception (not UNKNOWN) with no trailing ": ".
        for (String msg : new String[]{null, "   "}) {
            var err = runWithNativeOutcome(() -> ParetoSearch.NativeOutcome.ofException(msg));
            assertTrue(err.getMessage(), err.getMessage().endsWith("; native optimization failed with Z3Exception"));
            assertFalse(err.getMessage(), err.getMessage().contains("returned UNKNOWN"));
        }
    }

    @Test(timeout = 30000)
    public void nonTimeoutUnknownAndNullModelSatisfiableSurfaceFallbackContext() throws Exception {
        var err = runWithNativeOutcome(() -> ParetoSearch.NativeOutcome.ofStatus(Status.UNKNOWN, null, "incomplete"));
        assertTrue(err.getMessage(), err.getMessage().contains("Pareto improvement limit reached"));
        assertTrue(err.getMessage(), err.getMessage().contains("native optimization returned UNKNOWN (incomplete)"));
        assertFalse(err.getMessage(), err.getMessage().contains("native optimization earlier timed out"));

        for (String reason : new String[]{null, "  "}) {
            var blankReason = runWithNativeOutcome(() -> ParetoSearch.NativeOutcome.ofStatus(Status.UNKNOWN, null, reason));
            assertTrue(blankReason.getMessage(), blankReason.getMessage().endsWith("; native optimization returned UNKNOWN"));
        }

        // SATISFIABLE with null model falls back safely and disables native search.
        var nullModel = runWithNativeOutcome(() -> ParetoSearch.NativeOutcome.ofStatus(Status.SATISFIABLE, null, "missing-model"));
        assertTrue(nullModel.getMessage(), nullModel.getMessage().contains("native optimization returned SATISFIABLE (missing-model)"));
    }

    @Test(timeout = 30000)
    public void suboptimalNativeCandidateSurfacesContextAndDisablesNativeRetry() throws Exception {
        var ir = ToIr.toIr(UNBOUNDED_MODEL);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var opts = new Z3Options(Map.of(), null, null, 100, 0, 10000, false, false, 0);

        try (var backend = new Z3Backend(ir, opts)) {
            ParetoSearch pareto = extractPareto(backend);
            Model suboptimal = grabSuboptimalModel(pareto, 0);
            AtomicInteger calls = new AtomicInteger();
            pareto.setNativeStepForTest(() -> {
                calls.incrementAndGet();
                return ParetoSearch.NativeOutcome.ofStatus(Status.SATISFIABLE, suboptimal, "canceled");
            });
            var timeoutErr = assertThrows(Z3Backend.Inconclusive.class, backend::nextInstance);
            assertTrue(timeoutErr.getMessage(), timeoutErr.getMessage().contains("native optimization earlier timed out"));
            assertTrue(timeoutErr.getMessage(), timeoutErr.getMessage().contains("UNKNOWN: canceled"));
            // Retrying nextInstance() after Inconclusive must NOT re-invoke the failed native step.
            var retryErr = assertThrows(Z3Backend.Inconclusive.class, backend::nextInstance);
            assertEquals(1, calls.get());
            assertTrue(retryErr.getMessage(), retryErr.getMessage().contains("native optimization earlier timed out"));
        }

        try (var backend = new Z3Backend(ir, opts)) {
            ParetoSearch pareto = extractPareto(backend);
            Model suboptimal = grabSuboptimalModel(pareto, 0);
            pareto.setNativeStepForTest(() -> ParetoSearch.NativeOutcome.ofStatus(Status.SATISFIABLE, suboptimal, "resource-limit"));
            var fallbackErr = assertThrows(Z3Backend.Inconclusive.class, backend::nextInstance);
            assertTrue(fallbackErr.getMessage(), fallbackErr.getMessage().contains("Pareto improvement limit reached"));
            assertTrue(fallbackErr.getMessage(), fallbackErr.getMessage().contains(
                    "native optimization returned SATISFIABLE with an uncertified candidate (resource-limit)"));
        }
    }

    @Test(timeout = 30000)
    public void guidedSearchStillCertifiesOptimumAfterNativeFallback() throws Exception {
        var ir = ToIr.toIr(BOUNDED_MODEL);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        var opts = new Z3Options(Map.of(), null, null, 100, 0, 10000, false, false, 32);
        try (var backend = new Z3Backend(ir, opts)) {
            ParetoSearch pareto = extractPareto(backend);
            pareto.setNativeStepForTest(() -> ParetoSearch.NativeOutcome.ofStatus(Status.UNKNOWN, null, "canceled"));
            var sol = backend.nextInstance();
            assertNotNull(sol);
            assertEquals(List.of(new ClaferModel.BigIntValue(BigInteger.TEN)), backend.objectiveValues());
            assertNull(backend.nextInstance());
        }
    }
}
