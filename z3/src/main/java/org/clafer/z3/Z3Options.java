package org.clafer.z3;

import java.math.BigInteger;
import java.util.Map;

/**
 * Explicit solver limits. Null integer endpoints mean unbounded on that side.
 *
 * @param chocoText each instance of a static model also has its text as Choco-solver prints it, for
 * {@code --moo} (see {@link ChocoText})
 */
public record Z3Options(Map<String, Long> scopes, BigInteger minInt, BigInteger maxInt,
        int timeoutMillis, int resourceLimit, int maxSlots, boolean useUids, boolean addTypes,
        int maxImprovementSteps, int traceLength, TemporalObjectivePolicy temporalObjectives, int encodingTimeoutMillis,
        boolean chocoText, int kInductionDepth) {
    public enum TemporalObjectivePolicy { REJECT, INITIAL, WORST }
    public static final int DEFAULT_OPTIMIZATION_TIMEOUT_MS = 10000;
    public static final Z3Options DEFAULT = new Z3Options(Map.of(), null, null, 0, 0, 10000, false, false);

    public Z3Options(Map<String, Long> scopes, BigInteger minInt, BigInteger maxInt,
            int timeoutMillis, int resourceLimit, int maxSlots, boolean useUids, boolean addTypes,
            int maxImprovementSteps, int traceLength, TemporalObjectivePolicy temporalObjectives, int encodingTimeoutMillis,
            boolean chocoText) {
        this(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes,
                maxImprovementSteps, traceLength, temporalObjectives, encodingTimeoutMillis, chocoText, 0);
    }

    public Z3Options(Map<String, Long> scopes, BigInteger minInt, BigInteger maxInt,
            int timeoutMillis, int resourceLimit, int maxSlots, boolean useUids, boolean addTypes,
            int maxImprovementSteps, int traceLength, TemporalObjectivePolicy temporalObjectives, int encodingTimeoutMillis) {
        this(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes,
                maxImprovementSteps, traceLength, temporalObjectives, encodingTimeoutMillis, false);
    }

    public Z3Options(Map<String, Long> scopes, BigInteger minInt, BigInteger maxInt,
            int timeoutMillis, int resourceLimit, int maxSlots, boolean useUids, boolean addTypes,
            int maxImprovementSteps, int traceLength) {
        this(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes,
                maxImprovementSteps, traceLength, TemporalObjectivePolicy.REJECT, 0);
    }

    public Z3Options(Map<String, Long> scopes, BigInteger minInt, BigInteger maxInt,
            int timeoutMillis, int resourceLimit, int maxSlots, boolean useUids, boolean addTypes) {
        this(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes, 256);
    }

    public Z3Options(Map<String, Long> scopes, BigInteger minInt, BigInteger maxInt,
            int timeoutMillis, int resourceLimit, int maxSlots, boolean useUids, boolean addTypes, int maxImprovementSteps) {
        this(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes, maxImprovementSteps, 0);
    }

    public Z3Options {
        java.util.Objects.requireNonNull(temporalObjectives);
        scopes = Map.copyOf(scopes);
        if (scopes.values().stream().anyMatch(n -> n < 0) || timeoutMillis < 0 || resourceLimit < 0 || maxSlots < 1 || maxImprovementSteps < 0 || traceLength < 0 || encodingTimeoutMillis < 0 || kInductionDepth < 0)
            throw new IllegalArgumentException("Scopes and solver limits must be nonnegative");
        if (minInt != null && maxInt != null && minInt.compareTo(maxInt) > 0)
            throw new IllegalArgumentException("The integer lower bound exceeds the upper bound");
    }

    public Z3Options withScopes(Map<String, Long> newScopes) {
        return new Z3Options(newScopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes,
                maxImprovementSteps, traceLength, temporalObjectives, encodingTimeoutMillis, chocoText, kInductionDepth);
    }

    public Z3Options withTraceLength(int newTraceLength) {
        return new Z3Options(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes,
                maxImprovementSteps, newTraceLength, temporalObjectives, encodingTimeoutMillis, chocoText, kInductionDepth);
    }

    public Z3Options withEncodingTimeoutMillis(int newEncodingTimeoutMillis) {
        return new Z3Options(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes,
                maxImprovementSteps, traceLength, temporalObjectives, newEncodingTimeoutMillis, chocoText, kInductionDepth);
    }

    public int effectiveOptimizationTimeoutMillis() {
        return timeoutMillis == 0 ? DEFAULT_OPTIMIZATION_TIMEOUT_MS : timeoutMillis;
    }

    public Z3Options withKInductionDepth(int newKInductionDepth) {
        return new Z3Options(scopes, minInt, maxInt, timeoutMillis, resourceLimit, maxSlots, useUids, addTypes,
                maxImprovementSteps, traceLength, temporalObjectives, encodingTimeoutMillis, chocoText, newKInductionDepth);
    }
}
