package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import java.util.function.Consumer;
import org.clafer.frontend.*;
import org.clafer.ig.*;
import org.clafer.z3.CandidateInvariantSynthesizer.LemmaTemplate;
import org.clafer.z3.SafetyAssertionCompiler.CompiledAssertion;
import org.clafer.z3.SafetyAssertionCompiler.Monitor;
import org.clafer.z3.Z3Backend.FeasibilityResult;
import org.clafer.z3.Z3Backend.FeasibilityStatus;
import org.clafer.z3.Z3Backend.InductionResult;
import org.clafer.z3.Z3Backend.InductionStatus;

/**
 * SMV/Kind 2-style unbounded k-induction engine over Clafer's Z3 symbolic transition system
 * ({@link TemporalTester} + {@link SafetyAssertionCompiler}), strengthened with:
 * <ul>
 *   <li><b>Simultaneous k-induction</b> across all model assertions (Houdini subset fixpoint so
 *       mutually inductive assertions prove each other without being poisoned by false assertions),</li>
 *   <li><b>Lightweight 1-inductive candidate invariant synthesis</b> ({@link CandidateInvariantSynthesizer})
 *       triggered lazily when plain {@code k = 1} does not immediately prove, and</li>
 *   <li><b>Z3 Spacer CHC (IC3/PDR) fallback</b> ({@link SpacerChcChecker}) for assertions that pass
 *       BMC through {@code maxDepth} yet require non-template inductive invariants.</li>
 * </ul>
 *
 * <p>Implements the soundness contract in {@code clafer-semantics}:
 * <ul>
 *   <li>Splits strict {@code Defined} and signed {@code Truth} checks
 *       ({@code kInduction_proves_assertion_split}), strengthening {@code Truth} with already-proved
 *       {@code Defined} and proved lemmas ({@code kInduction_strengthened}).</li>
 *   <li>Uses observational simple paths ({@code SimpleStepObs} / {@code ObsCongruence}) that
 *       canonicalize absent-slot reference values and track captured-{@code previous} history.</li>
 *   <li>Detects multi-step model/scenario impossibility via {@code NoInitPath k}
 *       ({@code compiled_scenario_impossible}) and finite-state {@code l2s} emptiness via
 *       {@link L2SChecker#checkModelFeasibility}, reporting {@link InductionStatus#VACUOUS} when
 *       emptiness is proved and marking {@link InductionResult#traceEstablished()} {@code false}
 *       whenever neither a certified infinite model trace nor emptiness could be established.</li>
 *   <li>Handles declarative dead ends via forward-viability lookahead; certified
 *       {@code COUNTEREXAMPLE} / {@code UNDEFINED} results require either
 *       {@link TemporalTester#exactSafetyModel} ({@code IsPositiveSafety}) with a
 *       {@code LassoSuffix} witness or a fair {@code l2s} Büchi lasso.</li>
 * </ul>
 */
final class KInductionChecker {
    private enum PhaseOutcome { PROVED, VACUOUS_NO_RUN, CERTIFIED_FAIL, UNCONFIRMED_FAIL, INCONCLUSIVE }

    private record SafetyProbeResult(
            FeasibilityResult feasibility,
            int checkedThrough,
            boolean timedOutAtFullTimeout) {}

    private record PhaseResult(
            PhaseOutcome outcome,
            int depth,
            Solution.Trace certifiedTrace,
            List<ClaferModel> prefixStates,
            String detail) {}

    private final class HoudiniCache {
        private List<LemmaTemplate> lemmas;

        boolean hasRun() { return lemmas != null; }
        List<LemmaTemplate> current() { return lemmas == null ? List.of() : lemmas; }

        List<LemmaTemplate> synthesizeIfNeeded() {
            if (lemmas == null) {
                lemmas = new CandidateInvariantSynthesizer(source, core, lowering, options, low, high).synthesize();
            }
            return lemmas;
        }
    }

    private final ToIr.Result source;
    private final Ir.Model core;
    private final GuardedLowering lowering;
    private final Z3Options options;
    private final BigInteger low;
    private final BigInteger high;
    private final Sugarer.Naming naming;
    private final boolean strengtheningEnabled;

    KInductionChecker(ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            Z3Options options, BigInteger low, BigInteger high, Sugarer.Naming naming) {
        this(source, core, lowering, options, low, high, naming, true);
    }

    KInductionChecker(ToIr.Result source, Ir.Model core, GuardedLowering lowering,
            Z3Options options, BigInteger low, BigInteger high, Sugarer.Naming naming,
            boolean strengtheningEnabled) {
        this.source = source;
        this.core = core;
        this.lowering = lowering;
        this.options = options;
        this.low = low;
        this.high = high;
        this.naming = naming;
        this.strengtheningEnabled = strengtheningEnabled;
    }

    /**
     * Checks {@code NoInitPath k} for {@code k = 0 .. maxDepth}. Returns the smallest horizon
     * {@code k} with no initial path of length {@code k} (proving no infinite trace satisfies
     * the model), or {@link OptionalInt#empty()} if an initial path exists at every depth up to
     * {@code maxDepth}.
     */
    OptionalInt proveNoInfiniteTrace(int maxDepth) {
        if (maxDepth < 0) throw new IllegalArgumentException("maxDepth must be nonnegative");
        try (var budget = EncodingBudget.start(options.encodingTimeoutMillis())) {
            for (int k = 0; k <= maxDepth; k++) {
                try (Context ctx = new Context()) {
                    TemporalTester tester = buildTester(ctx, k, true);
                    Solver solver = newSolver(ctx);
                    tester.assertModel(solver);
                    if (!checkSat(solver)) return OptionalInt.of(k);
                }
            }
            return OptionalInt.empty();
        }
    }

    /**
     * Checks unbounded temporal model feasibility directly without compiling or checking any
     * {@code assert} blocks in the model. Unlike {@link #checkAssertions}, this entry point does
     * not run the short capped upfront probe: every step uses the full per-query {@code --timeout}
     * (default 10,000 ms) under the shared {@code --z3-encoding-timeout} budget, and every
     * {@link FeasibilityStatus#HAS_RUN} result decodes its certified infinite {@link Solution.Trace}
     * witness.
     */
    FeasibilityResult checkModelFeasibility(int maxDepth) {
        if (maxDepth < 1) throw new IllegalArgumentException("maxDepth must be at least 1");
        try (var budget = EncodingBudget.start(options.encodingTimeoutMillis())) {
            HoudiniCache houdiniCache = new HoudiniCache();
            L2SChecker.StrengtheningProvider l2sStrengthening = new L2SChecker.StrengtheningProvider() {
                @Override public List<LemmaTemplate> currentHoudiniLemmas() { return houdiniCache.current(); }
                @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() {
                    return strengtheningEnabled ? houdiniCache.synthesizeIfNeeded() : List.of();
                }
                @Override public boolean houdiniHasRun() { return !strengtheningEnabled || houdiniCache.hasRun(); }
                @Override public List<Ir.Assertion> provedDefined() { return List.of(); }
                @Override public List<Ir.Assertion> provedTruth() { return List.of(); }
            };
            return checkSafetyModelFeasibility(1, false, true, maxDepth, maxDepth, null, l2sStrengthening, true);
        }
    }

    InductionResult checkAssertion(Ir.Assertion assertion, int maxDepth, int maxSuffixLength) {
        return checkAssertions(List.of(assertion), maxDepth, maxSuffixLength).getFirst();
    }

    /**
     * Checks all given assertions together, sharing proved definedness/truth invariants,
     * simultaneous k-induction (mutual lemmas), Houdini 1-inductive candidate invariants,
     * and Z3 Spacer CHC escalation.
     */
    List<InductionResult> checkAssertions(List<Ir.Assertion> assertions, int maxDepth, int maxSuffixLength) {
        return checkAssertions(assertions, maxDepth, maxSuffixLength, null);
    }

    /** Reports proved/certified outcomes promptly, then any feasibility refinements and final outcomes. */
    List<InductionResult> checkAssertions(List<Ir.Assertion> assertions, int maxDepth, int maxSuffixLength,
            Consumer<InductionResult> listener) {
        if (maxDepth < 1) throw new IllegalArgumentException("k-induction maxDepth must be at least 1");
        if (maxSuffixLength < 0) throw new IllegalArgumentException("maxSuffixLength must be nonnegative");
        if (assertions.isEmpty()) return List.of();

        int certDepth = Math.max(maxDepth, maxSuffixLength);
        int upfrontDepth = maxSuffixLength == 0 ? 1 : Math.max(1, Math.min(Math.min(certDepth, maxSuffixLength), 4));
        int n = assertions.size();
        String[] defUnsupported = new String[n];
        String[] truthUnsupported = new String[n];
        boolean[] defEdge = new boolean[n];
        boolean[] truthEdge = new boolean[n];
        boolean modelExactSafety = true;
        PhaseResult[] defResults = new PhaseResult[n];
        PhaseResult[] truthResults = new PhaseResult[n];
        String[] l2sInconclusiveNote = new String[n];
        String budgetError = null;
        FeasibilityResult[] modelFeasibility = { FeasibilityResult.unknown(0,
                "model trace existence was not established") };
        InductionResult[] reported = new InductionResult[n];
        Runnable progress = () -> {
            if (listener == null) return;
            FeasibilityResult feasibility = modelFeasibility[0];
            if (feasibility.status() == FeasibilityStatus.UNKNOWN) {
                FeasibilityResult inferred = inferFeasibilityFromPhases(defResults, truthResults);
                if (inferred != null) feasibility = inferred;
            }
            reportResults(assembleResults(assertions, defResults, truthResults, defUnsupported,
                    truthUnsupported, l2sInconclusiveNote, null, feasibility), reported, listener, false);
        };

        try (var budget = EncodingBudget.start(options.encodingTimeoutMillis())) {
            try {
                // Preflight classification at horizon 1 so unsupported constructs fail fast & cleanly.
                try (Context ctx = new Context()) {
                    TemporalTester preflight = buildTester(ctx, 1, true);
                    modelExactSafety = preflight.exactSafetyModel;
                    SafetyAssertionCompiler compiler = new SafetyAssertionCompiler(preflight);
                    for (int i = 0; i < n; i++) {
                        CompiledAssertion compiled = compiler.compile(assertions.get(i));
                        defUnsupported[i] = compiled.definedUnsupported();
                        truthUnsupported[i] = compiled.truthUnsupported();
                        defEdge[i] = compiled.defined() != null && compiled.defined().oneStepEdge();
                        truthEdge[i] = compiled.truth() != null && compiled.truth().oneStepEdge();
                    }
                } catch (UnsupportedModel u) {
                    List<InductionResult> out = new ArrayList<>(n);
                    String msg = "unsupported construct for k-induction: " + u.getMessage();
                    for (Ir.Assertion a : assertions)
                        out.add(new InductionResult(a, InductionStatus.INCONCLUSIVE, 0, null, List.of(), msg));
                    reportResults(out, reported, listener, true);
                    return List.copyOf(out);
                }

                HoudiniCache houdiniCache = new HoudiniCache();
                L2SChecker l2s = null;
                List<Ir.Assertion> provedDefined = new ArrayList<>();
                List<Ir.Assertion> provedTruth = new ArrayList<>();
                L2SChecker.StrengtheningProvider l2sStrengthening = new L2SChecker.StrengtheningProvider() {
                    @Override public List<LemmaTemplate> currentHoudiniLemmas() { return houdiniCache.current(); }
                    @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return houdiniCache.synthesizeIfNeeded(); }
                    @Override public boolean houdiniHasRun() { return houdiniCache.hasRun(); }
                    @Override public List<Ir.Assertion> provedDefined() { return provedDefined; }
                    @Override public List<Ir.Assertion> provedTruth() { return provedTruth; }
                };

                // Quick upfront bounded trace-existence probe (NoInitPath + short lasso only, no Step/Spacer):
                // capped to a short budget so it cannot consume --z3-encoding-timeout before proofs run,
                // certifies common satisfiable models before proofs stream so each proof prints once without
                // the trace-existence qualifier, and short-circuits immediately on shallow NoInitPath.
                int safetyCheckedThrough = -1;
                boolean safetyTimedOutAtFullTimeout = false;
                if (modelExactSafety) {
                    SafetyProbeResult probe = checkSafetyModelFeasibilityBounded(upfrontDepth);
                    modelFeasibility[0] = probe.feasibility();
                    safetyCheckedThrough = probe.checkedThrough();
                    safetyTimedOutAtFullTimeout = probe.timedOutAtFullTimeout();
                } else if (strengtheningEnabled) {
                    l2s = new L2SChecker(source, core, lowering, options, low, high, naming, l2sStrengthening);
                    modelFeasibility[0] = l2s.checkModelFeasibilityBounded(upfrontDepth);
                }

                if (modelFeasibility[0].status() != FeasibilityStatus.NO_RUN) {
                    // Stage A: Strict Definedness across all supported assertions.
                    List<Integer> activeDef = new ArrayList<>();
                    for (int i = 0; i < n; i++) if (defUnsupported[i] == null) activeDef.add(i);
                    runPhase(assertions, activeDef, true, defEdge, provedDefined, provedTruth,
                            houdiniCache, maxDepth, maxSuffixLength, defResults, progress);

                    // Stage A l2s escalation: handle definedness for assertions outside deterministic safety
                    // duality or unconfirmed/inconclusive definedness under models with dropped fairness.
                    if (strengtheningEnabled) {
                        for (int i = 0; i < n; i++) {
                            EncodingBudget.check();
                            boolean needsL2sDef = defUnsupported[i] != null
                                    || (!modelExactSafety && defResults[i] != null
                                        && (defResults[i].outcome() == PhaseOutcome.UNCONFIRMED_FAIL
                                            || defResults[i].outcome() == PhaseOutcome.INCONCLUSIVE));
                            if (!needsL2sDef) continue;
                            if (l2s == null) l2s = new L2SChecker(source, core, lowering, options, low, high, naming, l2sStrengthening);
                            L2SChecker.Result lr = l2s.check(assertions.get(i), true, maxDepth, certDepth);
                            if (lr.outcome() == L2SChecker.Outcome.PROVED) {
                                defResults[i] = new PhaseResult(PhaseOutcome.PROVED, lr.depth(), null, List.of(), lr.detail());
                                defUnsupported[i] = null;
                                provedDefined.add(assertions.get(i));
                            } else if (lr.outcome() == L2SChecker.Outcome.VACUOUS_NO_RUN) {
                                defResults[i] = new PhaseResult(PhaseOutcome.VACUOUS_NO_RUN, lr.depth(), null, List.of(), lr.detail());
                                defUnsupported[i] = null;
                            } else if (lr.outcome() == L2SChecker.Outcome.CERTIFIED_FAIL) {
                                defResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, lr.depth(),
                                        lr.certifiedTrace(), List.of(), lr.detail());
                                defUnsupported[i] = null;
                            }
                            progress.run();
                        }
                    }

                    // Stage B: Signed Truth across all assertions whose Definedness was proved.
                    List<Integer> activeTruth = new ArrayList<>();
                    for (int i = 0; i < n; i++) {
                        if (defResults[i] != null && defResults[i].outcome() == PhaseOutcome.PROVED
                                && truthUnsupported[i] == null) {
                            activeTruth.add(i);
                        }
                    }
                    runPhase(assertions, activeTruth, false, truthEdge, provedDefined, provedTruth,
                            houdiniCache, maxDepth, maxSuffixLength, truthResults, progress);

                    // Stage B l2s escalation: full LTL / liveness assertions (F, U, G F, F G, -->>)
                    // and fairness-dependent safety properties when the model contains dropped Büchi fairness.
                    if (strengtheningEnabled) {
                        for (int i = 0; i < n; i++) {
                            EncodingBudget.check();
                            if (defResults[i] == null || defResults[i].outcome() != PhaseOutcome.PROVED) continue;
                            boolean needsL2sTruth = truthUnsupported[i] != null
                                    || (!modelExactSafety && truthResults[i] != null
                                        && (truthResults[i].outcome() == PhaseOutcome.UNCONFIRMED_FAIL
                                            || truthResults[i].outcome() == PhaseOutcome.INCONCLUSIVE));
                            if (!needsL2sTruth) continue;
                            if (l2s == null) l2s = new L2SChecker(source, core, lowering, options, low, high, naming, l2sStrengthening);
                            L2SChecker.Result lr = l2s.check(assertions.get(i), false, maxDepth, certDepth);
                            switch (lr.outcome()) {
                                case PROVED -> {
                                    truthResults[i] = new PhaseResult(PhaseOutcome.PROVED, lr.depth(), null, List.of(), lr.detail());
                                    truthUnsupported[i] = null;
                                    provedTruth.add(assertions.get(i));
                                }
                                case VACUOUS_NO_RUN -> {
                                    truthResults[i] = new PhaseResult(PhaseOutcome.VACUOUS_NO_RUN, lr.depth(), null, List.of(), lr.detail());
                                    truthUnsupported[i] = null;
                                }
                                case CERTIFIED_FAIL -> {
                                    truthResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, lr.depth(),
                                            lr.certifiedTrace(), List.of(), lr.detail());
                                    truthUnsupported[i] = null;
                                }
                                case INCONCLUSIVE -> l2sInconclusiveNote[i] = lr.detail();
                            }
                            progress.run();
                        }
                    }

                    // Determine whether the model itself has an infinite trace whenever neither the upfront
                    // probe nor any assertion already established emptiness (NoInitPath) or a certified trace.
                    if (modelFeasibility[0].status() == FeasibilityStatus.UNKNOWN) {
                        FeasibilityResult existing = inferFeasibilityFromPhases(defResults, truthResults);
                        if (existing != null) {
                            modelFeasibility[0] = existing;
                        } else if (modelExactSafety) {
                            modelFeasibility[0] = checkSafetyModelFeasibility(
                                    Math.max(1, safetyCheckedThrough + 1), safetyTimedOutAtFullTimeout,
                                    safetyCheckedThrough < 0, maxDepth, certDepth, l2s, l2sStrengthening, false);
                        } else if (strengtheningEnabled) {
                            if (l2s == null) l2s = new L2SChecker(source, core, lowering, options, low, high, naming, l2sStrengthening);
                            modelFeasibility[0] = l2s.checkModelFeasibility(maxDepth, certDepth);
                        }
                    }
                }
            } catch (Z3Backend.Inconclusive inc) {
                // Preserve every assertion already decided before the timeout; only undecided entries
                // fall back to INCONCLUSIVE below.
                budgetError = inc.getMessage();
            }
        }

        if (modelFeasibility[0].status() == FeasibilityStatus.UNKNOWN) {
            FeasibilityResult existing = inferFeasibilityFromPhases(defResults, truthResults);
            if (existing != null) modelFeasibility[0] = existing;
        }
        List<InductionResult> results = assembleResults(assertions, defResults, truthResults,
                defUnsupported, truthUnsupported, l2sInconclusiveNote, budgetError, modelFeasibility[0]);
        reportResults(results, reported, listener, true);
        return results;
    }

    private static void reportResults(List<InductionResult> results, InductionResult[] reported,
            Consumer<InductionResult> listener, boolean complete) {
        if (listener == null) return;
        for (int i = 0; i < results.size(); i++) {
            InductionResult result = results.get(i);
            // Unconfirmed failures and inconclusive phases may still be resolved by l2s.
            boolean decided = switch (result.status()) {
                case PROVED, VACUOUS, COUNTEREXAMPLE, UNDEFINED -> true;
                default -> false;
            };
            if ((complete || decided) && !result.equals(reported[i])) {
                reported[i] = result;
                listener.accept(result);
            }
        }
    }

    private static List<InductionResult> assembleResults(List<Ir.Assertion> assertions,
            PhaseResult[] defResults, PhaseResult[] truthResults, String[] defUnsupported,
            String[] truthUnsupported, String[] l2sInconclusiveNote, String budgetError,
            FeasibilityResult modelFeasibility) {
        int n = assertions.size();
        boolean modelVacuous = modelFeasibility.status() == FeasibilityStatus.NO_RUN;
        boolean modelTraceEstablished = modelFeasibility.status() == FeasibilityStatus.HAS_RUN;

        // Assemble per-assertion results preserving original order and all already-decided outcomes.
        List<InductionResult> out = new ArrayList<>(n);
        for (int i = 0; i < n; i++) {
            Ir.Assertion a = assertions.get(i);
            PhaseResult defRes = defResults[i];
            if (defRes == null) {
                if (modelVacuous) {
                    out.add(new InductionResult(a, InductionStatus.VACUOUS, modelFeasibility.depth(),
                            null, List.of(), modelFeasibility.detail(), false));
                } else if (defUnsupported[i] != null) {
                    out.add(new InductionResult(a, InductionStatus.INCONCLUSIVE, 0, null, List.of(),
                            "definedness check unsupported: " + defUnsupported[i], modelTraceEstablished));
                } else {
                    out.add(new InductionResult(a, InductionStatus.INCONCLUSIVE, 0, null, List.of(),
                            budgetError != null ? budgetError : "definedness check did not complete",
                            modelTraceEstablished));
                }
                continue;
            }
            switch (defRes.outcome()) {
                case VACUOUS_NO_RUN -> {
                    out.add(new InductionResult(a, InductionStatus.VACUOUS, defRes.depth(), null, List.of(),
                            defRes.detail(), false));
                    continue;
                }
                case CERTIFIED_FAIL -> {
                    out.add(new InductionResult(a, InductionStatus.UNDEFINED, defRes.depth(),
                            defRes.certifiedTrace(), List.of(), defRes.detail(), true));
                    continue;
                }
                case UNCONFIRMED_FAIL -> {
                    if (modelVacuous) {
                        out.add(new InductionResult(a, InductionStatus.VACUOUS, modelFeasibility.depth(),
                                null, List.of(), modelFeasibility.detail(), false));
                    } else {
                        out.add(new InductionResult(a, InductionStatus.UNCONFIRMED_UNDEFINED, defRes.depth(),
                                null, defRes.prefixStates(), defRes.detail(), modelTraceEstablished));
                    }
                    continue;
                }
                case INCONCLUSIVE -> {
                    if (modelVacuous) {
                        out.add(new InductionResult(a, InductionStatus.VACUOUS, modelFeasibility.depth(),
                                null, List.of(), modelFeasibility.detail(), false));
                    } else {
                        out.add(new InductionResult(a, InductionStatus.INCONCLUSIVE, defRes.depth(), null, List.of(),
                                "definedness inconclusive: " + defRes.detail(), modelTraceEstablished));
                    }
                    continue;
                }
                case PROVED -> { /* proceed to Truth */ }
            }
            PhaseResult truthRes = truthResults[i];
            if (truthRes == null) {
                if (modelVacuous) {
                    out.add(new InductionResult(a, InductionStatus.VACUOUS, modelFeasibility.depth(),
                            null, List.of(), modelFeasibility.detail(), false));
                } else if (truthUnsupported[i] != null) {
                    String extra = l2sInconclusiveNote[i] != null ? "; " + l2sInconclusiveNote[i]
                            : (budgetError != null ? "; " + budgetError : "");
                    out.add(new InductionResult(a, InductionStatus.INCONCLUSIVE, defRes.depth(), null, List.of(),
                            "definedness proved (k=" + defRes.depth() + "), but " + truthUnsupported[i] + extra,
                            modelTraceEstablished));
                } else {
                    out.add(new InductionResult(a, InductionStatus.INCONCLUSIVE, defRes.depth(), null, List.of(),
                            "definedness proved (k=" + defRes.depth() + "), but "
                                    + (budgetError != null ? budgetError : "truth check did not complete"),
                            modelTraceEstablished));
                }
                continue;
            }
            out.add(switch (truthRes.outcome()) {
                case PROVED -> modelVacuous
                        ? new InductionResult(a, InductionStatus.VACUOUS,
                                modelFeasibility.depth(), null, List.of(), modelFeasibility.detail(), false)
                        : new InductionResult(a, InductionStatus.PROVED,
                                Math.max(defRes.depth(), truthRes.depth()), null, List.of(),
                                "definedness " + defRes.detail() + ", truth " + truthRes.detail(),
                                modelTraceEstablished);
                case VACUOUS_NO_RUN -> new InductionResult(a, InductionStatus.VACUOUS,
                        truthRes.depth(), null, List.of(), truthRes.detail(), false);
                case CERTIFIED_FAIL -> new InductionResult(a, InductionStatus.COUNTEREXAMPLE,
                        truthRes.depth(), truthRes.certifiedTrace(), List.of(), truthRes.detail(), true);
                case UNCONFIRMED_FAIL -> modelVacuous
                        ? new InductionResult(a, InductionStatus.VACUOUS,
                                modelFeasibility.depth(), null, List.of(), modelFeasibility.detail(), false)
                        : new InductionResult(a, InductionStatus.UNCONFIRMED_COUNTEREXAMPLE,
                                truthRes.depth(), null, truthRes.prefixStates(), truthRes.detail(),
                                modelTraceEstablished);
                case INCONCLUSIVE -> modelVacuous
                        ? new InductionResult(a, InductionStatus.VACUOUS,
                                modelFeasibility.depth(), null, List.of(), modelFeasibility.detail(), false)
                        : new InductionResult(a, InductionStatus.INCONCLUSIVE,
                                truthRes.depth(), null, List.of(), truthRes.detail(), modelTraceEstablished);
            });
        }
        return List.copyOf(out);
    }

    private static FeasibilityResult inferFeasibilityFromPhases(PhaseResult[] defResults, PhaseResult[] truthResults) {
        PhaseResult certified = null;
        for (int i = 0; i < defResults.length; i++) {
            for (PhaseResult r : new PhaseResult[]{defResults[i], truthResults[i]}) {
                if (r == null) continue;
                if (r.outcome() == PhaseOutcome.VACUOUS_NO_RUN) {
                    return FeasibilityResult.noRun(r.depth(), r.detail());
                }
                if (r.outcome() == PhaseOutcome.CERTIFIED_FAIL && certified == null) {
                    certified = r;
                }
            }
        }
        return certified == null ? null
                : FeasibilityResult.hasRun(certified.depth(), certified.certifiedTrace(), certified.detail());
    }

    /**
     * Bounded upfront safety-model feasibility probe: checks only {@code NoInitPath(0)} and
     * {@code NoInitPath} + lasso closure for {@code k = 1 .. endK} under a short total and
     * per-query time cap, without invoking {@code l2s} or Spacer CHC. Stops at the first
     * {@link Z3Backend.Inconclusive} and reports the last depth that completed cleanly.
     */
    private SafetyProbeResult checkSafetyModelFeasibilityBounded(int endK) {
        int probeBudgetMs = TemporalTester.upfrontProbeBudgetMillis();
        if (probeBudgetMs <= 0) {
            return new SafetyProbeResult(
                    FeasibilityResult.unknown(0, "upfront feasibility probe skipped (tight encoding budget)"),
                    -1, false);
        }
        int fullTimeout = TemporalTester.effectiveTimeoutMillis(
                options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, 0);
        int checkedThrough = -1;
        boolean inFullTimeoutQuery = false;
        try (var probeBudget = EncodingBudget.start(probeBudgetMs)) {
            // Check NoInitPath(0) first so impossible initial states report at horizon 0.
            EncodingBudget.check();
            try (Context ctx = new Context()) {
                TemporalTester tester = buildTester(ctx, 0, true);
                if (!tester.exactSafetyModel) {
                    return new SafetyProbeResult(
                            FeasibilityResult.unknown(0, "model contains liveness/fairness constraints"),
                            checkedThrough, false);
                }
                int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                if (qTimeout <= 0) {
                    return new SafetyProbeResult(
                            FeasibilityResult.unknown(0, "upfront feasibility probe budget reached"),
                            checkedThrough, false);
                }
                Solver solver = TemporalTester.newSolver(
                        ctx, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                tester.assertModel(solver);
                inFullTimeoutQuery = qTimeout >= fullTimeout;
                boolean hasInit = TemporalTester.checkSat(
                        solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                inFullTimeoutQuery = false;
                if (!hasInit) {
                    return new SafetyProbeResult(
                            FeasibilityResult.noRun(0,
                                    "model has no infinite trace (NoInitPath at horizon 0)"),
                            0, false);
                }
                checkedThrough = 0;
            }

            for (int k = 1; k <= endK; k++) {
                EncodingBudget.check();
                try (Context ctx = new Context()) {
                    TemporalTester tester = buildTester(ctx, k, true);
                    if (!tester.exactSafetyModel) {
                        return new SafetyProbeResult(
                                FeasibilityResult.unknown(k, "model contains liveness/fairness constraints"),
                                checkedThrough, false);
                    }
                    int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                    if (qTimeout <= 0) {
                        return new SafetyProbeResult(
                                FeasibilityResult.unknown(checkedThrough, "upfront feasibility probe budget reached"),
                                checkedThrough, false);
                    }
                    Solver solver = TemporalTester.newSolver(
                            ctx, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                    tester.assertModelUpTo(solver, k - 1);

                    List<BoolExpr> loopChoices = new ArrayList<>(k);
                    for (int loop = 0; loop < k; loop++) {
                        loopChoices.add(tester.sameObservableState(k, loop, List.of()));
                    }
                    BoolExpr anyLoop = tester.any(loopChoices);
                    if (!anyLoop.isFalse()) {
                        qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                        if (qTimeout <= 0) {
                            return new SafetyProbeResult(
                                    FeasibilityResult.unknown(checkedThrough,
                                            "upfront feasibility probe budget reached"),
                                    checkedThrough, false);
                        }
                        TemporalTester.configureSolver(
                                ctx, solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        solver.push();
                        solver.add(anyLoop);
                        inFullTimeoutQuery = qTimeout >= fullTimeout;
                        boolean hasLasso = TemporalTester.checkSat(
                                solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        inFullTimeoutQuery = false;
                        if (hasLasso) {
                            return new SafetyProbeResult(
                                    FeasibilityResult.hasRun(k - 1, null,
                                            "certified infinite model lasso (cycle closed at step " + k + ")"),
                                    k, false);
                        }
                        solver.pop();
                    }

                    qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                    if (qTimeout <= 0) {
                        return new SafetyProbeResult(
                                FeasibilityResult.unknown(checkedThrough, "upfront feasibility probe budget reached"),
                                checkedThrough, false);
                    }
                    TemporalTester.configureSolver(
                            ctx, solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                    for (BoolExpr c : tester.outClauses(k)) solver.add(c);
                    inFullTimeoutQuery = qTimeout >= fullTimeout;
                    boolean hasPath = TemporalTester.checkSat(
                            solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                    inFullTimeoutQuery = false;
                    if (!hasPath) {
                        return new SafetyProbeResult(
                                FeasibilityResult.noRun(k,
                                        "model has no infinite trace (NoInitPath at horizon " + k + ")"),
                                k, false);
                    }
                    checkedThrough = k;
                }
            }
            return new SafetyProbeResult(
                    FeasibilityResult.unknown(endK,
                            "no certified model lasso found within depth " + endK),
                    checkedThrough, false);
        } catch (Z3Backend.Inconclusive e) {
            if (Thread.currentThread().isInterrupted()) throw e;
            return new SafetyProbeResult(
                    FeasibilityResult.unknown(Math.max(0, checkedThrough), e.getMessage()),
                    checkedThrough, inFullTimeoutQuery);
        } catch (UnsupportedModel e) {
            return new SafetyProbeResult(
                    FeasibilityResult.unknown(Math.max(0, checkedThrough), e.getMessage()),
                    checkedThrough, false);
        }
    }

    /**
     * Checks trace existence for a temporal model: optionally checks {@code NoInitPath(0)} when
     * {@code checkInit0} is true (delegating fair models to {@link L2SChecker#checkModelFeasibility}
     * with horizon 0 marked checked), then for {@code IsPositiveSafety} models searches for a
     * certified infinite model lasso (decoding its {@link Solution.Trace} witness when
     * {@code decodeWitness} is true) or {@code NoInitPath(k)} from {@code startK} up to
     * {@code certDepth} (skipped when the upfront probe already timed out at the full per-query
     * timeout), falling back to finite-state {@code l2s} Spacer CHC for emptiness beyond
     * {@code certDepth}. Any timeout or unsupported construct yields {@link FeasibilityStatus#UNKNOWN}
     * without discarding already-proved assertions.
     */
    private FeasibilityResult checkSafetyModelFeasibility(int startK, boolean skipLassoLoop,
            boolean checkInit0, int maxDepth, int certDepth, L2SChecker existingL2s,
            L2SChecker.StrengtheningProvider l2sStrengthening, boolean decodeWitness) {
        int currentDepth = Math.max(0, startK - 1);
        boolean init0Checked = !checkInit0;
        try {
            if (!skipLassoLoop) {
                if (checkInit0) {
                    currentDepth = 0;
                    EncodingBudget.check();
                    boolean exactAt0;
                    try (Context ctx = new Context()) {
                        TemporalTester t0 = buildTester(ctx, 0, true);
                        exactAt0 = t0.exactSafetyModel;
                        Solver s0 = newSolver(ctx);
                        t0.assertModel(s0);
                        if (!checkSat(s0)) {
                            return FeasibilityResult.noRun(0,
                                    "model has no infinite trace (NoInitPath at horizon 0)");
                        }
                    }
                    init0Checked = true;
                    if (!exactAt0) {
                        if (!strengtheningEnabled) {
                            return FeasibilityResult.unknown(0,
                                    "model contains liveness/fairness constraints");
                        }
                        L2SChecker l2s = existingL2s != null ? existingL2s
                                : new L2SChecker(source, core, lowering, options, low, high, naming, l2sStrengthening);
                        l2s.noteModelBaseCheckedThrough(0);
                        return l2s.checkModelFeasibility(maxDepth, certDepth);
                    }
                }

                for (int k = startK; k <= certDepth; k++) {
                    currentDepth = k;
                    EncodingBudget.check();
                    boolean fallbackToL2s = false;
                    try (Context ctx = new Context()) {
                        TemporalTester tester = buildTester(ctx, k, true);
                        if (!tester.exactSafetyModel) {
                            if (!strengtheningEnabled) {
                                return FeasibilityResult.unknown(k,
                                        "model contains liveness/fairness constraints");
                            }
                            fallbackToL2s = true;
                        } else {
                            Solver solver = newSolver(ctx);
                            tester.assertModelUpTo(solver, k - 1);

                            List<BoolExpr> backEdges = new ArrayList<>(k);
                            boolean hasPossibleLoop = false;
                            for (int loop = 0; loop < k; loop++) {
                                BoolExpr backEdge = tester.sameObservableState(k, loop, List.of());
                                backEdges.add(backEdge);
                                if (!backEdge.isFalse()) hasPossibleLoop = true;
                            }
                            if (hasPossibleLoop) {
                                solver.push();
                                try {
                                    if (!decodeWitness) {
                                        solver.add(tester.any(backEdges));
                                        if (checkSat(solver)) {
                                            return FeasibilityResult.hasRun(k - 1, null,
                                                    "certified infinite model lasso (cycle closed at step " + k + ")");
                                        }
                                    } else {
                                        List<BoolExpr> loopChoices = new ArrayList<>(k);
                                        BoolExpr[] loopVars = new BoolExpr[k];
                                        for (int loop = 0; loop < k; loop++) {
                                            BoolExpr backEdge = backEdges.get(loop);
                                            if (!backEdge.isFalse()) {
                                                loopVars[loop] = ctx.mkBoolConst("feasLoop!" + loop);
                                                solver.add(ctx.mkImplies(loopVars[loop], backEdge));
                                                loopChoices.add(loopVars[loop]);
                                            }
                                        }
                                        solver.add(tester.any(loopChoices));
                                        if (checkSat(solver)) {
                                            Model model = solver.getModel();
                                            int chosenLoop = -1;
                                            for (int loop = 0; loop < k; loop++) {
                                                if (loopVars[loop] != null && model.eval(loopVars[loop], true).isTrue()) {
                                                    chosenLoop = loop;
                                                    break;
                                                }
                                            }
                                            if (chosenLoop < 0) {
                                                throw new IllegalStateException("Certified lasso model did not select a loop target");
                                            }
                                            List<ClaferModel> rawStates = tester.decodePrefix(model, k - 1);
                                            Solution.Trace witness = new Solution.Trace(Sugarer.sugarStates(naming, rawStates), chosenLoop);
                                            return FeasibilityResult.hasRun(k - 1, witness,
                                                    "certified infinite model lasso (cycle closed at step " + k
                                                            + ", loop=" + chosenLoop + ")");
                                        }
                                    }
                                } finally {
                                    solver.pop();
                                }
                            }

                            for (BoolExpr c : tester.outClauses(k)) solver.add(c);
                            if (!checkSat(solver)) {
                                return FeasibilityResult.noRun(k,
                                        "model has no infinite trace (NoInitPath at horizon " + k + ")");
                            }
                        }
                    }
                    if (fallbackToL2s) {
                        L2SChecker l2s = existingL2s != null ? existingL2s
                                : new L2SChecker(source, core, lowering, options, low, high, naming, l2sStrengthening);
                        if (init0Checked) l2s.noteModelBaseCheckedThrough(0);
                        return l2s.checkModelFeasibility(maxDepth, certDepth);
                    }
                }
            }
            if (strengtheningEnabled) {
                EncodingBudget.check();
                L2SChecker l2s = existingL2s != null ? existingL2s
                        : new L2SChecker(source, core, lowering, options, low, high, naming, l2sStrengthening);
                if (l2s.tryProveNoModelRunBySpacer()) {
                    return FeasibilityResult.noRun(certDepth,
                            "model has no infinite trace (proved by finite-state l2s)");
                }
                if (!l2s.isProvablyFiniteState()) {
                    return FeasibilityResult.unknown(certDepth,
                            "no certified model lasso found within depth " + certDepth
                                    + "; unbounded emptiness proof beyond NoInitPath requires a provably finite-state model");
                }
                return FeasibilityResult.unknown(certDepth,
                        "no certified model lasso or emptiness proof found within depth " + certDepth);
            }
            return FeasibilityResult.unknown(certDepth,
                    "no certified model lasso found within depth " + certDepth);
        } catch (UnsupportedModel u) {
            return FeasibilityResult.unknown(currentDepth,
                    "unsupported construct for k-induction: " + u.getMessage());
        } catch (Z3Backend.Inconclusive inc) {
            if (Thread.currentThread().isInterrupted()) throw inc;
            return FeasibilityResult.unknown(currentDepth, inc.getMessage());
        }
    }

    private void runPhase(
            List<Ir.Assertion> assertions,
            List<Integer> activeIndices,
            boolean checkDefined,
            boolean[] isOneStepEdge,
            List<Ir.Assertion> provedDefined,
            List<Ir.Assertion> provedTruth,
            HoudiniCache houdiniCache,
            int maxDepth,
            int maxSuffixLength,
            PhaseResult[] outResults,
            Runnable onProgress) {
        if (activeIndices.isEmpty()) return;

        List<Integer> pending = new ArrayList<>(activeIndices);
        int[] lookahead = new int[assertions.size()];
        String[] inconclusiveDetail = new String[assertions.size()];

        for (int k = 0; k <= maxDepth && !pending.isEmpty(); k++) {
            EncodingBudget.check();

            // 1. Base(k) check for each pending assertion.
            Iterator<Integer> it = pending.iterator();
            while (it.hasNext()) {
                int idx = it.next();
                if (k == 0 && isOneStepEdge[idx]) continue;
                try {
                    PhaseResult baseOutcome = checkBase(assertions.get(idx), checkDefined, k, lookahead, idx, maxSuffixLength);
                    if (baseOutcome != null) {
                        outResults[idx] = baseOutcome;
                        it.remove();
                        if (baseOutcome.outcome() == PhaseOutcome.VACUOUS_NO_RUN) {
                            // NoInitPath proves no infinite trace exists for the model as a whole.
                            while (it.hasNext()) {
                                int rem = it.next();
                                outResults[rem] = baseOutcome;
                                it.remove();
                            }
                            for (int p : pending) outResults[p] = baseOutcome;
                            pending.clear();
                            onProgress.run();
                            return;
                        }
                    }
                } catch (Z3Backend.Inconclusive inc) {
                    outResults[idx] = new PhaseResult(PhaseOutcome.INCONCLUSIVE, k, null, List.of(), inc.getMessage());
                    it.remove();
                }
                onProgress.run();
            }

            if (k == 0 || pending.isEmpty()) continue;

            // 2. Simultaneous Step(k) with Houdini subset shrinking.
            List<Integer> provedAtK = runSimultaneousStep(assertions, pending, checkDefined, isOneStepEdge,
                    lookahead, k, provedDefined, provedTruth, houdiniCache.current(), inconclusiveDetail);
            recordProved(assertions, pending, provedAtK, checkDefined, lookahead, k,
                    provedDefined, provedTruth, houdiniCache.current().size(), provedAtK.size() > 1, outResults);
            onProgress.run();

            // 3. Lazy Houdini 1-inductive invariant synthesis right after k = 1 if anything stays pending.
            if (strengtheningEnabled && k == 1 && !pending.isEmpty() && !houdiniCache.hasRun()) {
                List<LemmaTemplate> lemmas = houdiniCache.synthesizeIfNeeded();
                if (!lemmas.isEmpty()) {
                    List<Integer> provedWithHoudini = runSimultaneousStep(assertions, pending, checkDefined,
                            isOneStepEdge, lookahead, 1, provedDefined, provedTruth, lemmas, inconclusiveDetail);
                    recordProved(assertions, pending, provedWithHoudini, checkDefined, lookahead, 1,
                            provedDefined, provedTruth, lemmas.size(), provedWithHoudini.size() > 1, outResults);
                    onProgress.run();
                }
            }
        }

        // 4. Spacer CHC (IC3/PDR) escalation for assertions that passed Base through maxDepth.
        if (strengtheningEnabled && !pending.isEmpty()) {
            SpacerChcChecker spacer = new SpacerChcChecker(source, core, lowering, options, low, high);
            boolean progress = true;
            while (progress && !pending.isEmpty()) {
                progress = false;
                Iterator<Integer> it = pending.iterator();
                while (it.hasNext()) {
                    int idx = it.next();
                    EncodingBudget.check();
                    Ir.Assertion a = assertions.get(idx);
                    if (spacer.tryProve(a, checkDefined, provedDefined, provedTruth, houdiniCache.current())) {
                        outResults[idx] = new PhaseResult(PhaseOutcome.PROVED, maxDepth, null, List.of(),
                                "proved by Z3 Spacer CHC (IC3/PDR)");
                        if (checkDefined) provedDefined.add(a);
                        else provedTruth.add(a);
                        it.remove();
                        progress = true;
                        onProgress.run();
                    }
                }
            }
        }

        // 5. Finalize remaining assertions as INCONCLUSIVE.
        for (int idx : pending) {
            String detail = inconclusiveDetail[idx] != null ? inconclusiveDetail[idx]
                    : "reached maximum k-induction depth " + maxDepth + " without proof or counterexample";
            outResults[idx] = new PhaseResult(PhaseOutcome.INCONCLUSIVE, maxDepth, null, List.of(), detail);
        }
    }

    private void recordProved(
            List<Ir.Assertion> assertions,
            List<Integer> pending,
            List<Integer> provedNow,
            boolean checkDefined,
            int[] lookahead,
            int k,
            List<Ir.Assertion> provedDefined,
            List<Ir.Assertion> provedTruth,
            int houdiniCount,
            boolean simultaneous,
            PhaseResult[] outResults) {
        if (provedNow.isEmpty()) return;
        for (int idx : provedNow) {
            List<String> notes = new ArrayList<>();
            if (lookahead[idx] > 0) notes.add("dead-end lookahead=" + lookahead[idx]);
            if (simultaneous) notes.add("simultaneous");
            if (houdiniCount > 0) notes.add(houdiniCount + " synthesized invariant(s)");
            String detail = notes.isEmpty() ? "k=" + k : "k=" + k + " (" + String.join(", ", notes) + ")";
            outResults[idx] = new PhaseResult(PhaseOutcome.PROVED, k, null, List.of(), detail);
            if (checkDefined) provedDefined.add(assertions.get(idx));
            else provedTruth.add(assertions.get(idx));
        }
        pending.removeAll(provedNow);
    }

    /**
     * Checks {@code NoInitPath(k + lookahead)} and {@code Base(k, lookahead)} for a single
     * assertion. Returns {@code null} iff {@code Base(k)} passed (possibly after raising
     * {@code lookahead[idx]} to prune dead-end failing prefixes), or a final {@link PhaseResult}
     * on {@code VACUOUS_NO_RUN}, {@code CERTIFIED_FAIL}, or {@code UNCONFIRMED_FAIL}.
     */
    private PhaseResult checkBase(Ir.Assertion assertion, boolean checkDefined, int k,
            int[] lookahead, int idx, int maxSuffixLength) {
        int baseHorizon = k + lookahead[idx];
        int failStep;
        List<ClaferModel> prefix;
        boolean exactSafety;
        try (Context ctx = new Context()) {
            TemporalTester tester = buildTester(ctx, baseHorizon, true);
            CompiledAssertion compiled = new SafetyAssertionCompiler(tester).compile(assertion);
            Monitor monitor = checkDefined ? compiled.defined() : compiled.truth();

            Solver solver = newSolver(ctx);
            tester.assertModel(solver);
            monitor.assertInto(solver, true);

            // First verify at least one initial path of length baseHorizon exists (NoInitPath).
            if (!checkSat(solver)) {
                return new PhaseResult(PhaseOutcome.VACUOUS_NO_RUN, baseHorizon, null, List.of(),
                        "model has no infinite trace (NoInitPath at horizon " + baseHorizon + ")");
            }

            // Base obligation: check whether any step m in [0 .. k] violates monitor.holds[m].
            List<BoolExpr> violations = new ArrayList<>();
            for (int m = 0; m <= k; m++) violations.add(tester.not1(monitor.holds()[m]));
            solver.push();
            solver.add(tester.any(violations));
            boolean baseFailed = checkSat(solver);
            if (!baseFailed) {
                solver.pop();
                return null;
            }

            Model witnessModel = solver.getModel();
            failStep = earliestFailure(witnessModel, monitor.holds(), 0, k);
            prefix = Sugarer.sugarStates(naming, tester.decodePrefix(witnessModel, failStep));
            exactSafety = tester.exactSafetyModel;
            solver.pop();
        }

        // Release the Base(k) Z3 context before opening fresh contexts for suffix certification or lookahead.
        if (exactSafety) {
            Solution.Trace certified = tryCertifyLasso(assertion, checkDefined, failStep, maxSuffixLength);
            if (certified != null) {
                return new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, failStep, certified, List.of(),
                        "certified infinite lasso counterexample violating property at step " + failStep);
            }
        }

        // Check whether the failing prefix is actually a dead end that cannot extend forward.
        int deadEndLookahead = findDeadEndLookahead(assertion, checkDefined, k, lookahead[idx], maxSuffixLength);
        if (deadEndLookahead >= 0) {
            lookahead[idx] = deadEndLookahead;
            if (isNoInitPath(k + lookahead[idx])) {
                return new PhaseResult(PhaseOutcome.VACUOUS_NO_RUN, k + lookahead[idx], null, List.of(),
                        "model has no infinite trace (NoInitPath at horizon " + (k + lookahead[idx]) + ")");
            }
            return null;
        }

        String reason = exactSafety
                ? "violated at step " + failStep + "; no lasso suffix found within "
                        + maxSuffixLength + " step(s) to certify an infinite extension"
                : "violated at step " + failStep
                        + " in safety over-approximation (model contains liveness/fairness constraints)";
        return new PhaseResult(PhaseOutcome.UNCONFIRMED_FAIL, failStep, null, prefix, reason);
    }

    /**
     * Houdini-style simultaneous inductive step at depth {@code k}: returns the maximal subset
     * {@code S' <= pending} whose conjunction is simultaneously {@code k}-inductive under
     * {@code provedDefined}, {@code provedTruth} (in Truth phase), and {@code houdiniLemmas}.
     */
    private List<Integer> runSimultaneousStep(
            List<Ir.Assertion> assertions,
            List<Integer> pending,
            boolean checkDefined,
            boolean[] isOneStepEdge,
            int[] lookahead,
            int k,
            List<Ir.Assertion> provedDefined,
            List<Ir.Assertion> provedTruth,
            List<LemmaTemplate> houdiniLemmas,
            String[] inconclusiveDetail) {
        List<Integer> group = new ArrayList<>(pending);
        while (!group.isEmpty()) {
            EncodingBudget.check();
            int commonLookahead = 0;
            boolean anyEdge = false;
            for (int idx : group) {
                if (lookahead[idx] > commonLookahead) commonLookahead = lookahead[idx];
                if (isOneStepEdge[idx]) anyEdge = true;
            }
            int stepHorizon = k + commonLookahead;
            List<Integer> failed = new ArrayList<>();

            try (Context ctx = new Context()) {
                TemporalTester tester = buildTester(ctx, stepHorizon, false);
                SafetyAssertionCompiler compiler = new SafetyAssertionCompiler(tester);
                Map<Ir.Assertion, CompiledAssertion> cache = new IdentityHashMap<>();

                Solver solver = newSolver(ctx);
                tester.assertModel(solver);
                List<BoolExpr[]> extraLatches = new ArrayList<>();

                // Strengthening 1: Houdini 1-inductive state-local lemmas (zero extra latches).
                for (LemmaTemplate lemma : houdiniLemmas) {
                    for (int t = 0; t <= stepHorizon; t++)
                        solver.add(lemma.instantiate(ctx, tester.frames.get(t)));
                }

                // Strengthening 2: Already-proved Definedness monitors.
                for (Ir.Assertion a : provedDefined) {
                    CompiledAssertion ca = cache.computeIfAbsent(a, compiler::compile);
                    Monitor dm = ca.defined();
                    if (dm == null) continue;
                    dm.assertInto(solver, false);
                    extraLatches.addAll(dm.latches());
                    for (int t = 0; t <= stepHorizon; t++) solver.add(dm.holds()[t]);
                }

                // Strengthening 3: Already-proved Truth monitors (in Truth phase only).
                if (!checkDefined) {
                    for (Ir.Assertion a : provedTruth) {
                        CompiledAssertion ca = cache.computeIfAbsent(a, compiler::compile);
                        Monitor tm = ca.truth();
                        if (tm == null) continue;
                        tm.assertInto(solver, false);
                        extraLatches.addAll(tm.latches());
                        for (int t = 0; t <= stepHorizon; t++) solver.add(tm.holds()[t]);
                    }
                }

                // Active candidate group monitors.
                List<Monitor> groupMonitors = new ArrayList<>(group.size());
                for (int idx : group) {
                    CompiledAssertion ca = cache.computeIfAbsent(assertions.get(idx), compiler::compile);
                    Monitor m = checkDefined ? ca.defined() : ca.truth();
                    m.assertInto(solver, false);
                    extraLatches.addAll(m.latches());
                    groupMonitors.add(m);
                }

                // Observational simple path over 0..k (or 0..k-1 if any active monitor is 1-step edge).
                int simpleEnd = anyEdge ? k - 1 : k;
                if (simpleEnd > 0) solver.add(tester.simplePath(simpleEnd, extraLatches));

                // Simultaneous inductive hypothesis: every monitor in `group` holds on 0 .. k - 1.
                for (Monitor m : groupMonitors) {
                    for (int t = 0; t < k; t++) solver.add(m.holds()[t]);
                }

                // Check each candidate in `group` at step k.
                for (int g = 0; g < group.size(); g++) {
                    int idx = group.get(g);
                    solver.push();
                    try {
                        solver.add(tester.not1(groupMonitors.get(g).holds()[k]));
                        if (checkSat(solver)) failed.add(idx);
                    } catch (Z3Backend.Inconclusive inc) {
                        inconclusiveDetail[idx] = inc.getMessage();
                        failed.add(idx);
                    } finally {
                        solver.pop();
                    }
                }
            }

            if (failed.isEmpty()) return group;
            group.removeAll(failed);
        }
        return List.of();
    }

    /**
     * Searches for a certified infinite {@code LassoSuffix} violating the monitor at {@code failStep}:
     * builds {@code 0 .. L + 1} with {@code L = failStep + extra} ({@code extra = 0 .. maxSuffixLength}),
     * enforces {@code out} on {@code 0 .. L}, requires {@code ¬holds[failStep]}, and requires a back-edge
     * {@code sameObservableState(L + 1, loop)} for some {@code loop ∈ [0 .. L]}.
     */
    private Solution.Trace tryCertifyLasso(Ir.Assertion assertion, boolean checkDefined,
            int failStep, int maxSuffixLength) {
        for (int extra = 0; extra <= maxSuffixLength; extra++) {
            EncodingBudget.check();
            int lastState = failStep + extra;
            int horizon = lastState + 1;
            try (Context ctx = new Context()) {
                TemporalTester tester = buildTester(ctx, horizon, true);
                if (!tester.exactSafetyModel) return null;
                CompiledAssertion compiled = new SafetyAssertionCompiler(tester).compile(assertion);
                Monitor monitor = checkDefined ? compiled.defined() : compiled.truth();

                Solver solver = newSolver(ctx);
                tester.assertModelUpTo(solver, lastState);
                monitor.assertInto(solver, true);
                solver.add(tester.not1(monitor.holds()[failStep]));

                List<BoolExpr> loopChoices = new ArrayList<>(lastState + 1);
                BoolExpr[] loopVars = new BoolExpr[lastState + 1];
                for (int loop = 0; loop <= lastState; loop++) {
                    loopVars[loop] = ctx.mkBoolConst("lassoLoop!" + loop);
                    BoolExpr backEdge = tester.sameObservableState(horizon, loop, monitor.latches());
                    solver.add(ctx.mkImplies(loopVars[loop], backEdge));
                    loopChoices.add(loopVars[loop]);
                }
                solver.add(tester.any(loopChoices));

                if (checkSat(solver)) {
                    Model model = solver.getModel();
                    int chosenLoop = 0;
                    for (int loop = 0; loop <= lastState; loop++) {
                        if (model.eval(loopVars[loop], true).isTrue()) { chosenLoop = loop; break; }
                    }
                    List<ClaferModel> rawStates = tester.decodePrefix(model, lastState);
                    return new Solution.Trace(Sugarer.sugarStates(naming, rawStates), chosenLoop);
                }
            }
        }
        return null;
    }

    /**
     * Checks whether every failing prefix at depth {@code k} hits a dead end within
     * {@code currentLookahead + 1 .. currentLookahead + maxSuffixLength} forward steps.
     * Returns the smallest lookahead eliminating all failing prefixes, or {@code -1} if a
     * failing prefix still extends through the entire lookahead probe.
     */
    private int findDeadEndLookahead(Ir.Assertion assertion, boolean checkDefined,
            int k, int currentLookahead, int maxSuffixLength) {
        int maxProbe = Math.max(1, maxSuffixLength);
        for (int delta = 1; delta <= maxProbe; delta++) {
            EncodingBudget.check();
            int probeLookahead = currentLookahead + delta;
            try (Context ctx = new Context()) {
                TemporalTester tester = buildTester(ctx, k + probeLookahead, true);
                CompiledAssertion compiled = new SafetyAssertionCompiler(tester).compile(assertion);
                Monitor monitor = checkDefined ? compiled.defined() : compiled.truth();
                Solver solver = newSolver(ctx);
                tester.assertModel(solver);
                monitor.assertInto(solver, true);
                List<BoolExpr> violations = new ArrayList<>();
                for (int m = 0; m <= k; m++) violations.add(tester.not1(monitor.holds()[m]));
                solver.add(tester.any(violations));
                if (!checkSat(solver)) return probeLookahead;
            }
        }
        return -1;
    }

    private boolean isNoInitPath(int horizon) {
        try (Context ctx = new Context()) {
            TemporalTester tester = buildTester(ctx, horizon, true);
            Solver solver = newSolver(ctx);
            tester.assertModel(solver);
            return !checkSat(solver);
        }
    }

    private int earliestFailure(Model model, BoolExpr[] holds, int minK, int k) {
        for (int m = minK; m <= k; m++) {
            if (model.eval(holds[m], true).isFalse()) return m;
        }
        return k;
    }

    private TemporalTester buildTester(Context ctx, int horizon, boolean anchoredAtInit) {
        NumericEncoding numeric = new NumericEncoding(ctx, source.scopes().orElseThrow().decimalDigits());
        return new TemporalTester(ctx, source, core, lowering, numeric, options, horizon, anchoredAtInit, low, high);
    }

    private Solver newSolver(Context ctx) {
        return TemporalTester.newSolver(ctx, options);
    }

    private boolean checkSat(Solver solver) {
        return TemporalTester.checkSat(solver, options);
    }
}
