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
    static final int UPFRONT_FEASIBILITY_DEPTH_CAP = 20;
    static final int SAFETY_PRE_SPACER_STEP_CAP = 4;
    static final int SAFETY_PRE_SPACER_BASE_CAP = 20;

    record Stats(
            int safetyStepMaxK,
            int safetySpacerCalls,
            int l2sBaseCalls,
            int l2sStepCalls,
            int l2sSpacerCalls,
            int l2sAssertionChecks) {}

    private enum PhaseOutcome { PROVED, VACUOUS_NO_RUN, CERTIFIED_FAIL, UNCONFIRMED_FAIL, INCONCLUSIVE }

    private record PhaseResult(
            PhaseOutcome outcome,
            int depth,
            Solution.Trace certifiedTrace,
            List<ClaferModel> prefixStates,
            String detail) {}

    private static final class RunState {
        final boolean modelExactSafety;
        final int maxDepth;
        final int certDepth;
        final int upfrontDepth;
        final L2SChecker.StrengtheningProvider l2sStrengthening;
        FeasibilityResult modelFeasibility = FeasibilityResult.unknown(0,
                "model trace existence was not established");
        int safetyFeasibilityBaseChecked = -1;
        boolean safetyTimedOutAtFullTimeout;
        String safetyTimeoutDetail;
        boolean fullFeasibilityChecked;
        L2SChecker l2s;
        int safetyStepMaxK;
        int safetySpacerCalls;
        int l2sAssertionChecks;

        RunState(boolean modelExactSafety, int maxDepth, int certDepth, int upfrontDepth,
                L2SChecker.StrengtheningProvider l2sStrengthening) {
            this.modelExactSafety = modelExactSafety;
            this.maxDepth = maxDepth;
            this.certDepth = certDepth;
            this.upfrontDepth = upfrontDepth;
            this.l2sStrengthening = l2sStrengthening;
        }

        boolean knownHasRun() {
            return modelFeasibility.status() == FeasibilityStatus.HAS_RUN;
        }

        boolean knownNoRun() {
            return modelFeasibility.status() == FeasibilityStatus.NO_RUN;
        }

        int knownInitPathDepth() {
            int l2sChecked = l2s != null ? l2s.checkedModelBaseDepth() : -1;
            return Math.max(safetyFeasibilityBaseChecked, l2sChecked);
        }

        void recordHasRun(FeasibilityResult hasRun) {
            if (hasRun != null && hasRun.status() == FeasibilityStatus.HAS_RUN
                    && modelFeasibility.status() == FeasibilityStatus.UNKNOWN) {
                modelFeasibility = hasRun;
                fullFeasibilityChecked = true;
            }
            if (l2s != null && modelFeasibility.status() == FeasibilityStatus.HAS_RUN) {
                l2s.recordKnownHasRun(modelFeasibility);
            }
        }

        void recordNoRun(FeasibilityResult noRun) {
            if (noRun != null && noRun.status() == FeasibilityStatus.NO_RUN) {
                modelFeasibility = noRun;
                fullFeasibilityChecked = true;
            }
        }
    }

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
    private Stats lastStats;

    Stats lastStats() { return lastStats; }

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
            RunState state = new RunState(true, maxDepth, maxDepth, maxDepth, l2sStrengthening);
            return checkDirectModelFeasibility(state);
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
        int upfrontDepth = computeUpfrontFeasibilityDepth(certDepth, maxSuffixLength);
        int n = assertions.size();
        String[] defUnsupported = new String[n];
        String[] truthUnsupported = new String[n];
        boolean[] defEdge = new boolean[n];
        boolean[] truthEdge = new boolean[n];
        boolean[] alwaysViolatedDefAtInit = new boolean[n];
        boolean[] alwaysViolatedTruthAtInit = new boolean[n];
        boolean modelExactSafety = true;
        PhaseResult[] defResults = new PhaseResult[n];
        PhaseResult[] truthResults = new PhaseResult[n];
        String[] l2sInconclusiveNote = new String[n];
        String budgetError = null;
        RunState state = null;
        InductionResult[] reported = new InductionResult[n];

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
                    lastStats = new Stats(0, 0, 0, 0, 0, 0);
                    List<InductionResult> out = new ArrayList<>(n);
                    String msg = "unsupported construct for k-induction: " + u.getMessage();
                    for (Ir.Assertion a : assertions)
                        out.add(new InductionResult(a, InductionStatus.INCONCLUSIVE, 0, null, List.of(), msg));
                    reportResults(out, reported, listener, true);
                    return List.copyOf(out);
                }

                HoudiniCache houdiniCache = new HoudiniCache();
                List<Ir.Assertion> provedDefined = new ArrayList<>();
                List<Ir.Assertion> provedTruth = new ArrayList<>();
                L2SChecker.StrengtheningProvider l2sStrengthening = new L2SChecker.StrengtheningProvider() {
                    @Override public List<LemmaTemplate> currentHoudiniLemmas() { return houdiniCache.current(); }
                    @Override public List<LemmaTemplate> synthesizeHoudiniIfNeeded() { return houdiniCache.synthesizeIfNeeded(); }
                    @Override public boolean houdiniHasRun() { return houdiniCache.hasRun(); }
                    @Override public List<Ir.Assertion> provedDefined() { return provedDefined; }
                    @Override public List<Ir.Assertion> provedTruth() { return provedTruth; }
                };
                RunState runState = new RunState(modelExactSafety, maxDepth, certDepth, upfrontDepth, l2sStrengthening);
                state = runState;
                Runnable progress = () -> {
                    if (listener == null) return;
                    FeasibilityResult feasibility = runState.modelFeasibility;
                    if (feasibility.status() == FeasibilityStatus.UNKNOWN) {
                        FeasibilityResult inferred = inferFeasibilityFromPhases(defResults, truthResults);
                        if (inferred != null) feasibility = inferred;
                    }
                    reportResults(assembleResults(assertions, defResults, truthResults, defUnsupported,
                            truthUnsupported, l2sInconclusiveNote, null, feasibility), reported, listener, false);
                };

                // Phase 0: Fast bounded feasibility (NoInitPath + lasso Base search, no Step/Spacer).
                // Establishes HAS_RUN cheaply on satisfiable models (caching a certified witness and
                // letting later Base loops skip redundant NoInitPath checks) and short-circuits
                // immediately on NoInitPath models.
                runBoundedFeasibilityUpfront(state);
                if (state.knownNoRun()) progress.run();

                // Stage A: Strict Definedness across all supported assertions.
                if (!state.knownNoRun()) {
                    List<Integer> activeDef = new ArrayList<>();
                    for (int i = 0; i < n; i++) if (defUnsupported[i] == null) activeDef.add(i);
                    runPhase(assertions, activeDef, true, defEdge, provedDefined, provedTruth,
                            houdiniCache, maxDepth, maxSuffixLength, state, defResults, alwaysViolatedDefAtInit, progress);
                    syncFeasibilityFromPhases(state, defResults, truthResults);
                }

                // Stage A l2s escalation: handle definedness for assertions outside deterministic safety
                // duality or unconfirmed/inconclusive definedness under models with dropped fairness.
                if (strengtheningEnabled && !state.knownNoRun()) {
                    List<Integer> l2sDefIndices = new ArrayList<>();
                    for (int i = 0; i < n; i++) {
                        boolean needsL2sDef = defUnsupported[i] != null
                                || (!modelExactSafety && defResults[i] != null
                                    && (defResults[i].outcome() == PhaseOutcome.UNCONFIRMED_FAIL
                                        || defResults[i].outcome() == PhaseOutcome.INCONCLUSIVE));
                        if (needsL2sDef) l2sDefIndices.add(i);
                    }
                    if (!l2sDefIndices.isEmpty()) {
                        // Establish full model feasibility (including 1 finite-state l2s emptiness
                        // Spacer query when bounded search found no lasso) ONCE before escalating
                        // individual assertions to l2s Spacer.
                        ensureFullFeasibility(state, defResults, truthResults);
                        progress.run();
                        if (!state.knownNoRun()) {
                            L2SChecker l2s = ensureL2s(state);
                            for (int i : l2sDefIndices) {
                                EncodingBudget.check();
                                if (alwaysViolatedDefAtInit[i]) {
                                    if (state.knownHasRun() && state.modelFeasibility.witness() != null) {
                                        defResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, 0,
                                                state.modelFeasibility.witness(), List.of(),
                                                "certified infinite lasso witness where assertion is undefined at step 0 ("
                                                        + state.modelFeasibility.detail() + ")");
                                        defUnsupported[i] = null;
                                        progress.run();
                                        continue;
                                    }
                                    if (state.fullFeasibilityChecked) {
                                        // Emptiness-equivalent to checkModelFeasibility(maxDepth, certDepth)
                                        // which already ran and returned UNKNOWN.
                                        continue;
                                    }
                                }
                                state.l2sAssertionChecks++;
                                L2SChecker.Result lr = l2s.check(assertions.get(i), true, maxDepth, certDepth);
                                if (lr.outcome() == L2SChecker.Outcome.PROVED) {
                                    defResults[i] = new PhaseResult(PhaseOutcome.PROVED, lr.depth(), null, List.of(), lr.detail());
                                    defUnsupported[i] = null;
                                    provedDefined.add(assertions.get(i));
                                } else if (lr.outcome() == L2SChecker.Outcome.VACUOUS_NO_RUN) {
                                    defResults[i] = new PhaseResult(PhaseOutcome.VACUOUS_NO_RUN, lr.depth(), null, List.of(), lr.detail());
                                    defUnsupported[i] = null;
                                    state.recordNoRun(FeasibilityResult.noRun(lr.depth(), lr.detail()));
                                    progress.run();
                                    break;
                                } else if (lr.outcome() == L2SChecker.Outcome.CERTIFIED_FAIL) {
                                    defResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, lr.depth(),
                                            lr.certifiedTrace(), List.of(), lr.detail());
                                    defUnsupported[i] = null;
                                    state.recordHasRun(FeasibilityResult.hasRun(lr.depth(), lr.certifiedTrace(), lr.detail()));
                                }
                                progress.run();
                            }
                        }
                    }
                }

                // Stage B: Signed Truth across all assertions whose Definedness was proved.
                if (!state.knownNoRun()) {
                    List<Integer> activeTruth = new ArrayList<>();
                    for (int i = 0; i < n; i++) {
                        if (defResults[i] != null && defResults[i].outcome() == PhaseOutcome.PROVED
                                && truthUnsupported[i] == null) {
                            activeTruth.add(i);
                        }
                    }
                    runPhase(assertions, activeTruth, false, truthEdge, provedDefined, provedTruth,
                            houdiniCache, maxDepth, maxSuffixLength, state, truthResults, alwaysViolatedTruthAtInit, progress);
                    syncFeasibilityFromPhases(state, defResults, truthResults);
                }

                // Stage B l2s escalation: full LTL / liveness assertions (F, U, G F, F G, -->>)
                // and fairness-dependent safety properties when the model contains dropped Büchi fairness.
                if (strengtheningEnabled && !state.knownNoRun()) {
                    List<Integer> l2sTruthIndices = new ArrayList<>();
                    for (int i = 0; i < n; i++) {
                        if (defResults[i] == null || defResults[i].outcome() != PhaseOutcome.PROVED) continue;
                        boolean needsL2sTruth = truthUnsupported[i] != null
                                || (!modelExactSafety && truthResults[i] != null
                                    && (truthResults[i].outcome() == PhaseOutcome.UNCONFIRMED_FAIL
                                        || truthResults[i].outcome() == PhaseOutcome.INCONCLUSIVE));
                        if (needsL2sTruth) l2sTruthIndices.add(i);
                    }
                    if (!l2sTruthIndices.isEmpty()) {
                        ensureFullFeasibility(state, defResults, truthResults);
                        progress.run();
                        if (!state.knownNoRun()) {
                            L2SChecker l2s = ensureL2s(state);
                            for (int i : l2sTruthIndices) {
                                EncodingBudget.check();
                                if (alwaysViolatedTruthAtInit[i]) {
                                    if (state.knownHasRun() && state.modelFeasibility.witness() != null) {
                                        truthResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, 0,
                                                state.modelFeasibility.witness(), List.of(),
                                                "certified infinite lasso counterexample violating property at step 0 ("
                                                        + state.modelFeasibility.detail() + ")");
                                        truthUnsupported[i] = null;
                                        progress.run();
                                        continue;
                                    }
                                    if (state.fullFeasibilityChecked) {
                                        continue;
                                    }
                                }
                                state.l2sAssertionChecks++;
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
                                        state.recordNoRun(FeasibilityResult.noRun(lr.depth(), lr.detail()));
                                    }
                                    case CERTIFIED_FAIL -> {
                                        truthResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, lr.depth(),
                                                lr.certifiedTrace(), List.of(), lr.detail());
                                        truthUnsupported[i] = null;
                                        state.recordHasRun(FeasibilityResult.hasRun(lr.depth(), lr.certifiedTrace(), lr.detail()));
                                    }
                                    case INCONCLUSIVE -> l2sInconclusiveNote[i] = lr.detail();
                                }
                                progress.run();
                                if (state.knownNoRun()) break;
                            }
                        }
                    }
                }

                // Finalize model feasibility if neither earlier phases nor pre-l2s feasibility
                // already completed the full feasibility check (e.g., all assertions proved via
                // safety k-induction without entering l2s).
                ensureFullFeasibility(state, defResults, truthResults);
            } catch (Z3Backend.Inconclusive inc) {
                // Preserve every assertion already decided before the timeout; only undecided entries
                // fall back to INCONCLUSIVE below.
                budgetError = inc.getMessage();
            }
        }

        FeasibilityResult modelFeasibility = state != null
                ? state.modelFeasibility
                : FeasibilityResult.unknown(0, "model trace existence was not established");
        if (modelFeasibility.status() == FeasibilityStatus.UNKNOWN) {
            FeasibilityResult existing = inferFeasibilityFromPhases(defResults, truthResults);
            if (existing != null) modelFeasibility = existing;
        }
        lastStats = state == null
                ? new Stats(0, 0, 0, 0, 0, 0)
                : new Stats(
                        state.safetyStepMaxK,
                        state.safetySpacerCalls,
                        state.l2s != null ? state.l2s.baseCalls() : 0,
                        state.l2s != null ? state.l2s.stepCalls() : 0,
                        state.l2s != null ? state.l2s.spacerCalls() : 0,
                        state.l2sAssertionChecks);

        // If a later assertion or final feasibility check established a certified model witness
        // after an earlier always-violated-at-init assertion stayed UNCONFIRMED_FAIL, upgrade it
        // consistently with that witness (`not_possible_empty_iff_asserts_false`).
        if (modelFeasibility.status() == FeasibilityStatus.HAS_RUN && modelFeasibility.witness() != null) {
            for (int i = 0; i < n; i++) {
                if (alwaysViolatedDefAtInit[i] && defResults[i] != null
                        && defResults[i].outcome() == PhaseOutcome.UNCONFIRMED_FAIL) {
                    defResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, 0,
                            modelFeasibility.witness(), List.of(),
                            "certified infinite lasso witness where assertion is undefined at step 0 ("
                                    + modelFeasibility.detail() + ")");
                }
                if (alwaysViolatedTruthAtInit[i] && truthResults[i] != null
                        && truthResults[i].outcome() == PhaseOutcome.UNCONFIRMED_FAIL) {
                    truthResults[i] = new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, 0,
                            modelFeasibility.witness(), List.of(),
                            "certified infinite lasso counterexample violating property at step 0 ("
                                    + modelFeasibility.detail() + ")");
                }
            }
        }

        List<InductionResult> results = assembleResults(assertions, defResults, truthResults,
                defUnsupported, truthUnsupported, l2sInconclusiveNote, budgetError, modelFeasibility);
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

    private static int computeUpfrontFeasibilityDepth(int feasibilityDepth, int maxSuffixLength) {
        if (maxSuffixLength == 0) return 1;
        return Math.max(1, Math.min(Math.min(feasibilityDepth, maxSuffixLength), UPFRONT_FEASIBILITY_DEPTH_CAP));
    }

    private L2SChecker ensureL2s(RunState state) {
        if (state.l2s == null) {
            state.l2s = new L2SChecker(source, core, lowering, options, low, high, naming, state.l2sStrengthening);
        }
        if (state.knownHasRun()) {
            state.l2s.recordKnownHasRun(state.modelFeasibility);
        }
        return state.l2s;
    }

    private void syncFeasibilityFromPhases(RunState state, PhaseResult[] defResults, PhaseResult[] truthResults) {
        FeasibilityResult existing = inferFeasibilityFromPhases(defResults, truthResults);
        if (existing == null) return;
        if (existing.status() == FeasibilityStatus.NO_RUN) {
            state.recordNoRun(existing);
        } else if (existing.status() == FeasibilityStatus.HAS_RUN) {
            state.recordHasRun(existing);
        }
    }

    /**
     * Direct unbounded model-feasibility entry point (without compiling or checking assertions):
     * checks {@code NoInitPath(0)} first, then delegates fair models to {@link L2SChecker} and
     * runs bounded safety lasso search + finite-state {@code l2s} emptiness Spacer for pure-safety models.
     */
    private FeasibilityResult checkDirectModelFeasibility(RunState state) {
        int currentDepth = 0;
        try {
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
            state.safetyFeasibilityBaseChecked = 0;
            if (!exactAt0) {
                if (!strengtheningEnabled) {
                    return FeasibilityResult.unknown(0,
                            "model contains liveness/fairness constraints");
                }
                L2SChecker l2s = ensureL2s(state);
                l2s.noteModelBaseCheckedThrough(0);
                return l2s.checkModelFeasibility(state.maxDepth, state.certDepth);
            }

            FeasibilityResult bounded = checkSafetyModelFeasibilityBounded(state, state.certDepth, true, false);
            if (bounded.status() != FeasibilityStatus.UNKNOWN) return bounded;
            if (state.safetyFeasibilityBaseChecked < state.certDepth) return bounded;
            currentDepth = state.certDepth;
            if (strengtheningEnabled) {
                EncodingBudget.check();
                L2SChecker l2s = ensureL2s(state);
                if (l2s.tryProveNoModelRunBySpacer()) {
                    return FeasibilityResult.noRun(state.certDepth,
                            "model has no infinite trace (proved by finite-state l2s)");
                }
                if (!l2s.isProvablyFiniteState()) {
                    return FeasibilityResult.unknown(state.certDepth,
                            "no certified model lasso found within depth " + state.certDepth
                                    + "; unbounded emptiness proof beyond NoInitPath requires a provably finite-state model");
                }
                return FeasibilityResult.unknown(state.certDepth,
                        "no certified model lasso or emptiness proof found within depth " + state.certDepth);
            }
            return FeasibilityResult.unknown(state.certDepth,
                    "no certified model lasso found within depth " + state.certDepth);
        } catch (UnsupportedModel u) {
            return FeasibilityResult.unknown(currentDepth,
                    "unsupported construct for k-induction: " + u.getMessage());
        } catch (Z3Backend.Inconclusive inc) {
            if (Thread.currentThread().isInterrupted()) throw inc;
            return FeasibilityResult.unknown(currentDepth, inc.getMessage());
        }
    }

    /**
     * Runs only bounded feasibility ({@code NoInitPath} + lasso {@code Base} search up to
     * {@code state.upfrontDepth}) without invoking {@code Step} or Spacer CHC. Capped by
     * {@link TemporalTester#upfrontProbeBudgetMillis()} so Phase 0 cannot consume the caller's
     * encoding budget or stall fast {@code k = 1} safety proofs; any remaining depth resumes
     * incrementally in {@link #ensureFullFeasibility} without repeating checked depths or full timeouts.
     */
    private void runBoundedFeasibilityUpfront(RunState state) {
        if (state.modelExactSafety) {
            FeasibilityResult res = checkSafetyModelFeasibilityBounded(state, state.upfrontDepth, false, true);
            if (res.status() == FeasibilityStatus.HAS_RUN) state.recordHasRun(res);
            else if (res.status() == FeasibilityStatus.NO_RUN) state.recordNoRun(res);
        } else if (strengtheningEnabled) {
            L2SChecker l2s = ensureL2s(state);
            FeasibilityResult res = l2s.checkModelFeasibilityBounded(state.upfrontDepth);
            if (res.status() == FeasibilityStatus.HAS_RUN) state.recordHasRun(res);
            else if (res.status() == FeasibilityStatus.NO_RUN) state.recordNoRun(res);
        }
    }

    /**
     * Completes unbounded model feasibility checking up to {@code state.certDepth}
     * (including at most one finite-state {@code l2s} emptiness Spacer call when bounded search
     * found neither a lasso nor {@code NoInitPath}). Subsequent calls are a cached no-op.
     */
    private void ensureFullFeasibility(RunState state, PhaseResult[] defResults, PhaseResult[] truthResults) {
        syncFeasibilityFromPhases(state, defResults, truthResults);
        if (state.fullFeasibilityChecked || state.knownHasRun() || state.knownNoRun()) {
            state.fullFeasibilityChecked = true;
            return;
        }
        if (state.modelExactSafety) {
            FeasibilityResult bounded = checkSafetyModelFeasibilityBounded(state, state.certDepth, false, false);
            if (bounded.status() == FeasibilityStatus.HAS_RUN) {
                state.recordHasRun(bounded);
                return;
            }
            if (bounded.status() == FeasibilityStatus.NO_RUN) {
                state.recordNoRun(bounded);
                return;
            }
            if (strengtheningEnabled) {
                EncodingBudget.check();
                L2SChecker l2s = ensureL2s(state);
                if (l2s.tryProveNoModelRunBySpacer()) {
                    state.recordNoRun(FeasibilityResult.noRun(state.certDepth,
                            "model has no infinite trace (proved by finite-state l2s)"));
                    return;
                }
            }
            state.modelFeasibility = bounded;
            state.fullFeasibilityChecked = true;
        } else if (strengtheningEnabled) {
            L2SChecker l2s = ensureL2s(state);
            FeasibilityResult res = l2s.checkModelFeasibility(state.maxDepth, state.certDepth);
            if (res.status() == FeasibilityStatus.HAS_RUN) state.recordHasRun(res);
            else if (res.status() == FeasibilityStatus.NO_RUN) state.recordNoRun(res);
            else {
                state.modelFeasibility = res;
                state.fullFeasibilityChecked = true;
            }
        } else {
            state.fullFeasibilityChecked = true;
        }
    }

    /**
     * Bounded trace-existence search for an {@code IsPositiveSafety} model
     * ({@code exactSafetyModel == true}): checks {@code NoInitPath(0..maxDepth)} and searches for
     * a certified infinite model lasso up to {@code maxDepth}, resuming incrementally from
     * {@code state.safetyFeasibilityBaseChecked + 1}. When {@code cappedProbe} is true, enforces
     * {@link TemporalTester#upfrontProbeBudgetMillis()} and records full-timeout stops so
     * {@link #ensureFullFeasibility} never repeats a timed-out query. Never invokes Spacer CHC
     * unless {@code fullL2sOnFairFallback} is set for direct feasibility checking on fair models.
     */
    private FeasibilityResult checkSafetyModelFeasibilityBounded(RunState state, int maxDepth,
            boolean fullL2sOnFairFallback, boolean cappedProbe) {
        if (state.safetyFeasibilityBaseChecked >= maxDepth) {
            return FeasibilityResult.unknown(maxDepth,
                    "no certified model lasso found within depth " + maxDepth);
        }
        if (!cappedProbe && state.safetyTimedOutAtFullTimeout) {
            return FeasibilityResult.unknown(Math.max(0, state.safetyFeasibilityBaseChecked),
                    state.safetyTimeoutDetail != null
                            ? state.safetyTimeoutDetail
                            : "safety model feasibility timed out");
        }
        int probeBudgetMs = 0;
        int fullTimeout = 0;
        if (cappedProbe) {
            probeBudgetMs = TemporalTester.upfrontProbeBudgetMillis();
            if (probeBudgetMs <= 0) {
                return FeasibilityResult.unknown(Math.max(0, state.safetyFeasibilityBaseChecked),
                        "upfront feasibility probe skipped (tight encoding budget)");
            }
            fullTimeout = TemporalTester.effectiveTimeoutMillis(
                    options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, 0);
        }
        boolean inFullTimeoutQuery = false;
        try (var probeBudget = cappedProbe ? EncodingBudget.start(probeBudgetMs) : null) {
            if (state.safetyFeasibilityBaseChecked < 0) {
                EncodingBudget.check();
                try (Context ctx = new Context()) {
                    TemporalTester t0 = buildTester(ctx, 0, true);
                    if (!t0.exactSafetyModel) {
                        return FeasibilityResult.unknown(0, "model contains liveness/fairness constraints");
                    }
                    Solver s0;
                    boolean hasInit;
                    if (cappedProbe) {
                        int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                        if (qTimeout <= 0) {
                            return FeasibilityResult.unknown(0, "upfront feasibility probe budget reached");
                        }
                        s0 = TemporalTester.newSolver(
                                ctx, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        t0.assertModel(s0);
                        inFullTimeoutQuery = qTimeout >= fullTimeout;
                        hasInit = TemporalTester.checkSat(
                                s0, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        inFullTimeoutQuery = false;
                    } else {
                        s0 = newSolver(ctx);
                        t0.assertModel(s0);
                        inFullTimeoutQuery = true;
                        hasInit = checkSat(s0);
                        inFullTimeoutQuery = false;
                    }
                    if (!hasInit) {
                        return FeasibilityResult.noRun(0,
                                "model has no infinite trace (NoInitPath at horizon 0)");
                    }
                }
                state.safetyFeasibilityBaseChecked = 0;
            }

            for (int k = state.safetyFeasibilityBaseChecked + 1; k <= maxDepth; k++) {
                EncodingBudget.check();
                boolean fallbackToL2s = false;
                try (Context ctx = new Context()) {
                    TemporalTester tester = buildTester(ctx, k, true);
                    if (!tester.exactSafetyModel) {
                        if (cappedProbe || !strengtheningEnabled) {
                            return FeasibilityResult.unknown(k, "model contains liveness/fairness constraints");
                        }
                        fallbackToL2s = true;
                    } else {
                        Solver solver;
                        if (cappedProbe) {
                            int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                            if (qTimeout <= 0) {
                                return FeasibilityResult.unknown(Math.max(0, state.safetyFeasibilityBaseChecked),
                                        "upfront feasibility probe budget reached");
                            }
                            solver = TemporalTester.newSolver(
                                    ctx, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                        } else {
                            solver = newSolver(ctx);
                        }
                        tester.assertModelUpTo(solver, k - 1);

                        List<BoolExpr> loopChoices = new ArrayList<>(k);
                        BoolExpr[] loopVars = new BoolExpr[k];
                        List<BoolExpr> loopImplications = new ArrayList<>(k);
                        for (int loop = 0; loop < k; loop++) {
                            BoolExpr backEdge = tester.sameObservableState(k, loop, List.of());
                            if (backEdge.isFalse()) continue;
                            loopVars[loop] = ctx.mkBoolConst("feasLoop!" + loop);
                            loopImplications.add(ctx.mkImplies(loopVars[loop], backEdge));
                            loopChoices.add(loopVars[loop]);
                        }
                        BoolExpr anyLoop = tester.any(loopChoices);
                        if (!anyLoop.isFalse()) {
                            int qTimeout = 0;
                            if (cappedProbe) {
                                qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                                if (qTimeout <= 0) {
                                    return FeasibilityResult.unknown(Math.max(0, state.safetyFeasibilityBaseChecked),
                                            "upfront feasibility probe budget reached");
                                }
                                TemporalTester.configureSolver(
                                        ctx, solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                            }
                            solver.push();
                            try {
                                for (BoolExpr imp : loopImplications) solver.add(imp);
                                solver.add(anyLoop);
                                boolean hasLasso;
                                if (cappedProbe) {
                                    inFullTimeoutQuery = qTimeout >= fullTimeout;
                                    hasLasso = TemporalTester.checkSat(
                                            solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                                    inFullTimeoutQuery = false;
                                } else {
                                    inFullTimeoutQuery = true;
                                    hasLasso = checkSat(solver);
                                    inFullTimeoutQuery = false;
                                }
                                if (hasLasso) {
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
                                    Solution.Trace witness = new Solution.Trace(
                                            Sugarer.sugarStates(naming, tester.decodePrefix(model, k - 1)), chosenLoop);
                                    return FeasibilityResult.hasRun(k - 1, witness,
                                            "certified infinite model lasso (cycle closed at step " + k
                                                    + ", loop=" + chosenLoop + ")");
                                }
                            } finally {
                                solver.pop();
                            }
                        }

                        boolean hasPath;
                        if (cappedProbe) {
                            int qTimeout = TemporalTester.upfrontProbeQueryTimeoutMillis(fullTimeout);
                            if (qTimeout <= 0) {
                                return FeasibilityResult.unknown(Math.max(0, state.safetyFeasibilityBaseChecked),
                                        "upfront feasibility probe budget reached");
                            }
                            TemporalTester.configureSolver(
                                    ctx, solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                            for (BoolExpr c : tester.outClauses(k)) solver.add(c);
                            inFullTimeoutQuery = qTimeout >= fullTimeout;
                            hasPath = TemporalTester.checkSat(
                                    solver, options, TemporalTester.DEFAULT_KINDUCTION_TIMEOUT_MS, qTimeout);
                            inFullTimeoutQuery = false;
                        } else {
                            for (BoolExpr c : tester.outClauses(k)) solver.add(c);
                            inFullTimeoutQuery = true;
                            hasPath = checkSat(solver);
                            inFullTimeoutQuery = false;
                        }
                        if (!hasPath) {
                            return FeasibilityResult.noRun(k,
                                    "model has no infinite trace (NoInitPath at horizon " + k + ")");
                        }
                    }
                }
                if (fallbackToL2s) {
                    L2SChecker l2s = ensureL2s(state);
                    l2s.noteModelBaseCheckedThrough(0);
                    return fullL2sOnFairFallback
                            ? l2s.checkModelFeasibility(state.maxDepth, maxDepth)
                            : l2s.checkModelFeasibilityBounded(maxDepth);
                }
                state.safetyFeasibilityBaseChecked = k;
            }
            return FeasibilityResult.unknown(maxDepth,
                    "no certified model lasso found within depth " + maxDepth);
        } catch (Z3Backend.Inconclusive e) {
            if (inFullTimeoutQuery && !EncodingBudget.isExpired()) {
                state.safetyTimedOutAtFullTimeout = true;
                state.safetyTimeoutDetail = e.getMessage();
            }
            if (EncodingBudget.isExpired()) throw e;
            return FeasibilityResult.unknown(Math.max(0, state.safetyFeasibilityBaseChecked), e.getMessage());
        } catch (UnsupportedModel u) {
            return FeasibilityResult.unknown(Math.max(0, state.safetyFeasibilityBaseChecked),
                    "unsupported construct for k-induction: " + u.getMessage());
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
            RunState state,
            PhaseResult[] outResults,
            boolean[] alwaysViolatedAtInit,
            Runnable onProgress) {
        if (activeIndices.isEmpty()) return;

        List<Integer> pending = new ArrayList<>(activeIndices);
        int[] lookahead = new int[assertions.size()];
        String[] inconclusiveDetail = new String[assertions.size()];

        int stepCap = strengtheningEnabled ? Math.min(maxDepth, SAFETY_PRE_SPACER_STEP_CAP) : maxDepth;
        int spacerTriggerK = strengtheningEnabled ? Math.min(maxDepth, SAFETY_PRE_SPACER_BASE_CAP) : -1;
        boolean spacerAttempted = false;
        boolean[] allowDeepStep = new boolean[assertions.size()];
        boolean[] lookaheadRaisedAfterStepCap = new boolean[assertions.size()];
        Arrays.fill(allowDeepStep, !strengtheningEnabled);

        for (int k = 0; k <= maxDepth && !pending.isEmpty(); k++) {
            EncodingBudget.check();

            // 1. Base(k) check for each pending assertion.
            Iterator<Integer> it = pending.iterator();
            while (it.hasNext()) {
                int idx = it.next();
                if (k == 0 && isOneStepEdge[idx]) continue;
                int prevLookahead = lookahead[idx];
                try {
                    PhaseResult baseOutcome = checkBase(assertions.get(idx), checkDefined, k, lookahead, idx,
                            maxSuffixLength, state, alwaysViolatedAtInit);
                    if (lookahead[idx] > prevLookahead) {
                        allowDeepStep[idx] = true;
                        if (k > stepCap) lookaheadRaisedAfterStepCap[idx] = true;
                    }
                    if (baseOutcome != null) {
                        outResults[idx] = baseOutcome;
                        it.remove();
                        if (baseOutcome.outcome() == PhaseOutcome.VACUOUS_NO_RUN) {
                            state.recordNoRun(FeasibilityResult.noRun(baseOutcome.depth(), baseOutcome.detail()));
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
                        if (baseOutcome.outcome() == PhaseOutcome.CERTIFIED_FAIL) {
                            state.recordHasRun(FeasibilityResult.hasRun(
                                    baseOutcome.depth(), baseOutcome.certifiedTrace(), baseOutcome.detail()));
                        }
                    }
                } catch (Z3Backend.Inconclusive inc) {
                    if (EncodingBudget.isExpired()) throw inc;
                    outResults[idx] = new PhaseResult(PhaseOutcome.INCONCLUSIVE, k, null, List.of(), inc.getMessage());
                    it.remove();
                }
                onProgress.run();
            }

            if (k == 0 || pending.isEmpty()) continue;

            // 2. Simultaneous Step(k) with Houdini subset shrinking, capped at SAFETY_PRE_SPACER_STEP_CAP
            //    before Spacer CHC escalation to avoid quadratic SimplePath unrolling on large maxDepth.
            List<Integer> stepCandidates;
            if (k <= stepCap) {
                stepCandidates = pending;
            } else if (spacerAttempted) {
                stepCandidates = new ArrayList<>(pending.size());
                for (int idx : pending) if (allowDeepStep[idx]) stepCandidates.add(idx);
            } else {
                stepCandidates = List.of();
            }

            if (!stepCandidates.isEmpty()) {
                if (k > state.safetyStepMaxK) state.safetyStepMaxK = k;
                List<Integer> provedAtK = runSimultaneousStep(assertions, stepCandidates, checkDefined, isOneStepEdge,
                        lookahead, k, provedDefined, provedTruth, houdiniCache.current(), inconclusiveDetail);
                recordProved(assertions, pending, provedAtK, checkDefined, lookahead, k,
                        provedDefined, provedTruth, houdiniCache.current().size(), provedAtK.size() > 1, outResults);
                onProgress.run();
            }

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

            // 4. Spacer CHC (IC3/PDR) escalation once Base reaches spacerTriggerK.
            if (strengtheningEnabled && k == spacerTriggerK && !pending.isEmpty()) {
                spacerAttempted = true;
                SpacerChcChecker spacer = new SpacerChcChecker(source, core, lowering, options, low, high);
                SpacerChcChecker.Outcome[] lastOutcome = new SpacerChcChecker.Outcome[assertions.size()];
                boolean progress = true;
                while (progress && !pending.isEmpty()) {
                    progress = false;
                    Iterator<Integer> sit = pending.iterator();
                    while (sit.hasNext()) {
                        int idx = sit.next();
                        EncodingBudget.check();
                        Ir.Assertion a = assertions.get(idx);
                        state.safetySpacerCalls++;
                        SpacerChcChecker.Outcome outcome = spacer.tryProveStatus(
                                a, checkDefined, provedDefined, provedTruth, houdiniCache.current());
                        if (outcome == SpacerChcChecker.Outcome.PROVED) {
                            outResults[idx] = new PhaseResult(PhaseOutcome.PROVED, k, null, List.of(),
                                    "proved by Z3 Spacer CHC (IC3/PDR)");
                            if (checkDefined) provedDefined.add(a);
                            else provedTruth.add(a);
                            sit.remove();
                            progress = true;
                            onProgress.run();
                        } else {
                            lastOutcome[idx] = outcome;
                        }
                    }
                }

                // Only fall back to deep SimplePath Step for assertions outside Spacer's fragment
                // (e.g. Double/String or non-timeout UNKNOWN) or with dead-end lookahead > 0
                // (since Spacer encodes 1-step forward viability, not multi-step lookahead).
                List<Integer> fallbackStep = new ArrayList<>();
                boolean anyLookaheadRaised = false;
                for (int idx : pending) {
                    SpacerChcChecker.Outcome outcome = lastOutcome[idx];
                    if (outcome == SpacerChcChecker.Outcome.UNSUPPORTED || lookahead[idx] > 0) {
                        allowDeepStep[idx] = true;
                        fallbackStep.add(idx);
                        if (lookaheadRaisedAfterStepCap[idx]) anyLookaheadRaised = true;
                    }
                }
                int fallbackStartK = anyLookaheadRaised ? 1 : stepCap + 1;
                if (fallbackStartK <= k && !fallbackStep.isEmpty()) {
                    for (int stepK = fallbackStartK; stepK <= k && !fallbackStep.isEmpty(); stepK++) {
                        EncodingBudget.check();
                        if (stepK > state.safetyStepMaxK) state.safetyStepMaxK = stepK;
                        List<Integer> provedFallback = runSimultaneousStep(assertions, fallbackStep, checkDefined,
                                isOneStepEdge, lookahead, stepK, provedDefined, provedTruth,
                                houdiniCache.current(), inconclusiveDetail);
                        if (!provedFallback.isEmpty()) {
                            recordProved(assertions, pending, provedFallback, checkDefined, lookahead, stepK,
                                    provedDefined, provedTruth, houdiniCache.current().size(),
                                    provedFallback.size() > 1, outResults);
                            fallbackStep.removeAll(provedFallback);
                            onProgress.run();
                        }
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
            int[] lookahead, int idx, int maxSuffixLength, RunState state, boolean[] alwaysViolatedAtInit) {
        int baseHorizon = k + lookahead[idx];
        boolean knownHasRun = state.knownHasRun();
        int failStep;
        List<ClaferModel> prefix;
        boolean exactSafety;
        boolean alwaysViol0 = false;
        try (Context ctx = new Context()) {
            TemporalTester tester = buildTester(ctx, baseHorizon, true);
            CompiledAssertion compiled = new SafetyAssertionCompiler(tester).compile(assertion);
            Monitor monitor = checkDefined ? compiled.defined() : compiled.truth();

            Solver solver = newSolver(ctx);
            tester.assertModel(solver);
            monitor.assertInto(solver, true);

            // Verify at least one initial path of length baseHorizon exists (NoInitPath),
            // unless HAS_RUN was already certified or bounded feasibility already verified an
            // initial path through baseHorizon (deterministic monitors extend every model path).
            if (!knownHasRun && state.knownInitPathDepth() < baseHorizon && !checkSat(solver)) {
                return new PhaseResult(PhaseOutcome.VACUOUS_NO_RUN, baseHorizon, null, List.of(),
                        "model has no infinite trace (NoInitPath at horizon " + baseHorizon + ")");
            }

            // Base obligation: check whether any step m in [0 .. k] violates monitor.holds[m].
            List<BoolExpr> violations = new ArrayList<>();
            for (int m = 0; m <= k; m++) violations.add(tester.not1(monitor.holds()[m]));
            BoolExpr anyViolation = tester.any(violations);
            if (anyViolation.isFalse()) return null;

            solver.push();
            solver.add(anyViolation);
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

            // Check whether the assertion is violated at step 0 on EVERY initial state (e.g.
            // `assert [ 1 = 0 ]` or a contradiction with initial constraints). By
            // `not_possible_empty_iff_asserts_false` / `l2sSystem_reachable_bad_iff_emptiness_of_always_viol`,
            // any certified model trace immediately certifies a step-0 counterexample/undefinedness,
            // and emptiness checking covers the l2s proof without solving Spacer twice.
            if (k == 0 && lookahead[idx] == 0 && !monitor.oneStepEdge()) {
                if (monitor.holds()[0].isFalse() || monitor.holds()[0].simplify().isFalse()) {
                    alwaysViol0 = true;
                } else if (!exactSafety || knownHasRun) {
                    solver.push();
                    try {
                        solver.add(monitor.holds()[0]);
                        alwaysViol0 = !checkSat(solver);
                    } catch (Z3Backend.Inconclusive inc) {
                        if (EncodingBudget.isExpired()) throw inc;
                    } finally {
                        solver.pop();
                    }
                }
                if (alwaysViol0) alwaysViolatedAtInit[idx] = true;
            }
        }

        // Release the Base(k) Z3 context before opening fresh contexts for suffix certification or lookahead.
        if (alwaysViol0 && knownHasRun && state.modelFeasibility.witness() != null) {
            String label = checkDefined
                    ? "certified infinite lasso witness where assertion is undefined at step 0"
                    : "certified infinite lasso counterexample violating property at step 0";
            return new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, 0, state.modelFeasibility.witness(), List.of(),
                    label + " (" + state.modelFeasibility.detail() + ")");
        }

        if (exactSafety) {
            Solution.Trace certified = tryCertifyLasso(assertion, checkDefined, failStep, maxSuffixLength);
            if (certified != null) {
                return new PhaseResult(PhaseOutcome.CERTIFIED_FAIL, failStep, certified, List.of(),
                        "certified infinite lasso counterexample violating property at step " + failStep);
            }
        }

        // Check whether the failing prefix is actually a dead end that cannot extend forward.
        // If every initial state fails (`alwaysViol0`) and we already verified an initial path
        // exists up through `maxSuffixLength`, dead-end lookahead cannot eliminate the violation.
        int maxProbe = Math.max(1, maxSuffixLength);
        if (!(alwaysViol0 && (knownHasRun || state.knownInitPathDepth() >= maxProbe))) {
            int deadEndLookahead = findDeadEndLookahead(assertion, checkDefined, k, lookahead[idx], maxSuffixLength);
            if (deadEndLookahead >= 0) {
                lookahead[idx] = deadEndLookahead;
                if (isNoInitPath(k + lookahead[idx])) {
                    return new PhaseResult(PhaseOutcome.VACUOUS_NO_RUN, k + lookahead[idx], null, List.of(),
                            "model has no infinite trace (NoInitPath at horizon " + (k + lookahead[idx]) + ")");
                }
                return null;
            }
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
                    BoolExpr negHolds = tester.not1(groupMonitors.get(g).holds()[k]);
                    if (negHolds.isFalse()) continue;
                    solver.push();
                    try {
                        solver.add(negHolds);
                        if (checkSat(solver)) failed.add(idx);
                    } catch (Z3Backend.Inconclusive inc) {
                        if (EncodingBudget.isExpired()) throw inc;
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
