package org.clafer.alloy.solve;

import edu.mit.csail.sdg.alloy4.A4Reporter;
import edu.mit.csail.sdg.alloy4.Err;
import edu.mit.csail.sdg.alloy4.ErrorSyntax;
import edu.mit.csail.sdg.alloy4.ErrorWarning;
import edu.mit.csail.sdg.alloy4.Pos;
import edu.mit.csail.sdg.alloy4.SafeList;
import edu.mit.csail.sdg.ast.Command;
import edu.mit.csail.sdg.ast.CommandScope;
import edu.mit.csail.sdg.ast.Expr;
import edu.mit.csail.sdg.ast.ExprList;
import edu.mit.csail.sdg.ast.Func;
import edu.mit.csail.sdg.ast.Sig;
import edu.mit.csail.sdg.parser.CompModule;
import edu.mit.csail.sdg.parser.CompUtil;
import edu.mit.csail.sdg.translator.A4Options;
import edu.mit.csail.sdg.translator.A4Solution;
import edu.mit.csail.sdg.translator.A4TupleSet;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge.AtomRef;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge.Observable;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge.SymmetryMetadata;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge.TraceSpec;
import edu.mit.csail.sdg.translator.AlloySymmetryBridge.TupleRef;
import edu.mit.csail.sdg.translator.TranslateAlloyToKodkod;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.OptionalInt;
import java.util.Set;
import kodkod.engine.satlab.SATFactory;
import org.alloytools.solvers.natv.minisatprover.FixedMiniSatProver;

/**
 * An Alloy model in this JVM and its solutions: claferIG's {@code AlloyIG.java},
 * whose operations are the methods here rather than messages on a pipe. A
 * solution is Alloy's XML of it, as {@code AlloyIG} sends it.
 * <p>
 * The model is parsed from its text, in memory. The solutions of a dynamic
 * model, a trace each, are solved for one by one, without the traces given so
 * far ({@link #next}); {@link #fork} and {@link #nextConfiguration} give
 * other traces, and {@link #check} the counterexample of an assertion. The
 * unsat core of the model comes from the minisat prover, claferIG's fixed
 * one ({@link FixedMiniSatProver}).
 */
public final class AlloySession {

    // The only way to detect unsatisfiability is to wait for the minimized callback to be called.
    // If it is called, then unsatisfiable. Otherwise not. See alloy4whole/SimpleReporter.java.
    private static final class Reporter extends A4Reporter {

        private int minimizedBefore;
        private int minimizedAfter;

        @Override
        public void warning(ErrorWarning msg) {
            System.err.print("Relevance Warning:\n" + (msg.toString().trim()) + "\n\n");
            System.err.flush();
        }

        @Override
        public void minimized(Object command, int before, int after) {
            minimizedBefore = before;
            minimizedAfter = after;
            super.minimized(command, before, after);
        }
    }

    /**
     * A sig of the model, as {@code load} sends it.
     *
     * @param label its label, e.g., {@code this/c0_A}
     * @param multiplicity {@code One}, {@code Lone}, {@code Some} or
     * {@code Any}
     * @param subset the type of a subset sig, without its braces, or empty
     * @param startingScope its scope in the command, if any
     */
    public record SigInfo(String label, String multiplicity, String subset, OptionalInt startingScope) {
    }

    /**
     * The sigs of the model and the global scope of its command.
     */
    public record Loaded(List<SigInfo> sigs, int globalScope) {
    }

    static {
        // Alloy logs its progress at the info level and warns whenever a native solver is garbage collected.
        if (System.getProperty("org.slf4j.simpleLogger.defaultLogLevel") == null) {
            System.setProperty("org.slf4j.simpleLogger.defaultLogLevel", "error");
        }
        AlloyNativeLibs.configure();
    }

    private final Reporter rep = new Reporter();
    private CompModule world;
    private SafeList<Sig> sigs;
    private Command command;
    // Alloy parses the model from a temporary file; positions only match with its name.
    private String modelFile = "";
    private A4Solution ans;
    // The solution of the model, as solved by the last resolve: if it is unsatisfiable, the
    // model has no instances, and its unsat core explains why.
    private A4Solution resolved;
    // The command that produced `resolved`, and the lazily computed prover solution for its unsat core.
    private Command resolvedCommand;
    private A4Solution proverResolved;
    private int proverCoreMinimization = -1;
    private boolean dynamic;
    private boolean allStaticTemporal;
    // In a dynamic model, the traces given so far are excluded from the next solutions, and the
    // configurations given so far from the next configuration. The next trace is solved for
    // when it is asked for, after the trace shown last.
    private record CapturedTrace(TraceSpec spec, int boundsVersion) {
    }

    private List<CapturedTrace> givenTraces = new ArrayList<>();
    private List<CapturedTrace> givenConfigurations = new ArrayList<>();
    // Optional Clafer containment metadata enabling Kodkod-level symmetry breaking.
    private SymmetryMetadata symmetryMetadata;
    private boolean symmetryBreakingEnabled = true;
    private boolean constraintsMutated;
    private boolean resolvedWithSymmetry;
    // Incremented whenever scopes, bitwidth, or symmetry state change so previously
    // captured TraceSpecs do not pin concrete atoms against a different partition.
    private int boundsVersion;
    private int ansBoundsVersion;
    private int pendingBoundsVersion;
    private int shownBoundsVersion;
    // Only the latest displayed solution is kept pending. Convert it to a snapshot
    // before advancing, so a long `next` session does not retain every solver state.
    private A4Solution pendingConfiguration;
    private A4Solution shown;
    private boolean stale;
    // the static model gave its last instance
    private boolean exhausted;
    private final A4Options options = new A4Options();
    private Util.State<StateExtra> state;

    public AlloySession() {
        this(defaultSolver());
    }

    AlloySession(SATFactory solver) {
        options.coreMinimization = 2; // fastest
        // Partial instance inference triggers quadratic PardinusBounds.resolve() overhead on
        // Alloy 6.2.0 and slows static model translation even with Alloy PR #355.
        options.inferPartialInstance = false;
        options.solver = solver;
    }

    private static SATFactory defaultSolver() {
        // The prover is not available on every platform (notably Windows).
        SATFactory prover = new FixedMiniSatProver.Factory();
        return prover.isPresent() ? prover : SATFactory.get("sat4j");
    }

    /** Whether the original model is UNSAT at the current scopes, independently of enumeration. */
    public boolean isUnsatisfiable() {
        return resolved != null && !resolved.satisfiable();
    }

    public boolean supportsUnsatCores() {
        return options.solver.prover();
    }

    /**
     * {@code load}: parses the model.
     *
     * @throws Err the errors of the model
     */
    public Loaded load(String model) throws Err {
        return load(model, null);
    }

    /**
     * Parses the model with optional Clafer containment metadata for sound
     * Kodkod-level symmetry breaking.
     */
    Loaded load(String model, SymmetryMetadata symmetryMetadata) throws Err {
        world = CompUtil.parseEverything_fromString(rep, model);
        sigs = world.getAllSigs();
        Util.splitFacts(world.getAllReachableSigs());
        command = world.getAllCommands().get(0);
        boolean mutable = hasMutableRelations(sigs);
        dynamic = mutable || command.maxprefix > 0;
        allStaticTemporal = dynamic && !mutable;
        modelFile = command.pos.filename;
        this.symmetryMetadata = symmetryMetadata;
        this.constraintsMutated = false;
        this.resolvedWithSymmetry = false;
        this.boundsVersion++;
        List<SigInfo> infos = new ArrayList<>();
        for (Sig sig : sigs) {
            CommandScope scope = command.getScope(sig);
            infos.add(new SigInfo(sig.label, multiplicity(sig),
                    sig instanceof Sig.PrimSig ? "" : removeCurly(sig.type().toString()),
                    scope == null ? OptionalInt.empty() : OptionalInt.of(scope.startingScope)));
        }
        return new Loaded(infos, command.overall);
    }

    /** Enables or disables Clafer symmetry breaking (used by soundness tests). */
    void setSymmetryBreakingEnabled(boolean enabled) {
        if (this.symmetryBreakingEnabled != enabled) {
            this.symmetryBreakingEnabled = enabled;
            this.boundsVersion++;
        }
    }

    private SymmetryMetadata activeSymmetry() {
        return symmetryBreakingEnabled && !constraintsMutated ? symmetryMetadata : null;
    }

    /**
     * @return whether the model has mutable sigs or fields: its solutions are
     * traces
     */
    public boolean isDynamic() {
        return dynamic;
    }

    /**
     * {@code resolve}: solves the command again, from its first solution.
     */
    public void resolve() throws Err {
        rep.minimizedBefore = 0;
        rep.minimizedAfter = 0;
        givenTraces = new ArrayList<>();
        givenConfigurations = new ArrayList<>();
        pendingConfiguration = null;
        shown = null;
        stale = false;
        exhausted = false;
        proverResolved = null;
        proverCoreMinimization = -1;
        resolvedCommand = command;
        A4Options resolveOptions = dynamic ? options : withoutSkolems(options);
        if (useFastInitialSolver()) {
            resolveOptions = withoutCore(resolveOptions);
        }
        SymmetryMetadata sym = activeSymmetry();
        resolvedWithSymmetry = sym != null;
        ans = executeAlloy(rep, command, resolveOptions, sym, List.of());
        ansBoundsVersion = boundsVersion;
        resolved = ans;
    }

    /**
     * {@code next}: the next solution, if any.
     */
    public Optional<String> next() throws Err {
        if (exhausted) {
            return Optional.empty();
        }
        if (stale) {
            flushPendingConfiguration(stateFields(world.getAllReachableSigs()));
            if (dynamic) {
                // Alloy does not enumerate the traces of a temporal model: it gives few of them,
                // of the length it found first, or none at all, depending on the model. Instead,
                // the next trace is solved for, without the traces given so far. The reporter of
                // the model stays as it is, since no more traces is not an unsat core of the model.
                ans = executeAlloy(new Reporter(), command, withoutCore(options),
                        activeSymmetry(), activeSpecs(givenTraces));
                ansBoundsVersion = boundsVersion;
            } else {
                A4Solution nextAns = ans.next();
                // AlloyIG quits here: the static model has no more instances
                if (nextAns == ans) {
                    exhausted = true;
                    stale = false;
                    return Optional.empty();
                }
                ans = nextAns;
            }
            stale = false;
        }
        if (!ans.satisfiable()) {
            return Optional.empty();
        }
        String xml = toXml(ans);
        if (dynamic) {
            List<Sig.Field> fields = stateFields(world.getAllReachableSigs());
            givenTraces.add(new CapturedTrace(
                    captureTrace(ans, fields, fields, ans.getTraceLength(), true, false, true),
                    ansBoundsVersion));
        }
        pendingConfiguration = ans;
        pendingBoundsVersion = ansBoundsVersion;
        shown = ans;
        shownBoundsVersion = ansBoundsVersion;
        stale = true;
        return Optional.of(xml);
    }

    /**
     * {@code fork}: a trace with the same states as the trace shown last
     * before the given state, which differs from the traces given so far.
     */
    public Optional<String> fork(int forkState) throws Err {
        return other(true, forkState);
    }

    /**
     * {@code nextConfiguration}: a trace whose relations that do not change
     * over time differ from those of the traces given so far, or an instance
     * of a static model whose structure differs from those of the instances
     * given so far.
     */
    public Optional<String> nextConfiguration() throws Err {
        return other(false, 0);
    }

    private Optional<String> other(boolean fork, int forkState) throws Err {
        // Both differ from the traces given so far.
        A4Solution other = null;
        if ((dynamic || !fork) && shown != null) {
            List<Sig.Field> fields = stateFields(world.getAllReachableSigs());
            flushPendingConfiguration(fields);
            List<TraceSpec> specs = new ArrayList<>(givenTraces.size() + (fork ? 1 : givenConfigurations.size()));
            specs.addAll(activeSpecs(givenTraces));
            if (fork) {
                TraceSpec prefix = captureTrace(shown, fields, fields, forkState, false, true, true);
                specs.add(shownBoundsVersion == boundsVersion ? prefix : prefix.withoutPinning());
            } else {
                specs.addAll(activeSpecs(givenConfigurations));
            }
            other = executeAlloy(new Reporter(), command,
                    withoutCore(dynamic ? options : withoutSkolems(options)),
                    activeSymmetry(), specs);
        }
        if (other == null || !other.satisfiable()) {
            return Optional.empty();
        }
        String xml = toXml(other);
        List<Sig.Field> fields = stateFields(world.getAllReachableSigs());
        shown = other;
        shownBoundsVersion = boundsVersion;
        if (dynamic) {
            givenTraces.add(new CapturedTrace(
                    captureTrace(other, fields, fields, other.getTraceLength(), true, false, true),
                    boundsVersion));
        }
        pendingConfiguration = other;
        pendingBoundsVersion = boundsVersion;
        ans = other;
        ansBoundsVersion = boundsVersion;
        stale = true;
        exhausted = false;
        return Optional.of(xml);
    }

    /**
     * {@code check}: the counterexample of the assertion with the given label,
     * at the scopes and the trace length of the model, if any. It has no unsat
     * core. The solutions of the model stay as they are.
     */
    public Optional<String> check(String assertion) throws Err {
        A4Options checkOptions = withoutCore(options);
        A4Solution counterexample = null;
        for (Command a : world.getAllCommands()) {
            if (a.check && a.label.equals(assertion)) {
                Command c = command;
                counterexample = executeAlloy(new Reporter(),
                        new Command(a.pos, a.nameExpr, a.label, true, c.overall, c.bitwidth, c.maxseq,
                                c.minprefix, c.maxprefix, a.expects, c.scope, c.additionalExactScopes,
                                a.commandKeyword, a.formula, a.parent),
                        checkOptions, activeSymmetry(), List.of());
            }
        }
        return counterexample != null && counterexample.satisfiable()
                ? Optional.of(toXml(counterexample)) : Optional.empty();
    }

    /** Checks model feasibility at the active bounds without consuming or blocking solutions. */
    public boolean hasInstance() throws Err {
        // Escapes can put an arbitrary run/check command first. Assertion checks use only its
        // bounds, so feasibility must likewise exclude that command's predicate or negated assertion.
        Command c = command;
        Command feasibility = new Command(c.pos, c.nameExpr, "model feasibility", false,
                c.overall, c.bitwidth, c.maxseq, c.minprefix, c.maxprefix, -1,
                c.scope, c.additionalExactScopes, c.commandKeyword, world.getAllReachableFacts(), null);
        return executeAlloy(new Reporter(), feasibility, withoutCore(options),
                activeSymmetry(), List.of()).satisfiable();
    }

    /** The active explicit step bound; an escaped command may leave Alloy's default unspecified. */
    public OptionalInt maxTraceLength() {
        return command.maxprefix > 0 ? OptionalInt.of(command.maxprefix) : OptionalInt.empty();
    }

    /**
     * Whether every selected assertion holds within the active scopes, bitwidth
     * and trace bounds. Negates the conjunction of complete Alloy assertions,
     * retaining their attachment, temporal and definedness guards. Like
     * {@link #check}, this leaves the model's enumeration and unsat core alone.
     * An empty selection holds vacuously; unknown assertion names are rejected.
     */
    public boolean checkAllHold(List<String> assertionNames) throws Err {
        if (assertionNames.isEmpty()) {
            return true;
        }
        Map<String, Expr> assertions = new java.util.HashMap<>();
        for (var assertion : world.getAllAssertions()) {
            assertions.put(assertion.label, assertion.expr);
        }
        List<Expr> bodies = new ArrayList<>();
        for (String name : assertionNames) {
            Expr body = assertions.get(name);
            if (body == null) {
                throw new IllegalArgumentException("Unknown assertion: " + name);
            }
            bodies.add(body);
        }
        Expr formula = world.getAllReachableFacts().and(
                ExprList.make(Pos.UNKNOWN, Pos.UNKNOWN, ExprList.Op.AND, bodies).not());
        Command c = command;
        Command batch = new Command(c.pos, c.nameExpr, "checkAll", true, c.overall, c.bitwidth, c.maxseq,
                c.minprefix, c.maxprefix, -1, c.scope, c.additionalExactScopes,
                c.commandKeyword, formula, null);
        A4Solution counterexample = executeAlloy(new Reporter(), batch, withoutCore(options),
                activeSymmetry(), List.of());
        return !counterexample.satisfiable();
    }

    /**
     * {@code setGlobalScope}.
     */
    public void setGlobalScope(int scopeSize) {
        Command c = command;
        command = new Command(c.pos, c.nameExpr, c.label, c.check, scopeSize, c.bitwidth, c.maxseq, c.minprefix,
                c.maxprefix, c.expects, c.scope, c.additionalExactScopes, c.commandKeyword, c.formula, c.parent);
        boundsVersion++;
    }

    /**
     * {@code setScope}: the scope of the sig with the given label.
     */
    public void setScope(String sigName, int scopeSize) throws ErrorSyntax {
        Sig sig = Util.findSig(sigName, sigs);
        List<CommandScope> scope = setScopeSize(sig, scopeSize, command.scope);
        Command c = command;
        command = new Command(c.pos, c.nameExpr, c.label, c.check, c.overall, c.bitwidth, c.maxseq, c.minprefix,
                c.maxprefix, c.expects, scope, c.additionalExactScopes, c.commandKeyword, c.formula, c.parent);
        boundsVersion++;
    }

    /**
     * {@code setBitwidth}.
     */
    public void setBitwidth(int bitwidth) {
        if (bitwidth < 1) {
            throw new IllegalArgumentException(bitwidth + " is an invalid bitwidth.");
        }
        Command c = command;
        command = new Command(c.pos, c.nameExpr, c.label, c.check, c.overall, bitwidth, c.maxseq, c.minprefix,
                c.maxprefix, c.expects, c.scope, c.additionalExactScopes, c.commandKeyword, c.formula, c.parent);
        boundsVersion++;
    }

    /**
     * {@code setMaxTraceLength}.
     */
    public void setMaxTraceLength(int maxTraceLength) {
        if (maxTraceLength < 1) {
            throw new IllegalArgumentException(maxTraceLength + " is an invalid trace length.");
        }
        command = withTraceLength(command, Math.min(command.minprefix, maxTraceLength), maxTraceLength);
    }

    /**
     * {@code unsatCoreMinimization}: 0 (best), 1 or 2 (fastest).
     */
    public void setUnsatCoreMinimization(int level) {
        if (level < 0 || level > 2) {
            throw new IllegalArgumentException(level + " is in invalid optimization level.");
        }
        options.coreMinimization = level;
    }

    /**
     * {@code saveState}: to generate counterexamples, the model is mutated;
     * its state is saved first and restored once completed.
     */
    public void saveState() {
        state = Util.saveState(sigs, new StateExtra(rep.minimizedBefore, rep.minimizedAfter, ans, resolved,
                resolvedCommand, proverResolved, proverCoreMinimization, command,
                List.copyOf(givenTraces), List.copyOf(givenConfigurations),
                constraintsMutated, resolvedWithSymmetry, boundsVersion, ansBoundsVersion,
                pendingBoundsVersion, shownBoundsVersion, pendingConfiguration, shown, stale, exhausted));
    }

    /**
     * {@code restoreState}.
     */
    public void restoreState() {
        StateExtra extra = Util.restoreState(state, sigs);
        rep.minimizedBefore = extra.minimizedBefore();
        rep.minimizedAfter = extra.minimizedAfter();
        ans = extra.answer();
        resolved = extra.resolved();
        resolvedCommand = extra.resolvedCommand();
        proverResolved = extra.proverResolved();
        proverCoreMinimization = extra.proverCoreMinimization();
        command = extra.command();
        givenTraces = new ArrayList<>(extra.givenTraces());
        givenConfigurations = new ArrayList<>(extra.givenConfigurations());
        constraintsMutated = extra.constraintsMutated();
        resolvedWithSymmetry = extra.resolvedWithSymmetry();
        boundsVersion = extra.boundsVersion();
        ansBoundsVersion = extra.ansBoundsVersion();
        pendingBoundsVersion = extra.pendingBoundsVersion();
        shownBoundsVersion = extra.shownBoundsVersion();
        pendingConfiguration = extra.pendingConfiguration();
        shown = extra.shown();
        stale = extra.stale();
        exhausted = extra.exhausted();
    }

    /**
     * {@code removeConstraint}: the constraint at the span, as the unsat core
     * gives it (the second column one more than Alloy's).
     *
     * @throws IllegalStateException if there is no constraint at the span
     */
    public void removeConstraint(int y, int x, int y2, int x2) {
        if (!tryRemoveConstraint(y, x, y2, x2)) {
            throw new IllegalStateException(String.format(
                    "Cannot remove constraint (line=%d, column=%d)-(line=%d, column=%d)",
                    y, x, y2, x2 - 1));
        }
    }

    /**
     * Attempts to remove the constraint at the given unsat-core span.
     *
     * @return {@code true} if the constraint was found and removed, {@code false} otherwise
     */
    public boolean tryRemoveConstraint(int y, int x, int y2, int x2) {
        // The second column is one less than it should be. Not sure if Alloy bug or intended.
        Pos constraint = new Pos(modelFile, x, y, x2 - 1, y2);
        Command newCommand = Util.removeGlobalConstraint(constraint, command);
        if (newCommand == null) {
            if (!Util.removeLocalConstraint(constraint, sigs)) {
                return false;
            }
        } else {
            command = newCommand;
        }
        constraintsMutated = true;
        boundsVersion++;
        return true;
    }

    /**
     * {@code unsatCore}: the spans of the constraints of the unsat core of the
     * model, each as {line, column, line, column + 1}, or none. Only the model
     * has an unsat core: not the next solution, when the solutions of the
     * model run out. Alloy reports no minimized core when it finds the model
     * unsatisfiable without solving, e.g., {@code [ some b ]} and
     * {@code [ no b ]}, so the core is not checked by its size.
     *
     * @throws Err if the prover cannot compute the explanation
     */
    public List<int[]> unsatCore() throws Err {
        List<int[]> core = new ArrayList<>();
        if (isUnsatisfiable() && supportsUnsatCores()) {
            A4Solution coreSol = resolved;
            if (proverResolved != null && proverCoreMinimization == options.coreMinimization) {
                coreSol = proverResolved;
            } else if (useFastInitialSolver() || resolvedWithSymmetry) {
                Reporter coreRep = new Reporter();
                A4Options coreOptions = dynamic ? options : withoutSkolems(options);
                coreSol = executeAlloy(coreRep, resolvedCommand != null ? resolvedCommand : command,
                        coreOptions, null, List.of());
                rep.minimizedBefore = coreRep.minimizedBefore;
                rep.minimizedAfter = coreRep.minimizedAfter;
                proverResolved = coreSol;
                proverCoreMinimization = options.coreMinimization;
            }
            Set<Pos> unsatCore = coreSol.highLevelCore().a;
            for (Pos p : unsatCore) {
                // The second column is one less than it should be.
                core.add(new int[]{p.y, p.x, p.y2, p.x2 + 1});
            }
        }
        return core;
    }

    private boolean useFastInitialSolver() {
        return options.solver.prover() && SATFactory.find("minisat").filter(SATFactory::isPresent).isPresent();
    }

    // Alloy's BoundsComputer.size(sig, n, false) encodes a non-exact scope n >= 2 on a
    // non-top-level signature whose upper bound exceeds n as n nested existential quantifiers
    // (O(upper^n) in FOL2BoolTranslator). Simply omitting the CommandScope is not enough because
    // ScopeComputer.derive_abstract_scope() re-infers n as the sum of the children's scopes.
    // For an intermediate abstract signature whose direct children already enforce a total upper
    // bound <= n (and are not all fixed-lower-bound), raising its non-exact scope to its top-level
    // ancestor's scope prevents derive_abstract_scope() from re-inferring n and guarantees
    // upper.size() <= scope without allocating any extra atoms or relaxing any constraint.
    // Works around a Pardinus 6.2.0 off-by-one bug in TemporalPardinusSolver$SolutionIterator:
    // its constructor advances `current_trace` with `while (translation.trivial() && current_trace <= maxTraceLength)`,
    // which can exit at `current_trace = maxTraceLength + 1` with a non-trivial translation;
    // `nextNonTrivialSolutionSAT` then skips its `<= maxTraceLength` loop and calls `unsat(null, stats)`.
    // For all-static temporal models every trace is constant across ticks, so retrying at exact length
    // `maxTraceLength + 1` (known non-trivial) preserves exact satisfiability and infinite behaviors.
    private A4Solution executeAlloy(A4Reporter reporter, Command cmd, A4Options opts,
            SymmetryMetadata sym, List<TraceSpec> specs) throws Err {
        Command prepared = prepareCommand(cmd);
        if (!opts.solver.prover()
                && opts.decompose_mode == 0
                && !(opts.solver instanceof SimplifyingSatSolver.Factory)
                && "minisat".equals(opts.solver.id())) {
            int[] primaryVars = {-1};
            A4Reporter baseReporter = reporter != null ? reporter : A4Reporter.NOP;
            reporter = new A4Reporter(baseReporter) {
                @Override
                public void solve(int step, int primary, int totalVariables, int clauses) {
                    // Ignore Alloy's synthetic solve(0, 0, 0, 0) emitted after a trivial first
                    // solution, which would clobber the -1 sentinel of a pre-translated next solver.
                    if (totalVariables > 0 || clauses > 0) {
                        primaryVars[0] = primary;
                    }
                    super.solve(step, primary, totalVariables, clauses);
                }
            };
            opts = opts.dup();
            opts.solver = new SimplifyingSatSolver.Factory(
                    opts.solver, () -> primaryVars[0], () -> primaryVars[0] = -1);
        }
        try {
            return AlloySymmetryBridge.execute(reporter, world.getAllReachableSigs(), prepared, opts, sym, specs);
        } catch (Err err) {
            if (allStaticTemporal && prepared.maxprefix > 0 && isPardinusTrivialUnsatNpe(err)) {
                int retryLength = prepared.maxprefix + 1;
                return AlloySymmetryBridge.execute(reporter, world.getAllReachableSigs(),
                        withTraceLength(prepared, retryLength, retryLength), opts, sym, specs);
            }
            throw err;
        }
    }

    private static boolean isPardinusTrivialUnsatNpe(Throwable error) {
        for (Throwable cur = error; cur != null; cur = cur.getCause()) {
            if (cur instanceof NullPointerException) {
                StackTraceElement[] stack = cur.getStackTrace();
                if (stack.length > 0
                        && "kodkod.engine.TemporalPardinusSolver".equals(stack[0].getClassName())
                        && "unsat".equals(stack[0].getMethodName())) {
                    return true;
                }
            }
        }
        return false;
    }

    private Command prepareCommand(Command c) throws Err {
        if (sigs == null) {
            return c;
        }
        Map<Sig, CommandScope> bySig = new java.util.IdentityHashMap<>();
        for (CommandScope cs : c.scope) {
            bySig.put(cs.sig, cs);
        }
        Map<Sig.PrimSig, Long> effectiveUpper = new java.util.IdentityHashMap<>();
        Map<Sig.PrimSig, Integer> raised = new java.util.IdentityHashMap<>();
        for (Sig s : sigs) {
            if (!(s instanceof Sig.PrimSig ps) || ps.builtin || ps.isTopLevel() || ps.isAbstract == null) {
                continue;
            }
            if (ps.children().isEmpty() || allExactDescendants(ps, bySig)) {
                continue;
            }
            CommandScope cs = bySig.get(ps);
            if (cs != null && (cs.isExact || cs.startingScope != cs.endingScope || cs.startingScope < 2)) {
                continue;
            }
            int topScope = topLevelScope(ps, c, bySig);
            if (topScope < 2) {
                continue;
            }
            long childSum = childrenUpperBound(ps, bySig, effectiveUpper);
            if (childSum < 2 || childSum >= topScope) {
                continue;
            }
            if (cs == null || (cs.startingScope < topScope && childSum <= cs.startingScope)) {
                raised.put(ps, topScope);
            }
        }
        if (raised.isEmpty()) {
            return c;
        }
        List<CommandScope> updated = new ArrayList<>(c.scope.size() + raised.size());
        for (CommandScope cs : c.scope) {
            Integer target = cs.sig instanceof Sig.PrimSig ps ? raised.remove(ps) : null;
            updated.add(target != null ? setCommandScopeSize(target, cs) : cs);
        }
        for (var entry : raised.entrySet()) {
            updated.add(new CommandScope(entry.getKey(), false, entry.getValue()));
        }
        return new Command(c.pos, c.nameExpr, c.label, c.check, c.overall, c.bitwidth, c.maxseq,
                c.minprefix, c.maxprefix, c.expects, updated, c.additionalExactScopes,
                c.commandKeyword, c.formula, c.parent);
    }

    private static int topLevelScope(Sig.PrimSig sig, Command c, Map<Sig, CommandScope> bySig) {
        Sig.PrimSig top = sig;
        while (!top.isTopLevel()) {
            top = top.parent;
        }
        CommandScope cs = bySig.get(top);
        if (cs != null) {
            return cs.startingScope == cs.endingScope ? cs.startingScope : -1;
        }
        if (top.isOne != null || top.isLone != null) {
            return 1;
        }
        return c.overall >= 0 ? c.overall : (c.scope.isEmpty() ? 3 : -1);
    }

    private static boolean allExactDescendants(Sig.PrimSig sig, Map<Sig, CommandScope> bySig) {
        CommandScope cs = bySig.get(sig);
        if ((sig.isOne != null && sig.isVariable == null) || (cs != null && cs.isExact)) {
            return true;
        }
        if (sig.isAbstract == null || sig.children().isEmpty()) {
            return false;
        }
        for (Sig.PrimSig child : sig.children()) {
            if (!allExactDescendants(child, bySig)) {
                return false;
            }
        }
        return true;
    }

    private static long childrenUpperBound(Sig.PrimSig sig, Map<Sig, CommandScope> bySig,
            Map<Sig.PrimSig, Long> memo) {
        SafeList<Sig.PrimSig> children = sig.children();
        if (children.isEmpty()) {
            return -1;
        }
        long childSum = 0;
        for (Sig.PrimSig child : children) {
            long bound = effectiveUpperBound(child, bySig, memo);
            if (bound < 0) {
                return -1;
            }
            childSum += bound;
        }
        return childSum;
    }

    private static long effectiveUpperBound(Sig.PrimSig sig, Map<Sig, CommandScope> bySig,
            Map<Sig.PrimSig, Long> memo) {
        Long cached = memo.get(sig);
        if (cached != null) {
            return cached;
        }
        long result = -1;
        if (sig.isOne != null || sig.isLone != null) {
            result = 1;
        } else if (sig.isAbstract != null) {
            SafeList<Sig.PrimSig> children = sig.children();
            if (!children.isEmpty()) {
                long sum = 0;
                boolean allBounded = true;
                for (Sig.PrimSig child : children) {
                    long b = effectiveUpperBound(child, bySig, memo);
                    if (b < 0) {
                        allBounded = false;
                        break;
                    }
                    sum += b;
                }
                if (allBounded) {
                    result = sum;
                }
            }
        }
        CommandScope cs = bySig.get(sig);
        if (cs != null && cs.startingScope == cs.endingScope
                && (cs.isExact || cs.startingScope <= 1 || sig.isTopLevel() || sig.isAbstract == null)) {
            long csBound = cs.startingScope;
            result = result < 0 ? csBound : Math.min(result, csBound);
        }
        memo.put(sig, result);
        return result;
    }

    // ----------------------------------------------------------------------
    // AlloyIG's helpers
    // ----------------------------------------------------------------------
    private record StateExtra(int minimizedBefore, int minimizedAfter, A4Solution answer, A4Solution resolved,
            Command resolvedCommand, A4Solution proverResolved, int proverCoreMinimization,
            Command command, List<CapturedTrace> givenTraces, List<CapturedTrace> givenConfigurations,
            boolean constraintsMutated, boolean resolvedWithSymmetry, int boundsVersion, int ansBoundsVersion,
            int pendingBoundsVersion, int shownBoundsVersion, A4Solution pendingConfiguration,
            A4Solution shown, boolean stale, boolean exhausted) {
    }

    private List<TraceSpec> activeSpecs(List<CapturedTrace> captured) {
        List<TraceSpec> specs = new ArrayList<>(captured.size());
        for (CapturedTrace ct : captured) {
            specs.add(ct.boundsVersion() == boundsVersion ? ct.spec() : ct.spec().withoutPinning());
        }
        return specs;
    }

    private void flushPendingConfiguration(List<Sig.Field> fields) throws Err {
        if (pendingConfiguration == null) {
            return;
        }
        TraceSpec spec = dynamic
                ? captureTrace(pendingConfiguration, staticFields(fields), fields, 1, false, false, false)
                : captureStaticStructure(pendingConfiguration, world.getAllReachableSigs());
        givenConfigurations.add(new CapturedTrace(spec, pendingBoundsVersion));
        pendingConfiguration = null;
    }

    private static CommandScope setCommandScopeSize(int scopeSize, CommandScope cs) throws ErrorSyntax {
        return new CommandScope(cs.pos, cs.sigPos, cs.sig, cs.isExact, scopeSize, scopeSize, cs.increment);
    }

    private static List<CommandScope> setScopeSize(Sig sig, int scopeSize, List<CommandScope> scope)
            throws ErrorSyntax {
        List<CommandScope> newScope = new ArrayList<>();
        boolean found = false;
        for (CommandScope cs : scope) {
            if (sig.equals(cs.sig)) {
                found = true;
                newScope.add(setCommandScopeSize(scopeSize, cs));
            } else {
                newScope.add(cs);
            }
        }
        if (!found) {
            newScope.add(new CommandScope(sig, false, scopeSize));
        }
        return newScope;
    }

    private static String toXml(A4Solution ans) throws Err {
        StringWriter xml = new StringWriter();
        ans.writeXML(new PrintWriter(xml), Collections.<Func>emptyList(), null);
        return xml.toString();
    }

    // Whether the model declares any mutable (`var`) sigs or fields.
    private static boolean hasMutableRelations(SafeList<Sig> sigs) {
        for (Sig sig : sigs) {
            if (sig.isVariable != null) {
                return true;
            }
            for (Sig.Field field : sig.getFields()) {
                if (field.isVariable != null) {
                    return true;
                }
            }
        }
        return false;
    }

    // The relations of the instance in a state of a trace: the containment relations of the
    // clafers (r_c0_name) and their references (c0_name_ref).
    private static List<Sig.Field> stateFields(Iterable<Sig> sigs) {
        List<Sig.Field> fields = new ArrayList<>();
        for (Sig sig : sigs) {
            for (Sig.Field field : sig.getFields()) {
                if (isContainmentField(field) || isReferenceField(field)) {
                    fields.add(field);
                }
            }
        }
        return fields;
    }

    private static boolean isReferenceField(Sig.Field field) {
        String owner = field.sig.label;
        String shortOwner = owner.startsWith("this/") ? owner.substring(5) : owner;
        return field.label.equals(shortOwner + "_ref")
                || (field.label.endsWith("_ref") && !field.label.startsWith("r_"));
    }

    private static boolean isContainmentField(Sig.Field field) {
        return field.label.startsWith("r_") && !isReferenceField(field);
    }

    // The given relations as they are seen in a state: the references of the clafers in it. The
    // model constrains a reference only while its clafer is alive, so a clafer that is not in the
    // state has any value, and a trace that differs only in such values is the same trace. A
    // clafer is alive when it is the child of a clafer, which is alive itself (the parent of
    // each child is alive in the model).
    private static List<Expr> visible(List<Sig.Field> fields, List<Sig.Field> all) {
        Expr alive = null;
        for (Sig.Field field : all) {
            if (isContainmentField(field)) {
                Expr children = Sig.UNIV.join(field);
                alive = alive == null ? children : alive.plus(children);
            }
        }
        List<Expr> visible = new ArrayList<>();
        for (Sig.Field field : fields) {
            visible.add(alive != null && isReferenceField(field) ? alive.domain(field) : field);
        }
        return visible;
    }

    // The relations of a configuration of a dynamic model, which do not change over time.
    private static List<Sig.Field> staticFields(List<Sig.Field> fields) {
        List<Sig.Field> statics = new ArrayList<>();
        for (Sig.Field field : fields) {
            if (field.isVariable == null) {
                statics.add(field);
            }
        }
        return statics;
    }

    private static TraceSpec captureTrace(A4Solution ans, List<Sig.Field> fields, List<Sig.Field> all,
            int count, boolean withLoop, boolean positive, boolean fullTrace) throws Err {
        List<Expr> evalExprs = visible(fields, all);
        boolean hasContainment = all.stream().anyMatch(AlloySession::isContainmentField);
        List<Observable> observables = new ArrayList<>(fields.size());
        for (Sig.Field field : fields) {
            observables.add(new Observable.FieldObs(field, hasContainment && isReferenceField(field)));
        }
        return captureSnapshot(ans, observables, evalExprs, count, withLoop, positive, fullTrace);
    }

    private static TraceSpec captureStaticStructure(A4Solution ans, Iterable<Sig> sigs) throws Err {
        List<Observable> observables = new ArrayList<>();
        List<Expr> evalExprs = new ArrayList<>();
        for (Sig sig : sigs) {
            if (!sig.builtin && sig.isAbstract == null) {
                observables.add(new Observable.SigObs(sig));
                evalExprs.add(sig);
            }
            for (Sig.Field field : sig.getFields()) {
                if (isContainmentField(field)) {
                    observables.add(new Observable.FieldObs(field, false));
                    evalExprs.add(field);
                }
            }
        }
        return captureSnapshot(ans, observables, evalExprs, 1, false, false, false);
    }

    private static TraceSpec captureSnapshot(A4Solution ans, List<Observable> observables, List<? extends Expr> evalExprs,
            int count, boolean withLoop, boolean positive, boolean fullTrace) throws Err {
        int length = Math.max(ans.getTraceLength(), 1);
        int loop = ans.getLoopState();
        int states = Math.min(count, length);
        List<List<List<TupleRef>>> stateTuples = new ArrayList<>(observables.size());
        for (int i = 0; i < observables.size(); i++) {
            Expr expr = evalExprs.get(i);
            List<List<TupleRef>> perState = new ArrayList<>(states);
            for (int s = 0; s < states; s++) {
                A4TupleSet ts = (A4TupleSet) ans.eval(expr, s);
                kodkod.instance.TupleSet kts = ts.debugGetKodkodTupleset();
                List<TupleRef> tuples = new ArrayList<>(kts.size());
                for (kodkod.instance.Tuple tuple : kts) {
                    int arity = tuple.arity();
                    List<AtomRef> atoms = new ArrayList<>(arity);
                    for (int k = 0; k < arity; k++) {
                        Object rawAtom = tuple.atom(k);
                        atoms.add(new AtomRef(rawAtom, ans.atom2sig(rawAtom)));
                    }
                    tuples.add(new TupleRef(atoms));
                }
                perState.add(tuples);
            }
            stateTuples.add(perState);
        }
        return new TraceSpec(observables, stateTuples, length, loop, withLoop, positive, fullTrace);
    }

    // The command with the given bounds of the trace length.
    private static Command withTraceLength(Command c, int minTraceLength, int maxTraceLength) {
        return new Command(c.pos, c.nameExpr, c.label, c.check, c.overall, c.bitwidth, c.maxseq, minTraceLength,
                maxTraceLength, c.expects, c.scope, c.additionalExactScopes, c.commandKeyword, c.formula, c.parent);
    }

    private static String multiplicity(Sig sig) {
        if (sig.isOne != null) {
            return "One";
        } else if (sig.isLone != null) {
            return "Lone";
        } else if (sig.isSome != null) {
            return "Some";
        }
        return "Any";
    }

    // The options for a solve whose unsatisfiability is not shown as an unsat core: a check, and the next
    // trace, fork or configuration. The solver is not the prover, which logs the translation to a file for
    // an unsat core; that log of a large model can take gigabytes, more than a temporary folder holds.
    private static A4Options withoutSkolems(A4Options options) {
        A4Options without = options.dup();
        without.skolemDepth = -1;
        return without;
    }

    private static A4Options withoutCore(A4Options options) {
        A4Options without = options.dup();
        without.solver = SATFactory.find("minisat").filter(SATFactory::isPresent)
                .orElseGet(() -> SATFactory.get("sat4j"));
        return without;
    }

    private static String removeCurly(String string) {
        int length = string.length();
        if (length > 0 && string.charAt(0) == '{' && string.charAt(length - 1) == '}') {
            return string.substring(1, length - 1);
        }
        throw new IllegalArgumentException("\"" + string + "\" is not surrounded by curly brackets.");
    }
}
