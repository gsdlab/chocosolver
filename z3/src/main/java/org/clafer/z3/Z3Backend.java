package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import java.util.function.Consumer;
import java.util.function.UnaryOperator;
import org.clafer.frontend.*;
import org.clafer.ig.*;

/** Standalone static and bounded temporal Z3 backend. Owns one closeable native context. */
public final class Z3Backend implements Backend, AutoCloseable {
    @FunctionalInterface public interface Loader { ToIr.Result load() throws Exception; }
    public record CoreItem(SourceSpan span, Optional<Ir.Origin> origin, String description) {}
    public enum AssertionStatus { HOLDS, COUNTEREXAMPLE, UNDEFINED }
    public record AssertionResult(Ir.Assertion assertion, AssertionStatus status, Solution witness) {}
    public enum InductionStatus {
        PROVED, VACUOUS, COUNTEREXAMPLE, UNDEFINED,
        UNCONFIRMED_COUNTEREXAMPLE, UNCONFIRMED_UNDEFINED, INCONCLUSIVE
    }
    public record InductionResult(Ir.Assertion assertion, InductionStatus status, int depth,
            Solution.Trace witness, List<ClaferModel> prefixStates, String detail, boolean traceEstablished) {
        public InductionResult(Ir.Assertion assertion, InductionStatus status, int depth,
                Solution.Trace witness, List<ClaferModel> prefixStates, String detail) {
            this(assertion, status, depth, witness, prefixStates, detail,
                    status == InductionStatus.COUNTEREXAMPLE || status == InductionStatus.UNDEFINED);
        }
    }
    public static final class Inconclusive extends IllegalStateException {
        public Inconclusive(String reason) { super("Z3 search is inconclusive: " + reason); }
    }

    private final Loader loader;
    private final String fileName;
    private Z3Options options;
    private ToIr.Result input;
    private Ir.Model core;
    private GuardedLowering lowering;
    private BigInteger intLow;
    private BigInteger intHigh;
    private SolverSession session;
    private SlotAllocator slots;
    private ExpressionEncoder expressions;
    private ModelDecoder decoder;
    private ParetoSearch optimization;
    private InstanceIsomorphism instances;
    private TemporalEncoding temporal;
    private Sugarer.Naming naming;
    private Map<String, JsonGenerator.Info> infos;
    private int number;

    public Z3Backend(ToIr.Result input) throws Exception { this(() -> input, "model.cfr", Z3Options.DEFAULT); }
    public Z3Backend(ToIr.Result input, Z3Options options) throws Exception { this(() -> input, "model.cfr", options); }
    public Z3Backend(Loader loader, String fileName, Z3Options options) throws Exception {
        this.loader = loader; this.fileName = fileName; this.options = options;
        reload();
    }

    /** UNKNOWN is always exceptional; callers cannot confuse it with exhausted search. */
    public static boolean isSat(Status status, String reasonUnknown) {
        return switch (status) {
            case SATISFIABLE -> true;
            case UNSATISFIABLE -> false;
            case UNKNOWN -> throw new Inconclusive("UNKNOWN: " + reasonUnknown);
        };
    }

    private void reload() throws Exception {
        try (var budget = EncodingBudget.start(options.encodingTimeoutMillis())) { reloadWithinBudget(); }
    }

    private void reloadWithinBudget() throws Exception {
        ToIr.Result next = loader.load();
        if (!next.messages().isEmpty()) throw new IllegalArgumentException(String.join("\n", next.messages()));
        boolean dynamic = options.traceLength() > 0 || next.model().options().traceLength().isPresent()
                || Core.firstTemporal(next.model()).isPresent();
        int length = options.traceLength() > 0 ? options.traceLength() : next.model().options().traceLength().orElse(10);
        if (dynamic && !next.model().objectives().isEmpty() && options.temporalObjectives() == Z3Options.TemporalObjectivePolicy.REJECT)
            throw new UnsupportedModel(next.model().objectives().getFirst().span(), "temporal objectives without an explicit time policy");
        if (dynamic) {
            Ir.Model m = next.model();
            next = new ToIr.Result(new Ir.Model(m.span(), new Ir.Options(m.options().core(), OptionalInt.of(length)),
                    m.elements(), m.objectives(), m.assertions()), next.diagnostics(), next.errors(), next.scopes(), next.files(), next.names());
        }
        GuardedLowering lowering = new GuardedLowering();
        Ir.Model lowered = lowering.lower(next, dynamic);
        SolverSession fresh = new SolverSession(options);
        try {
            NumericEncoding numeric = new NumericEncoding(fresh.context, next.scopes().orElseThrow().decimalDigits());
            var sourceOptions = next.files().options();
            BigInteger low = options.minInt() != null ? options.minInt() : sourceOptions.minInt().isPresent()
                    ? BigInteger.valueOf(sourceOptions.minInt().getAsLong()) : null;
            BigInteger high = options.maxInt() != null ? options.maxInt() : sourceOptions.maxInt().isPresent()
                    ? BigInteger.valueOf(sourceOptions.maxInt().getAsLong()) : null;
            TemporalEncoding freshTemporal = dynamic ? new TemporalEncoding(fresh, next, lowered, lowering, numeric, options, length, low, high) : null;
            SlotAllocator allocated = dynamic ? freshTemporal.frames.getFirst()
                    : new SlotAllocator(fresh.context, lowered, next.scopes().orElseThrow(), options);
            ExpressionEncoder evaluator = new ExpressionEncoder(fresh.context, allocated, numeric, lowering);
            if (!dynamic) new StructuralEncoder(fresh, allocated, evaluator).encode(lowered, low, high);
            // Compile assertions now as well, so unsupported syntax cannot hide behind an empty search.
            if (!dynamic) for (Ir.Assertion a : lowered.assertions()) evaluator.evaluate(a.exp(), new ExpressionEncoder.Environment(allocated.root, Map.of()));
            if (!dynamic) SymmetryBreaking.encode(fresh, allocated, lowered);
            ModelDecoder freshDecoder = new ModelDecoder(fresh.context, allocated, numeric);
            ParetoSearch freshOptimization = lowered.objectives().isEmpty() ? null
                    : dynamic ? new ParetoSearch(fresh, freshDecoder, lowered.objectives(),
                            o -> freshTemporal.objective(o, options.temporalObjectives()), freshTemporal::assignment)
                    : new ParetoSearch(fresh, freshDecoder, evaluator, allocated, lowered.objectives());
            EncodingBudget.check();
            if (session != null) session.close();
            session = fresh; input = next; core = lowered; this.lowering = lowering; intLow = low; intHigh = high;
            slots = allocated; expressions = evaluator;
            decoder = freshDecoder; optimization = freshOptimization; temporal = freshTemporal;
            Map<String, Sugarer.ClaferInfo> names = new LinkedHashMap<>();
            infos = new LinkedHashMap<>(JsonGenerator.infos(input.names().clafers()));
            for (Ir.ClaferDecl d : slots.declarations.values()) {
                JsonGenerator.Info info = infos.get(d.name().text());
                String ident = info == null ? d.name().text() : info.ident();
                String ref = slots.reference(d) == null ? null : slots.reference(d).target().text();
                names.put(d.name().text(), new Sugarer.ClaferInfo(ident, d.superName().map(Ir.Name::text).orElse(null), ref));
                infos.putIfAbsent(d.name().text(), new JsonGenerator.Info(ident, d.superName().map(Ir.Name::text).orElse(null),
                        ref, d.card().low(), d.card().high()));
            }
            naming = new Sugarer.Naming(names, UnaryOperator.identity(), options.useUids(), options.addTypes(), Map.of());
            instances = new InstanceIsomorphism(allocated.fixedIdentities);
            number = 0;
        } catch (Throwable error) { fresh.close(); throw error; }
    }

    private void open() { if (session == null) throw new IllegalStateException("Z3 backend is closed"); }
    private Solution.Instance solution(Model model) {
        ClaferModel raw = decoder.decode(model);
        return new Solution.Instance(Sugarer.sugarInstance(naming, raw), options.chocoText() ? ChocoText.print(raw, infos) : null);
    }

    /** Returns null only after a conclusive UNSAT check of the remaining observable assignments. */
    public Solution.Instance nextInstance() {
        open();
        if (temporal != null) throw new IllegalStateException("Use nextTrace or nextSolution for a temporal model");
        while (true) {
            Model model;
            if (optimization != null) model = optimization.next();
            else {
                if (!session.sat(session.enumeration)) return null;
                model = session.enumeration.getModel();
                session.enumeration.add(session.context.mkNot(decoder.assignment(model)));
            }
            if (model == null) return null;
            if (instances.add(decoder.decode(model))) return solution(model);
        }
    }

    public Solution nextSolution() { return isDynamic() ? nextTrace() : nextInstance(); }

    public Solution.Trace nextTrace() {
        open();
        if (temporal == null) throw new IllegalStateException("The model is static");
        if (optimization == null) {
            Model model = temporal.next();
            return model == null ? null : temporal.decode(model, naming);
        }
        Model model;
        while ((model = optimization.next()) != null)
            if (temporal.remember(model) != null) return temporal.decode(model, naming);
        return null;
    }

    public Solution.Trace forkTrace(int state) {
        open();
        if (temporal == null) throw new IllegalStateException("The model is static");
        if (optimization != null) return reoptimize(temporal.forkRestriction(state));
        Model model = temporal.fork(state);
        return model == null ? null : temporal.decode(model, naming);
    }

    public Solution.Trace nextConfigurationTrace() {
        open();
        if (temporal == null) throw new IllegalStateException("The model is static");
        if (optimization != null) return reoptimize(temporal.configurationRestriction());
        Model model = temporal.configuration();
        return model == null ? null : temporal.decode(model, naming);
    }

    private Solution decode(Model model) { return temporal == null ? solution(model) : temporal.decode(model, naming); }

    private Solution.Trace reoptimize(BoolExpr restriction) {
        try (var budget = EncodingBudget.start(options.encodingTimeoutMillis())) {
            ParetoSearch next;
            session.enumeration.push();
            try {
                session.enumeration.add(restriction);
                next = new ParetoSearch(session, decoder, core.objectives(),
                        o -> temporal.objective(o, options.temporalObjectives()), temporal::assignment);
                EncodingBudget.check();
            } finally { session.enumeration.pop(); }
            session.enumeration.add(restriction);
            optimization = next;
        }
        return nextTrace();
    }

    public boolean hasObjectives() { open(); return optimization != null; }

    /** Exact values of the most recently selected Pareto vector, in source objective order. */
    public List<ClaferModel.Value> objectiveValues() {
        open(); return optimization == null ? List.of() : optimization.values();
    }

    /**
     * Advance to a certified Pareto vector, skipping any unconsumed ties in the previous batch.
     * Returns null only when the Pareto search is conclusively exhausted.
     */
    public ParetoBatch nextParetoBatch() {
        open();
        if (optimization == null) throw new IllegalStateException("The model has no objectives");
        return optimization.advance() ? new ParetoBatch(optimization) : null;
    }

    public final class ParetoBatch {
        private final ParetoSearch search;
        private final long generation;
        private final List<ClaferModel.Value> values;
        private ParetoBatch(ParetoSearch search) {
            this.search = search; this.generation = search.generation(); this.values = search.values();
        }
        public List<ClaferModel.Value> values() { return values; }
        public Solution.Instance nextInstance() {
            if (isDynamic()) throw new IllegalStateException("Use nextTrace or nextSolution for a temporal Pareto batch");
            return (Solution.Instance) nextSolution();
        }
        public Solution.Trace nextTrace() {
            if (!isDynamic()) throw new IllegalStateException("The Pareto batch is static");
            return (Solution.Trace) nextSolution();
        }
        public Solution nextSolution() {
            open();
            if (optimization != search || generation != search.generation())
                throw new IllegalStateException("This Pareto batch is no longer current");
            Model model;
            while ((model = search.nextInBatch()) != null) {
                if (temporal != null) {
                    if (temporal.remember(model) != null) return decode(model);
                    continue;
                }
                if (instances.add(decoder.decode(model))) return solution(model);
            }
            return null;
        }
    }

    /** Conservative: source constraints may still restrict these primitive domains to a small finite set. */
    public boolean needsEnumerationLimit() {
        open();
        boolean boundedIntegers = (options.minInt() != null || input.files().options().minInt().isPresent())
                && (options.maxInt() != null || input.files().options().maxInt().isPresent());
        return slots.slots.stream().anyMatch(s -> s.reference() != null && switch (s.kind()) {
            case INTEGER -> !boundedIntegers;
            case DECIMAL, REAL, STRING, DOUBLE -> true;
            case BITVEC -> s.bitWidth() > 8;
            default -> false;
        });
    }

    /** Explain source definedness obligations only when they occur in an unsatisfiable core. */
    public List<String> definednessDiagnostics() {
        open();
        if (!session.hasNonTrivialDefinedness()) return List.of();
        return unsatCore().stream().filter(item -> item.description().startsWith("definedness of constraint"))
                .map(item -> input.files().format(new Diagnostic(item.span(), item.description()))).toList();
    }

    SolverSession session() { open(); return session; }

    public List<CoreItem> unsatCore() { open(); return session.unsatCore(); }

    /** Independent checks on the base model, unaffected by next() blocking clauses. */
    public List<AssertionResult> checkAssertions() {
        return checkAssertions(null);
    }

    /**
     * Unbounded k-induction safety verification over all infinite traces (within the non-primitive
     * identity scopes, keeping primitive domains unbounded unless explicitly bounded).
     */
    public List<InductionResult> checkAssertionsByKInduction() {
        int depth = options.kInductionDepth() > 0 ? options.kInductionDepth() : 20;
        return checkAssertionsByKInduction(depth);
    }

    public List<InductionResult> checkAssertionsByKInduction(int maxDepth) {
        open();
        return checkAssertionsByKInduction(null, maxDepth, certificationDepth(maxDepth), null);
    }

    private int certificationDepth(int maxDepth) {
        int resolvedTraceLength = core.options().traceLength().orElse(options.traceLength());
        return Math.max(Math.max(10, resolvedTraceLength), maxDepth);
    }

    /**
     * Uses an explicit safety suffix bound and a fair-lasso certification horizon of
     * {@code max(maxDepth, maxSuffixLength)}, independently of the configured trace length.
     */
    public List<InductionResult> checkAssertionsByKInduction(int maxDepth, int maxSuffixLength) {
        return checkAssertionsByKInduction(maxDepth, maxSuffixLength, null);
    }

    /**
     * Streams proved/certified outcomes on the calling thread as they are decided. An assertion
     * may be reported again if subsequent model-feasibility evidence establishes a trace or
     * vacuity; use the latest result for that assertion. Unresolved outcomes are reported at
     * completion. The returned immutable list always contains final results in source order.
     * An exception thrown by the listener aborts checking, and time spent in the listener
     * counts toward {@link Z3Options#encodingTimeoutMillis()}. A null listener disables
     * notifications.
     */
    public List<InductionResult> checkAssertionsByKInduction(int maxDepth, int maxSuffixLength,
            Consumer<InductionResult> listener) {
        return checkAssertionsByKInduction(null, maxDepth, maxSuffixLength, listener);
    }

    private List<InductionResult> checkAssertionsByKInduction(Integer line, int maxDepth, int maxSuffixLength,
            Consumer<InductionResult> listener) {
        open();
        if (temporal == null) throw new IllegalStateException("k-induction requires a temporal model");
        List<Ir.Assertion> targets = new ArrayList<>();
        for (Ir.Assertion assertion : core.assertions()) {
            if (line != null && assertion.span().line() != line) continue;
            targets.add(assertion);
        }
        return new KInductionChecker(input, core, lowering, options, intLow, intHigh, naming)
                .checkAssertions(targets, maxDepth, maxSuffixLength, listener);
    }

    /**
     * Checks {@code NoInitPath k} for {@code k = 0 .. maxDepth}. Returns the smallest horizon
     * {@code k} with no initial path of length {@code k} (proving no infinite trace satisfies
     * the model), or {@link OptionalInt#empty()} if paths exist through {@code maxDepth}.
     */
    public OptionalInt proveNoInfiniteTrace(int maxDepth) {
        open();
        if (temporal == null) throw new IllegalStateException("k-induction requires a temporal model");
        return new KInductionChecker(input, core, lowering, options, intLow, intHigh, naming)
                .proveNoInfiniteTrace(maxDepth);
    }

    private List<AssertionResult> checkAssertions(Integer line) {
        open();
        List<AssertionResult> results = new ArrayList<>();
        if (temporal != null) {
            for (var assertion : temporal.assertions) if (line == null || assertion.source().span().line() == line)
                results.add(check(assertion.source(), assertion.defined(), assertion.truth()));
        } else for (Ir.Assertion assertion : core.assertions()) {
            if (line != null && assertion.span().line() != line) continue;
            var value = expressions.evaluate(assertion.exp(), new ExpressionEncoder.Environment(slots.root, Map.of()));
            results.add(check(assertion, value.defined(), expressions.truth(value)));
        }
        return List.copyOf(results);
    }

    private AssertionResult check(Ir.Assertion assertion, BoolExpr defined, BoolExpr truth) {
        Solver base = session.base();
        base.push();
        try {
            base.add(session.context.mkNot(defined));
            if (session.sat(base))
                return new AssertionResult(assertion, AssertionStatus.UNDEFINED, decode(base.getModel()));
        } finally { base.pop(); }
        base.push();
        try {
            base.add(defined, session.context.mkNot(truth));
            boolean failed = session.sat(base);
            return new AssertionResult(assertion, failed ? AssertionStatus.COUNTEREXAMPLE : AssertionStatus.HOLDS,
                    failed ? decode(base.getModel()) : null);
        } finally { base.pop(); }
    }

    /** The scope of each clafer, by its name, as the {@code scope} command shows them. */
    public Map<String, Long> scopes() { open(); return Collections.unmodifiableMap(slots.scopes); }
    @Override public boolean isDynamic() { return temporal != null; }
    @Override public String prompt() { return "\nZ3> "; }
    @Override public String help() { return "next, check, ki [MAX_K], scope [UID N], r (reload), unsatCore, fork STATE, config, tl N, quit\n"; }
    @Override public void start(Repl.Io io) { io.out().println("Z3 " + (isDynamic() ? "temporal" : "static") + " backend; type help for commands."); }
    @Override public Shown next(Repl.Io io) {
        Solution solution = nextSolution();
        if (solution == null) {
            // as the Alloy REPL has them, which the web tools recognize
            io.out().println(isDynamic()
                    ? "No more traces found. Try increasing the scopes or the maximum trace length ('tl') to get more traces (type 'h' for help)."
                    : "No more instances found. Try increasing the scopes to get more instances (type 'h' for help).");
            definednessDiagnostics().forEach(io.out()::println);
        }
        return solution == null ? null : new Shown(solution, null);
    }
    @Override public Shown fork(Repl.Io io, int state) {
        if (!isDynamic()) { io.out().println("fork requires a temporal model."); return null; }
        Solution.Trace trace = forkTrace(state);
        if (trace == null) io.out().println("No trace differs at the requested state with that prefix.");
        return trace == null ? null : new Shown(trace, null);
    }
    @Override public Shown nextConfiguration(Repl.Io io) {
        if (!isDynamic()) { io.out().println("config requires a temporal model."); return null; }
        Solution.Trace trace = nextConfigurationTrace();
        if (trace == null) io.out().println("No other configuration within the scopes.");
        return trace == null ? null : new Shown(trace, null);
    }
    @Override public void check(Repl.Io io, Integer line, Repl.Displayer display) {
        checkStatus(io, line, display);
    }

    /**
     * Checks assertions (using k-induction when configured on a temporal model) and returns a
     * validation exit code: {@code 0} when all assertions hold or are proved (including
     * {@link InductionStatus#VACUOUS} proofs and {@link InductionStatus#PROVED} results where
     * {@link InductionResult#traceEstablished()} is {@code false}, or when no assertions exist),
     * {@code 2} when any assertion fails or is undefined (including unconfirmed failure prefixes),
     * or {@code 3} when no assertion failed but at least one is inconclusive.
     */
    public int checkStatus(Repl.Io io, Integer line, Repl.Displayer display) {
        if (isDynamic() && options.kInductionDepth() > 0) {
            return checkKInduction(io, line, options.kInductionDepth(), display);
        }
        int status = 0;
        List<AssertionResult> results = checkAssertions(line);
        // A counterexample or undefinedness witness already establishes model feasibility.
        // Use the base solver: enumeration may have excluded every trace shown so far.
        if (isDynamic() && !results.isEmpty()
                && results.stream().allMatch(r -> r.status() == AssertionStatus.HOLDS)
                && !session.sat(session.base())) {
            io.out().println("Warning: Model has no trace within the scopes and maximum trace length (tl="
                    + core.options().traceLength().orElseThrow()
                    + "); assertions hold vacuously. Increase --tl or the scopes, or check the model for contradictions.");
        }
        for (AssertionResult result : results) {
            io.out().println(input.files().format(new Diagnostic(result.assertion().span(), switch (result.status()) {
                case HOLDS -> "Assertion holds within the scopes" + (isDynamic() ? " and maximum trace length." : ".");
                case COUNTEREXAMPLE -> "Assertion has a counterexample.";
                case UNDEFINED -> "Assertion is undefined in an admissible " + (isDynamic() ? "trace." : "instance.");
            })));
            if (result.status() != AssertionStatus.HOLDS) status = 2;
            if (result.witness() != null) display.display(new Shown(result.witness(), null));
        }
        return status;
    }

    private int checkKInduction(Repl.Io io, Integer line, int maxDepth, Repl.Displayer display) {
        open();
        Set<Ir.Assertion> reported = Collections.newSetFromMap(new IdentityHashMap<>());
        List<InductionResult> results = checkAssertionsByKInduction(line, maxDepth, certificationDepth(maxDepth), result -> {
            boolean update = !reported.add(result.assertion());
            io.out().println(input.files().format(new Diagnostic(result.assertion().span(),
                    (update ? "Updated result: " : "") + switch (result.status()) {
                case PROVED -> "Assertion proved for all infinite traces within the scopes (k=" + result.depth() + "; " + result.detail() + ")"
                        + (result.traceEstablished() ? "." : "; it was not established that the model has an infinite trace.");
                case VACUOUS -> "Assertion holds vacuously: the model has no infinite traces (" + result.detail() + ").";
                case COUNTEREXAMPLE -> "Assertion has a certified infinite-trace counterexample (" + result.detail() + ").";
                case UNDEFINED -> "Assertion is undefined in a certified admissible trace (" + result.detail() + ").";
                case UNCONFIRMED_COUNTEREXAMPLE -> "Assertion failed at step " + result.depth() + " (unconfirmed: " + result.detail() + ").";
                case UNCONFIRMED_UNDEFINED -> "Assertion is undefined at step " + result.depth() + " (unconfirmed: " + result.detail() + ").";
                case INCONCLUSIVE -> "Assertion is inconclusive by k-induction (" + result.detail() + ").";
            })));
            if (result.witness() != null && display != null) display.display(new Shown(result.witness(), null));
            io.out().flush();
        });
        int status = 0;
        for (InductionResult result : results) {
            switch (result.status()) {
                case PROVED, VACUOUS -> {}
                case COUNTEREXAMPLE, UNDEFINED, UNCONFIRMED_COUNTEREXAMPLE, UNCONFIRMED_UNDEFINED -> status = 2;
                case INCONCLUSIVE -> { if (status == 0) status = 3; }
            }
        }
        return status;
    }
    @Override public boolean command(Repl.Io io, String input, List<String> words, Repl.Context context) throws Exception {
        if (words.isEmpty()) return false;
        switch (words.getFirst()) {
            case "r", "reload" -> { reload(); io.out().println("Reloaded."); }
            case "scope" -> {
                if (words.size() == 1) slots.scopes.forEach((uid, n) -> io.out().println(uid + " = " + n));
                else if (words.size() == 3 && slots.declarations.containsKey(words.get(1))) {
                    Map<String, Long> scopes = new LinkedHashMap<>(options.scopes());
                    scopes.put(words.get(1), Long.parseLong(words.get(2)));
                    Z3Options previous = options;
                    options = options.withScopes(scopes);
                    try { reload(); } catch (Exception e) { options = previous; throw e; }
                } else io.out().println("Usage: scope [UID N]");
            }
            case "tl" -> {
                if (!isDynamic()) io.out().println("tl requires a temporal model.");
                else if (words.size() != 2) io.out().println("Usage: tl N");
                else {
                    int length = Integer.parseInt(words.get(1));
                    if (length < 1) throw new IllegalArgumentException("Trace length must be positive");
                    Z3Options previous = options;
                    options = options.withTraceLength(length);
                    try { reload(); } catch (Exception e) { options = previous; throw e; }
                    io.out().println("Maximum trace length = " + length);
                }
            }
            case "ki", "kinduction" -> {
                if (!isDynamic()) io.out().println("kinduction requires a temporal model.");
                else if (words.size() > 2) io.out().println("Usage: ki [MAX_K]");
                else {
                    int maxK = words.size() == 2 ? Integer.parseInt(words.get(1))
                            : options.kInductionDepth() > 0 ? options.kInductionDepth() : 20;
                    if (maxK < 1) throw new IllegalArgumentException("k-induction depth must be positive");
                    checkKInduction(io, null, maxK, shown -> io.out().println(show(number(context), shown)));
                }
            }
            case "u", "unsatCore" -> {
                for (CoreItem item : unsatCore()) io.out().println(this.input.files().format(new Diagnostic(item.span(), item.description())));
            }
            default -> { return false; }
        }
        return true;
    }
    @Override public void unknown(Repl.Io io, String input) { io.out().println("Unknown command: " + input); }
    @Override public int number(Repl.Context context) { return ++number; }
    @Override public String show(int n, Shown shown) { return SolutionView.showSolution(n, shown.solution()); }
    @Override public UnaryOperator<String> names() { return uid -> Sugarer.claferName(naming, uid); }
    @Override public JsonGenerator.Info jsonInfo(String uid) { return infos.get(uid); }
    @Override public String modelFileName() { return fileName; }
    @Override public void quit() { close(); }
    @Override public void close() { if (session != null) { session.close(); session = null; } }
}
