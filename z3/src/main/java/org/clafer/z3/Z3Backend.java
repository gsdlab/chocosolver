package org.clafer.z3;

import com.microsoft.z3.*;
import java.math.BigInteger;
import java.util.*;
import java.util.function.UnaryOperator;
import org.clafer.frontend.*;
import org.clafer.ig.*;

/** Static milestone of the standalone Z3 backend. Owns one closeable native context. */
public final class Z3Backend implements Backend, AutoCloseable {
    @FunctionalInterface public interface Loader { ToIr.Result load() throws Exception; }
    public record CoreItem(SourceSpan span, Optional<Ir.Origin> origin, String description) {}
    public enum AssertionStatus { HOLDS, COUNTEREXAMPLE, UNDEFINED }
    public record AssertionResult(Ir.Assertion assertion, AssertionStatus status, Solution.Instance witness) {}
    public static final class Inconclusive extends IllegalStateException {
        public Inconclusive(String reason) { super("Z3 returned UNKNOWN: " + reason); }
    }

    private final Loader loader;
    private final String fileName;
    private Z3Options options;
    private ToIr.Result input;
    private Ir.Model core;
    private SolverSession session;
    private SlotAllocator slots;
    private ExpressionEncoder expressions;
    private ModelDecoder decoder;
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
            case UNKNOWN -> throw new Inconclusive(reasonUnknown);
        };
    }

    private void reload() throws Exception {
        ToIr.Result next = loader.load();
        if (!next.messages().isEmpty()) throw new IllegalArgumentException(String.join("\n", next.messages()));
        validate(next.model());
        Ir.Model lowered = ToCore.toCore(next.model(), span -> {
            var position = next.files().position(span.line());
            return new Ir.Position(position.path(), position.line(), span.column());
        }, Set.of());
        SolverSession fresh = new SolverSession(options);
        try {
            SlotAllocator allocated = new SlotAllocator(fresh.context, lowered, next.scopes().orElseThrow(), options);
            NumericEncoding numeric = new NumericEncoding(fresh.context, next.scopes().orElseThrow().decimalDigits());
            ExpressionEncoder evaluator = new ExpressionEncoder(fresh.context, allocated, numeric);
            var sourceOptions = next.files().options();
            BigInteger low = options.minInt() != null ? options.minInt() : sourceOptions.minInt().isPresent()
                    ? BigInteger.valueOf(sourceOptions.minInt().getAsLong()) : null;
            BigInteger high = options.maxInt() != null ? options.maxInt() : sourceOptions.maxInt().isPresent()
                    ? BigInteger.valueOf(sourceOptions.maxInt().getAsLong()) : null;
            new StructuralEncoder(fresh, allocated, evaluator).encode(lowered, low, high);
            // Compile assertions now as well, so unsupported syntax cannot hide behind an empty search.
            for (Ir.Assertion a : lowered.assertions()) evaluator.evaluate(a.exp(), new ExpressionEncoder.Environment(allocated.root, Map.of()));
            if (session != null) session.close();
            session = fresh; input = next; core = lowered; slots = allocated; expressions = evaluator;
            decoder = new ModelDecoder(fresh.context, slots, numeric);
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
            number = 0;
        } catch (Throwable error) { fresh.close(); throw error; }
    }

    private static void validate(Ir.Node node) {
        switch (node) {
            case Ir.Model m when !m.objectives().isEmpty() -> throw new UnsupportedModel(m.objectives().getFirst().span(), "optimization (phase 3)");
            case Ir.Model m when m.options().traceLength().isPresent() -> throw new UnsupportedModel(m.span(), "temporal models (phase 4)");
            case Ir.Temporal t -> throw new UnsupportedModel(t.span(), "temporal operators (phase 4)");
            case Ir.Initializer i -> {
                // The existing core lowering erases the distinction between declaration guards and ordinary implication.
                // Admit total literal initializers until a definedness-preserving lowering companion is available.
                if (!literal(i.value()))
                    throw new UnsupportedModel(i.span(), "nonliteral initializers requiring preserved definedness guards");
            }
            case Ir.Unary u when Set.of(Ir.UnaryOp.PRODUCT, Ir.UnaryOp.MIN, Ir.UnaryOp.MAX,
                    Ir.UnaryOp.INVERSE, Ir.UnaryOp.CLOSURE, Ir.UnaryOp.REFLEXIVE_CLOSURE).contains(u.op()) ->
                throw new UnsupportedModel(u.span(), u.op() + " (phase 2)");
            case Ir.Binary b when Set.of(Ir.BinaryOp.UNION, Ir.BinaryOp.DIFF, Ir.BinaryOp.INTER,
                    Ir.BinaryOp.DOMAIN, Ir.BinaryOp.RANGE).contains(b.op()) ->
                throw new UnsupportedModel(b.span(), b.op() + " (phase 2)");
            case Ir.Cast c -> throw new UnsupportedModel(c.span(), "casts (phase 2)");
            case Ir.RelationOf r -> throw new UnsupportedModel(r.span(), "relations (phase 2)");
            case Ir.Connected c -> throw new UnsupportedModel(c.span(), "connected (phase 2)");
            case Ir.ConstantSet c -> throw new UnsupportedModel(c.span(), "constant tables (phase 2)");
            default -> { }
        }
        for (Ir.Node child : Core.children(node)) validate(child);
    }

    private static boolean literal(Ir.Exp e) {
        return e instanceof Ir.IntLit || e instanceof Ir.DecimalLit || e instanceof Ir.DoubleLit || e instanceof Ir.StringLit
                || e instanceof Ir.Unary u && u.op() == Ir.UnaryOp.MINUS && literal(u.arg());
    }

    private void open() { if (session == null) throw new IllegalStateException("Z3 backend is closed"); }
    private Solution.Instance solution(Model model) {
        return new Solution.Instance(Sugarer.sugarInstance(naming, decoder.decode(model)));
    }

    /** Returns null only after a conclusive UNSAT check of the remaining observable assignments. */
    public Solution.Instance nextInstance() {
        open();
        if (!session.sat(session.enumeration)) return null;
        Model model = session.enumeration.getModel();
        Solution.Instance result = solution(model);
        session.enumeration.add(session.context.mkNot(decoder.assignment(model)));
        return result;
    }

    public List<CoreItem> unsatCore() { open(); return session.unsatCore(); }

    /** Independent checks on the base model, unaffected by next() blocking clauses. */
    public List<AssertionResult> checkAssertions() {
        return checkAssertions(null);
    }

    private List<AssertionResult> checkAssertions(Integer line) {
        open();
        List<AssertionResult> results = new ArrayList<>();
        for (Ir.Assertion assertion : core.assertions()) {
            if (line != null && assertion.span().line() != line) continue;
            var value = expressions.evaluate(assertion.exp(), new ExpressionEncoder.Environment(slots.root, Map.of()));
            session.base.push();
            try {
                session.base.add(session.context.mkNot(value.defined()));
                if (session.sat(session.base)) {
                    results.add(new AssertionResult(assertion, AssertionStatus.UNDEFINED, solution(session.base.getModel())));
                    continue;
                }
            } finally { session.base.pop(); }
            session.base.push();
            try {
                session.base.add(value.defined(), session.context.mkNot(expressions.truth(value)));
                boolean failed = session.sat(session.base);
                results.add(new AssertionResult(assertion, failed ? AssertionStatus.COUNTEREXAMPLE : AssertionStatus.HOLDS,
                        failed ? solution(session.base.getModel()) : null));
            } finally { session.base.pop(); }
        }
        return List.copyOf(results);
    }

    @Override public boolean isDynamic() { return false; }
    @Override public String prompt() { return "\nClaferZ3IG> "; }
    @Override public String help() { return "next, check, scope [UID N], r (reload), unsatCore, quit\n"; }
    @Override public void start(Repl.Io io) { io.out().println("Z3 static backend; type help for commands."); }
    @Override public Shown next(Repl.Io io) {
        Solution.Instance solution = nextInstance();
        if (solution == null) io.out().println("No more instances within the scopes.");
        return solution == null ? null : new Shown(solution, null);
    }
    @Override public Shown fork(Repl.Io io, int state) { io.out().println("fork requires the temporal backend milestone."); return null; }
    @Override public Shown nextConfiguration(Repl.Io io) { io.out().println("config requires the temporal backend milestone."); return null; }
    @Override public void check(Repl.Io io, Integer line, Repl.Displayer display) {
        for (AssertionResult result : checkAssertions(line)) {
            io.out().println(input.files().format(new Diagnostic(result.assertion().span(), switch (result.status()) {
                case HOLDS -> "Assertion holds within the scopes.";
                case COUNTEREXAMPLE -> "Assertion has a counterexample.";
                case UNDEFINED -> "Assertion is undefined in an admissible instance.";
            })));
            if (result.witness() != null) display.display(new Shown(result.witness(), null));
        }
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
                    options = new Z3Options(scopes, options.minInt(), options.maxInt(), options.timeoutMillis(),
                            options.resourceLimit(), options.maxSlots(), options.useUids(), options.addTypes());
                    try { reload(); } catch (Exception e) { options = previous; throw e; }
                } else io.out().println("Usage: scope [UID N]");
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
