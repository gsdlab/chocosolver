package org.clafer.alloy;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.clafer.alloy.Concat.ExactCard;
import org.clafer.alloy.Concat.IrPExp;
import org.clafer.alloy.Concat.LowerCard;
import org.clafer.alloy.Concat.UpperCard;
import org.clafer.alloy.Mirror.IClafer;
import org.clafer.alloy.Mirror.IConstraint;
import org.clafer.alloy.Mirror.IDeclPExp;
import org.clafer.alloy.Mirror.IElement;
import org.clafer.alloy.Mirror.IFunExp;
import org.clafer.alloy.Mirror.PExp;
import org.clafer.frontend.Ir;
import org.clafer.frontend.SourceSpan;

/**
 * The Alloy 6 code of a temporal model, as {@code clafer -m alloy} writes it
 * ({@code P.als}): the port of the compiler's {@code Generator/AlloyLtl.hs}
 * ({@link AlloyLtl}) on the input the compiler builds for it
 * ({@link AlloyInput}). The compiler also uses this encoding for static Alloy output.
 */
public final class AlloyGenerator {

    private AlloyGenerator() {
    }

    /** Raw Alloy body and its span in the concatenated original model, excluding delimiters. */
    public record Escape(String code, SourceSpan source) {}

    /** Extract actual Alloy tokens in source/import order; comments, strings and Choco-solver escapes are ignored. */
    public static List<Escape> escapes(String source) {
        return escapes(source, org.clafer.frontend.ModelOptions.of(source));
    }

    /** Include experimental layout's legacy transformations when the compiler selects them. */
    public static List<Escape> escapes(String source, org.clafer.frontend.ModelOptions options) {
        return org.clafer.frontend.ClaferParser.parse(source, options).comments().stream()
                .filter(t -> t.kind() == org.clafer.frontend.TokenKind.ESCAPE && t.text().startsWith("[alloy|"))
                .map(t -> new Escape(t.text().substring(7, t.text().length() - 2).replace("\r\n", "\n"),
                        new SourceSpan(t.span().line(), t.span().column() + 7,
                                t.span().endLine(), t.span().endColumn() - 2)))
                .toList();
    }

    /**
     * A model that the port does not translate.
     */
    public static final class UnsupportedModel extends Exception {

        private final SourceSpan span;

        UnsupportedModel(AlloyInput.Unsupported failure) {
            super(failure.getMessage());
            span = failure.span();
        }

        public java.util.Optional<SourceSpan> span() { return java.util.Optional.ofNullable(span); }
    }

    /**
     * @param rich the rich explicit IR of a temporal model, as {@code ToIr}
     * gives it
     * @param scopes its scopes, by UID, in the order of the UIDs
     * @param traceLength the trace length ({@code --tl})
     * @param keepUnused {@code -k}: keep the abstract clafers that nothing
     * needs
     * @param validate {@code -v}: without the {@code run} command
     * @return the Alloy code, without the statistics comment
     */
    public static String generate(Ir.Model rich, Map<String, Long> scopes, int traceLength, boolean keepUnused,
            boolean validate)
            throws UnsupportedModel {
        return generate(rich, scopes, traceLength, keepUnused, validate, List.of());
    }

    /** Generate with raw Alloy bodies extracted from the original source. */
    public static String generate(Ir.Model rich, Map<String, Long> scopes, int traceLength, boolean keepUnused,
            boolean validate, List<Escape> escapes) throws UnsupportedModel {
        try {
            AlloyInput.Input in = AlloyInput.input(rich, scopes, traceLength, keepUnused);
            return AlloyLtl.genAlloyLtlModule(in.statics(), in.staticRefs(), in.literals(), validate, in.root(),
                    in.scopes(), in.traceLength(), escapes).code();
        } catch (AlloyInput.Unsupported e) {
            throw new UnsupportedModel(e);
        }
    }

    /** A compiler trace, including group cardinalities omitted from solver unsat cores. */
    public record SourceMapping(long line, long column, long endLine, long endColumn,
            String kind, String id, boolean group, String uid, SourceSpan source) {}

    /**
     * Compiler output and non-default solver scopes. {@code mapping} retains legacy
     * trimmed coordinates; {@code sourceMapping} covers complete generated expressions.
     */
    public record CompilerOutput(String code, List<SourceMapping> mapping, Map<String, Long> scopes,
            List<SourceMapping> sourceMapping) {
        public CompilerOutput(String code, List<SourceMapping> mapping, Map<String, Long> scopes) {
            this(code, mapping, scopes, mapping);
        }
    }

    public static CompilerOutput compile(Ir.Model rich, Map<String, Long> scopes, int traceLength,
            boolean keepUnused, boolean validate) throws UnsupportedModel {
        return compile(rich, scopes, traceLength, keepUnused, validate, List.of());
    }

    /** Generate and map raw Alloy bodies along with the compiled Clafer regions. */
    public static CompilerOutput compile(Ir.Model rich, Map<String, Long> scopes, int traceLength,
            boolean keepUnused, boolean validate, List<Escape> escapes) throws UnsupportedModel {
        try {
            AlloyInput.Input input = AlloyInput.input(rich, scopes, traceLength, keepUnused);
            AlloyLtl.Result output = AlloyLtl.genAlloyLtlModule(input.statics(), input.staticRefs(), input.literals(),
                    validate, input.root(), input.scopes(), input.traceLength(), escapes);
            Map<Object, SourceSpan> spans = new IdentityHashMap<>();
            positions(input.root(), spans, new ArrayList<>(), output.assertionNames());
            Map<Object, String> ids = new IdentityHashMap<>();
            Map<String, String> originalNames = new java.util.HashMap<>();
            input.names().forEach((uid, name) -> originalNames.put(name, uid));
            List<SourceMapping> mapping = new ArrayList<>();
            List<SourceMapping> sourceMapping = new ArrayList<>();
            for (var entry : output.mapping()) {
                AlloyLtl.Span span = entry.legacySpan();
                String kind, id, uid = null;
                boolean group = false;
                SourceSpan source = null;
                switch (entry.trace()) {
                    case IrPExp e -> {
                        kind = "IrPExp";
                        id = ids.computeIfAbsent(e.pUid(), ignored -> "e" + ids.size() + "_");
                        source = spans.get(e.pUid());
                    }
                    case Concat.EscapeTrace e -> { kind = "AlloyEscape"; id = "escape" + e.index(); source = e.source(); }
                    case LowerCard c -> { kind = "LowerCard"; id = c.pUid(); group = c.isGroup(); }
                    case UpperCard c -> { kind = "UpperCard"; id = c.pUid(); group = c.isGroup(); }
                    case ExactCard c -> { kind = "ExactCard"; id = c.pUid(); group = c.isGroup(); }
                    default -> { continue; }
                }
                if (!kind.equals("IrPExp") && !kind.equals("AlloyEscape")) uid = originalNames.getOrDefault(id, id);
                mapping.add(new SourceMapping(span.startLine(), span.startColumn(), span.endLine(), span.endColumn(),
                        kind, id, group, uid, source));
                AlloyLtl.Span full = entry.sourceSpan();
                sourceMapping.add(new SourceMapping(full.startLine(), full.startColumn(), full.endLine(), full.endColumn(),
                        kind, id, group, uid, source));
            }
            Map<String, Long> exportedScopes = new java.util.TreeMap<>();
            input.scopes().forEach(e -> exportedScopes.put(originalNames.getOrDefault(e.getKey(), e.getKey()), e.getValue()));
            return new CompilerOutput(output.code(), List.copyOf(mapping), java.util.Collections.unmodifiableMap(exportedScopes),
                    List.copyOf(sourceMapping));
        } catch (AlloyInput.Unsupported e) {
            throw new UnsupportedModel(e);
        }
    }

    /**
     * What the code of a region of the Alloy code is: a constraint of the
     * model, or a cardinality of a clafer (not a group cardinality).
     */
    public enum Kind {
        CONSTRAINT, LOWER_CARD, UPPER_CARD, EXACT_CARD
    }

    /**
     * A region of the Alloy code (1-based lines and columns, as
     * {@code mapLineCol} gives them) and what it is the code of.
     *
     * @param clafer for a cardinality, the clafer's Alloy name
     * @param span for a constraint, its span in the model's text
     */
    public record Mapped(long line, long column, long endLine, long endColumn, Kind kind, String clafer,
            SourceSpan span) {
    }

    /**
     * An assertion of the model, with its name in the Alloy code.
     */
    public record Assertion(String name, SourceSpan span) {
    }

    /**
     * The Alloy code of a model for solving it, as claferIG has the compiler
     * write it, and what claferIG reads from the compiler with it.
     *
     * @param code the Alloy code, with the {@code run} command
     * @param mapping the regions of the code that are constraints and
     * cardinalities, for the unsat cores
     * @param strings each string literal by its integer
     * @param alloyNames the Alloy name of each clafer whose UID is not one,
     * by UID
     * @param assertions the assertions, in the order of the model
     * @param maxInt the largest integer of the model, for the bitwidth
     */
    public record Translation(String code, List<Mapped> mapping, Map<Integer, String> strings,
            Map<String, String> alloyNames, List<Assertion> assertions, long maxInt) {
    }

    /**
     * The Alloy code of a static or temporal model for solving it, as claferIG has the
     * compiler write it: with {@code -k}, so that no abstract clafer is
     * removed.
     *
     * @param rich the rich explicit IR of a temporal model
     * @param scopes its scopes, by UID, in the order of the UIDs
     * @param traceLength the trace length ({@code --tl})
     */
    public static Translation translate(Ir.Model rich, Map<String, Long> scopes, int traceLength)
            throws UnsupportedModel {
        return translate(rich, scopes, traceLength, List.of());
    }

    /** Translate for solving, retaining the supplied raw Alloy bodies. */
    public static Translation translate(Ir.Model rich, Map<String, Long> scopes, int traceLength,
            List<Escape> escapes) throws UnsupportedModel {
        AlloyInput.Input in;
        AlloyLtl.Result result;
        try {
            boolean staticModel = rich.options().traceLength().isEmpty()
                    && org.clafer.frontend.Core.firstTemporal(rich).isEmpty();
            in = AlloyInput.input(rich, scopes, traceLength, true, true, escapes.isEmpty(), staticModel);
            result = AlloyLtl.genAlloyLtlModule(in.statics(), in.staticRefs(), in.literals(), false, in.root(),
                    in.scopes(), in.traceLength(), escapes, staticModel);
        } catch (AlloyInput.Unsupported e) {
            throw new UnsupportedModel(e);
        }
        Map<Object, SourceSpan> spans = new IdentityHashMap<>();
        List<Assertion> assertions = new ArrayList<>();
        positions(in.root(), spans, assertions, result.assertionNames());
        assertions.sort(Comparator.comparing(Assertion::span,
                Comparator.comparingInt(SourceSpan::line).thenComparingInt(SourceSpan::column)));
        List<Mapped> mapping = new ArrayList<>();
        for (var e : result.mapping()) {
            AlloyLtl.Span at = e.legacySpan();
            Mapped m = switch (e.trace()) {
                case IrPExp p -> spans.containsKey(p.pUid())
                        ? new Mapped(at.startLine(), at.startColumn(), at.endLine(), at.endColumn(), Kind.CONSTRAINT,
                                null, spans.get(p.pUid())) : null;
                case LowerCard c when !c.isGroup() -> new Mapped(at.startLine(), at.startColumn(), at.endLine(),
                        at.endColumn(), Kind.LOWER_CARD, c.pUid(), null);
                case UpperCard c when !c.isGroup() -> new Mapped(at.startLine(), at.startColumn(), at.endLine(),
                        at.endColumn(), Kind.UPPER_CARD, c.pUid(), null);
                case ExactCard c when !c.isGroup() -> new Mapped(at.startLine(), at.startColumn(), at.endLine(),
                        at.endColumn(), Kind.EXACT_CARD, c.pUid(), null);
                default -> null;
            };
            if (m != null) {
                mapping.add(m);
            }
        }
        Map<Integer, String> strings = new LinkedHashMap<>();
        in.strings().forEach((text, i) -> strings.put(i, org.clafer.frontend.Lexer.unescape(text)));
        return new Translation(result.code(), List.copyOf(mapping), strings, Map.copyOf(in.names()),
                List.copyOf(assertions), AlloyInput.maxInModel(rich));
    }

    /**
     * The spans of the expressions of the constraints, by their ids, and the
     * assertions ({@code parseConstraints}, {@code parseAssertions}).
     */
    private static void positions(IClafer c, Map<Object, SourceSpan> spans, List<Assertion> assertions,
            Map<PExp, String> assertionNames) {
        for (IElement e : c.elements) {
            switch (e) {
                case IClafer sub -> positions(sub, spans, assertions, assertionNames);
                case IConstraint k -> {
                    subexpressions(k.pexp(), spans);
                    if (!k.isHard()) {
                        String name = assertionNames.getOrDefault(k.pexp(), AlloyLtl.assertionName(k.pexp()));
                        assertions.add(new Assertion(name, k.pexp().inPos()));
                    }
                }
                default -> {
                }
            }
        }
    }

    private static void subexpressions(PExp p, Map<Object, SourceSpan> spans) {
        spans.putIfAbsent(p.pid(), p.inPos());
        switch (p.exp()) {
            case Mirror.ILet l -> {
                subexpressions(l.value(), spans);
                subexpressions(l.body(), spans);
            }
            case IDeclPExp d -> {
                d.oDecls().forEach(x -> subexpressions(x.body(), spans));
                subexpressions(d.bpexp(), spans);
            }
            case IFunExp f -> f.exps().forEach(x -> subexpressions(x, spans));
            default -> {
            }
        }
    }
}
