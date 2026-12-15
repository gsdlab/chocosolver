package org.clafer.frontend;

import java.io.IOException;
import java.io.InputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;
import java.util.Optional;
import java.util.regex.Pattern;

/**
 * Versioned, one-request-per-process presentation interface for claferwiki.
 * Input is UTF-8 Clafer source with column-one //# FRAGMENT delimiters. All
 * fragments are compiled together. This interface never invokes Haskell or
 * reads imports: wiki code blocks are an in-memory model, as with the old API.
 * Output is a single JSON object even when the model is invalid (exit code 1).
 */
public final class WikiRenderer {
    private WikiRenderer() { }

    public record Result(boolean ok, List<String> fragments, String html, String document,
            String statistics, String graph, String cvlgraph, String css,
            List<Diagnostic> diagnostics, List<String> errors) {
        public Result {
            fragments = List.copyOf(fragments);
            diagnostics = List.copyOf(diagnostics);
            errors = List.copyOf(errors);
        }

        public String json() {
            StringBuilder out = new StringBuilder("{\"version\":1,\"ok\":").append(ok)
                    .append(",\"fragments\":").append(strings(fragments))
                    .append(",\"html\":").append(quote(html)).append(",\"document\":").append(quote(document))
                    .append(",\"statistics\":").append(quote(statistics))
                    .append(",\"graph\":").append(quote(graph)).append(",\"cvlgraph\":").append(quote(cvlgraph))
                    .append(",\"css\":").append(quote(css)).append(",\"errors\":").append(strings(errors))
                    .append(",\"diagnostics\":[");
            boolean first = true;
            for (Diagnostic d : diagnostics) {
                if (!first) out.append(',');
                first = false;
                out.append("{\"line\":").append(d.span().line()).append(",\"column\":").append(d.span().column())
                        .append(",\"endLine\":").append(d.span().endLine()).append(",\"endColumn\":").append(d.span().endColumn())
                        .append(",\"message\":").append(quote(d.message())).append('}');
            }
            return out.append("]}").toString();
        }
    }

    public static Result render(String source) {
        ModelFiles files = ModelFiles.of("", source);
        ToIr.Result model;
        if (!files.options().imports().isEmpty()) {
            String message = "Wiki fragments must contain the complete model; imports are not read by --wiki.";
            model = new ToIr.Result(new Ir.Model(SourceSpan.at(1, 1), Ir.Options.Rich, List.of(), List.of(), List.of()),
                    List.of(new Diagnostic(SourceSpan.at(1, 1), message)), List.of(message), Optional.empty(), files, Names.None);
        } else model = ToIr.toIr(files);
        boolean ok = model.messages().isEmpty();
        String html = HtmlGenerator.render(model, true);
        List<String> fragments = Arrays.asList(html.split(Pattern.quote(HtmlGenerator.Fragment), -1));
        String statistics = ok ? Statistics.of(model) : "";
        return new Result(ok, fragments, html, HtmlGenerator.document(html), statistics,
                ok ? ModelGraph.simple(model, "model", false) : "",
                ok ? ModelGraph.cvl(model, "model") : "", HtmlGenerator.css(), model.diagnostics(), model.errors());
    }

    static int run(InputStream in, PrintStream out) {
        try {
            Result result = render(new String(in.readAllBytes(), StandardCharsets.UTF_8));
            out.println(result.json());
            out.flush();
            return result.ok() ? 0 : 1;
        } catch (IOException e) {
            out.println("{\"version\":1,\"ok\":false,\"errors\":" + strings(List.of(e.getMessage())) + "}");
            out.flush();
            return 2;
        }
    }

    static String strings(List<String> values) {
        return values.stream().map(WikiRenderer::quote).collect(java.util.stream.Collectors.joining(",", "[", "]"));
    }

    static String quote(String value) {
        StringBuilder out = new StringBuilder("\"");
        for (int i = 0; i < value.length(); i++) {
            char c = value.charAt(i);
            switch (c) {
                case '\\' -> out.append("\\\\");
                case '"' -> out.append("\\\"");
                case '\n' -> out.append("\\n");
                case '\r' -> out.append("\\r");
                case '\t' -> out.append("\\t");
                default -> {
                    if (c < 32 || Character.isSurrogate(c)) out.append(String.format("\\u%04x", (int) c));
                    else out.append(c);
                }
            }
        }
        return out.append('"').toString();
    }
}
