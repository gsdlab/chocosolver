/*
 Copyright (C) 2012 Christopher Walker, Michal Antkiewicz <http://gsd.uwaterloo.ca>

 Permission is hereby granted, free of charge, to any person obtaining a copy of
 this software and associated documentation files (the "Software"), to deal in
 the Software without restriction, including without limitation the rights to
 use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies
 of the Software, and to permit persons to whom the Software is furnished to do
 so, subject to the following conditions:

 The above copyright notice and this permission notice shall be included in all
 copies or substantial portions of the Software.

 THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
 SOFTWARE.
*/
package org.clafer.frontend;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Collectors;
import org.clafer.frontend.Syntax.*;

/**
 * HTML presentation of the source model, before lowering. The CSS classes, UID
 * anchors and fragment delimiter are the compiler/wiki contract. Expressions
 * retain their grammar precedence; all source text is escaped, including errors.
 * Based on Language.Clafer.Generator.Html (Christopher Walker and Michal
 * Antkiewicz, 2012), distributed under the MIT license; see LICENSE.
 */
public final class HtmlGenerator {
    public static final String Fragment = "<!-- # FRAGMENT /-->";
    private final ToIr.Result result;
    private final Map<SourceSpan, String> declarations = new HashMap<>();
    private final List<Event> events = new ArrayList<>();
    private final StringBuilder out = new StringBuilder();
    private final List<String> containers = new ArrayList<>();
    private int event;
    /** In a filtered aggregate's filter, where a bare {@code |} would end the filter. */
    private boolean inAggregateFilter;

    private record Event(int line, int column, String html, boolean fragment) { }

    private HtmlGenerator(ToIr.Result result, boolean comments) {
        this.result = result;
        for (Symbols.ClaferSymbol c : result.names().clafers()) {
            declarations.put(c.nameSpan(), c.uid());
        }
        int line = 1;
        for (ModelFiles.ModelFile f : result.files().files()) {
            if (!f.path().isEmpty()) {
                events.add(new Event(line, 0, "<div class=\"file\">" + escape(f.path()) + "</div>\n", false));
            }
            line += (int) f.text().chars().filter(c -> c == '\n').count();
        }
        for (Token token : ClaferLexer.lex(result.files().text()).others()) {
            String text = token.text();
            SourceSpan s = token.span();
            if (token.kind() == TokenKind.ESCAPE) {
                // a part of the model, so shown also without the comments, as written (as clafer -m html)
                events.add(new Event(s.line(), s.column(), "<pre class=\"escape\">" + escape(text) + "</pre>\n", false));
                continue;
            }
            if (token.kind() != TokenKind.COMMENT) continue;
            if (s.column() == 1 && isFragment(text)) {
                events.add(new Event(s.line(), s.column(), "", true));
            } else if (comments) {
                String html;
                String directive = text.startsWith("//#") ? text.substring(2).trim() : null;
                if (directive != null && !directive.equals("# FRAGMENT")) {
                    html = "<!-- " + escape(directive).replaceAll("-(?=-)", "- ") + " /-->\n";
                } else {
                    String kind = s.column() == 1 || text.startsWith("/*") ? "standalonecomment" : "inlinecomment";
                    html = "<span class=\"" + kind + "\">" + escape(text).replace("\n", "<br>\n") + "</span>\n";
                }
                events.add(new Event(s.line(), s.column(), html, false));
            }
        }
        events.sort(Comparator.comparingInt(Event::line).thenComparingInt(Event::column));
    }

    private static boolean isFragment(String text) {
        return text.equals("//# FRAGMENT") || text.equals("//# FRAGMENT\r");
    }

    /** Render all fragments, compiling them as one model; errors also retain the delimiters. */
    public static String render(ToIr.Result result, boolean comments) {
        if (!result.diagnostics().isEmpty() || !result.errors().isEmpty()) return errors(result);
        HtmlGenerator p = new HtmlGenerator(result, comments);
        for (Declaration d : ClaferParser.parse(result.files().text(), result.files().options()).model().declarations()) p.declaration(d, 0);
        p.eventsBefore(Integer.MAX_VALUE, Integer.MAX_VALUE);
        return p.out.toString();
    }

    public static String css() {
        try (var in = HtmlGenerator.class.getResourceAsStream("clafer.css")) {
            if (in == null) throw new IllegalStateException("Missing clafer.css");
            return new String(in.readAllBytes(), StandardCharsets.UTF_8);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    public static String document(String html) {
        return "<!DOCTYPE html>\n<html>\n<head>\n<meta charset=\"UTF-8\">\n<title>Clafer model</title>\n<style>"
                + css() + "</style>\n</head>\n<body>\n" + html + "</body>\n</html>\n";
    }

    /** Escape both text nodes and double-quoted attributes. */
    public static String escape(String text) {
        return text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
                .replace("\"", "&quot;").replace("'", "&#39;");
    }

    private static String keyword(String text) { return span("keyword", text); }
    private static String temporal(String text) { return span("tKeyword", text); }
    private static String span(String kind, String text) {
        return "<span class=\"" + kind + "\">" + escape(text) + "</span>";
    }
    private static String deprecated(String text, String replacement) {
        return "<span class=\"deprecated\" title=\"Use " + escape(replacement) + " instead.\">" + escape(text) + "</span>";
    }
    private static String link(String uid, String text) {
        return "<a href=\"#" + escape(uid) + "\">" + span("reference", text) + "</a>";
    }
    private String ident(Ident id, boolean declaration) {
        if (declaration && declarations.containsKey(id.span())) {
            return "<span class=\"claferDecl\" id=\"" + escape(declarations.get(id.span())) + "\">"
                    + escape(id.text()) + "</span>";
        }
        if (List.of("this", "parent", "dref", "root").contains(id.text())) return keyword(id.text());
        if (id.text().equals("ref")) return deprecated("ref", "dref");
        Symbols.ClaferSymbol target = result.names().uses().get(id.span());
        return target == null ? escape(id.text()) : link(target.uid(), id.text());
    }

    private void eventsBefore(int line, int column) {
        while (event < events.size()) {
            Event e = events.get(event);
            if (e.line() > line || e.line() == line && e.column() >= column) break;
            event++;
            if (e.fragment()) {
                // Each fragment must be valid on its own, even if a block spans two fragments.
                for (int i = containers.size() - 1; i >= 0; i--) out.append("</div>\n");
                out.append(Fragment).append('\n');
                for (String container : containers) out.append(container);
            } else out.append(e.html());
        }
    }

    private void declaration(Declaration d, int depth) {
        eventsBefore(d.span().line(), d.span().column());
        String container = depth == 0 ? "<div>\n" : "<div class=\"indent\">\n";
        out.append(container);
        containers.add(container);
        Optional<Elements> children = Optional.empty();
        int headerLine = d.span().line();
        switch (d) {
            case EnumDecl e -> out.append(keyword("enum")).append(' ').append(ident(e.name(), true))
                    .append(" = ").append(e.literals().stream().map(x -> ident(x, true)).collect(Collectors.joining(" | ")));
            case Clafer c -> {
                if (c.isAbstract()) out.append(keyword("abstract")).append(' ');
                c.modifiers().forEach(m -> out.append(temporal(m.kind().syntax())).append(' '));
                c.groupCard().ifPresent(g -> out.append(switch (g) {
                    case GroupKeyword k -> keyword(k.keyword()) + " ";
                    case NCard n -> interval(n) + " ";
                    case NCardExp n -> cardBoundHtml(n.low()) + ".."
                            + n.high().map(this::cardBoundHtml).orElse("*") + " ";
                }));
                out.append(ident(c.name(), true));
                if (!c.typeParams().isEmpty()) {
                    out.append("&lt;").append(c.typeParams().stream().map(p -> escape(p.text()))
                            .collect(Collectors.joining(", "))).append("&gt;");
                }
                for (Exp dim : c.dimensions()) {
                    out.append('[').append(exp(dim, 0)).append(']');
                }
                c.superClafer().ifPresent(s -> out.append(keyword(" : ")).append(exp(s.exp(), 260)));
                c.reference().ifPresent(r -> out.append(keyword(r.bag() ? " ->> " : " -> ")).append(exp(r.exp(), 230)));
                out.append(card(c.card()));
                c.init().ifPresent(i -> out.append(switch (i.how()) {
                    case Constant -> " = ";
                    case Default -> " := ";
                    case Each -> " := " + keyword("each") + " ";
                    case Together -> " := " + keyword("together") + " ";
                }).append(exp(i.exp(), 0)));
                c.transition().ifPresent(t -> out.append(arrow(t.arrow())).append(exp(t.exp(), 0)));
                children = c.elements();
                headerLine = c.name().span().line();
            }
            case ClaferUse u -> {
                Symbols.ClaferSymbol symbol = result.names().clafers().stream()
                        .filter(c -> c.declaration().span().equals(u.span())).findFirst().orElse(null);
                String text = u.name().path().stream().map(Ident::text).collect(Collectors.joining("\\"));
                out.append('`');
                if (symbol != null) out.append("<span class=\"claferDecl\" id=\"").append(escape(symbol.uid())).append("\">");
                out.append(symbol != null && symbol.superClafer().isPresent()
                        ? link(symbol.superClafer().get().uid(), text) : escape(text));
                if (symbol != null) out.append("</span>");
                out.append(card(u.card()));
                children = u.elements();
            }
            case Constraint c -> c.exps().forEach(e -> out.append(keyword("[")).append(' ')
                    .append(exp(e, 0)).append(' ').append(keyword("]")));
            case Assertion a -> a.exps().forEach(e -> out.append(keyword("assert [")).append(' ')
                    .append(exp(e, 0)).append(' ').append(keyword("]")));
            case Goal g -> {
                out.append("&lt;&lt;").append(switch (g.kind()) {
                    case MinDeprecated -> deprecated("min ", "minimize");
                    case MaxDeprecated -> deprecated("max ", "maximize");
                    default -> keyword(g.kind().syntax() + " ");
                });
                g.exps().forEach(e -> out.append(exp(e, 0, true, false)));
                out.append("&gt;&gt;");
            }
            case ForLoop fl -> {
                out.append(keyword("for")).append(' ').append(escape(fl.var().text())).append(' ')
                        .append(keyword("in")).append(' ').append(exp(fl.low(), 0))
                        .append("..").append(exp(fl.high(), 0));
                children = Optional.of(fl.elements());
                headerLine = fl.var().span().line();
            }
            case StaticIf si -> {
                out.append(keyword("if")).append(' ').append(exp(si.condition(), 0));
                eventsBefore(si.condition().span().endLine(), Integer.MAX_VALUE);
                out.append('\n');
                si.thenElements().elements().forEach(e -> declaration(e, depth + 1));
                si.elseElements().ifPresent(el -> {
                    eventsBefore(el.span().line(), 0);
                    out.append(keyword("else")).append('\n');
                    el.elements().forEach(e -> declaration(e, depth + 1));
                });
                eventsBefore(d.span().endLine(), d.span().endColumn());
                out.append("</div>\n");
                containers.remove(containers.size() - 1);
                return;
            }
        }
        // A comment on a declaration's first line precedes its nested declarations.
        eventsBefore(headerLine, Integer.MAX_VALUE);
        out.append('\n');
        children.ifPresent(es -> es.elements().forEach(e -> declaration(e, depth + 1)));
        eventsBefore(d.span().endLine(), d.span().endColumn());
        out.append("</div>\n");
        containers.remove(containers.size() - 1);
    }

    static String interval(NCard n) { return n.low() + ".." + n.high().orElse("*"); }
    static String card(Optional<Card> c) {
        return c.map(x -> " " + switch (x) {
            case CardSymbol s -> s.symbol();
            case CardNum n -> n.number();
            case CardExp e -> escape(cardBoundText(e.exp()));
            case NCard n -> interval(n);
            case NCardExp n -> escape(cardBoundText(n.low()) + ".."
                    + n.high().map(HtmlGenerator::cardBoundText).orElse("*"));
        }).orElse("");
    }

    private String cardBoundHtml(Exp e) {
        String s = exp(e, 0);
        return (e instanceof Literal || (e instanceof ClaferId id && id.name().path().size() == 1)) ? s : "(" + s + ")";
    }

    private String templateArgHtml(Exp e) {
        if (e instanceof IfThenElse ite) {
            return keyword("if") + " " + exp(ite.condition(), 10) + " " + keyword("then") + " "
                    + templateArgHtml(ite.then()) + " " + keyword("else") + " " + templateArgHtml(ite.otherwise());
        }
        boolean parens = (e instanceof Binary b && b.op() == BinaryOp.UnionCom) || e.level() < 170;
        String s = exp(e, 0);
        return parens ? "(" + s + ")" : s;
    }

    private static String cardBoundText(Exp e) {
        String s = SyntaxPrinter.print(e).trim();
        return (e instanceof Literal || (e instanceof ClaferId id && id.name().path().size() == 1)) ? s : "(" + s + ")";
    }

    private String arrow(TransArrow a) {
        return a.guard().map(g -> temporal(" -[") + exp(g, 10) + temporal(a.sync() ? "]->> " : "]-> "))
                .orElseGet(() -> temporal(a.sync() ? " -->> " : " --> "));
    }

    private String exp(Exp e, int level) {
        return exp(e, level, false, false);
    }

    private String filterHtml(Exp filter, boolean inGoal, boolean inCallArg) {
        boolean outer = inAggregateFilter;
        inAggregateFilter = true;
        try {
            return exp(filter, 10, inGoal, inCallArg);
        } finally {
            inAggregateFilter = outer;
        }
    }

    private String exp(Exp e, int level, boolean inGoal, boolean inCallArg) {
        boolean parens = e.level() < level
                || (inGoal && e instanceof Binary b && b.op() == BinaryOp.AShr)
                || (inCallArg && e instanceof Binary b && b.op() == BinaryOp.UnionCom)
                || (inAggregateFilter && e instanceof Binary b && b.op() == BinaryOp.BitOr);
        boolean childGoal = parens ? false : inGoal;
        boolean childCallArg = parens ? false : inCallArg;
        boolean prevFilter = inAggregateFilter;
        if (parens) inAggregateFilter = false;
        String text;
        try {
        text = switch (e) {
            case ClaferId id -> id.name().path().stream().map(x -> ident(x, false)).collect(Collectors.joining("\\"));
            case Literal l -> escape(l.text());
            case Call c -> escape(c.function().text()) + "("
                    + c.args().stream().map(a -> exp(a, 0, false, true)).collect(Collectors.joining(", ")) + ")";
            case Binary b -> {
                String op = switch (b.op()) {
                    case Until, Since, Triggered, WeakUntil -> temporal(" " + b.op().syntax() + " ");
                    case Join, Union, Difference, Intersection, Domain, Range -> escape(b.op().syntax());
                    case UnionCom -> ", ";
                    case IntersectionDeprecated -> deprecated("&", "**");
                    default -> " " + escape(b.op().syntax()) + " ";
                };
                yield exp(b.left(), b.op().level(), childGoal, childCallArg) + op
                        + exp(b.right(), b.op().level() + 1, childGoal, childCallArg);
            }
            case Unary u -> {
                String op = switch (u.op()) {
                    case Eventually, Globally, Next, Previous, Once, Historically -> temporal(u.op().syntax() + " ");
                    case Sum, Product -> keyword(u.op().syntax() + " ");
                    case Minus, BitNot -> escape(u.op().syntax());
                    default -> escape(u.op().syntax()) + " ";
                };
                yield op + exp(u.exp(), u.op().operandLevel(), childGoal, childCallArg);
            }
            case QuantExp q -> keyword(q.quant().syntax()) + " " + exp(q.exp(), 200, childGoal, childCallArg);
            case FilteredAggregate a -> keyword(a.product() ? "product " : "sum ") + escape(a.local().text())
                    + " : " + exp(a.domain(), 210) + keyword(" where ") + filterHtml(a.filter(), childGoal, childCallArg)
                    + " | " + exp(a.body(), 160, childGoal, childCallArg);
            case IndexFold f -> keyword(f.kind().syntax() + " ") + escape(f.local().text())
                    + keyword(" in ") + exp(f.low(), 10) + ".." + filterHtml(f.high(), childGoal, childCallArg)
                    + " | " + exp(f.body(), f.level(), childGoal, childCallArg);
            case IndexExp ix -> exp(ix.target(), 260) + "[" + switch (ix.arg()) {
                case IndexAll a -> "*";
                case IndexSingle s -> exp(s.index(), 0);
                case IndexRange r -> exp(r.low(), 0) + ".." + exp(r.high(), 0);
            } + "]";
            case TemplateApp t -> t.name().path().stream().map(x -> ident(x, false)).collect(Collectors.joining("\\"))
                    + "&lt;" + t.args().stream().map(this::templateArgHtml).collect(Collectors.joining(", ")) + "&gt;";
            case Quantified q -> keyword(q.quant().syntax() + (q.disj() ? " disj" : "")) + " "
                    + q.decl().locals().stream().map(x -> escape(x.text())).collect(Collectors.joining("; "))
                    + keyword(" : ") + exp(q.decl().exp(), 210) + " | " + exp(q.body(), 10, childGoal, childCallArg);
            case IfThenElse i -> keyword("if ") + exp(i.condition(), 10) + keyword(" then ")
                    + exp(i.then(), 10, childGoal, childCallArg) + keyword(" else ") + exp(i.otherwise(), 10, childGoal, childCallArg);
            case Let l -> keyword("let ") + escape(l.local().text()) + keyword(" = ") + exp(l.value(), 160)
                    + keyword(" in ") + exp(l.body(), 10, childGoal, childCallArg);
            case Anchor a -> temporal(a.initially() ? "initially " : "finally ") + exp(a.exp(), 30, childGoal, childCallArg);
            case TransitionExp t -> exp(t.from(), 10) + arrow(t.arrow()) + exp(t.to(), 0);
            case Pattern p -> {
                String body = switch (p.kind()) {
                    case Precede, Follow -> exp(p.exps().get(0), 30)
                            + temporal(p.kind() == PatternKind.Precede ? " must precede " : " must follow ")
                            + exp(p.exps().get(1), 30);
                    default -> temporal(switch (p.kind()) {
                        case Never -> "never "; case Sometime -> "sometime ";
                        case LessOrOnce -> "lonce "; default -> "always ";
                    }) + exp(p.exps().get(0), 30);
                };
                if (p.scope().isPresent()) {
                    PatternScope s = p.scope().get();
                    body += temporal(switch (s.kind()) {
                        case Before -> " before "; case BetweenAnd -> " between "; default -> " after ";
                    }) + exp(s.exps().get(0), 110);
                    if (s.exps().size() > 1) body += temporal(s.kind() == ScopeKind.BetweenAnd ? " and " : " until ")
                            + exp(s.exps().get(1), 110);
                }
                yield body;
            }
        };
        } finally {
            inAggregateFilter = prevFilter;
        }
        return parens ? "(" + text + ")" : text;
    }

    private static String errors(ToIr.Result result) {
        StringBuilder out = new StringBuilder();
        for (String error : result.errors()) out.append("<div class=\"error\">").append(escape(error)).append("</div>\n");
        int line = 1;
        for (ModelFiles.ModelFile f : result.files().files()) {
            if (!f.path().isEmpty()) out.append("<div class=\"file\">").append(escape(f.path())).append("</div>\n");
            out.append("<pre>\n");
            for (String raw : f.text().split("\n", -1)) {
                String text = raw.endsWith("\r") ? raw.substring(0, raw.length() - 1) : raw;
                if (isFragment(text)) {
                    out.append("</pre>\n").append(Fragment).append("\n<pre>\n");
                } else {
                    final int at = line;
                    List<Diagnostic> ds = result.diagnostics().stream().filter(d -> d.span().line() == at).toList();
                    if (ds.isEmpty()) out.append(escape(text));
                    else {
                        int column = ds.stream().mapToInt(d -> d.span().column()).min().orElse(1);
                        int offset = columnOffset(text, column);
                        out.append(escape(text.substring(0, offset))).append("<span class=\"error\" title=\"")
                                .append(escape(ds.stream().map(result.files()::format).collect(Collectors.joining("\n"))))
                                .append("\">").append(offset == text.length() ? "&nbsp;" : escape(text.substring(offset)))
                                .append("</span>");
                    }
                    out.append('\n');
                }
                line++;
            }
            line--; // withNewline guarantees a final, empty split element
            out.append("</pre>\n");
        }
        return out.toString();
    }

    private static int columnOffset(String line, int column) {
        int offset = 0, col = 1;
        while (offset < line.length() && col < column) {
            int cp = line.codePointAt(offset);
            offset += Character.charCount(cp);
            col = cp == '\t' ? col + 8 - (col - 1) % 8 : col + 1;
        }
        return offset;
    }
}
