/*
 Copyright (C) 2012 Christopher Walker <http://gsd.uwaterloo.ca>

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

import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import org.clafer.frontend.Symbols.ClaferSymbol;
import org.clafer.frontend.Syntax.*;

/**
 * Model diagrams in the compiler's simplified and CVL notations. Simple diagrams
 * show top-level/abstract clafers with their source as tooltips; nested concrete
 * clafers contribute relationships to their containing node. CVL diagrams show
 * the individual choices, group multiplicities and constraints.
 * Based on Language.Clafer.Generator.Graph (Christopher Walker, 2012), MIT license.
 */
public final class ModelGraph {
    private record SymbolKey(ClaferSymbol parent, SourceSpan span, String name) { }

    private final ToIr.Result model;
    private final StringBuilder dot = new StringBuilder();
    private final Map<SourceSpan, ClaferSymbol> symbols = new HashMap<>();
    private final Map<SymbolKey, ClaferSymbol> symbolsByName = new HashMap<>();

    private ModelGraph(ToIr.Result model, String name, boolean cvl) {
        if (!model.messages().isEmpty()) throw new IllegalArgumentException("Cannot diagram an invalid model");
        this.model = model;
        for (ClaferSymbol c : model.names().clafers()) {
            symbols.putIfAbsent(c.declaration().span(), c);
            symbolsByName.putIfAbsent(new SymbolKey(c.lexicalParent().orElse(null), c.declaration().span(), c.name()), c);
        }
        dot.append("digraph ").append(quote(name)).append(" {\nrankdir=BT;\n")
                .append("node [shape=box fontname=Sans fontsize=11];\nedge [fontname=Sans fontsize=11");
        if (cvl) dot.append(" arrowhead=none");
        dot.append("];\n");
    }

    public static String simple(ToIr.Result model, String name, boolean references) {
        ModelGraph graph = new ModelGraph(model, name, false);
        graph.simple(references);
        return graph.dot.append("}\n").toString();
    }

    public static String cvl(ToIr.Result model, String name) {
        ModelGraph graph = new ModelGraph(model, name, true);
        Model parsed = ClaferParser.parse(model.files().text(), model.files().options()).model();
        Model expanded = StaticExpansion.expand(parsed).model();
        for (Declaration d : expanded.declarations()) graph.cvl(d, null, null);
        return graph.dot.append("}\n").toString();
    }

    /** DOT quoted strings: identifiers and text must never become DOT syntax. */
    static String quote(String text) {
        return "\"" + text.replace("\\", "\\\\").replace("\"", "\\\"")
                .replace("\r", "").replace("\n", "\\n") + "\"";
    }

    private static ClaferSymbol owner(ClaferSymbol c) {
        while (c.lexicalParent().isPresent() && !c.isAbstract()) c = c.lexicalParent().get();
        return c;
    }

    private void simple(boolean references) {
        Set<String> nodes = new LinkedHashSet<>();
        for (ClaferSymbol c : model.names().clafers()) {
            ClaferSymbol node = owner(c);
            if (nodes.add(node.uid())) {
                String tooltip = source(node.declaration());
                dot.append(quote(node.uid())).append(" [label=").append(quote(tooltip.lines().findFirst().orElse(node.name())))
                        .append(" URL=").append(quote("#" + node.uid())).append(" tooltip=")
                        .append(quote(tooltip)).append("];\n");
            }
            c.superClafer().ifPresent(s -> {
                String attributes = node == c ? "arrowhead=onormal weight=100"
                        : "arrowhead=vee arrowtail=diamond dir=both weight=10 label=" + quote(c.name());
                edge(node.uid(), owner(s).uid(), attributes);
            });
            c.reference().ifPresent(r -> {
                // Use resolved occurrences, retaining all targets of union references.
                Set<ClaferSymbol> targets = new LinkedHashSet<>();
                referenceTargets(r.target(), targets);
                for (ClaferSymbol target : targets) {
                    String colour = references ? "lightgray" : "transparent";
                    edge(node.uid(), owner(target).uid(), "arrowhead=" + (r.isSet() ? "vee" : "veevee")
                            + " color=" + colour + " fontcolor=" + colour + " label="
                            + quote(node == c ? "" : c.name()));
                }
            });
        }
    }

    private void referenceTargets(Exp exp, Set<ClaferSymbol> targets) {
        switch (exp) {
            case ClaferId id -> {
                Ident last = id.name().path().getLast();
                ClaferSymbol target = model.names().uses().get(last.span());
                if (target != null) targets.add(target);
            }
            case Binary b -> {
                // A navigation denotes its final type; a set expression retains each
                // named alternative even when they share a common supertype.
                if (b.op() != BinaryOp.Join) referenceTargets(b.left(), targets);
                referenceTargets(b.right(), targets);
            }
            default -> { }
        }
    }

    private void edge(String from, String to, String attributes) {
        dot.append(quote(from)).append(" -> ").append(quote(to));
        if (!attributes.isEmpty()) dot.append(" [").append(attributes).append(']');
        dot.append(";\n");
    }

    private void cvl(Declaration declaration, ClaferSymbol parentSymbol, String parent) {
        ClaferSymbol symbol = switch (declaration) {
            case Clafer c -> symbolsByName.getOrDefault(
                    new SymbolKey(parentSymbol, c.span(), c.name().text()), symbols.get(c.span()));
            case ClaferUse u -> symbolsByName.getOrDefault(
                    new SymbolKey(parentSymbol, u.span(), u.name().path().getLast().text()), symbols.get(u.span()));
            default -> symbols.get(declaration.span());
        };
        if (declaration instanceof EnumDecl e) {
            for (ClaferSymbol c : model.names().clafers()) {
                if (c.declaration().span().equals(e.span())) {
                    dot.append(quote(c.uid())).append(" [label=").append(quote(c.name()))
                            .append(" URL=").append(quote("#" + c.uid())).append("];\n");
                    c.parent().ifPresent(p -> edge(c.uid(), p.uid(), ""));
                }
            }
            return;
        }
        if (symbol != null && (declaration instanceof Clafer || declaration instanceof ClaferUse)) {
            Optional<Elements> children = declaration instanceof Clafer c ? c.elements() : ((ClaferUse) declaration).elements();
            Symbols.Interval interval = symbol.card();
            boolean choice = interval.high() >= 0 && interval.high() <= 1;
            String label = symbol.name();
            if (declaration instanceof Clafer c) {
                if (c.superClafer().isPresent()) label += ":" + expression(c.superClafer().get().exp());
                if (c.reference().isPresent()) label += (c.reference().get().bag() ? "->>" : "->")
                        + expression(c.reference().get().exp());
            } else if (symbol.superClafer().isPresent()) label += ":" + symbol.superClafer().get().name();
            if (!choice) label += " [" + interval + "]";
            dot.append(quote(symbol.uid())).append(" [label=").append(quote(label))
                    .append(" URL=").append(quote("#" + symbol.uid()));
            if (choice) dot.append(" style=rounded");
            if (symbol.superClafer().isPresent()) dot.append(" shape=oval");
            dot.append("];\n");
            if (parent != null) edge(symbol.uid(), parent, interval.low() == 0 ? "style=dashed" : "");
            String childParent = symbol.uid();
            if (declaration instanceof Clafer c && c.groupCard().isPresent()) {
                GCard g = c.groupCard().get();
                String group = switch (g) {
                    case NCard n -> HtmlGenerator.interval(n);
                    case NCardExp n -> "";
                    case GroupKeyword k -> switch (k.keyword()) {
                        case "xor" -> "1..1"; case "or" -> "1..*"; case "mux" -> "0..1"; default -> "";
                    };
                };
                if (!group.isEmpty()) {
                    childParent = "group:" + symbol.uid();
                    dot.append(quote(childParent)).append(" [label=").append(quote(group)).append(" shape=triangle fontsize=10];\n");
                    edge(childParent, symbol.uid(), "weight=10");
                }
            }
            String target = childParent;
            children.ifPresent(es -> es.elements().forEach(e -> cvl(e, symbol, target)));
        } else {
            String uid = "expression:" + declaration.span();
            dot.append(quote(uid)).append(" [label=").append(quote(source(declaration)))
                    .append(" shape=parallelogram];\n");
            if (parent != null) edge(uid, parent, "");
        }
    }

    private String expression(Exp e) {
        return SyntaxPrinter.print(e).trim();
    }

    private String source(Node node) {
        SourceSpan span = node.span();
        String[] lines = model.files().text().split("\n", -1);
        StringBuilder text = new StringBuilder();
        for (int line = span.line(); line <= span.endLine() && line <= lines.length; line++) {
            String s = lines[line - 1];
            int start = line == span.line() ? offset(s, span.column()) : 0;
            int end = line == span.endLine() ? offset(s, span.endColumn()) : s.length();
            text.append(s, Math.min(start, end), end).append('\n');
        }
        return text.toString().stripTrailing();
    }

    private static int offset(String line, int column) {
        int index = 0, col = 1;
        while (index < line.length() && col < column) {
            int cp = line.codePointAt(index);
            index += Character.charCount(cp);
            col = cp == '\t' ? col + 8 - (col - 1) % 8 : col + 1;
        }
        return index;
    }
}
