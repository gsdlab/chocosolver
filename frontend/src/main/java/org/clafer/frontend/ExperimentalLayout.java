package org.clafer.frontend;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * The legacy --nl character-level resolver (LayoutResolver.resLayout), including
 * its space-only indentation, empty-line removal and raw bracket counting.
 * Inserted characters retain source origins so native diagnostics still name the authored position.
 */
final class ExperimentalLayout {
    private record CharacterAt(int cp, SourceSpan source) {}
    private record Point(int line, int column) {}
    private final List<CharacterAt> input = new ArrayList<>(), output = new ArrayList<>();
    private final ArrayDeque<Integer> levels = new ArrayDeque<>();
    private int next, level, brackets;
    private SourceSpan eof = SourceSpan.at(1, 1);

    private ExperimentalLayout(String source) {
        List<CharacterAt> line = new ArrayList<>();
        int row = 1, col = 1;
        for (int i = 0; i < source.length();) {
            int cp = source.codePointAt(i);
            i += Character.charCount(cp);
            // Windows CRLF files retain '\r' in Java; skip it before '\n' so blank
            // lines and //# FRAGMENT match GHC text-mode input while preserving spans.
            if (cp == '\r' && i < source.length() && source.charAt(i) == '\n') {
                col++;
                continue;
            }
            int endRow = cp == '\n' ? row + 1 : row;
            int endCol = cp == '\n' ? 1 : cp == '\t' ? ((col + 7) / 8) * 8 + 1 : col + 1;
            CharacterAt c = new CharacterAt(cp, new SourceSpan(row, col, endRow, endCol));
            if (cp == '\n') {
                if (!line.isEmpty()) { addLine(line, c); line.clear(); }
            } else line.add(c);
            row = endRow; col = endCol;
        }
        eof = SourceSpan.at(row, col);
        if (!line.isEmpty()) addLine(line, new CharacterAt('\n', eof));
    }

    private void addLine(List<CharacterAt> line, CharacterAt newline) {
        StringBuilder text = new StringBuilder();
        line.forEach(c -> text.appendCodePoint(c.cp()));
        // Language.Clafer.fragments replaces an exact directive with one space
        // before resLayout runs; that space is significant to experimental layout.
        if (text.toString().equals("//# FRAGMENT")) input.add(new CharacterAt(' ', line.getFirst().source()));
        else input.addAll(line);
        input.add(newline);
    }

    private CharacterAt get() {
        if (next == input.size()) throw new IllegalArgumentException("Experimental layout ends after indentation");
        return input.get(next++);
    }

    private CharacterAt inserted(int cp) {
        SourceSpan at = next < input.size() ? input.get(next).source() : eof;
        return new CharacterAt(cp, SourceSpan.at(at.line(), at.column()));
    }

    private void bracket(int cp) {
        if (cp == '[' || cp == '{') brackets++;
        if (cp == ']' || cp == '}') brackets--;
    }

    private void expand() {
        while (next < input.size()) {
            CharacterAt c = get();
            if (c.cp() == '\n') {
                output.add(c);
                int spaces = 0;
                while (next < input.size() && input.get(next).cp() == ' ') { output.add(get()); spaces++; }
                int indentation = brackets > 0 ? level : spaces;
                CharacterAt following = indentation > 0 ? get() : inserted('\n');
                if (indentation > level) {
                    if (brackets < 1) output.add(new CharacterAt('{', SourceSpan.at(following.source().line(), following.source().column())));
                    levels.push(level);
                    level = indentation;
                }
                while (indentation < level) {
                    if (brackets < 1) output.add(new CharacterAt('}', SourceSpan.at(following.source().line(), following.source().column())));
                    level = levels.pop();
                }
                bracket(following.cp());
                output.add(following);
            } else { bracket(c.cp()); output.add(c); }
        }
    }

    static ClaferLexer.Result lex(String source) {
        ExperimentalLayout layout = new ExperimentalLayout(source);
        try { layout.expand(); }
        catch (IllegalArgumentException e) {
            return new ClaferLexer.Result(List.of(new Token(TokenKind.EOF, "", layout.eof)), List.of(),
                    List.of(new Diagnostic(layout.eof, e.getMessage())));
        }
        StringBuilder text = new StringBuilder();
        Map<Point, Integer> positions = new HashMap<>();
        int row = 1, col = 1;
        for (int i = 0; i < layout.output.size(); i++) {
            int cp = layout.output.get(i).cp();
            positions.put(new Point(row, col), i);
            text.appendCodePoint(cp);
            if (cp == '\n') { row++; col = 1; }
            else if (cp == '\t') col = ((col + 7) / 8) * 8 + 1;
            else col++;
        }
        positions.put(new Point(row, col), layout.output.size());
        ClaferLexer.Result lexed = ClaferLexer.lex(text.toString());
        return new ClaferLexer.Result(
                lexed.tokens().stream().map(t -> new Token(t.kind(), t.text(), layout.original(t.span(), positions))).toList(),
                lexed.others().stream().map(t -> new Token(t.kind(), t.text(), layout.original(t.span(), positions))).toList(),
                lexed.diagnostics().stream().map(d -> new Diagnostic(layout.original(d.span(), positions), d.message())).toList());
    }

    private SourceSpan original(SourceSpan span, Map<Point, Integer> positions) {
        int first = positions.get(new Point(span.line(), span.column()));
        int after = positions.get(new Point(span.endLine(), span.endColumn()));
        SourceSpan start = first < output.size() ? output.get(first).source() : eof;
        if (after <= first) return SourceSpan.at(start.line(), start.column());
        SourceSpan end = output.get(after - 1).source();
        return new SourceSpan(start.line(), start.column(), end.endLine(), end.endColumn());
    }
}
