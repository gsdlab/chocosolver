package org.clafer.frontend;

import java.util.*;
import org.clafer.alloy.AlloyGenerator.SourceMapping;

/** Sidecars of one Alloy compilation: legacy traces plus direct original-source locations. */
final class AlloyMetadata {
    private AlloyMetadata() {}

    static String scopes(Map<String, Long> scopes) {
        List<String> entries = new ArrayList<>();
        new TreeMap<>(scopes).forEach((uid, scope) -> entries.add("{\"lpqName\":" + ClaferCommand.json(uid) + ",\"scope\":" + scope + "}"));
        return "[" + String.join(",", entries) + "]";
    }

    /** Haskell Show's list of (Span, IrTrace), in coordinates before the statistics comment. */
    static String legacy(List<SourceMapping> mappings) {
        List<String> entries = new ArrayList<>();
        for (SourceMapping m : mappings) if (!m.kind().equals("AlloyEscape")) entries.add("(Span (Pos " + m.line() + " " + m.column() + ") (Pos "
                + m.endLine() + " " + m.endColumn() + ")," + m.kind() + " {pUid = " + ClaferCommand.json(m.id())
                + (m.kind().equals("IrPExp") ? "" : ", isGroup = " + (m.group() ? "True" : "False")) + "})");
        return "[" + String.join(",", entries) + "]";
    }

    /** Complete generated spans in the actual .als artifact, including its optional statistics prefix. */
    static String sources(List<SourceMapping> mappings, ToIr.Result model, String prefix) {
        long offset = prefix.chars().filter(c -> c == '\n').count();
        Map<String, SourceSpan> declarations = new HashMap<>();
        model.names().clafers().forEach(c -> declarations.put(c.uid(), c.declaration().span()));
        List<String> entries = new ArrayList<>();
        for (SourceMapping m : mappings) {
            SourceSpan span = m.source() == null ? declarations.get(m.uid()) : m.source();
            String source = "null";
            if (span != null) {
                ModelFiles.Position position = model.files().position(span.line());
                source = "{\"file\":" + ClaferCommand.json(position.path()) + ",\"start\":" + position(position.line(), span.column())
                        + ",\"end\":" + position(position.line() + span.endLine() - span.line(), span.endColumn()) + "}";
            }
            entries.add("{\"kind\":" + ClaferCommand.json(m.kind()) + ",\"id\":" + ClaferCommand.json(m.id())
                    + ",\"group\":" + m.group() + ",\"uid\":" + (m.uid() == null ? "null" : ClaferCommand.json(m.uid()))
                    + ",\"alloy\":{\"start\":" + position(m.line() + offset, m.column())
                    + ",\"end\":" + position(m.endLine() + offset, m.endColumn()) + "},\"source\":" + source + "}");
        }
        return "{\"version\":1,\"mappings\":[" + String.join(",", entries) + "]}";
    }

    private static String position(long line, long column) { return "{\"line\":" + line + ",\"column\":" + column + "}"; }
}
