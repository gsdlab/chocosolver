package org.clafer.cli;

import java.io.IOException;
import java.util.ArrayList;
import java.util.List;
import org.clafer.javascript.Javascript;
import org.clafer.javascript.JavascriptFile;
import org.clafer.frontend.ClaferLexer;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.SourceSpan;
import org.clafer.frontend.TokenKind;
import org.mozilla.javascript.RhinoException;

/** The legacy Choco-solver escape contract: append all bodies, in import/source order, after model construction. */
final class ChocoEscapes {
    private ChocoEscapes() {}

    public static final class Failure extends Frontend.ModelException {
        Failure(String message) { super(message); }
    }

    private record Block(int offset, String body, SourceSpan span) {}

    static boolean hasEscapes(ModelFiles files) {
        for (var token : ClaferLexer.lex(files.text()).others()) {
            if (token.kind() == TokenKind.ESCAPE && token.text().startsWith("[choco|")) return true;
        }
        return false;
    }

    public static JavascriptFile apply(ModelFiles files, JavascriptFile seed) throws Failure {
        StringBuilder script = new StringBuilder();
        List<Block> blocks = new ArrayList<>();
        for (var token : ClaferLexer.lex(files.text()).others()) {
            if (token.kind() == TokenKind.ESCAPE && token.text().startsWith("[choco|")) {
                String body = token.text().substring(7, token.text().length() - 2);
                blocks.add(new Block(script.length(), body, token.span()));
                script.append(body);
            }
        }
        if (blocks.isEmpty()) return seed;
        try {
            return Javascript.extendModel("<Choco-solver escapes>", script.toString(), seed);
        } catch (RhinoException e) {
            if (e.lineNumber() <= 0 || !"<Choco-solver escapes>".equals(e.sourceName())) {
                throw new Failure("Choco-solver escape: " + e.details());
            }
            int start = offset(script.toString(), e.lineNumber(), e.columnNumber());
            if (e.columnNumber() > 0) {
                throw new Failure(position(files, blockAt(blocks, start), start) + ": Choco-solver escape: " + e.details());
            }
            // Rhino runtime errors often have only a line. Several source blocks
            // can share that line because the legacy contract inserts no separators.
            int end = offset(script.toString(), e.lineNumber() + 1, 1);
            List<String> locations = new ArrayList<>();
            for (Block block : blocks) {
                if (block.offset() < end && block.offset() + block.body().length() > start) {
                    locations.add(position(files, block, Math.max(start, block.offset())));
                }
            }
            if (locations.isEmpty()) locations.add(position(files, blockAt(blocks, start), start));
            String location = locations.size() == 1 ? locations.getFirst()
                    : "shared script line " + e.lineNumber() + " (source fragments: " + String.join(", ", locations) + ")";
            throw new Failure(location + ": Choco-solver escape: " + e.details());
        } catch (IOException | RuntimeException e) {
            throw new Failure("Choco-solver escape: " + e.getMessage());
        }
    }

    private static Block blockAt(List<Block> blocks, int offset) {
        Block fallback = blocks.getFirst();
        for (Block block : blocks) {
            int end = block.offset() + block.body().length();
            if (offset >= block.offset() && offset < end) return block;
            if (block.offset() <= offset && !block.body().isEmpty()) fallback = block;
        }
        return fallback;
    }

    private static String position(ModelFiles files, Block block, int offset) {
        int line = block.span().line(), column = block.span().column() + 7;
        int end = Math.min(Math.max(0, offset - block.offset()), block.body().length());
        for (int i = 0; i < end;) {
            int cp = block.body().codePointAt(i);
            i += Character.charCount(cp);
            if (cp == '\n') { line++; column = 1; }
            else if (cp == '\t') column += 8 - (column - 1) % 8;
            else column++;
        }
        ModelFiles.Position position = files.position(line);
        return position.path() + ":" + position.line() + ":" + column;
    }

    private static int offset(String script, int line, int column) {
        int start = 0, currentLine = 1;
        while (currentLine < line && start < script.length()) {
            char c = script.charAt(start++);
            if (c == '\r') {
                if (start < script.length() && script.charAt(start) == '\n') start++;
                currentLine++;
            } else if (c == '\n' || c == '\u2028' || c == '\u2029') currentLine++;
        }
        return Math.min(script.length(), start + Math.max(0, column - 1));
    }
}
