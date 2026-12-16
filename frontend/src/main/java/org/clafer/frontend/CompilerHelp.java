package org.clafer.frontend;

/** cmdargs-compatible help selectors, rendered from the Java compiler's own usage text. */
final class CompilerHelp {
    private CompilerHelp() {}

    static String render(String help, String format) {
        boolean html = false;
        int width = Integer.MAX_VALUE;
        for (String part : format.split(",")) {
            switch (part.toLowerCase(java.util.Locale.ROOT)) {
                case "", "all", "one", "def" -> { /* one command, with no hidden modes */ }
                case "html" -> html = true;
                case "text" -> html = false;
                default -> {
                    if (!part.chars().allMatch(c -> c >= '0' && c <= '9')) {
                        throw new IllegalArgumentException("unrecognised help format, expected one of: all one def html text <NUMBER>");
                    }
                    try {
                        width = Math.max(1, Integer.parseInt(part));
                        html = false;
                    } catch (NumberFormatException e) {
                        throw new IllegalArgumentException("unrecognised help format, expected one of: all one def html text <NUMBER>");
                    }
                }
            }
        }
        if (html) return "<pre class=\"cmdargs\">" + help.replace("&", "&amp;").replace("<", "&lt;")
                .replace(">", "&gt;").replace("\"", "&quot;") + "</pre>\n";
        if (width == Integer.MAX_VALUE) return help;
        StringBuilder result = new StringBuilder();
        for (String line : help.split("\n", -1)) {
            if (line.isBlank()) { result.append('\n'); continue; }
            int indent = line.length() - line.stripLeading().length();
            String prefix = " ".repeat(Math.min(indent, Math.max(0, width - 1)));
            StringBuilder current = new StringBuilder(prefix);
            for (String word : line.strip().split(" +")) {
                if (current.length() > prefix.length() && current.length() + 1L + word.length() > width) {
                    result.append(current).append('\n');
                    current.setLength(0);
                    current.append(prefix);
                }
                if (current.length() > prefix.length()) current.append(' ');
                current.append(word);
            }
            result.append(current).append('\n');
        }
        return result.toString();
    }
}
