package org.clafer.frontend;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import static org.junit.Assert.*;

/** Exact, reviewed adjustments to frozen Haskell output; all other bytes still match. */
final class StaticFinalityReference {
    static String corrected(String name, String reference) throws IOException {
        if (reference == null) return null;
        String path = "/alloy/static-finality/" + name.replaceFirst("\\.cfr$", "") + ".als";
        try (var input = StaticFinalityReference.class.getResourceAsStream(path)) {
            if (input == null) return reference;
            String corrections = new String(input.readAllBytes(), StandardCharsets.UTF_8);
            if (corrections.contains("// Replace block\n")) {
                String[] sections = corrections.split("// Remove block\n", -1);
                for (String entry : sections[0].split("// Replace block\n")) {
                    if (entry.isEmpty()) continue;
                    String[] parts = entry.split("// With block\n", -1);
                    assertEquals(name + ": malformed replace correction", 2, parts.length);
                    String from = parts[0];
                    String to = parts[1];
                    int start = reference.indexOf(from);
                    assertTrue(name + ": missing replacement correction", start >= 0);
                    assertEquals(name + ": ambiguous replacement correction", -1, reference.indexOf(from, start + 1));
                    reference = reference.substring(0, start) + to + reference.substring(start + from.length());
                }
                for (int i = 1; i < sections.length; i++) {
                    String block = sections[i];
                    if (block.isEmpty()) continue;
                    int start = reference.indexOf(block);
                    assertTrue(name + ": missing finality correction", start >= 0);
                    assertEquals(name + ": ambiguous finality correction", -1, reference.indexOf(block, start + 1));
                    reference = reference.substring(0, start) + reference.substring(start + block.length());
                }
                return reference;
            }
            for (String block : corrections.split("// Remove block\n")) {
                if (block.isEmpty()) continue;
                int start = reference.indexOf(block);
                assertTrue(name + ": missing finality correction", start >= 0);
                assertEquals(name + ": ambiguous finality correction", -1, reference.indexOf(block, start + 1));
                reference = reference.substring(0, start) + reference.substring(start + block.length());
            }
            return reference;
        }
    }
}
