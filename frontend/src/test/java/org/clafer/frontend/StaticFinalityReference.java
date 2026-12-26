package org.clafer.frontend;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import static org.junit.Assert.*;

/** Exact, reviewed omissions from the frozen Haskell output; all other bytes still match. */
final class StaticFinalityReference {
    static String corrected(String name, String reference) throws IOException {
        if (reference == null) return null;
        String path = "/alloy/static-finality/" + name.replaceFirst("\\.cfr$", "") + ".als";
        try (var input = StaticFinalityReference.class.getResourceAsStream(path)) {
            if (input == null) return reference;
            String corrections = new String(input.readAllBytes(), StandardCharsets.UTF_8);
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
