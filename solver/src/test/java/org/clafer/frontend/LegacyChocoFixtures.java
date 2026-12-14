package org.clafer.frontend;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import org.clafer.javascript.Javascript;
import org.clafer.javascript.JavascriptFile;

/** Correct the old generator's extra source-string quoting before comparing semantics. */
final class LegacyChocoFixtures {
    private LegacyChocoFixtures() {}

    static JavascriptFile read(File file) throws IOException {
        // These generated .js.reg files pass source tokens such as '"ax"' to
        // constant(), whose API expects the value 'ax'. Decode at that boundary,
        // before concatenation or any other operation; leave all other constants,
        // scopes, constraints and objectives intact. Ordinary JavaScript input and
        // the API round-trip tests continue to use Javascript.readModel directly.
        String source = """
                var originalConstant = constant;
                constant = function(value) {
                    if (arguments.length === 1 && typeof value === "string") {
                        if (value.length < 2 || value.charAt(0) !== '"' || value.charAt(value.length - 1) !== '"')
                            throw new Error("Expected a quoted source string in the legacy fixture");
                        return originalConstant(Packages.org.clafer.frontend.Lexer.unescape(value));
                    }
                    return originalConstant.apply(this, arguments);
                };
                """ + Files.readString(file.toPath());
        return Javascript.readModel(file.getName(), source, Javascript.newEngine());
    }
}
