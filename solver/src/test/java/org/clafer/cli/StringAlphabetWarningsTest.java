package org.clafer.cli;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import org.clafer.assertion.Assertion;
import org.clafer.ast.*;
import org.clafer.compiler.ClaferOption;
import org.clafer.javascript.JavascriptFile;
import org.clafer.objective.Objective;
import org.clafer.scope.Scope;
import org.junit.Test;
import static org.clafer.ast.Asts.*;
import static org.junit.Assert.*;

public class StringAlphabetWarningsTest {
    @Test public void checksDecodedValuesAndInclusiveBoundsWithoutChangingTheModel() {
        var model = newModel();
        var parent = model.addAbstract("Parent");
        parent.addConstraint(equal(constant("tab\there"), constant("tab\there")));
        model.addConstraint(equal(constant("\"\\\n\r\u001b\u00e9"), constant("")));
        // Empty, boundary ASCII, and a literal backslash followed by t are allowed.
        model.addConstraint(equal(constant(" ~\\t"), constant("")));
        var objectives = new Objective[]{Objective.minimize(length(constant("tab\there")))};
        var assertions = new Assertion[]{new Assertion(equal(constant("tab\there"), constant("tab\there")))};
        var scope = Scope.defaultScope(1).toScope();
        var file = new JavascriptFile(model, scope, ClaferOption.Default, objectives, assertions);
        String before = AstPrinter.print(model, objectives, assertions);
        String warnings = report(file, scope);
        assertEquals(warnings, 2, warnings.lines().count());
        assertTrue(warnings, warnings.contains("\"tab\\there\""));
        assertTrue(warnings, warnings.contains("\\\"\\\\\\n\\u000d\\u001b\\u00e9"));
        assertTrue(warnings, warnings.contains("chars [32, 126]"));
        assertEquals(before, AstPrinter.print(model, objectives, assertions));
        assertEquals("", report(file, scope.toBuilder().charLow((char) 1).charHigh((char) 255).toScope()));
    }

    @Test public void includesAssertionAndObjectiveLiteralsWithoutConstraints() {
        var scope = Scope.defaultScope(1).toScope();
        var file = new JavascriptFile(newModel(), scope, ClaferOption.Default,
                new Objective[]{Objective.minimize(length(constant("objective\t")))},
                new Assertion[]{new Assertion(equal(constant("assertion\n"), constant("assertion\n")))});
        String warnings = report(file, scope);
        assertEquals(warnings, 2, warnings.lines().count());
        assertTrue(warnings, warnings.contains("objective\\t"));
        assertTrue(warnings, warnings.contains("assertion\\n"));
    }

    @Test(timeout = 10000) public void scansDeepSharedExpressionsWithoutRewritingOrRecursiveHashing() {
        AstSetExpr expression = constant("\t");
        for (int i = 0; i < 10000; i++) expression = new AstConcat(expression, expression);
        var objective = Objective.minimize(length(expression));
        var scope = Scope.defaultScope(1).toScope();
        var file = new JavascriptFile(newModel(), scope, ClaferOption.Default,
                new Objective[]{objective}, new Assertion[0]);
        String warnings = report(file, scope);
        assertEquals(warnings, 1, warnings.lines().count());
        assertSame(expression, ((AstLength) objective.getExpr()).string());
    }

    private static String report(JavascriptFile file, Scope scope) {
        var output = new ByteArrayOutputStream();
        StringAlphabetWarnings.report(file, scope, new PrintStream(output, true, StandardCharsets.UTF_8));
        return output.toString(StandardCharsets.UTF_8);
    }
}
