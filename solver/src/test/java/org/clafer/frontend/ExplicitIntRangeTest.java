package org.clafer.frontend;

import java.io.File;
import java.io.OutputStream;
import java.io.PrintStream;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import joptsimple.OptionParser;
import org.clafer.ast.AstModel;
import org.clafer.ast.ToAst;
import org.clafer.cli.Frontend;
import org.clafer.cli.Utils;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.ig.Repl;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.javascript.Javascript;
import org.clafer.javascript.JavascriptFile;
import org.clafer.scope.Scope;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

/**
 * Regression tests for #346: Choco-solver must honor explicit {@code --minint}/{@code --maxint}
 * bounds (and explicit {@link Scope} endpoints) even when {@code PartialIntAnalyzer}
 * narrows a reference variable's domain from a direct constant equality or disjunction,
 * while preserving unspecified default endpoints and optional-clafer empty instances.
 */
public class ExplicitIntRangeTest {

    @Rule
    public TemporaryFolder folder = new TemporaryFolder();

    private static OptionParser cliParser() {
        var parser = new OptionParser();
        parser.accepts("import").withRequiredArg().ofType(String.class);
        parser.accepts("import-root").withRequiredArg().ofType(String.class);
        parser.accepts("public-imports");
        parser.accepts("import-base").withRequiredArg().ofType(String.class);
        parser.accepts("haskell-frontend");
        parser.accepts("i");
        parser.accepts("l");
        parser.accepts("c");
        parser.accepts("f");
        parser.accepts("ss").withRequiredArg().ofType(String.class);
        parser.accepts("scope").withRequiredArg().ofType(Integer.class);
        parser.accepts("decimal-digits").withRequiredArg().ofType(Integer.class);
        parser.accepts("minint").withRequiredArg().ofType(Integer.class);
        parser.accepts("maxint").withRequiredArg().ofType(Integer.class);
        parser.accepts("scope-file").withRequiredArg().ofType(File.class);
        return parser;
    }

    private List<String> solveCliChoco(String source, String... cliArgs) throws Exception {
        Path file = folder.newFile("m" + System.nanoTime() + ".cfr").toPath();
        Files.writeString(file, source);
        var opts = cliParser().parse(cliArgs);
        JavascriptFile jf = Frontend.read(file.toFile(), opts, new PrintStream(OutputStream.nullOutputStream()));
        Scope scope = Utils.resolveScopes(file.toFile(), jf, opts);
        ClaferSolver solver = ClaferCompiler.compile(jf.getModel(), scope, ClaferOption.Default);
        return collectSolutions(solver);
    }

    private static List<String> collectSolutions(ClaferSolver solver) {
        List<String> out = new ArrayList<>();
        while (solver.find()) {
            InstanceModel inst = solver.instance();
            if (inst.getTopClafers().length == 0) {
                out.add("EMPTY");
            } else {
                StringBuilder sb = new StringBuilder();
                for (InstanceClafer top : inst.getTopClafers()) {
                    if (sb.length() > 0) sb.append(",");
                    sb.append(formatClafer(top));
                }
                out.add(sb.toString());
            }
        }
        Collections.sort(out);
        return out;
    }

    private static String formatClafer(InstanceClafer c) {
        String name = c.getType().getName();
        int idx = name.indexOf('_');
        if (idx >= 0) name = name.substring(idx + 1);
        StringBuilder sb = new StringBuilder(name);
        if (c.hasRef()) {
            sb.append("=").append(c.getRef());
        }
        for (InstanceClafer child : c.getChildren()) {
            sb.append("[").append(formatClafer(child)).append("]");
        }
        return sb.toString();
    }

    private static int countZ3(String source, Integer minInt, Integer maxInt) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(List.of(), ir.messages());
        var options = new Z3Options(Map.of(),
                minInt == null ? null : BigInteger.valueOf(minInt),
                maxInt == null ? null : BigInteger.valueOf(maxInt),
                0, 0, 10000, false, false, 256, 1);
        var quiet = new Repl.Io(null,
                new PrintStream(OutputStream.nullOutputStream()),
                new PrintStream(OutputStream.nullOutputStream()));
        try (var z3 = new Z3Backend(ir, options)) {
            int count = 0;
            while (z3.next(quiet) != null) {
                count++;
            }
            return count;
        }
    }

    @Test(timeout = 60000)
    public void explicitOptionsAndCliBoundsEnforceDirectEqualityAndDisjunction() throws Exception {
        // Exact #346 reproducer via //# OPTIONS.
        String optEq = """
                //# OPTIONS --minint=0 --maxint=7
                x -> integer
                [ x = 100 ]
                """;
        assertEquals(List.of(), solveCliChoco(optEq));
        assertEquals(0, countZ3("x -> integer\n[ x = 100 ]\n", 0, 7));

        // Same model via CLI --minint / --maxint.
        assertEquals(List.of(), solveCliChoco("x -> integer\n[ x = 100 ]\n", "--minint", "0", "--maxint", "7"));

        // Disjunction with one in-range and one out-of-range constant retains only the in-range value.
        String optDisj = """
                //# OPTIONS --minint=0 --maxint=7
                x -> integer
                [ x = 7 || x = 100 ]
                """;
        assertEquals(List.of("x=7"), solveCliChoco(optDisj));
        assertEquals(1, countZ3("x -> integer\n[ x = 7 || x = 100 ]\n", 0, 7));
    }

    @Test(timeout = 60000)
    public void optionalReferenceAndOptionalParentRetainEmptyInstanceWhenOutOfRange() throws Exception {
        // Optional integer reference constrained out-of-range retains ONLY the empty instance (matches Z3).
        String optRef = """
                //# OPTIONS --minint=1 --maxint=7
                x -> integer ?
                  [ this = 100 ]
                """;
        assertEquals(List.of("EMPTY"), solveCliChoco(optRef));
        assertEquals(1, countZ3("x -> integer ?\n  [ this = 100 ]\n", 1, 7));

        // Optional parent containing a mandatory integer reference constrained to 100 retains ONLY empty.
        String optParent = """
                //# OPTIONS --minint=1 --maxint=7
                p ?
                  x -> integer
                  [ x = 100 ]
                """;
        assertEquals(List.of("EMPTY"), solveCliChoco(optParent));
        assertEquals(1, countZ3("p ?\n  x -> integer\n  [ x = 100 ]\n", 1, 7));

        // In-range optional reference constrained to 7 still allows both absence and presence.
        String optInRange = """
                //# OPTIONS --minint=1 --maxint=7
                x -> integer ?
                  [ this = 7 ]
                """;
        assertEquals(List.of("EMPTY", "x=7"), solveCliChoco(optInRange));
        assertEquals(2, countZ3("x -> integer ?\n  [ this = 7 ]\n", 1, 7));
    }

    @Test(timeout = 60000)
    public void singleEndpointAndNoOptionsPreserveUnspecifiedEndpoints() throws Exception {
        // No options: backward compatibility retains x = 200 outside default -128..127.
        assertEquals(List.of("x=200"), solveCliChoco("x -> integer\n[ x = 200 ]\n"));

        // Only --maxint=7 (options and CLI): rejects 100, retains -200 (matches Z3).
        String maxOnlyAllowNeg = """
                //# OPTIONS --maxint=7
                x -> integer
                [ x = -200 ]
                """;
        assertEquals(List.of("x=-200"), solveCliChoco(maxOnlyAllowNeg));
        assertEquals(List.of("x=-200"), solveCliChoco("x -> integer\n[ x = -200 ]\n", "--maxint", "7"));
        assertEquals(1, countZ3("x -> integer\n[ x = -200 ]\n", null, 7));
        assertEquals(List.of(), solveCliChoco("x -> integer\n[ x = 100 ]\n", "--maxint", "7"));

        // Only --minint=0 (options and CLI): rejects -5, retains 200 (matches Z3).
        String minOnlyAllowPos = """
                //# OPTIONS --minint=0
                x -> integer
                [ x = 200 ]
                """;
        assertEquals(List.of("x=200"), solveCliChoco(minOnlyAllowPos));
        assertEquals(List.of("x=200"), solveCliChoco("x -> integer\n[ x = 200 ]\n", "--minint", "0"));
        assertEquals(1, countZ3("x -> integer\n[ x = 200 ]\n", 0, null));
        assertEquals(List.of(), solveCliChoco("x -> integer\n[ x = -5 ]\n", "--minint", "0"));
    }

    @Test(timeout = 60000)
    public void supplyingOppositeBoundRestoresExactIssue371Witnesses() throws Exception {
        String positive = "x -> integer ?\n[ x = 250 || no x ]\n";
        String negative = "x -> integer ?\n[ x = -250 || no x ]\n";
        assertEquals(List.of("EMPTY", "x=250"), solveCliChoco(positive, "--minint=200", "--maxint=300"));
        assertEquals(List.of("EMPTY", "x=-250"), solveCliChoco(negative, "--minint=-300", "--maxint=-200"));
        assertEquals(List.of("EMPTY", "x=250"), solveCliChoco("//# OPTIONS --minint=200 --maxint=300\n" + positive));
        assertEquals(List.of("EMPTY", "x=-250"), solveCliChoco("//# OPTIONS --minint=-300 --maxint=-200\n" + negative));
        assertEquals(2, countZ3(positive, 200, 300));
        assertEquals(2, countZ3(negative, -300, -200));
        // Both CLI overrides take effect before validation; the source upper bound is initially too small.
        assertEquals(List.of("EMPTY", "x=250"), solveCliChoco("//# OPTIONS --minint=0 --maxint=127\n" + positive,
                "--minint=200", "--maxint=300"));
        File scopeFile = folder.newFile("issue371.cfr-scope");
        Files.writeString(scopeFile.toPath(), "[{\"int\": [0, 300]}]\n");
        assertEquals(List.of("EMPTY", "x=250"), solveCliChoco(positive,
                "--scope-file", scopeFile.getPath(), "--minint=200"));
        var error = assertThrows(Frontend.ModelException.class, () -> solveCliChoco(positive,
                "--scope-file", scopeFile.getPath(), "--minint=400"));
        assertTrue(error.getMessage(), error.getMessage().contains("Supply compatible --minint and --maxint"));
        assertEquals(List.of("EMPTY"), solveCliChoco(positive, "--minint=200", "--maxint=249"));
    }

    @Test(timeout = 60000)
    public void javaScopeApiTracksPerEndpointExplicitness() {
        AstModel eq100 = ToAst.toAst(ToIr.toIr("x -> integer\n[ x = 100 ]\n").model()).model();
        AstModel eqNeg200 = ToAst.toAst(ToIr.toIr("x -> integer\n[ x = -200 ]\n").model()).model();

        // Default Scope (neither endpoint explicit): accepts 100 and -200.
        Scope defScope = Scope.defaultScope(1).toScope();
        assertFalse(defScope.isIntLowExplicit());
        assertFalse(defScope.isIntHighExplicit());
        assertEquals(List.of("x=100"), collectSolutions(ClaferCompiler.compile(eq100, defScope)));
        assertEquals(List.of("x=-200"), collectSolutions(ClaferCompiler.compile(eqNeg200, defScope)));

        // Only intHigh(7) explicit: rejects 100, retains -200.
        Scope highOnly = Scope.defaultScope(1).intHigh(7).toScope();
        assertFalse(highOnly.isIntLowExplicit());
        assertTrue(highOnly.isIntHighExplicit());
        assertEquals(List.of(), collectSolutions(ClaferCompiler.compile(eq100, highOnly)));
        assertEquals(List.of("x=-200"), collectSolutions(ClaferCompiler.compile(eqNeg200, highOnly)));

        // Only intLow(0) explicit: retains 100, rejects -200.
        Scope lowOnly = Scope.defaultScope(1).intLow(0).toScope();
        assertTrue(lowOnly.isIntLowExplicit());
        assertFalse(lowOnly.isIntHighExplicit());
        assertEquals(List.of("x=100"), collectSolutions(ClaferCompiler.compile(eq100, lowOnly)));
        assertEquals(List.of(), collectSolutions(ClaferCompiler.compile(eqNeg200, lowOnly)));

        // Both intLow(0) and intHigh(7) explicit: rejects both 100 and -200.
        Scope both = Scope.defaultScope(1).intLow(0).intHigh(7).toScope();
        assertTrue(both.isIntLowExplicit());
        assertTrue(both.isIntHighExplicit());
        assertEquals(List.of(), collectSolutions(ClaferCompiler.compile(eq100, both)));
        assertEquals(List.of(), collectSolutions(ClaferCompiler.compile(eqNeg200, both)));
    }

    @Test(timeout = 60000)
    public void legacyJavascriptIntRangeStaysNonExplicitUntilCliOverridesIt() throws Exception {
        String js = """
                defaultScope(1);
                intRange(-8, 7);
                stringLength(16);
                x = Clafer("x").withCard(1, 1);
                x.refTo(Int);
                x.addConstraint(equal(joinRef($this()), constant(10)));
                """;
        File jsFile = folder.newFile("legacy" + System.nanoTime() + ".js");
        Files.writeString(jsFile.toPath(), js);
        JavascriptFile jf = Javascript.readModel(jsFile);
        assertFalse(jf.getScope().isIntLowExplicit());
        assertFalse(jf.getScope().isIntHighExplicit());

        // Without CLI --maxint, legacy JS intRange(-8, 7) keeps backward compatibility for x = 10.
        Scope noCli = Utils.resolveScopes(jsFile, jf, cliParser().parse());
        assertEquals(List.of("x=10"), collectSolutions(ClaferCompiler.compile(jf.getModel(), noCli, ClaferOption.Default)));

        // With explicit CLI --maxint 7, x = 10 is rejected.
        Scope cliMax = Utils.resolveScopes(jsFile, jf, cliParser().parse("--maxint", "7"));
        assertTrue(cliMax.isIntHighExplicit());
        assertEquals(List.of(), collectSolutions(ClaferCompiler.compile(jf.getModel(), cliMax, ClaferOption.Default)));

        // An explicit .cfr-scope file with {"int": [0, 7]} enforces both endpoints on Choco-solver (matching Z3Cli).
        File scopeFile = folder.newFile("explicit" + System.nanoTime() + ".cfr-scope");
        Files.writeString(scopeFile.toPath(), "[{\"int\": [0, 7]}]\n");
        assertEquals(List.of(), solveCliChoco("x -> integer\n[ x = 100 ]\n", "--scope-file", scopeFile.getPath()));
        assertEquals(List.of("x=7"), solveCliChoco("x -> integer\n[ x = 7 || x = 100 ]\n", "--scope-file", scopeFile.getPath()));
    }
}
