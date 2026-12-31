package org.clafer.frontend;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * The scope files and the files of models with imports, on small models, each
 * as the compiler gives them ({@code clafer -m clafer --meta-data}).
 */
public class ScopesTest {

    @Rule
    public TemporaryFolder folder = new TemporaryFolder();

    private static String scopes(String... clafers) {
        return scopes(-128, 127, 16, 0, "-21474835, 21474835", clafers);
    }

    private static String scopes(long low, long high, int stringLength, int digits, String decimal,
            String... clafers) {
        StringBuilder sb = new StringBuilder("[\n");
        for (int i = 0; i < clafers.length; i += 2) {
            sb.append("{\"lpqName\": \"").append(clafers[i]).append("\", \"scope\": ").append(clafers[i + 1])
                    .append("},\n");
        }
        return sb + "{\"defaultScope\": 1},\n{\"int\": [" + low + ", " + high + "]},\n{\"mul\": [" + low + ", " + high
                + "]},\n{\"stringLength\": " + stringLength + "},\n{\"chars\": [32, 126]},\n{\"decimalDigits\": " + digits
                + "},\n{\"decimal\": [" + decimal + "]}\n]\n";
    }

    private static String scopeFile(String model) {
        ToIr.Result result = ToIr.toIr(model);
        assertEquals(List.of(), result.messages());
        return result.scopes().orElseThrow().scopeFile();
    }

    /**
     * The scopes of the clafers and the ranges of the options.
     */
    @Test
    public void testScopeFile() {
        assertEquals(scopes(-5, 20, 16, 0, "-21474835, 21474835", "A", "3", "n", "3"),
                scopeFile("//# OPTIONS --minint=-5 --maxint=20\nA 2..3\n  n -> int\n[sum A.n > 4]\n"));
        assertEquals(scopes(-128, 50, 16, 0, "-21474835, 21474835", "A", "1", "x", "1"),
                scopeFile("//# OPTIONS --maxint 50\nA\n  x -> integer\n"));
        assertEquals(scopes(-128, 127, 16, 3, "-21474.835, 21474.835", "A", "1"),
                scopeFile("//# OPTIONS --decimal-digits=3\nA -> decimal\n[A = 1.5]\n"));
        assertEquals(scopes(-128, 127, 16, 2, "-214748.35, 214748.35", "A", "1"),
                scopeFile("//# OPTIONS --decimal-digits=2\nA\n"));
        String model = "abstract Fe\nGr : Fe 3\n  h 2\n[#Gr = 3]\n";
        assertEquals(scopes("Fe", "3", "Gr", "3", "h", "6"), scopeFile(model));
        assertEquals(scopes("Fe", "1", "Gr", "1", "h", "1"), scopeFile("//# OPTIONS --ss=none\n" + model));
        assertEquals(scopes(-128, 127, 34, 0, "-21474835, 21474835", "name", "1"),
                scopeFile("name -> string\n[name = \"a very long string literal of 30\"]\n"));
    }

    private String write(String name, String text) throws IOException {
        Path p = folder.getRoot().toPath().resolve(name);
        Files.createDirectories(p.getParent());
        Files.writeString(p, text, StandardCharsets.UTF_8);
        return p.toString();
    }

    /**
     * A model with imports, relative to the importing file, with their
     * options combined.
     */
    @Test
    public void testImports() throws IOException {
        String model = write("imp1.cfr", "//# OPTIONS --import=sub/lib.cfr\nCar : Vehicle\n[some Car.wheel]\n");
        write("sub/lib.cfr", "//# OPTIONS --import=base.cfr --maxint=40\nabstract Vehicle\n  wheel 2..4\n");
        write("sub/base.cfr", "//# OPTIONS --minint=-30\nabstract Thing\nb\n  [some nothere]\n");
        ToIr.Result result = ToIr.read(model);
        String base = folder.getRoot().toPath().resolve("sub/base.cfr").toString();
        assertEquals(List.of(base + ":4:9: Name resolver: 'nothere' not found within paths:b\nin context of '\"b\"'"),
                result.messages());
        write("sub/base.cfr", "//# OPTIONS --minint=-30\nabstract Thing\n");
        result = ToIr.read(model);
        assertEquals(List.of(), result.messages());
        assertEquals(scopes(-30, 40, 16, 0, "-21474835, 21474835", "Car", "1", "Thing", "0", "Vehicle", "1", "wheel", "4"),
                result.scopes().orElseThrow().scopeFile());
    }

    /**
     * The errors of the imports, as the compiler gives them.
     */
    @Test
    public void testImportErrors() throws IOException {
        String dir = folder.getRoot().toString();
        String missing = write("imp2.cfr", "//# OPTIONS --import=missing.cfr\nA\n");
        assertEquals(List.of(missing + ": the file " + Path.of(dir, "missing.cfr") + " does not exist"), ToIr.read(missing).messages());
        String text = write("imp3.cfr", "//# OPTIONS --import=notes.txt\nA\n");
        assertEquals(List.of(text + ": the import " + Path.of(dir, "notes.txt") + " is not a .cfr file"), ToIr.read(text).messages());
        String cycle = write("cyc1.cfr", "//# OPTIONS --import=cyc2.cfr\nA\n");
        write("cyc2.cfr", "//# OPTIONS --import=cyc1.cfr\nB\n");
        assertEquals(List.of("Import cycle: " + Path.of(dir, "cyc1.cfr") + " imports "
                + Path.of(dir, "cyc2.cfr") + " imports " + Path.of(dir, "cyc1.cfr")), ToIr.read(cycle).messages());
        String ss = write("imp4.cfr", "//# OPTIONS --import=ssn.cfr\nA\n");
        write("ssn.cfr", "//# OPTIONS --ss=none\nB\n");
        assertEquals(List.of("The option --ss must be the same in all files of the model: it differs in "
                + Path.of(dir, "ssn.cfr") + " from " + ss), ToIr.read(ss).messages());
        String meta = write("imp5.cfr", "//# OPTIONS --import=meta.cfr\nA\n");
        write("meta.cfr", "//# OPTIONS --meta-data\nB\n");
        assertEquals(List.of(Path.of(dir, "meta.cfr") + ": the option --meta-data can only be given in the compiled model or on the"
                + " command line, not in an imported file"), ToIr.read(meta).messages());
    }

    /**
     * A qualified name is its last name, and its errors are there.
     */
    @Test
    public void testQualifiedNames() {
        assertEquals(List.of("5:4: clafer \"b\" is not unique. Available paths:\nA.A__b\nC.C__b\n"),
                ToIr.toIr("A\n  b\nC\n  b\n[A\\b]\n").messages());
        assertEquals(List.of("5:16: Name resolver: 'A' not found within paths:B\nin context of '\"B\"'"),
                ToIr.toIr("A\n  b\n[some A\\b]\nB\n  [this.parent\\A = A]\n").messages());
        assertEquals(List.of(), ToIr.toIr("A\n  b\n[some A\\b]\n[some M\\A]\n").messages());
    }

    /**
     * Regression tests for #347: cyclic containment/inheritance in
     * {@code ScopeAnalysis.bounded} must not overflow the stack, while acyclic
     * shared-parent dependencies and explicit abstract upper bounds stay bounded.
     */
    @Test
    public void testRecursiveReferenceBoundedCycleGuard() {
        // Exact #347 reproducer (optional reference and optional top-level subtype).
        String optionalRecursive = """
                abstract P
                  D : P ?
                    r -> P ?
                B : P ?
                """;
        ToIr.Result optRes = ToIr.toIr(optionalRecursive);
        assertEquals(List.of(), optRes.messages());
        assertTrue(optRes.scopes().isPresent());

        // Mandatory variant.
        String mandatoryRecursive = """
                abstract P
                  D : P ?
                    r -> P
                B : P
                """;
        ToIr.Result mandRes = ToIr.toIr(mandatoryRecursive);
        assertEquals(List.of(), mandRes.messages());
        assertTrue(mandRes.scopes().isPresent());

        // Mutual recursion across two abstract clafers.
        String mutualRecursive = """
                abstract P
                  D : Q ?
                    r -> P ?
                abstract Q
                  E : P ?
                B : P ?
                """;
        ToIr.Result mutRes = ToIr.toIr(mutualRecursive);
        assertEquals(List.of(), mutRes.messages());
        assertTrue(mutRes.scopes().isPresent());

        // Unbounded recursive type with a wide set reference: bounded(P) must
        // return false on cycle revisit so #125 does not falsely cap r to 2.
        String unboundedRecursiveWideRef = """
                abstract P
                  D : P ?
                    r -> P 0..10
                B : P ?
                """;
        ToIr.Result wideRes = ToIr.toIr(unboundedRecursiveWideRef);
        assertEquals(List.of(), wideRes.messages());
        assertEquals(10L, scopeOf(wideRes.scopes().orElseThrow().clafers(), "r"));

        // Explicit abstract bound nested under an unbounded vs bounded recursive parent:
        // under unbounded Outer, bounded(P) must check bounded(Outer) and return false (r=20);
        // under bounded Outer 2, bounded(P) returns true and #125 caps r to 4.
        String explicitUnderUnboundedParent = """
                abstract Outer
                  C : Outer ?
                    abstract P 3
                    B : P ?
                    r -> P 0..10
                Root : Outer ?
                """;
        ToIr.Result unboundedParentRes = ToIr.toIr(explicitUnderUnboundedParent);
        assertEquals(List.of(), unboundedParentRes.messages());
        assertEquals(20L, scopeOf(unboundedParentRes.scopes().orElseThrow().clafers(), "r"));

        String explicitUnderBoundedParent = """
                abstract Outer 2
                  C : Outer ?
                    abstract P 3
                    B : P ?
                    r -> P 0..10
                Root : Outer ?
                """;
        ToIr.Result boundedParentRes = ToIr.toIr(explicitUnderBoundedParent);
        assertEquals(List.of(), boundedParentRes.messages());
        assertEquals(4L, scopeOf(boundedParentRes.scopes().orElseThrow().clafers(), "r"));

        // Acyclic shared-parent control: Container is visited via both A and B;
        // revisiting a completed dependency must still recognize Item as bounded
        // and apply the #125 set-reference cap on refs (max 2 * 4 = 8, not 20).
        String sharedParentDiamond = """
                abstract Item
                Container 2
                  A : Item 1
                  B : Item 1
                  refs -> Item 0..10
                """;
        ToIr.Result diamondRes = ToIr.toIr(sharedParentDiamond);
        assertEquals(List.of(), diamondRes.messages());
        var diamondScopes = diamondRes.scopes().orElseThrow().clafers();
        long itemScope = scopeOf(diamondScopes, "Item");
        long refsScope = scopeOf(diamondScopes, "refs");
        assertEquals(4L, itemScope);
        assertEquals(8L, refsScope);

        // Recursive type with an explicit abstract upper bound still bounds set references.
        String boundedRecursive = """
                abstract P 3
                  D : P ?
                    r -> P 0..10
                B : P ?
                """;
        ToIr.Result boundedRes = ToIr.toIr(boundedRecursive);
        assertEquals(List.of(), boundedRes.messages());
        var boundedScopes = boundedRes.scopes().orElseThrow().clafers();
        long rScope = scopeOf(boundedScopes, "r");
        long dScope = scopeOf(boundedScopes, "D");
        long pScope = scopeOf(boundedScopes, "P");
        assertEquals(2L, pScope);
        assertEquals(1L, dScope);
        assertEquals(2L, rScope);
        assertTrue("Expected #125 tightening below 10 on r, got " + rScope, rScope < 10L);
        assertEquals("Expected #125 set-reference cap dScope * pScope on r", dScope * pScope, rScope);
    }

    private static long scopeOf(Map<String, Long> scopes, String name) {
        return scopes.entrySet().stream()
                .filter(e -> e.getKey().equals(name) || e.getKey().endsWith("_" + name))
                .map(Map.Entry::getValue)
                .findFirst()
                .orElse(1L);
    }

    @Test
    public void testMutuallyRecursiveAbstractUnions() {
        String model = "abstract P\n  D : Q ?\nabstract Q : P\nB : Q\n";
        assertEquals(scopes("B", "1", "D", "1", "P", "2", "Q", "2"), scopeFile(model));
        assertEquals(scopes("B", "1", "D", "1", "P", "2", "Q", "2"),
                scopeFile("B : Q\nabstract Q : P\nabstract P\n  D : Q ?\n"));
        // A longer inheritance chain must propagate the union all the way up.
        assertEquals(scopes("B", "1", "D", "1", "P", "2", "Q", "2", "R", "2"),
                scopeFile("abstract P\n  D : R ?\nabstract Q : P\nabstract R : Q\nB : R\n"));
        // Downstream containment and references see the completed abstract scopes.
        assertEquals(scopes("B", "1", "D", "1", "P", "2", "Q", "2", "e", "2", "r", "2"),
                scopeFile("abstract P\n  D : Q ?\n    r -> P 0..2\nabstract Q : P\n  e ?\nB : Q ?\n"));
        // The abstract union still respects an explicit multiplicity bound.
        assertEquals(scopes("B", "1", "D", "1", "P", "1", "Q", "2"),
                scopeFile(model.replace("abstract P\n", "abstract P 1\n")));
        assertEquals(scopes("B", "1", "D", "1", "P", "1", "Q", "1"),
                scopeFile(model.replace("abstract Q : P\n", "abstract Q : P 1\n")));
        // This change belongs to the simple analysis; the none strategy stays explicit.
        assertEquals(scopes("B", "1", "D", "1", "P", "1", "Q", "1"),
                scopeFile("//# OPTIONS --ss=none\n" + model));
    }

    @Test(timeout = 10000)
    public void testNestedAbstractCapUsesFinalParentScope() {
        String model = "abstract P\n  abstract Q : P 0..1\n"
                + "  D0 : Q ?\n  D1 : Q ?\n  D2 : Q ?\nB : P\n";
        assertEquals(scopes("B", "1", "D0", "1", "D1", "1", "D2", "1", "P", "4", "Q", "3"),
                scopeFile(model));
        // A cap on P propagates through Q's cap and back through the union.
        assertEquals(scopes("B", "1", "D0", "1", "D1", "1", "D2", "1", "P", "2", "Q", "2"),
                scopeFile(model.replace("abstract P\n", "abstract P 0..2\n")));
        // Scope analysis operates on totals, without enumerating possible instances.
        assertEquals(scopes("B", "1000000000", "D0", "1", "D1", "1", "D2", "1",
                "P", "1000000003", "Q", "3"),
                scopeFile(model.replace("B : P\n", "B : P 1000000000\n")));
    }
}
