package org.clafer;

import java.io.OutputStream;
import java.io.PrintStream;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.chocosolver.solver.Model;
import org.chocosolver.solver.constraints.Constraint;
import org.clafer.alloy.solve.AlloyBackend;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.Asts;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferSolver;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.ig.Solution;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

/**
 * Regression and cross-backend parity tests for Choco-solver's union disjointness
 * analysis and cardinality lowering
 * (https://github.com/gsdlab/chocosolver/issues/294).
 */
public class UnionCardinalityTest {

    private static final int DEFAULT_SCOPE = 3;
    private static final int INSTANCE_LIMIT = 256;
    private static final Repl.Io QUIET = new Repl.Io(null,
            new PrintStream(OutputStream.nullOutputStream()),
            new PrintStream(OutputStream.nullOutputStream()));

    private static ToIr.Result parse(String source) {
        ToIr.Result ir = ToIr.toIr(source);
        assertEquals(ir.messages().toString(), List.of(), ir.messages());
        return ir;
    }

    private static ClaferSolver compileChoco(String source, ClaferOption option) {
        ToIr.Result ir = parse(source);
        ToAst.Result built = ToAst.toAst(ir.model());
        assertEquals(built.diagnostics().toString(), List.of(), built.diagnostics());
        Scope scope = Scope.defaultScope(DEFAULT_SCOPE).toScope();
        if (ir.scopes().isPresent()) {
            scope = ScopeFile.parse(ir.scopes().get().scopeFile(), "test.cfr-scope")
                    .applyTo(scope, built.model());
        }
        return ClaferCompiler.compile(built.model(), scope, option);
    }

    private static int chocoInstanceCount(String source, ClaferOption option) {
        ClaferSolver solver = compileChoco(source, option);
        int count = 0;
        while (solver.find()) {
            count++;
            assertTrue("Exceeded Choco-solver instance limit for:\n" + source, count <= INSTANCE_LIMIT);
        }
        return count;
    }

    private static int z3InstanceCount(String source) throws Exception {
        ToIr.Result ir = parse(source);
        try (Z3Backend backend = new Z3Backend(ir)) {
            int count = 0;
            while (backend.nextInstance() != null) {
                count++;
                assertTrue("Exceeded Z3 instance limit for:\n" + source, count <= INSTANCE_LIMIT);
            }
            return count;
        }
    }

    private static int alloyInstanceCount(String source) throws Exception {
        ToIr.Result ir = parse(source);
        AlloyBackend backend = new AlloyBackend(() -> ir, "test.cfr", new AlloyBackend.Options(4, true, false));
        try {
            backend.prepare();
            Set<String> unique = new HashSet<>();
            int count = 0;
            for (var shown = backend.next(QUIET); shown != null; shown = backend.next(QUIET)) {
                assertTrue(shown.solution() instanceof Solution.Instance);
                String json = JsonGenerator.solutionJSON(shown.solution(), backend::jsonInfo);
                assertTrue("Duplicate Alloy instance: " + json, unique.add(json));
                count++;
                assertTrue("Exceeded Alloy instance limit for:\n" + source, count <= INSTANCE_LIMIT);
            }
            return count;
        } finally {
            backend.quit();
        }
    }

    private static void assertAllBackendsAgree(String label, String source, int expected) throws Exception {
        int chocoDefault = chocoInstanceCount(source, ClaferOption.Default);
        int chocoNoOpt = chocoInstanceCount(source, ClaferOption.Default.basicOptimizations());
        int z3 = z3InstanceCount(source);
        int alloy = alloyInstanceCount(source);
        assertEquals(label + " (Choco-solver default)", expected, chocoDefault);
        assertEquals(label + " (Choco-solver basic-opt)", expected, chocoNoOpt);
        assertEquals(label + " (Z3)", expected, z3);
        assertEquals(label + " (Alloy)", expected, alloy);
    }

    private static void assertChocoZ3AlloyAgree(String label, String source) throws Exception {
        int z3 = z3InstanceCount(source);
        int alloy = alloyInstanceCount(source);
        int chocoDefault = chocoInstanceCount(source, ClaferOption.Default);
        int chocoNoOpt = chocoInstanceCount(source, ClaferOption.Default.basicOptimizations());
        assertEquals(label + " (Z3 vs Alloy)", z3, alloy);
        assertEquals(label + " (Choco-solver default vs Z3)", z3, chocoDefault);
        assertEquals(label + " (Choco-solver basic-opt vs Z3)", z3, chocoNoOpt);
    }

    private static int countConstraintsNamed(Model model, String name) {
        int count = 0;
        for (Constraint c : model.getCstrs()) {
            if (name.equals(c.getName())) {
                count++;
            }
        }
        return count;
    }

    @Test
    public void testSiblingSetUnionQuantifiersAndCounts() throws Exception {
        String header = ""
                + "abstract Grid<R, C, T>\n"
                + "    c[R][C] : T\n"
                + "abstract Cell\n"
                + "    xor val\n"
                + "        d1\n"
                + "        d2\n"
                + "        d3\n";

        assertChocoZ3AlloyAgree("one row", header
                + "Board : Grid<1, 3, Cell>\n"
                + "    [ one c[0][*].val.d1 ]\n");

        assertChocoZ3AlloyAgree("lone row", header
                + "Board : Grid<1, 3, Cell>\n"
                + "    [ lone c[0][*].val.d1 ]\n");

        assertChocoZ3AlloyAgree("some row", header
                + "Board : Grid<1, 3, Cell>\n"
                + "    [ some c[0][*].val.d1 ]\n");

        assertChocoZ3AlloyAgree("no row", header
                + "Board : Grid<1, 3, Cell>\n"
                + "    [ no c[0][*].val.d1 ]\n");

        assertChocoZ3AlloyAgree("exact count = 2", header
                + "Board : Grid<1, 3, Cell>\n"
                + "    [ #(c[0][*].val.d1) = 2 ]\n");

        assertChocoZ3AlloyAgree("count <= 2 and >= 1", header
                + "Board : Grid<1, 3, Cell>\n"
                + "    [ #(c[0][*].val.d1) <= 2 ]\n"
                + "    [ #(c[0][*].val.d2) >= 2 ]\n");

        assertChocoZ3AlloyAgree("count != 1", header
                + "Board : Grid<1, 3, Cell>\n"
                + "    [ #(c[0][*].val.d1) != 1 ]\n");

        assertChocoZ3AlloyAgree("2x2 Latin square via one", ""
                + "abstract Grid<R, C, T>\n"
                + "    c[R][C] : T\n"
                + "abstract Cell\n"
                + "    xor val\n"
                + "        d1\n"
                + "        d2\n"
                + "Board : Grid<2, 2, Cell>\n"
                + "    for r in 0..1\n"
                + "        [ one c[r][*].val.d1 ]\n"
                + "        [ one c[r][*].val.d2 ]\n"
                + "    for col in 0..1\n"
                + "        [ one c[*][col].val.d1 ]\n"
                + "        [ one c[*][col].val.d2 ]\n");
    }

    @Test
    public void testOverlappingAndDuplicateUnionsRemainSound() throws Exception {
        // Previously miscompiled by AstCompiler.visit(AstUnion)'s anyMatch check (returned 2 instead of 3).
        assertAllBackendsAgree("overlapping top-level union", ""
                + "a ?\n"
                + "b ?\n"
                + "c ?\n"
                + "[ one ((a ++ b) ++ (b ++ c)) ]\n", 3);

        assertAllBackendsAgree("overlapping subtype union", ""
                + "abstract Item\n"
                + "a : Item ?\n"
                + "b : Item ?\n"
                + "c : Item ?\n"
                + "[ one ((a ++ b) ++ (b ++ c)) ]\n", 3);

        assertAllBackendsAgree("duplicate single sibling", ""
                + "abstract Cell\n"
                + "    a ?\n"
                + "    b ?\n"
                + "c1 : Cell\n"
                + "c2 : Cell\n"
                + "[ one (c1.a ++ c1.a) ]\n", 8);

        assertChocoZ3AlloyAgree("overlapping grid slices", ""
                + "abstract Grid<R, C, T>\n"
                + "    c[R][C] : T\n"
                + "abstract Cell\n"
                + "    xor val\n"
                + "        d1\n"
                + "        d2\n"
                + "Board : Grid<2, 2, Cell>\n"
                + "    [ one (c[0][0..1].val.d1 ++ c[0..1][0].val.d1) ]\n");

        assertAllBackendsAgree("mixed upcast overlapping (sibling union ++ shared)", ""
                + "abstract Flag\n"
                + "abstract Cell\n"
                + "    a : Flag ?\n"
                + "c1 : Cell\n"
                + "c2 : Cell\n"
                + "other : Flag ?\n"
                + "[ one ((c1.a ++ c2.a) ++ (c2.a ++ other)) ]\n", 3);

        assertAllBackendsAgree("mixed upcast overlapping (shared in both)", ""
                + "abstract Flag\n"
                + "abstract Cell\n"
                + "    a : Flag ?\n"
                + "c1 : Cell\n"
                + "c2 : Cell\n"
                + "other : Flag ?\n"
                + "[ one ((c1.a ++ other) ++ (c2.a ++ other)) ]\n", 3);
    }

    @Test
    public void testOptionalParentsMultiCardAndAbstractSiblings() throws Exception {
        assertChocoZ3AlloyAgree("optional parents one", ""
                + "abstract Cell\n"
                + "    a ?\n"
                + "c1 : Cell ?\n"
                + "c2 : Cell ?\n"
                + "c3 : Cell ?\n"
                + "[ one (c1.a ++ c2.a ++ c3.a) ]\n");

        assertChocoZ3AlloyAgree("optional parents lone", ""
                + "abstract Cell\n"
                + "    a ?\n"
                + "c1 : Cell ?\n"
                + "c2 : Cell ?\n"
                + "c3 : Cell ?\n"
                + "[ lone (c1.a ++ c2.a ++ c3.a) ]\n");

        assertChocoZ3AlloyAgree("multi-cardinality sibling union", ""
                + "abstract Box\n"
                + "    item 0..2\n"
                + "b1 : Box\n"
                + "b2 : Box\n"
                + "[ #(b1.item ++ b2.item) = 2 ]\n");

        assertChocoZ3AlloyAgree("abstract sibling union", ""
                + "abstract Holder\n"
                + "    abstract Entry\n"
                + "    e1 : Entry ?\n"
                + "    e2 : Entry ?\n"
                + "h1 : Holder\n"
                + "h2 : Holder\n"
                + "[ one (h1.Entry ++ h2.Entry) ]\n");

        assertEquals(3, chocoInstanceCount(""
                + "a ?\n"
                + "b ?\n"
                + "c ?\n"
                + "[ one ((a ++ b) ++ (b ++ c)) ]\n", ClaferOption.Basic));
    }

    @Test
    public void testNonDisjointAliasingUnionsRemainSound() throws Exception {
        // r1.dref and r2.dref may point to the same Item: when both point to i1, #(r1.dref ++ r2.dref) = 1.
        String refBase = ""
                + "abstract Item\n"
                + "i1 : Item\n"
                + "i2 : Item\n"
                + "r1 -> Item ?\n"
                + "r2 -> Item ?\n";

        assertChocoZ3AlloyAgree("aliasing refs one", refBase + "[ one (r1.dref ++ r2.dref) ]\n");
        assertChocoZ3AlloyAgree("aliasing refs lone", refBase + "[ lone (r1.dref ++ r2.dref) ]\n");
        assertChocoZ3AlloyAgree("aliasing refs some", refBase + "[ some (r1.dref ++ r2.dref) ]\n");
        assertChocoZ3AlloyAgree("aliasing refs no", refBase + "[ no (r1.dref ++ r2.dref) ]\n");
        assertChocoZ3AlloyAgree("aliasing refs card = 2", refBase + "[ #(r1.dref ++ r2.dref) = 2 ]\n");

        // Reference-indexed sibling sets where r1 and r2 may alias the same Cell.
        assertChocoZ3AlloyAgree("aliasing ref-indexed siblings one", ""
                + "abstract Cell\n"
                + "    a ?\n"
                + "c1 : Cell\n"
                + "c2 : Cell\n"
                + "r1 -> Cell\n"
                + "r2 -> Cell\n"
                + "[ one (r1.a ++ r2.a) ]\n");

        // Mixed non-disjoint sub-union unioned with a disjoint subtype.
        assertChocoZ3AlloyAgree("mixed non-disjoint + disjoint", ""
                + "abstract Base\n"
                + "abstract A : Base\n"
                + "a1 : A\n"
                + "a2 : A\n"
                + "b : Base ?\n"
                + "r1 -> A ?\n"
                + "r2 -> A ?\n"
                + "[ one ((r1.dref ++ r2.dref) ++ b) ]\n");

        // Integer value unions may alias.
        assertChocoZ3AlloyAgree("integer value union one", ""
                + "x -> integer ?\n"
                + "y -> integer ?\n"
                + "[ x.dref >= 0 && x.dref <= 1 ]\n"
                + "[ y.dref >= 0 && y.dref <= 1 ]\n"
                + "[ one (x.dref ++ y.dref) ]\n");
    }

    @Test
    public void testNegatedImplicationConditionalAndQuantifiedContexts() throws Exception {
        String cells = ""
                + "abstract Cell\n"
                + "    a ?\n"
                + "c1 : Cell\n"
                + "c2 : Cell\n"
                + "c3 : Cell\n"
                + "flag ?\n";

        assertChocoZ3AlloyAgree("negated one", cells + "[ !(one (c1.a ++ c2.a ++ c3.a)) ]\n");
        assertChocoZ3AlloyAgree("negated lone", cells + "[ !(lone (c1.a ++ c2.a ++ c3.a)) ]\n");
        assertChocoZ3AlloyAgree("negated some", cells + "[ !(some (c1.a ++ c2.a ++ c3.a)) ]\n");
        assertChocoZ3AlloyAgree("negated no", cells + "[ !(no (c1.a ++ c2.a ++ c3.a)) ]\n");
        assertChocoZ3AlloyAgree("implication to one", cells + "[ flag => one (c1.a ++ c2.a ++ c3.a) ]\n");
        assertChocoZ3AlloyAgree("ite one vs no", cells
                + "[ if flag then one (c1.a ++ c2.a ++ c3.a) else no (c1.a ++ c2.a ++ c3.a) ]\n");
        assertChocoZ3AlloyAgree("disjunction of ones", ""
                + "abstract Cell\n"
                + "    a ?\n"
                + "    b ?\n"
                + "c1 : Cell\n"
                + "c2 : Cell\n"
                + "[ one (c1.a ++ c2.a) || one (c1.b ++ c2.b) ]\n");
        assertChocoZ3AlloyAgree("quantified union over possibly equal cells", ""
                + "abstract Cell\n"
                + "    a ?\n"
                + "c1 : Cell\n"
                + "c2 : Cell\n"
                + "[ some x : Cell | some y : Cell | one (x.a ++ y.a) ]\n");
    }

    @Test
    public void testNoIntermediateUnionSetVarsForEmptinessAndSiblingUnits() {
        // Non-disjoint union with no / some must not materialize any union constraint.
        String nonDisjointSome = ""
                + "abstract Item\n"
                + "i1 : Item\n"
                + "i2 : Item\n"
                + "r1 -> Item ?\n"
                + "r2 -> Item ?\n"
                + "[ some (r1.dref ++ r2.dref) ]\n";
        ClaferSolver someSolver = compileChoco(nonDisjointSome, ClaferOption.Default.basicOptimizations());
        assertEquals(0, countConstraintsNamed(someSolver.getInternalSolver().getModel(), "union"));

        String nonDisjointNo = ""
                + "abstract Item\n"
                + "i1 : Item\n"
                + "i2 : Item\n"
                + "r1 -> Item ?\n"
                + "r2 -> Item ?\n"
                + "flag ?\n"
                + "[ flag => no (r1.dref ++ r2.dref) ]\n";
        ClaferSolver noSolver = compileChoco(nonDisjointNo, ClaferOption.Default.basicOptimizations());
        assertEquals(0, countConstraintsNamed(noSolver.getInternalSolver().getModel(), "union"));

        // 4x4 grid with 4 digits: only the 4 global d1..d4 sibling unions may exist, zero unit unions.
        StringBuilder grid4 = new StringBuilder();
        grid4.append("abstract Grid<R, C, T>\n    c[R][C] : T\n");
        grid4.append("abstract Cell\n    xor val\n");
        for (int d = 1; d <= 4; d++) {
            grid4.append("        d").append(d).append("\n");
        }
        grid4.append("Board : Grid<4, 4, Cell>\n");
        grid4.append("    for r in 0..3\n");
        for (int d = 1; d <= 4; d++) {
            grid4.append("        [ one c[r][*].val.d").append(d).append(" ]\n");
        }
        grid4.append("    for col in 0..3\n");
        for (int d = 1; d <= 4; d++) {
            grid4.append("        [ one c[*][col].val.d").append(d).append(" ]\n");
        }
        ClaferSolver gridSolver = compileChoco(grid4.toString(), ClaferOption.Default);
        assertEquals(4, countConstraintsNamed(gridSolver.getInternalSolver().getModel(), "union"));
    }

    @Test
    public void testIssue294InkalaSudokuOneHotSolvesUniquely() {
        StringBuilder sb = new StringBuilder();
        sb.append("abstract Grid<R, C, T>\n");
        sb.append("    c[R][C] : T\n");
        sb.append("abstract Cell\n");
        sb.append("    xor val\n");
        for (int d = 1; d <= 9; d++) {
            sb.append("        d").append(d).append("\n");
        }
        sb.append("Board : Grid<9, 9, Cell>\n");
        sb.append("    for r in 0..8\n");
        for (int d = 1; d <= 9; d++) {
            sb.append("        [ one c[r][*].val.d").append(d).append(" ]\n");
        }
        sb.append("    for col in 0..8\n");
        for (int d = 1; d <= 9; d++) {
            sb.append("        [ one c[*][col].val.d").append(d).append(" ]\n");
        }
        sb.append("    for br in 0..2\n");
        sb.append("        for bc in 0..2\n");
        for (int d = 1; d <= 9; d++) {
            sb.append("            [ one c[(3 * br)..(3 * br + 2)][(3 * bc)..(3 * bc + 2)].val.d")
                    .append(d).append(" ]\n");
        }
        int[][] givens = {
            {0, 2, 5}, {0, 3, 3}, {1, 0, 8}, {1, 7, 2}, {2, 1, 7}, {2, 4, 1}, {2, 6, 5},
            {3, 0, 4}, {3, 5, 5}, {3, 6, 3}, {4, 1, 1}, {4, 4, 7}, {4, 8, 6}, {5, 2, 3},
            {5, 3, 2}, {5, 7, 8}, {6, 1, 6}, {6, 3, 5}, {6, 8, 9}, {7, 2, 4}, {7, 7, 3},
            {8, 5, 9}, {8, 6, 7}
        };
        for (int[] g : givens) {
            sb.append("    [ c[").append(g[0]).append("][").append(g[1])
                    .append("].val.d").append(g[2]).append(" ]\n");
        }

        ClaferSolver solver = compileChoco(sb.toString(), ClaferOption.Default);
        // Only the 9 global d1..d9 sibling-set unions remain; all 243 unit `one` constraints
        // compile directly to linear boolean sums.
        assertEquals(9, countConstraintsNamed(solver.getInternalSolver().getModel(), "union"));

        solver.getInternalSolver().limitTime("10s");
        assertTrue("Expected unique solution for Inkala 9x9 one-hot Sudoku", solver.find());
        InstanceModel instance = solver.instance();
        assertFalse("Expected Inkala 9x9 one-hot Sudoku solution to be unique", solver.find());

        // Verify the decoded 9x9 board satisfies all givens and Sudoku unit invariants.
        int[][] grid = new int[9][9];
        InstanceClafer board = instance.getTopClafers()[0];
        for (InstanceClafer cell : board.getChildren()) {
            String name = cell.getType().getName();
            String[] parts = name.split("_");
            int r = Integer.parseInt(parts[1]);
            int col = Integer.parseInt(parts[2]);
            InstanceClafer val = cell.getChildren()[0];
            assertEquals(1, val.getChildren().length);
            String dName = val.getChildren()[0].getType().getName();
            grid[r][col] = Integer.parseInt(dName.substring(1));
        }
        for (int[] g : givens) {
            assertEquals("Given mismatch at (" + g[0] + "," + g[1] + ")", g[2], grid[g[0]][g[1]]);
        }
        for (int i = 0; i < 9; i++) {
            Set<Integer> row = new HashSet<>();
            Set<Integer> col = new HashSet<>();
            for (int j = 0; j < 9; j++) {
                assertTrue(grid[i][j] >= 1 && grid[i][j] <= 9);
                assertTrue("Duplicate in row " + i, row.add(grid[i][j]));
                assertTrue("Duplicate in col " + i, col.add(grid[j][i]));
            }
        }
        for (int br = 0; br < 3; br++) {
            for (int bc = 0; bc < 3; bc++) {
                Set<Integer> box = new HashSet<>();
                for (int dr = 0; dr < 3; dr++) {
                    for (int dc = 0; dc < 3; dc++) {
                        assertTrue("Duplicate in box (" + br + "," + bc + ")",
                                box.add(grid[3 * br + dr][3 * bc + dc]));
                    }
                }
            }
        }
    }

    @Test
    public void unionWithInverseOrTransitiveClosureDoesNotStackOverflow() {
        // Regressions from PR #297 review: non-IrSetArrayVar relations (IrInverse,
        // IrTransitiveClosure) must not recurse infinitely in indexedSiblingOrigin.
        AstModel inverseModel = Asts.newModel();
        AstConcreteClafer a1 = inverseModel.addChild("A").withCard(2, 2);
        AstConcreteClafer r1 = a1.addChild("R").withCard(0, 1);
        r1.refTo(a1);
        a1.addConstraint(Asts.one(Asts.union(
                Asts.join(Asts.$this(), Asts.inverse(Asts.ref(r1))),
                Asts.global(r1))));
        ClaferSolver inverseSolver = ClaferCompiler.compile(inverseModel, Scope.defaultScope(3));
        assertEquals(2, inverseSolver.allInstances().length);

        AstModel tcModel = Asts.newModel();
        AstConcreteClafer a2 = tcModel.addChild("A").withCard(2, 2);
        AstConcreteClafer r2 = a2.addChild("R").withCard(0, 1);
        r2.refTo(a2);
        a2.addConstraint(Asts.lone(Asts.union(
                Asts.join(Asts.$this(), Asts.transitiveClosure(Asts.join(Asts.relation(r2), Asts.ref(r2)))),
                Asts.global(a2))));
        ClaferSolver tcSolver = ClaferCompiler.compile(tcModel, Scope.defaultScope(3));
        assertEquals(0, tcSolver.allInstances().length);
    }
}
