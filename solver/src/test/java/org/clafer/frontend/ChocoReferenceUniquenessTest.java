package org.clafer.frontend;

import java.util.*;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstUtil;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ReachedLimitException;
import org.clafer.ig.ClaferModel;
import org.clafer.instance.InstanceClafer;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;

/** Expected counts and decoded-key checks independent of either backend's encoding. */
@RunWith(Parameterized.class)
public class ChocoReferenceUniquenessTest {
    private static final String ENUM = "enum T = a | b | c\nR -> T 2\n  child ?\n";

    @Parameterized.Parameter public String source;
    @Parameterized.Parameter(1) public int expectedCount;

    @Parameterized.Parameters(name = "case {index}") public static List<Object[]> cases() {
        Map<String, Integer> cases = new LinkedHashMap<>();
        // Choose a pair of three targets, then choose each head's optional child: 3 * 4.
        cases.put(ENUM, 12);
        cases.put(ENUM.replace("R -> T 2", "R -> T 3"), 8);
        cases.put("enum T = a | b | c | d\nR -> T 3\n  child ?\n", 32);
        cases.put("T 3\nR -> T 2\n  child ?\n", 3);
        cases.put(ENUM + "[ some r : R | some r.child ]\n[ some r : R | no r.child ]\n", 6);
        cases.put(ENUM + "[ all disj x; y : R | x.dref != y.dref ]\n", 12);
        cases.put(ENUM + "[ #R.dref = 1 ]\n", 0);
        // Bags allow repetition: unordered pairs drawn from six target/child combinations.
        cases.put(ENUM.replace("R -> T", "R ->> T"), 21);
        cases.put("R -> integer 2\n  child ?\n[ R in 1, 2, 3 ]\n", 12);
        cases.put("R -> string 2\n  child ?\n[ R in \"\", \"a\", \"b\" ]\n", 12);
        // For each target: absent, present without a child, or present with a child.
        cases.put(ENUM.replace("R -> T 2", "R -> T 0..3"), 27);
        cases.put("enum T = a | b\nP 2\n  R -> T 2\n    child ?\n", 10);
        cases.put("enum T = a | b | c\nabstract Base -> T\n  child ?\nR : Base 2\n", 12);
        cases.put("enum T = a | b | c\nabstract Base -> T\n  child ?\nR : Base 3\n", 8);
        cases.put("enum T = a | b | c\nP ?\n  R -> T 3\n    child ?\n", 9);
        // Inherited keys remain local to each concrete declaration and parent.
        cases.put("enum T = a | b\nabstract Base -> T\n  child ?\nA : Base\nB : Base\n", 16);
        cases.put(ENUM + "selector -> R\n[ selector.dref.dref = a ]\n", 8);
        cases.put("enum T = a | b | c\nR -> T 2\nselector ->> R 2\n", 9);
        cases.put("enum T = a | b | c\nR -> T 2\n", 3);
        cases.put("enum T = a | b | c\nR -> T 0..3\n", 8);
        cases.put("enum T = a | b | c\nR ->> T 2\n", 6);
        return cases.entrySet().stream().map(e -> new Object[]{e.getKey(), e.getValue()}).toList();
    }

    // These are semantic checks. Give each model its own budget on slower CI
    // runners, while retaining a bounded search for every optimization mode.
    @Test(timeout = 180000) public void uniquenessDoesNotDependOnSymmetryOrOptimizationOptions() throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(source, List.of(), input.messages());
        var ast = ToAst.toAst(input.model());
        assertEquals(source, List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "keys.cfr-scope")
                .applyTo(Scope.builder().toScope(), ast.model());
        Set<String> expected = null;
        for (var option : List.of(ClaferOption.Default, ClaferOption.Default.basicOptimizations(),
                ClaferOption.Default.basicSymmetryBreaking(), ClaferOption.Basic)) {
            var solver = ClaferCompiler.compile(ast.model(), scope, option);
            // Without the full symmetry channels, explicitly label the remaining
            // auxiliary sets too, so this compares complete decoded instances.
            if (option.isBasicSymmetryBreaking()) {
                var internal = solver.getInternalSolver();
                var sets = internal.getModel().retrieveSetVars();
                if (sets.length > 0) {
                    var setSearch = org.chocosolver.solver.search.strategy.Search.setVarSearch(sets);
                    if (internal.getSearch() == null) internal.setSearch(setSearch);
                    else internal.setSearch(internal.getSearch(), setSearch);
                }
            }
            solver.limitTime(30000);
            Set<ClaferModel> labeledInstances = new HashSet<>();
            int count = 0;
            try {
                while (solver.find()) {
                    assertTrue(source + "\n" + option, ++count < 100000);
                    var roots = solver.instance().getTopClafers();
                    checkSiblingKeys(roots, source);
                    labeledInstances.add(new ClaferModel(
                            Arrays.stream(roots).map(Z3DistinctConformanceTest::raw).toList()));
                }
            } catch (ReachedLimitException e) {
                throw new AssertionError("Reference uniqueness search timed out:\n" + source + "\n" + option, e);
            }
            if (source.equals(ENUM) && option.isFullSymmetryBreaking()) assertEquals(12, count);
            // Auxiliary assignments can decode to the exact same labeled model.
            // Check every solution's keys above, but canonicalize each model once,
            // after exhausting search so the oracle does not consume its time budget.
            Set<String> instances = new HashSet<>();
            for (ClaferModel model : labeledInstances)
                instances.add(Z3DistinctConformanceTest.canonical(model));
            // Choco-solver can retain isomorphic labelings of anonymous targets even
            // with full symmetry breaking. Compare semantic instances across modes.
            assertEquals(source + "\n" + option, expectedCount, instances.size());
            if (expected == null) expected = instances;
            else assertEquals(source + "\n" + option, expected, instances);
        }
    }

    private static void checkSiblingKeys(InstanceClafer[] siblings, String source) {
        Map<AstClafer, Set<Object>> keys = new HashMap<>();
        for (var sibling : siblings) {
            var ref = AstUtil.getInheritedRef(sibling.getType());
            if (ref != null && ref.isUnique()) {
                Object value = sibling.getRef();
                Object key = value instanceof InstanceClafer target
                        ? Map.entry(target.getType(), target.getId()) : value;
                assertTrue("Repeated sibling target: " + source,
                        keys.computeIfAbsent(sibling.getType(), ignored -> new HashSet<>()).add(key));
            }
            checkSiblingKeys(sibling.getChildren(), source);
        }
    }
}
