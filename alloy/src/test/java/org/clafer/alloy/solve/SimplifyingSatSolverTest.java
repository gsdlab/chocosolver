package org.clafer.alloy.solve;

import java.util.ArrayList;
import java.util.BitSet;
import java.util.HashSet;
import java.util.List;
import java.util.Random;
import java.util.Set;
import kodkod.engine.satlab.SATFactory;
import kodkod.engine.satlab.SATSolver;
import org.alloytools.solvers.natv.minisatprover.FixedMiniSatProver;
import org.junit.Test;
import static org.junit.Assert.*;
import static org.junit.Assume.*;

/**
 * Soundness, model-reconstruction, incremental-enumeration, and integration tests
 * for {@link SimplifyingSatSolver} (#353).
 */
public class SimplifyingSatSolverTest {

    private static List<SATFactory> availableSolvers() {
        List<SATFactory> list = new ArrayList<>();
        list.add(SATFactory.get("sat4j"));
        SATFactory.find("minisat").filter(SATFactory::isPresent).ifPresent(list::add);
        return list;
    }

    /**
     * Generates a random CNF with {@code primary} primary variables and Tseitin-style
     * auxiliary gates (binary AND trees, implications, chains, pure gates, and random
     * clauses) containing at least {@link SimplifyingSatSolver#MIN_CLAUSES_TO_SIMPLIFY}
     * clauses so simplification always runs.
     */
    private static List<int[]> generateTseitinCnf(Random rng, int primary, int auxCount, boolean forceUnsat) {
        int totalVars = primary + auxCount;
        List<int[]> clauses = new ArrayList<>();
        // Build a DAG of 1-occurrence Plaisted-Greenbaum gates over primary and earlier aux vars,
        // flipping auxiliary polarity randomly so both singleLit > 0 and singleLit < 0 paths are exercised.
        for (int a = primary + 1; a <= totalVars; a++) {
            int litA = rng.nextBoolean() ? a : -a;
            int kind = rng.nextInt(4);
            int l1 = randomLit(rng, a - 1);
            int l2 = randomLit(rng, a - 1);
            if (kind == 0) {
                // Binary chain: litA -> l1, and parent/clause using litA
                clauses.add(new int[]{-litA, l1});
                int guard = randomLit(rng, primary);
                clauses.add(new int[]{guard, litA});
            } else if (kind == 1) {
                // 2-input AND gate: litA -> l1, litA -> l2, guard -> litA
                clauses.add(new int[]{-litA, l1});
                clauses.add(new int[]{-litA, l2});
                int guard = randomLit(rng, primary);
                clauses.add(new int[]{guard, litA});
            } else if (kind == 2) {
                // 3-clause ternary definition with duplicate/tautology noise
                clauses.add(new int[]{-litA, l1, l2});
                clauses.add(new int[]{randomLit(rng, primary), litA, litA});
                clauses.add(new int[]{litA, -litA, l1}); // tautology
            } else {
                // Pure auxiliary literal (both positive and negative polarities) or multi-occurrence gate
                clauses.add(new int[]{litA, l1, l2});
                if (rng.nextBoolean()) {
                    clauses.add(new int[]{-litA, randomLit(rng, primary)});
                    clauses.add(new int[]{-litA, randomLit(rng, a - 1)});
                }
            }
        }
        // Pad with random primary clauses to ensure >= MIN_CLAUSES_TO_SIMPLIFY and varied SAT/UNSAT mix.
        int extra = Math.max(20, SimplifyingSatSolver.MIN_CLAUSES_TO_SIMPLIFY - clauses.size() + 10);
        for (int i = 0; i < extra; i++) {
            int len = 2 + rng.nextInt(2);
            int[] cl = new int[len];
            for (int k = 0; k < len; k++) {
                cl[k] = randomLit(rng, primary);
            }
            clauses.add(cl);
        }
        if (forceUnsat && primary >= 2) {
            int chain = totalVars;
            clauses.add(new int[]{1});
            clauses.add(new int[]{-1, chain});
            clauses.add(new int[]{-chain});
        }
        return clauses;
    }

    private static int randomLit(Random rng, int maxVar) {
        int v = 1 + rng.nextInt(maxVar);
        return rng.nextBoolean() ? v : -v;
    }

    private static Set<BitSet> enumeratePrimaryModels(SATSolver solver, int totalVars, int primary,
            List<int[]> clauses, boolean verifyAllClauses) {
        solver.addVariables(totalVars);
        // Deliberately reuse a single scratch array per length (matching Kodkod's Bool2CNFTranslator)
        // to ensure SimplifyingSatSolver never aliases caller arrays.
        int[] buf1 = new int[1];
        int[] buf2 = new int[2];
        int[] buf3 = new int[3];
        for (int[] cl : clauses) {
            int[] arg;
            if (cl.length == 1) {
                buf1[0] = cl[0];
                arg = buf1;
            } else if (cl.length == 2) {
                buf2[0] = cl[0];
                buf2[1] = cl[1];
                arg = buf2;
            } else if (cl.length == 3) {
                buf3[0] = cl[0];
                buf3[1] = cl[1];
                buf3[2] = cl[2];
                arg = buf3;
            } else {
                arg = cl.clone();
            }
            solver.addClause(arg);
            // Mutate caller buffer immediately after addClause.
            for (int i = 0; i < arg.length; i++) {
                arg[i] = 1;
            }
        }
        Set<BitSet> models = new HashSet<>();
        int[] block = new int[primary];
        while (solver.solve()) {
            if (verifyAllClauses) {
                for (int[] cl : clauses) {
                    boolean sat = false;
                    for (int lit : cl) {
                        if ((lit > 0) == solver.valueOf(Math.abs(lit))) {
                            sat = true;
                            break;
                        }
                    }
                    assertTrue("Reconstructed model violated original clause " + java.util.Arrays.toString(cl), sat);
                }
            }
            BitSet proj = new BitSet(primary);
            for (int p = 1; p <= primary; p++) {
                boolean val = solver.valueOf(p);
                if (val) {
                    proj.set(p);
                }
                block[p - 1] = val ? -p : p;
            }
            assertTrue("Duplicate projected model returned during enumeration", models.add(proj));
            solver.addClause(block);
            assertTrue("Model count exceeded exhaustive enumeration bound", models.size() <= 256);
        }
        return models;
    }

    @Test(timeout = 60000)
    public void randomCnfExhaustiveModelEquivalenceAndEnumeration() {
        Random rng = new Random(20260353L);
        int totalEliminated = 0;
        for (SATFactory base : availableSolvers()) {
            for (int trial = 0; trial < 60; trial++) {
                int primary = 4 + rng.nextInt(4); // 4..7 primary vars (<= 128 models, fully enumerable)
                int aux = 25 + rng.nextInt(25);
                int totalVars = primary + aux;
                boolean forceUnsat = (trial % 7 == 0);
                List<int[]> clauses = generateTseitinCnf(rng, primary, aux, forceUnsat);

                SATSolver oracle = SATFactory.get("sat4j").instance();
                Set<BitSet> expected;
                try {
                    expected = enumeratePrimaryModels(oracle, totalVars, primary, clauses, false);
                } finally {
                    oracle.free();
                }

                SimplifyingSatSolver simplified = new SimplifyingSatSolver(base, () -> primary);
                Set<BitSet> actual;
                try {
                    actual = enumeratePrimaryModels(simplified, totalVars, primary, clauses, true);
                    totalEliminated += simplified.eliminatedVariableCount();
                    assertEquals("numberOfVariables", totalVars, simplified.numberOfVariables());
                } finally {
                    simplified.free();
                }
                assertEquals("Trial " + trial + " (" + base.id() + ") model set mismatch", expected, actual);
            }
        }
        assertTrue("Expected non-trivial auxiliary eliminations across trials", totalEliminated > 100);
    }

    @Test(timeout = 60000)
    public void highFanoutBinaryConjunctionTreeCollapsesCompletely() {
        // Mirrors rubik/cube3-8step.cfr: guard m => (e_1 && e_2 && ... && e_100) encoded as a binary AND-tree.
        int primary = 101; // 1 = guard, 2..101 = leaf variables
        int internalGates = 99;
        int totalVars = primary + internalGates;
        List<int[]> clauses = new ArrayList<>();
        // Build binary AND-tree: gate g_0 = (2 && 3), g_k = (g_{k-1} && (k+3))
        int prev = 2;
        for (int i = 0; i < internalGates; i++) {
            int gate = primary + 1 + i;
            int leaf = 3 + i;
            clauses.add(new int[]{-gate, prev});
            clauses.add(new int[]{-gate, leaf});
            prev = gate;
        }
        // guard (var 1) => root gate (prev)
        clauses.add(new int[]{-1, prev});
        // Force guard true so all leaves must become true.
        clauses.add(new int[]{1});

        for (SATFactory base : availableSolvers()) {
            SimplifyingSatSolver solver = new SimplifyingSatSolver(base, () -> primary);
            try {
                solver.addVariables(totalVars);
                for (int[] cl : clauses) {
                    solver.addClause(cl);
                }
                assertTrue(solver.solve());
                assertEquals("All 99 binary AND-tree gates should be eliminated",
                        internalGates, solver.eliminatedVariableCount());
                assertEquals("Only frozen primary vars should reach delegate",
                        primary, solver.delegateVariableCount());
                for (int v = 1; v <= totalVars; v++) {
                    assertTrue("Var " + v + " should be true", solver.valueOf(v));
                }
            } finally {
                solver.free();
            }
        }
    }

    @Test(timeout = 60000)
    public void derivesUnsatDuringEliminationAndHandlesEmptyClause() {
        // Contradiction on auxiliary chain (derived directly as empty resolvent during BVE).
        int primary = 2;
        int totalVars = 40;
        SimplifyingSatSolver solver = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> primary);
        try {
            solver.addVariables(totalVars);
            // Chain: 3 -> 4 -> ... -> 38, plus unit [3] and unit [-38].
            solver.addClause(new int[]{3});
            for (int v = 3; v < 38; v++) {
                solver.addClause(new int[]{-v, v + 1});
            }
            solver.addClause(new int[]{-38});
            // Pad to exceed MIN_CLAUSES_TO_SIMPLIFY.
            for (int i = 0; i < 40; i++) {
                solver.addClause(new int[]{1, 2});
            }
            assertFalse("Auxiliary chain contradiction must be UNSAT", solver.solve());
            assertFalse("Repeated solve() on UNSAT must remain false", solver.solve());
            assertThrows(IllegalStateException.class, () -> solver.valueOf(1));
        } finally {
            solver.free();
        }

        // Direct empty clause before solve().
        SimplifyingSatSolver empty = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> 1);
        try {
            empty.addVariables(2);
            assertFalse(empty.addClause(new int[0]));
            assertFalse(empty.solve());
        } finally {
            empty.free();
        }
    }

    @Test(timeout = 60000)
    public void postSolveClauseReferencingEliminatedVariableTriggersSafeRebuild() {
        int primary = 2;
        int aux = 40;
        int totalVars = primary + aux;
        // 1 => aux(3) => aux(4) => ... => 2; plus padding >= MIN_CLAUSES_TO_SIMPLIFY.
        List<int[]> clauses = new ArrayList<>();
        clauses.add(new int[]{-1, 3});
        for (int v = 3; v < totalVars; v++) {
            clauses.add(new int[]{-v, v + 1});
        }
        clauses.add(new int[]{-totalVars, 2});
        // Pad with harmless tautology-free clauses on primary vars.
        for (int i = 0; i < 30; i++) {
            clauses.add(new int[]{1, -1, 2}); // tautology ignored
            clauses.add(new int[]{-1, 2});
        }
        clauses.add(new int[]{1}); // forces 1=true, 3..totalVars=true, 2=true

        SimplifyingSatSolver solver = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> primary);
        try {
            solver.addVariables(totalVars);
            for (int[] cl : clauses) {
                solver.addClause(cl);
            }
            assertTrue(solver.solve());
            assertTrue("Expected auxiliary chain vars eliminated", solver.eliminatedVariableCount() > 10);
            assertTrue(solver.valueOf(1));
            assertTrue(solver.valueOf(2));
            assertTrue(solver.valueOf(5));

            // Now add a post-solve clause directly negating eliminated auxiliary variable 5:
            // since 1=true forces 3 -> 4 -> 5, asserting -5 must make the formula UNSAT!
            solver.addClause(new int[]{-5});
            assertFalse("Post-solve clause on eliminated var must safely rebuild and detect UNSAT", solver.solve());
        } finally {
            solver.free();
        }
    }

    @Test(timeout = 10000)
    public void largeLeftDeepBinaryConjunctionTreeScalesLinearlyInBothVariableOrderings() {
        // Blocking review test: N = 4,000 leaves in a left-deep binary AND-tree would produce
        // ~8M intermediate resolvents (O(N^2)) under naive ascending elimination; both bottom-up
        // (Kodkod CBCFactory order) and top-down variable orderings must stay linear and fast.
        int leaves = 4_000;
        int primary = leaves + 1; // 1 = guard, 2..leaves+1 = leaves
        int internalGates = leaves - 1;
        int totalVars = primary + internalGates;

        for (boolean topDownNumbering : new boolean[]{false, true}) {
            List<int[]> clauses = new ArrayList<>(2 * internalGates + 2);
            int prev = 2;
            for (int i = 0; i < internalGates; i++) {
                int gate = topDownNumbering ? (totalVars - i) : (primary + 1 + i);
                int leaf = 3 + i;
                clauses.add(new int[]{-gate, prev});
                clauses.add(new int[]{-gate, leaf});
                prev = gate;
            }
            clauses.add(new int[]{-1, prev});
            clauses.add(new int[]{1});

            SimplifyingSatSolver solver = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> primary);
            try {
                solver.addVariables(totalVars);
                for (int[] cl : clauses) {
                    solver.addClause(cl);
                }
                assertTrue("topDown=" + topDownNumbering, solver.solve());
                if (!topDownNumbering) {
                    assertEquals("Bottom-up Kodkod order should eliminate every internal AND-tree gate",
                            internalGates, solver.eliminatedVariableCount());
                    assertEquals("Only frozen primary vars should reach delegate",
                            primary, solver.delegateVariableCount());
                } else {
                    assertTrue("Top-down adversarial order should still eliminate >90% of gates within budget: "
                            + solver.eliminatedVariableCount(),
                            solver.eliminatedVariableCount() > leaves * 9 / 10);
                }
                for (int v = 1; v <= totalVars; v++) {
                    assertTrue("Var " + v + " should be true", solver.valueOf(v));
                }
            } finally {
                solver.free();
            }
        }
    }

    @Test(timeout = 60000)
    public void negativeSingleOccurrenceAndPureNegativeAuxEliminationReconstructExactly() {
        // Explicitly test singlePos == false (singleLit < 0) and pure-negative auxiliary variables.
        int primary = 3;
        int auxCount = 40;
        int totalVars = primary + auxCount;
        List<int[]> clauses = new ArrayList<>();
        // Negative-single-occ chain: each aux a has 1 negative clause (-a v guard) and 2 positive clauses (a v p1), (a v p2).
        for (int a = primary + 1; a <= primary + 25; a++) {
            clauses.add(new int[]{-a, 1});
            clauses.add(new int[]{a, 2});
            clauses.add(new int[]{a, -3});
        }
        // Pure-negative auxiliary variables (appear ONLY negated across multiple clauses -> must reconstruct false).
        for (int a = primary + 26; a <= totalVars; a++) {
            clauses.add(new int[]{-a, 1, 2});
            clauses.add(new int[]{-a, -1, 3});
        }

        for (SATFactory base : availableSolvers()) {
            SATSolver oracle = SATFactory.get("sat4j").instance();
            Set<BitSet> expected;
            try {
                expected = enumeratePrimaryModels(oracle, totalVars, primary, clauses, false);
            } finally {
                oracle.free();
            }
            SimplifyingSatSolver simplified = new SimplifyingSatSolver(base, () -> primary);
            Set<BitSet> actual;
            try {
                actual = enumeratePrimaryModels(simplified, totalVars, primary, clauses, true);
                assertEquals("All auxiliary variables should be eliminated", auxCount, simplified.eliminatedVariableCount());
            } finally {
                simplified.free();
            }
            assertEquals("base=" + base.id(), expected, actual);
        }
    }

    @Test(timeout = 60000)
    public void postSolveAddVariablesAndUnconstrainedPrimaryWorkIncrementally() {
        // Primary var 2 never appears in any initial clause; verify blocking on var 2 works,
        // and adding a brand-new variable after solve() works across all available solvers.
        int primary = 3;
        int totalVars = 40;
        for (SATFactory base : availableSolvers()) {
            SimplifyingSatSolver solver = new SimplifyingSatSolver(base, () -> primary);
            try {
                solver.addVariables(totalVars);
                solver.addClause(new int[]{1});
                for (int v = 4; v < totalVars; v++) {
                    solver.addClause(new int[]{-v, v + 1});
                    solver.addClause(new int[]{3, v});
                }
                assertTrue(solver.solve());
                boolean v2First = solver.valueOf(2);
                // Force opposite value of unconstrained primary var 2.
                solver.addClause(new int[]{v2First ? -2 : 2});
                assertTrue(solver.solve());
                assertEquals(!v2First, solver.valueOf(2));

                // Add a brand-new variable after solve() and force it true.
                solver.addVariables(1);
                int newVar = totalVars + 1;
                assertEquals(newVar, solver.numberOfVariables());
                solver.addClause(new int[]{newVar});
                assertTrue(solver.solve());
                assertTrue(solver.valueOf(newVar));
            } finally {
                solver.free();
            }
        }
    }

    @Test(timeout = 60000)
    public void invalidLiteralsZeroVarsAndPrimaryGeTotalVarsAreHandledCleanly() {
        // totalVars == 0 with empty formula is SAT.
        SimplifyingSatSolver emptyVars = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> 0);
        try {
            assertTrue(emptyVars.solve());
            assertEquals(0, emptyVars.numberOfVariables());
            assertThrows(IllegalArgumentException.class, () -> emptyVars.valueOf(1));
        } finally {
            emptyVars.free();
        }

        // Invalid literals rejected cleanly; primary >= totalVars skips elimination cleanly.
        SimplifyingSatSolver s = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> 100);
        try {
            assertThrows(IllegalArgumentException.class, () -> s.addVariables(-1));
            s.addVariables(5);
            assertThrows(IllegalArgumentException.class, () -> s.addClause(new int[]{0}));
            assertThrows(IllegalArgumentException.class, () -> s.addClause(new int[]{Integer.MIN_VALUE}));
            assertThrows(IllegalArgumentException.class, () -> s.addClause(new int[]{6}));
            assertThrows(IllegalArgumentException.class, () -> s.addClause(new int[]{-6}));
            for (int i = 0; i < 70; i++) {
                s.addClause(new int[]{1, 2});
            }
            assertTrue(s.solve());
            assertEquals(0, s.eliminatedVariableCount());
        } finally {
            s.free();
        }
    }

    @Test(timeout = 60000)
    public void proverFactoryRejectedAndFreeIsIdempotent() {
        SATFactory prover = new FixedMiniSatProver.Factory();
        assertThrows(IllegalArgumentException.class, () -> new SimplifyingSatSolver.Factory(prover, () -> 0));

        SimplifyingSatSolver solver = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> 1);
        solver.addVariables(2);
        solver.free();
        solver.free(); // idempotent
        assertThrows(IllegalStateException.class, solver::solve);
        assertThrows(IllegalStateException.class, () -> solver.addVariables(1));
        assertThrows(IllegalStateException.class, () -> solver.addClause(new int[]{1}));
        assertThrows(IllegalStateException.class, () -> solver.valueOf(1));
    }

    @Test(timeout = 60000)
    public void factoryResetsPrimaryTrackerAndHandlesZeroOrNegativePrimaryVars() {
        int[] tracker = {99};
        SATFactory factory = new SimplifyingSatSolver.Factory(
                SATFactory.get("sat4j"), () -> tracker[0], () -> tracker[0] = -1);

        // Creating a solver resets tracker to -1; without a reporter callback, simplification is skipped safely.
        SimplifyingSatSolver s1 = (SimplifyingSatSolver) factory.instance();
        assertEquals(-1, tracker[0]);
        try {
            s1.addVariables(70);
            for (int v = 2; v < 70; v++) {
                s1.addClause(new int[]{-v, v + 1});
            }
            s1.addClause(new int[]{2});
            assertTrue(s1.solve());
            assertEquals(0, s1.eliminatedVariableCount());
            assertTrue(s1.valueOf(70));
        } finally {
            s1.free();
        }

        // Zero primary vars (all variables auxiliary) simplifies cleanly and reconstructs all values.
        SimplifyingSatSolver s2 = (SimplifyingSatSolver) factory.instance();
        assertEquals(-1, tracker[0]);
        tracker[0] = 0;
        try {
            s2.addVariables(70);
            for (int v = 1; v < 70; v++) {
                s2.addClause(new int[]{-v, v + 1});
            }
            s2.addClause(new int[]{1});
            assertTrue(s2.solve());
            assertTrue("Expected auxiliary variables eliminated when primary=0", s2.eliminatedVariableCount() > 50);
            for (int v = 1; v <= 70; v++) {
                assertTrue("Var " + v + " must be true", s2.valueOf(v));
            }
        } finally {
            s2.free();
        }
    }

    @Test(timeout = 60000)
    public void alloySessionEndToEndEnumerationTemporalAndUnsatCoreMatchOracle() throws Exception {
        assumeTrue(SATFactory.find("minisat").filter(SATFactory::isPresent).isPresent());
        // Static model with a chain of implications producing >= 64 clauses and multiple instances.
        StringBuilder model = new StringBuilder();
        model.append("one sig Root { a: lone A, b: lone B, c: lone C, d: lone D }\n");
        model.append("sig A, B, C, D {}\n");
        model.append("fact { A = Root.a and B = Root.b and C = Root.c and D = Root.d }\n");
        for (int i = 0; i < 40; i++) {
            model.append("fact F").append(i).append(" { (some Root.a and some Root.b) => (some Root.c iff some Root.d) }\n");
        }
        model.append("run {} for 1\n");

        int minisatCount = countAlloyInstances(new AlloySession(), model.toString());
        int sat4jCount = countAlloyInstances(new AlloySession(SATFactory.get("sat4j")), model.toString());
        // 2^4 = 16 subsets minus 2 where (a & b & (c != d)) => 14 exact instances.
        assertEquals(14, sat4jCount);
        assertEquals("Simplified MiniSat must enumerate the exact same instance count as SAT4J",
                sat4jCount, minisatCount);

        // Temporal model enumeration + fork.
        String temporal = """
                var sig A {}
                one sig Root { var r: set A }
                fact { always (A = Root.r) }
                fact { some A => eventually no A }
                run {} for 1 but 1..2 steps
                """;
        int tempMinisat = countAlloyInstances(new AlloySession(), temporal);
        int tempSat4j = countAlloyInstances(new AlloySession(SATFactory.get("sat4j")), temporal);
        assertTrue(tempSat4j > 0);
        assertEquals(tempSat4j, tempMinisat);

        AlloySession forkSession = new AlloySession();
        forkSession.load(temporal);
        forkSession.resolve();
        assertTrue(forkSession.next().isPresent());
        // Forking from step 0 must succeed or exhaust cleanly without error.
        forkSession.fork(0);

        // Trivial-first-solution static model with >= 64 clauses in its 2nd-solution blocking CNF:
        // verifies Alloy's synthetic solve(0, 0, 0, 0) does not clobber primaryVars to 0 on next().
        String trivialFirst = """
                sig A { r: set A }
                run {} for 6 A
                """;
        AlloySession trivialMinisat = new AlloySession();
        trivialMinisat.load(trivialFirst);
        trivialMinisat.resolve();
        Set<String> seen = new HashSet<>();
        for (int i = 0; i < 6; i++) {
            String xml = trivialMinisat.next().orElseThrow();
            assertTrue("Trivial-first next() returned duplicate instance #" + i, seen.add(xml));
        }

        // UNSAT core must still work cleanly via FixedMiniSatProver.
        String unsat = """
                one sig Root { a: lone A }
                sig A {}
                fact { some Root.a }
                fact { no Root.a }
                run {} for 1
                """;
        AlloySession unsatSession = new AlloySession();
        unsatSession.load(unsat);
        unsatSession.resolve();
        assertTrue(unsatSession.isUnsatisfiable());
        if (unsatSession.supportsUnsatCores()) {
            assertFalse("Unsat core should remain non-empty", unsatSession.unsatCore().isEmpty());
        }
    }

    @Test(timeout = 60000)
    public void streamingPassthroughFallbackPreservesModelsAndReleasesBuffers() {
        Random rng = new Random(20260377L);
        int primary = 5;
        int aux = 35;
        int totalVars = primary + aux;
        List<int[]> clauses = generateTseitinCnf(rng, primary, aux, false);
        int totalLits = 0;
        for (int[] cl : clauses) {
            totalLits += cl.length;
        }

        SATSolver oracle = SATFactory.get("sat4j").instance();
        Set<BitSet> expected;
        try {
            expected = enumeratePrimaryModels(oracle, totalVars, primary, clauses, false);
        } finally {
            oracle.free();
        }

        // Exercise all three size-limit triggers: var limit, clause limit, and literal limit.
        int[][] limitConfigs = {
            {totalVars - 1, 10_000, 100_000},        // exceeds maxVarsToSimplify on addVariables
            {10_000, clauses.size() / 2, 100_000},   // exceeds maxClausesToSimplify mid-stream
            {10_000, 10_000, totalLits / 2},         // exceeds maxLitsToSimplify mid-stream
            {0, 0, 0}                                // immediate passthrough on first addVariables
        };

        for (SATFactory base : availableSolvers()) {
            for (int[] cfg : limitConfigs) {
                SimplifyingSatSolver solver = new SimplifyingSatSolver(base, () -> primary, cfg[0], cfg[1], cfg[2]);
                try {
                    Set<BitSet> actual = enumeratePrimaryModels(solver, totalVars, primary, clauses, true);
                    assertTrue("Expected streaming passthrough mode for config " + java.util.Arrays.toString(cfg),
                            solver.isPassthrough());
                    assertFalse("Raw buffer must be released after switching to passthrough",
                            solver.hasRawBuffer());
                    assertEquals(0, solver.eliminatedVariableCount());
                    assertEquals(totalVars, solver.delegateVariableCount());
                    assertEquals(expected, actual);
                } finally {
                    solver.free();
                }
            }
        }
    }

    @Test(timeout = 60000)
    public void passthroughHandlesPostSolveVariablesInvalidLiteralsAndEmptyClause() {
        for (SATFactory base : availableSolvers()) {
            // Trigger passthrough mid-stream via small clause limit (2 clauses).
            SimplifyingSatSolver solver = new SimplifyingSatSolver(base, () -> 2, 100, 2, 100);
            try {
                solver.addVariables(3);
                solver.addClause(new int[]{1, 2});
                solver.addClause(new int[]{-1, 3});
                assertFalse(solver.isPassthrough());
                // Third clause crosses maxClausesToSimplify -> flushes and releases buffers.
                solver.addClause(new int[]{1});
                assertTrue(solver.isPassthrough());
                assertFalse(solver.hasRawBuffer());

                // Validation still rejects invalid literals in passthrough mode.
                assertThrows(IllegalArgumentException.class, () -> solver.addClause(new int[]{0}));
                assertThrows(IllegalArgumentException.class, () -> solver.addClause(new int[]{Integer.MIN_VALUE}));
                assertThrows(IllegalArgumentException.class, () -> solver.addClause(new int[]{4}));
                assertThrows(IllegalArgumentException.class, () -> solver.addClause(new int[]{-4}));

                assertTrue(solver.solve());
                assertTrue(solver.valueOf(1));
                assertTrue(solver.valueOf(3));

                // Adding variables and clauses after solve() in passthrough mode works incrementally.
                solver.addVariables(2);
                assertEquals(5, solver.numberOfVariables());
                solver.addClause(new int[]{4});
                solver.addClause(new int[]{-5});
                assertTrue(solver.solve());
                assertTrue(solver.valueOf(4));
                assertFalse(solver.valueOf(5));

                // Empty clause in passthrough mode forces UNSAT.
                assertFalse(solver.addClause(new int[0]));
                assertFalse(solver.solve());
                assertThrows(IllegalStateException.class, () -> solver.valueOf(1));
            } finally {
                solver.free();
            }
        }
    }

    @Test(timeout = 60000)
    public void passthroughAfterTrivialUnsatAndZeroEliminationReleaseBuffers() {
        // Empty clause followed by var-limit overflow stays UNSAT cleanly.
        SimplifyingSatSolver unsat = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> 1, 5, 100, 100);
        try {
            unsat.addVariables(2);
            assertThrows(IllegalArgumentException.class, () -> unsat.addVariables(Integer.MAX_VALUE));
            assertFalse(unsat.addClause(new int[0]));
            unsat.addVariables(10); // crosses maxVarsToSimplify after triviallyUnsat
            assertTrue(unsat.isPassthrough());
            assertFalse(unsat.hasRawBuffer());
            assertFalse(unsat.addClause(new int[]{1, 2}));
            assertFalse(unsat.solve());
        } finally {
            unsat.free();
        }

        // Post-solve eliminated-var rebuild that crosses maxClausesToSimplify falls back to passthrough cleanly.
        SimplifyingSatSolver rebuildOverflow = new SimplifyingSatSolver(
                SATFactory.get("sat4j"), () -> 2, 100, 70, 10_000);
        try {
            rebuildOverflow.addVariables(42);
            rebuildOverflow.addClause(new int[]{-1, 3});
            for (int v = 3; v < 42; v++) {
                rebuildOverflow.addClause(new int[]{-v, v + 1});
            }
            rebuildOverflow.addClause(new int[]{-42, 2});
            for (int i = 0; i < 25; i++) {
                rebuildOverflow.addClause(new int[]{-1, 2});
            }
            rebuildOverflow.addClause(new int[]{1}); // 67 clauses (<= 70)
            assertTrue(rebuildOverflow.solve());
            assertTrue(rebuildOverflow.eliminatedVariableCount() > 10);
            // Push rawClauseCount past 70 with harmless post-solve clauses, then touch eliminated var 5.
            for (int i = 0; i < 5; i++) {
                rebuildOverflow.addClause(new int[]{1, 2});
            }
            rebuildOverflow.addClause(new int[]{-5});
            assertFalse("Rebuild past maxClausesToSimplify must fall back to passthrough and detect UNSAT",
                    rebuildOverflow.solve());
            assertTrue(rebuildOverflow.isPassthrough());
            assertFalse(rebuildOverflow.hasRawBuffer());
        } finally {
            rebuildOverflow.free();
        }

        // Simplification with 0 eliminated variables (all aux vars occur >= 2 times in both polarities)
        // releases the raw buffer after loading into the delegate.
        SimplifyingSatSolver noElim = new SimplifyingSatSolver(SATFactory.get("sat4j"), () -> 2);
        try {
            noElim.addVariables(4);
            for (int i = 0; i < 20; i++) {
                noElim.addClause(new int[]{1, 3});
                noElim.addClause(new int[]{2, 3});
                noElim.addClause(new int[]{-1, -3});
                noElim.addClause(new int[]{-2, -3});
                noElim.addClause(new int[]{1, 4});
                noElim.addClause(new int[]{2, 4});
                noElim.addClause(new int[]{-1, -4});
                noElim.addClause(new int[]{-2, -4});
            }
            assertTrue(noElim.solve());
            assertFalse(noElim.isPassthrough());
            assertEquals(0, noElim.eliminatedVariableCount());
            assertFalse("Raw buffer should be released when zero variables were eliminated",
                    noElim.hasRawBuffer());
            // Post-solve incremental blocking still works cleanly.
            boolean v1 = noElim.valueOf(1);
            noElim.addClause(new int[]{v1 ? -1 : 1});
            assertTrue(noElim.solve());
            assertEquals(!v1, noElim.valueOf(1));
        } finally {
            noElim.free();
        }
    }

    private static int countAlloyInstances(AlloySession session, String source) throws Exception {
        session.load(source);
        session.resolve();
        int count = 0;
        while (session.next().isPresent()) {
            count++;
            assertTrue("Too many instances", count <= 50);
        }
        return count;
    }
}
