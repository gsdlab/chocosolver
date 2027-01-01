package org.clafer.frontend;

import java.util.*;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstLocal;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstUtil;
import org.clafer.ast.Asts;
import org.clafer.ast.Card;
import org.clafer.ast.ToAst;
import org.clafer.ast.analysis.AbstractOffsetAnalyzer;
import org.clafer.ast.analysis.Analyzer;
import org.clafer.ast.analysis.Format;
import org.clafer.ast.analysis.FormatAnalyzer;
import org.clafer.ast.analysis.InverseAnalyzer;
import org.clafer.ast.analysis.OptimizerAnalyzer;
import org.clafer.ast.analysis.PartialIntAnalyzer;
import org.clafer.ast.analysis.PartialSolutionAnalyzer;
import org.clafer.ast.analysis.PartitionAnalyzer;
import org.clafer.ast.analysis.ScopeAnalyzer;
import org.clafer.ast.analysis.SymmetryAnalyzer;
import org.clafer.ast.analysis.TypeAnalyzer;
import org.clafer.ast.compiler.AstCompiler;
import org.clafer.common.UnsatisfiableException;
import org.clafer.compiler.ClaferAsserter;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ClaferOptimizer;
import org.clafer.compiler.ClaferUnsat;
import org.clafer.compiler.ReachedLimitException;
import org.clafer.ig.ClaferModel;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.ir.IrBinPacking;
import org.clafer.ir.IrBoolChannel;
import org.clafer.ir.IrJoinRelation;
import org.clafer.ir.IrModule;
import org.clafer.ir.IrSortStrings;
import org.clafer.ir.IrTernary;
import org.clafer.ir.analysis.Optimizer;
import org.clafer.ir.analysis.deduction.FBBT;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/**
 * Tests functional-partition {@code Format.TargetGroup} lowering,
 * {@code AstCompiler.concatRefs()} weighted-scalar and {@code IrBinPacking}
 * optimizations, and the Issue #193 benchmark targets.
 */
public class FunctionalPartitionSetSumTest {

    private static final String VM_PACKING_HOSTED = """
            //# OPTIONS --minint=0 --maxint=36900
            abstract VM
              ram -> integer
              storage -> integer

            abstract Server
              ram -> integer
              storage -> integer
              hosted -> VM *
              [ sum hosted.ram <= ram ]
              [ sum hosted.storage <= storage ]

            srv0 : Server ?
              [ ram = 2 && storage = 100 ]
            srv1 : Server ?
              [ ram = 4 && storage = 800 ]
            srv2 : Server ?
              [ ram = 4 && storage = 1000 ]
            srv3 : Server ?
              [ ram = 16 && storage = 8000 ]
            srv4 : Server ?
              [ ram = 8 && storage = 3000 ]
            srv5 : Server ?
              [ ram = 16 && storage = 6000 ]
            srv6 : Server ?
              [ ram = 16 && storage = 4000 ]
            srv7 : Server ?
              [ ram = 32 && storage = 2000 ]
            srv8 : Server ?
              [ ram = 8 && storage = 1000 ]
            srv9 : Server ?
              [ ram = 16 && storage = 10000 ]
            srv10 : Server ?
              [ ram = 8 && storage = 1000 ]

            vm0 : VM
              [ ram = 1 && storage = 100 ]
            vm1 : VM
              [ ram = 16 && storage = 900 ]
            vm2 : VM
              [ ram = 4 && storage = 710 ]
            vm3 : VM
              [ ram = 2 && storage = 800 ]
            vm4 : VM
              [ ram = 4 && storage = 7000 ]
            vm5 : VM
              [ ram = 8 && storage = 4000 ]
            vm6 : VM
              [ ram = 2 && storage = 800 ]
            vm7 : VM
              [ ram = 4 && storage = 2500 ]
            vm8 : VM
              [ ram = 16 && storage = 450 ]
            vm9 : VM
              [ ram = 16 && storage = 3700 ]
            vm10 : VM
              [ ram = 12 && storage = 1300 ]

            [ all v : VM | one s : Server | v in s.hosted.dref ]
            << minimize #Server >>
            """;

    private static final String BACKUP_HOSTED = """
            //# OPTIONS --minint=0 --maxint=3312
            abstract File
              size -> integer

            abstract Storage
              capacity -> integer
              stored -> File *
              [ sum stored.size <= capacity ]

            disk0 : Storage
              [ capacity = 700 ]
            disk1 : Storage ?
              [ capacity = 30 ]
            disk2 : Storage ?
              [ capacity = 100 ]
            disk3 : Storage ?
              [ capacity = 800 ]
            disk4 : Storage ?
              [ capacity = 100 ]
            disk5 : Storage ?
              [ capacity = 800 ]
            disk6 : Storage ?
              [ capacity = 300 ]
            disk7 : Storage ?
              [ capacity = 150 ]
            disk8 : Storage ?
              [ capacity = 60 ]
            disk9 : Storage ?
              [ capacity = 500 ]
            disk10 : Storage ?
              [ capacity = 1000 ]

            file0 : File
              [ size = 18 ]
            file1 : File
              [ size = 57 ]
            file2 : File
              [ size = 291 ]
            file3 : File
              [ size = 184 ]
            file4 : File
              [ size = 167 ]
            file5 : File
              [ size = 496 ]
            file6 : File
              [ size = 45 ]
            file7 : File
              [ size = 368 ]
            file8 : File
              [ size = 144 ]
            file9 : File
              [ size = 428 ]
            file10 : File
              [ size = 15 ]
            file11 : File
              [ size = 100 ]
            file12 : File
              [ size = 999 ]

            [ all f : File | one d : Storage | f in d.stored.dref ]
            << minimize #Storage >>
            """;

    private record Compiled(ToIr.Result ir, ToAst.Result ast, Scope scope) {}

    private static Compiled compile(String source) throws Exception {
        var ir = ToIr.toIr(source);
        assertEquals(source + "\n" + ir.messages(), List.of(), ir.messages());
        var ast = ToAst.toAst(ir.model());
        assertEquals(source + "\n" + ast.diagnostics(), List.of(), ast.diagnostics());
        Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), "test.cfr-scope")
                .applyTo(Scope.builder().toScope(), ast.model());
        return new Compiled(ir, ast, scope);
    }

    private static Set<String> enumerateZ3(ToIr.Result ir) throws Exception {
        Set<String> out = new HashSet<>();
        try (var z3 = new Z3Backend(ir)) {
            org.clafer.ig.Solution.Instance inst;
            while ((inst = z3.nextInstance()) != null) {
                assertTrue("Duplicate Z3 instance", out.add(Z3DistinctConformanceTest.canonical(inst.model())));
                assertTrue("Too many Z3 instances", out.size() < 2000);
            }
        }
        return out;
    }

    private static Set<String> enumerateChoco(Compiled compiled, ClaferOption option, boolean checkNoDuplicates)
            throws Exception {
        var solver = ClaferCompiler.compile(compiled.ast.model(), compiled.scope, option);
        if (option.isBasicSymmetryBreaking()) {
            var internal = solver.getInternalSolver();
            var sets = internal.getModel().retrieveSetVars();
            if (sets.length > 0) {
                var setSearch = org.chocosolver.solver.search.strategy.Search.setVarSearch(sets);
                if (internal.getSearch() == null) internal.setSearch(setSearch);
                else internal.setSearch(internal.getSearch(), setSearch);
            }
        }
        solver.limitTime(15000);
        Set<String> out = new HashSet<>();
        int count = 0;
        while (solver.find()) {
            assertTrue("Too many Choco-solver instances (" + option + ")", ++count < 100000);
            String key = Z3DistinctConformanceTest.canonical(new ClaferModel(
                    Arrays.stream(solver.instance().getTopClafers())
                            .map(Z3DistinctConformanceTest::raw).toList()));
            boolean fresh = out.add(key);
            if (checkNoDuplicates) {
                assertTrue("Duplicate canonical Choco-solver instance:\n" + key, fresh);
            }
        }
        return out;
    }

    private static void assertMatchesZ3AcrossOptions(String source, boolean checkNoDuplicatesOnDefault)
            throws Exception {
        Compiled compiled = compile(source);
        Set<String> z3Instances = enumerateZ3(compiled.ir);
        for (ClaferOption option : List.of(
                ClaferOption.Default,
                ClaferOption.Default.basicOptimizations(),
                ClaferOption.Default.basicSymmetryBreaking(),
                ClaferOption.Basic)) {
            Set<String> chocoInstances = enumerateChoco(
                    compiled, option, checkNoDuplicatesOnDefault && option == ClaferOption.Default);
            assertEquals("Mismatch for option " + option + " on:\n" + source, z3Instances, chocoInstances);
        }
    }

    private static AstConcreteClafer findConcrete(Compiled compiled, String name) {
        return AstUtil.getConcreteClafers(compiled.ast.model()).stream()
                .filter(c -> c.getName().equals(name))
                .findFirst()
                .orElseThrow(() -> new AssertionError("Missing clafer " + name));
    }

    @Test(timeout = 60000)
    public void totalPartitionMultiCapacityMatchesZ3() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=50
                abstract VM
                  ram -> integer
                  disk -> integer
                abstract Server
                  ram -> integer
                  disk -> integer
                  hosted -> VM *
                  [ sum hosted.ram <= ram ]
                  [ sum hosted.disk <= disk ]
                s0 : Server ?
                  [ ram = 4 && disk = 10 ]
                s1 : Server ?
                  [ ram = 6 && disk = 8 ]
                s2 : Server ?
                  [ ram = 8 && disk = 12 ]
                v0 : VM
                  [ ram = 2 && disk = 5 ]
                v1 : VM
                  [ ram = 4 && disk = 6 ]
                v2 : VM
                  [ ram = 3 && disk = 3 ]
                v3 : VM
                  [ ram = 1 && disk = 2 ]
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        Compiled compiled = compile(source);
        IrModule module = new IrModule();
        var map = AstCompiler.compile(compiled.ast.model(), compiled.scope, module, true);
        AstConcreteClafer hosted = findConcrete(compiled, "hosted");
        assertEquals(Format.TargetGroup, map.getAnalysis().getFormat(hosted));
        assertEquals(4, map.getAnalysis().getScope(hosted));
        assertEquals(2, module.getConstraints().stream().filter(IrBinPacking.class::isInstance).count());
        assertEquals(0, module.getConstraints().stream().filter(IrSortStrings.class::isInstance).count());

        assertMatchesZ3AcrossOptions(source, true);
    }

    @Test(timeout = 60000)
    public void partialPartitionLoneMatchesZ3() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Item
                  w -> integer
                abstract Bin
                  cap -> integer
                  packed -> Item *
                  [ sum packed.w <= cap ]
                b0 : Bin ?
                  [ cap = 5 ]
                b1 : Bin ?
                  [ cap = 6 ]
                i0 : Item
                  [ w = 3 ]
                i1 : Item
                  [ w = 4 ]
                i2 : Item
                  [ w = 2 ]
                [ all i : Item | lone b : Bin | i in b.packed.dref ]
                """;
        Compiled compiled = compile(source);
        IrModule module = new IrModule();
        var map = AstCompiler.compile(compiled.ast.model(), compiled.scope, module, true);
        assertEquals(Format.TargetGroup, map.getAnalysis().getFormat(findConcrete(compiled, "packed")));
        assertEquals(1, module.getConstraints().stream().filter(IrBinPacking.class::isInstance).count());

        assertMatchesZ3AcrossOptions(source, true);
    }

    @Test(timeout = 60000)
    public void optionalTargetsUnderOneAndLoneMatchZ3() throws Exception {
        String base = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                abstract Server
                  ram -> integer
                  hosted -> VM *
                  [ sum hosted.ram <= ram ]
                s0 : Server
                  [ ram = 5 ]
                s1 : Server ?
                  [ ram = 4 ]
                v0 : VM
                  [ ram = 3 ]
                v1 : VM ?
                  [ ram = 2 ]
                v2 : VM ?
                  [ ram = 4 ]
                """;
        for (String q : List.of("one", "lone")) {
            String source = base + "[ all v : VM | " + q + " s : Server | v in s.hosted.dref ]\n";
            Compiled compiled = compile(source);
            IrModule module = new IrModule();
            var map = AstCompiler.compile(compiled.ast.model(), compiled.scope, module, true);
            assertEquals(Format.TargetGroup, map.getAnalysis().getFormat(findConcrete(compiled, "hosted")));
            assertEquals(1, module.getConstraints().stream().filter(IrBinPacking.class::isInstance).count());
            assertMatchesZ3AcrossOptions(source, true);
        }
    }

    @Test(timeout = 60000)
    public void interchangeableSiblingParentsBreakSymmetry() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 2 ]
                v1 : VM
                  [ ram = 3 ]
                v2 : VM
                  [ ram = 4 ]
                Server 0..3
                  hosted -> VM *
                  [ sum hosted.ram <= 6 ]
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        Compiled compiled = compile(source);
        IrModule module = new IrModule();
        var map = AstCompiler.compile(compiled.ast.model(), compiled.scope, module, true);
        assertEquals(Format.TargetGroup, map.getAnalysis().getFormat(findConcrete(compiled, "hosted")));

        assertMatchesZ3AcrossOptions(source, true);
    }

    @Test(timeout = 60000)
    public void negativeAndVariableAndZeroWeightsMatchZ3() throws Exception {
        String negativeWeights = """
                //# OPTIONS --minint=-10 --maxint=10
                abstract Item
                  score -> integer
                i0 : Item
                  [ score = -3 ]
                i1 : Item
                  [ score = 1 ]
                i2 : Item
                  [ score = 2 ]
                i3 : Item
                  [ score = 0 ]
                abstract Group
                  items -> Item *
                  [ sum items.score = 0 ]
                g0 : Group
                g1 : Group
                [ all i : Item | one g : Group | i in g.items.dref ]
                """;
        assertMatchesZ3AcrossOptions(negativeWeights, true);

        String variableWeights = """
                //# OPTIONS --minint=0 --maxint=10
                abstract VM
                  ram -> integer
                  [ ram >= 1 && ram <= 2 ]
                v0 : VM
                v1 : VM
                v2 : VM
                abstract Server
                  cap -> integer
                  [ cap >= 2 && cap <= 3 ]
                  hosted -> VM *
                  [ sum hosted.ram <= cap ]
                s0 : Server
                s1 : Server ?
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        assertMatchesZ3AcrossOptions(variableWeights, true);

        String zeroWeights = """
                //# OPTIONS --minint=0 --maxint=10
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 0 ]
                v1 : VM
                  [ ram = 0 ]
                abstract Server
                  hosted -> VM *
                  [ sum hosted.ram <= 0 ]
                s0 : Server
                s1 : Server ?
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        assertMatchesZ3AcrossOptions(zeroWeights, true);
    }

    @Test(timeout = 60000)
    public void cardinalityMembershipAndUnionExpressionsWithPartitionMatchZ3() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 2 ]
                v1 : VM
                  [ ram = 3 ]
                v2 : VM
                  [ ram = 4 ]
                v3 : VM
                  [ ram = 1 ]
                abstract Server
                  hosted -> VM 1..2
                  [ sum hosted.ram <= 6 ]
                s0 : Server
                s1 : Server
                s2 : Server ?
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                [ v0 in s0.hosted.dref ]
                [ v1 not in s0.hosted.dref ]
                [ sum (s0.hosted ++ s1.hosted).ram <= 9 ]
                """;
        Compiled compiled = compile(source);
        IrModule module = new IrModule();
        var map = AstCompiler.compile(compiled.ast.model(), compiled.scope, module, true);
        assertEquals(Format.TargetGroup, map.getAnalysis().getFormat(findConcrete(compiled, "hosted")));

        assertMatchesZ3AcrossOptions(source, true);
    }

    @Test(timeout = 60000)
    public void nonPartitionSetSumsShareBoolChannelAndSkipTernaries() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                  disk -> integer
                v0 : VM
                  [ ram = 2 && disk = 4 ]
                v1 : VM
                  [ ram = 3 && disk = 5 ]
                v2 : VM
                  [ ram = 4 && disk = 3 ]
                abstract Server
                  ram -> integer
                  disk -> integer
                  hosted -> VM *
                  [ sum hosted.ram <= ram ]
                  [ sum hosted.disk <= disk ]
                s0 : Server ?
                  [ ram = 6 && disk = 8 ]
                s1 : Server ?
                  [ ram = 5 && disk = 7 ]
                """;
        Compiled compiled = compile(source);
        IrModule module = new IrModule();
        var map = AstCompiler.compile(compiled.ast.model(), compiled.scope, module, true);
        AstConcreteClafer hosted = findConcrete(compiled, "hosted");
        assertEquals(Format.LowGroup, map.getAnalysis().getFormat(hosted));

        IrModule opt = new FBBT().propagateAndConstructiveDisjunction(Optimizer.optimize(module)).getSnd();
        assertEquals("Expected no IrTernary for constant-weight set sums",
                0, countExprs(opt, IrTernary.class));
        assertEquals("Expected no IrJoinRelation for mandatory ParentGroup attributes",
                0, countExprs(opt, IrJoinRelation.class));
        // Only one boolChannel per server's hosted.dref (shared by ram and disk) plus set channels.
        long boolChannels = module.getConstraints().stream().filter(IrBoolChannel.class::isInstance).count();
        assertTrue("Expected shared boolChannels (<= 4), got " + boolChannels, boolChannels <= 4);

        assertMatchesZ3AcrossOptions(source, true);
    }

    @Test(timeout = 60000)
    public void ineligibleClafersFallBackToLowGroupAndMatchZ3() throws Exception {
        String bagRef = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Item
                  w -> integer
                i0 : Item
                  [ w = 2 ]
                i1 : Item
                  [ w = 3 ]
                abstract Bin
                  items ->> Item 0..2
                  [ sum items.w <= 4 ]
                b0 : Bin
                b1 : Bin
                [ all i : Item | one b : Bin | i in b.items.dref ]
                """;
        Compiled bagCompiled = compile(bagRef);
        assertEquals(Format.LowGroup, AstCompiler.compile(
                bagCompiled.ast.model(), bagCompiled.scope, new IrModule(), true)
                .getAnalysis().getFormat(findConcrete(bagCompiled, "items")));
        assertMatchesZ3AcrossOptions(bagRef, false);

        String withChild = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Item
                  w -> integer
                i0 : Item
                  [ w = 2 ]
                i1 : Item
                  [ w = 3 ]
                abstract Bin
                  items -> Item *
                    flag ?
                  [ sum items.w <= 5 ]
                b0 : Bin
                b1 : Bin
                [ all i : Item | one b : Bin | i in b.items.dref ]
                """;
        Compiled childCompiled = compile(withChild);
        assertEquals(Format.LowGroup, AstCompiler.compile(
                childCompiled.ast.model(), childCompiled.scope, new IrModule(), true)
                .getAnalysis().getFormat(findConcrete(childCompiled, "items")));
        Set<String> childZ3 = enumerateZ3(childCompiled.ir);
        assertEquals(childZ3, enumerateChoco(childCompiled, ClaferOption.Default, true));
        assertEquals(childZ3, enumerateChoco(childCompiled, ClaferOption.Default.basicOptimizations(), true));

        String targetedByRef = """
                //# OPTIONS --minint=0 --maxint=20
                abstract Item
                  w -> integer
                i0 : Item
                  [ w = 2 ]
                i1 : Item
                  [ w = 3 ]
                abstract Bin
                  items -> Item *
                  [ sum items.w <= 5 ]
                b0 : Bin
                b1 : Bin
                audit -> items
                [ all i : Item | one b : Bin | i in b.items.dref ]
                """;
        Compiled targetCompiled = compile(targetedByRef);
        assertEquals(Format.LowGroup, AstCompiler.compile(
                targetCompiled.ast.model(), targetCompiled.scope, new IrModule(), true)
                .getAnalysis().getFormat(findConcrete(targetCompiled, "items")));
        Set<String> targetZ3 = enumerateZ3(targetCompiled.ir);
        assertEquals(targetZ3, enumerateChoco(targetCompiled, ClaferOption.Default, true));
        assertEquals(targetZ3, enumerateChoco(targetCompiled, ClaferOption.Default.basicOptimizations(), true));
    }

    @Test(timeout = 60000)
    public void underScopedPartitionStaysLowGroupAndIsUnsat() throws Exception {
        String source = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 1 ]
                v1 : VM
                  [ ram = 1 ]
                v2 : VM
                  [ ram = 1 ]
                abstract Server
                  hosted -> VM *
                  [ sum hosted.ram <= 10 ]
                s0 : Server
                s1 : Server
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        Compiled compiled = compile(source);
        AstConcreteClafer hosted = findConcrete(compiled, "hosted");
        Scope underScoped = compiled.scope.toBuilder().setScope(hosted, 2).toScope();
        var map = AstCompiler.compile(compiled.ast.model(), underScoped, new IrModule(), true);
        assertEquals(Format.LowGroup, map.getAnalysis().getFormat(hosted));
        assertFalse(ClaferCompiler.compile(compiled.ast.model(), underScoped).find());
    }

    @Test(timeout = 60000)
    public void unsatCoreAndAssertionsRespectPartitionSemantics() throws Exception {
        String unsatSource = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 10 ]
                v1 : VM
                  [ ram = 10 ]
                abstract Server
                  hosted -> VM *
                  [ sum hosted.ram <= 5 ]
                s0 : Server
                s1 : Server
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        Compiled unsatCompiled = compile(unsatSource);
        assertFalse(ClaferCompiler.compile(unsatCompiled.ast.model(), unsatCompiled.scope).find());
        ClaferUnsat unsat = ClaferCompiler.compileUnsat(unsatCompiled.ast.model(), unsatCompiled.scope);
        assertFalse("Expected non-empty unsat core", unsat.minUnsat().getFst().isEmpty());

        String assertionSource = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 2 ]
                v1 : VM
                  [ ram = 2 ]
                abstract Server
                  hosted -> VM *
                  [ sum hosted.ram <= 5 ]
                s0 : Server
                s1 : Server
                [ all v : VM | lone s : Server | v in s.hosted.dref ]
                assert [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        Compiled assertCompiled = compile(assertionSource);
        ClaferAsserter asserter = ClaferCompiler.compile(
                assertCompiled.ast.model(), assertCompiled.scope, assertCompiled.ast.assertions());
        assertTrue("lone does not entail one; expected counterexample", asserter.find());

        String validAssertionSource = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 2 ]
                v1 : VM
                  [ ram = 2 ]
                abstract Server
                  hosted -> VM *
                  [ sum hosted.ram <= 5 ]
                s0 : Server
                s1 : Server
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                assert [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        Compiled validCompiled = compile(validAssertionSource);
        ClaferAsserter validAsserter = ClaferCompiler.compile(
                validCompiled.ast.model(), validCompiled.scope, validCompiled.ast.assertions());
        assertFalse("one entails one; expected no counterexample", validAsserter.find());
    }

    @Test(timeout = 60000)
    public void cyclicSelfAndMutualPartitionsRespectBreakableRefMatchesZ3() throws Exception {
        String selfDerangement2 = """
                Node 2
                  nxt -> Node *
                  [ this not in nxt.dref ]
                [ all v : Node | one s : Node | v in s.nxt.dref ]
                """;
        Compiled c1 = compile(selfDerangement2);
        assertEquals(Format.TargetGroup, AstCompiler.compile(
                c1.ast.model(), c1.scope, new IrModule(), true)
                .getAnalysis().getFormat(findConcrete(c1, "nxt")));
        assertMatchesZ3AcrossOptions(selfDerangement2, false);

        String selfAll2 = """
                Node 2
                  nxt -> Node *
                [ all v : Node | one s : Node | v in s.nxt.dref ]
                """;
        assertMatchesZ3AcrossOptions(selfAll2, false);

        String selfDerangement3 = """
                Node 3
                  nxt -> Node *
                  [ this not in nxt.dref ]
                [ all v : Node | one s : Node | v in s.nxt.dref ]
                """;
        assertMatchesZ3AcrossOptions(selfDerangement3, false);

        String selfLone2 = """
                Node 2
                  nxt -> Node *
                  [ this not in nxt.dref ]
                [ all v : Node | lone s : Node | v in s.nxt.dref ]
                """;
        assertMatchesZ3AcrossOptions(selfLone2, false);

        String mutualCycle = """
                A 2
                  b -> B *
                B 2
                  a -> A *
                [ all x : B | one y : A | x in y.b.dref ]
                [ all y : A | one x : B | y in x.a.dref ]
                [ all y : A | y not in y.b.dref.a.dref ]
                """;
        Compiled c2 = compile(mutualCycle);
        var map2 = AstCompiler.compile(c2.ast.model(), c2.scope, new IrModule(), true);
        assertEquals(Format.TargetGroup, map2.getAnalysis().getFormat(findConcrete(c2, "b")));
        assertEquals(Format.TargetGroup, map2.getAnalysis().getFormat(findConcrete(c2, "a")));
        assertMatchesZ3AcrossOptions(mutualCycle, false);
    }

    @Test(timeout = 60000)
    public void exactCardTargetGroupAndOptionalSingletonParentGroupMatchZ3() throws Exception {
        String exactCard2 = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 2 ]
                v1 : VM
                  [ ram = 3 ]
                Server
                  hosted -> VM 2
                  [ sum hosted.ram <= 10 ]
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                [ #Server.hosted = 2 ]
                [ sum Server.hosted.ram = 5 ]
                """;
        Compiled c1 = compile(exactCard2);
        assertEquals(Format.TargetGroup, AstCompiler.compile(
                c1.ast.model(), c1.scope, new IrModule(), true)
                .getAnalysis().getFormat(findConcrete(c1, "hosted")));
        assertMatchesZ3AcrossOptions(exactCard2, true);

        String optionalSingletonParentGroup = """
                //# OPTIONS --minint=0 --maxint=20
                abstract VM
                  ram -> integer
                v0 : VM
                  [ ram = 2 ]
                v1 : VM
                  [ ram = 3 ]
                Server 0..2
                  hosted -> VM 1
                  [ sum hosted.ram <= 3 ]
                [ all v : VM | one s : Server | v in s.hosted.dref ]
                """;
        assertMatchesZ3AcrossOptions(optionalSingletonParentGroup, true);
    }

    @Test(timeout = 60000)
    public void optionalParentSelfIntersectionSumAndProductPreserveAbsentInstance() throws Exception {
        String emptyLiveSum = """
                //# OPTIONS --minint=0 --maxint=10
                Opt ?
                  x -> integer
                    [ this = 1 && this = 2 ]
                  [ sum (x ** x).dref <= 5 ]
                """;
        assertMatchesZ3AcrossOptions(emptyLiveSum, true);

        String emptyLiveProduct = """
                //# OPTIONS --minint=0 --maxint=10
                Opt ?
                  x -> integer
                    [ this = 1 && this = 2 ]
                  [ product (x ** x).dref <= 5 ]
                """;
        assertMatchesZ3AcrossOptions(emptyLiveProduct, true);

        String variableSum = """
                //# OPTIONS --minint=0 --maxint=3
                Opt ?
                  x -> integer
                  [ sum (x ** x).dref <= 2 ]
                """;
        assertMatchesZ3AcrossOptions(variableSum, true);

        String variableProduct = """
                //# OPTIONS --minint=0 --maxint=3
                Opt ?
                  x -> integer
                  [ product (x ** x).dref <= 2 ]
                """;
        assertMatchesZ3AcrossOptions(variableProduct, true);

        String unsatWhenPresentSum = """
                //# OPTIONS --minint=0 --maxint=3
                Opt ?
                  x -> integer
                  [ x >= 1 ]
                  [ sum (x ** x).dref < 1 ]
                """;
        assertMatchesZ3AcrossOptions(unsatWhenPresentSum, true);

        String constantWeightPresentAndAbsent = """
                //# OPTIONS --minint=-10 --maxint=10
                Opt ?
                  a -> integer
                    [ this = 5 ]
                  b -> integer
                    [ this = 1 ]
                  c -> integer
                    [ this = -1 ]
                  d -> integer
                    [ this = 0 ]
                  [ sum (a ** a).dref <= 5 ]
                  [ sum (b ** b).dref + sum (c ** c).dref + sum (d ** d).dref = 0 ]
                """;
        assertMatchesZ3AcrossOptions(constantWeightPresentAndAbsent, true);

        String constantWeightUnsatWhenPresent = """
                //# OPTIONS --minint=-10 --maxint=10
                Opt ?
                  x -> integer
                    [ this = 5 ]
                  [ sum (x ** x).dref <= 2 ]
                """;
        assertMatchesZ3AcrossOptions(constantWeightUnsatWhenPresent, true);

        String constantWeightOptionalChildMulti = """
                //# OPTIONS --minint=-10 --maxint=10
                Opt ?
                  x -> integer 2..2
                    [ this = 3 ]
                  [ sum x.dref <= 6 ]
                """;
        assertMatchesZ3AcrossOptions(constantWeightOptionalChildMulti, true);
    }

    @Test(timeout = 60000)
    public void infeasibleTargetGroupCardThrowsUnsatisfiableNotIllegalArgument() {
        AstModel mandatoryModel = Asts.newModel();
        AstConcreteClafer vm = mandatoryModel.addChild("VM").withCard(1, 1);
        AstConcreteClafer srv = mandatoryModel.addChild("Server").withCard(1, 1);
        AstConcreteClafer hosted = srv.addChild("hosted").refToUnique(vm).withCard(2, 3);
        AstLocal v = Asts.local("v");
        AstLocal s = Asts.local("s");
        mandatoryModel.addConstraint(Asts.all(Asts.decl(v, Asts.global(vm)),
                Asts.one(Asts.decl(s, Asts.global(srv)),
                        Asts.in(v, Asts.joinRef(Asts.join(s, hosted))))));
        Scope sc = Scope.setScope(vm, 1).setScope(srv, 1).setScope(hosted, 1).toScope();
        Analyzer[] analyzers = new Analyzer[]{
            new TypeAnalyzer(),
            new InverseAnalyzer(),
            new PartitionAnalyzer(),
            a -> a.setGlobalCardMap(Map.of(
                    mandatoryModel.getRoot(), new Card(1, 1),
                    mandatoryModel.getAbstractRoot(), new Card(0, 0),
                    mandatoryModel.getTypeRoot(), new Card(2, 3),
                    vm, new Card(1, 1),
                    srv, new Card(1, 1),
                    hosted, new Card(0, 1))),
            new ScopeAnalyzer(),
            new FormatAnalyzer(),
            new AbstractOffsetAnalyzer(),
            new OptimizerAnalyzer(),
            new PartialSolutionAnalyzer(),
            new TypeAnalyzer(),
            PartialIntAnalyzer::analyze,
            new SymmetryAnalyzer()
        };
        try {
            AstCompiler.compile(mandatoryModel, sc, new IrModule(), analyzers, true);
            fail("Expected UnsatisfiableException for infeasible mandatory TargetGroup cardinality");
        } catch (UnsatisfiableException expected) {
            // Cleanly reported as UNSAT rather than IllegalArgumentException / IllegalIntException.
        }

        AstModel optionalModel = Asts.newModel();
        AstConcreteClafer optVm = optionalModel.addChild("VM").withCard(1, 1);
        AstConcreteClafer optSrv = optionalModel.addChild("Server").withCard(0, 1);
        AstConcreteClafer optHosted = optSrv.addChild("hosted").refToUnique(optVm).withCard(2, 3);
        AstLocal v2 = Asts.local("v");
        AstLocal s2 = Asts.local("s");
        optionalModel.addConstraint(Asts.all(Asts.decl(v2, Asts.global(optVm)),
                Asts.lone(Asts.decl(s2, Asts.global(optSrv)),
                        Asts.in(v2, Asts.joinRef(Asts.join(s2, optHosted))))));
        Scope optSc = Scope.setScope(optVm, 1).setScope(optSrv, 1).setScope(optHosted, 1).toScope();
        Analyzer[] optAnalyzers = new Analyzer[]{
            new TypeAnalyzer(),
            new InverseAnalyzer(),
            new PartitionAnalyzer(),
            a -> a.setGlobalCardMap(Map.of(
                    optionalModel.getRoot(), new Card(1, 1),
                    optionalModel.getAbstractRoot(), new Card(0, 0),
                    optionalModel.getTypeRoot(), new Card(1, 3),
                    optVm, new Card(1, 1),
                    optSrv, new Card(0, 1),
                    optHosted, new Card(0, 1))),
            new ScopeAnalyzer(),
            new FormatAnalyzer(),
            new AbstractOffsetAnalyzer(),
            new OptimizerAnalyzer(),
            new PartialSolutionAnalyzer(),
            new TypeAnalyzer(),
            PartialIntAnalyzer::analyze,
            new SymmetryAnalyzer()
        };
        var optMap = AstCompiler.compile(optionalModel, optSc, new IrModule(), optAnalyzers, true);
        assertEquals(Format.TargetGroup, optMap.getAnalysis().getFormat(optHosted));
    }

    @Test(timeout = 60000)
    public void optionalTargetPartitionDoesNotEmitDuplicateInstances() throws Exception {
        String source = """
                //# OPTIONS --minint=-20 --maxint=20
                abstract V
                  w -> integer
                v0 : V
                  [ w = 1 ]
                v1 : V
                  [ w = 1 ]
                v2 : V ?
                S 1..2
                  h -> V 0..2
                  [ #h != 1 ]
                [ all x : V | one y : S | x in y.h.dref ]
                [ all disj a; b : S | !(lone (a.h.dref ** b.h.dref)) ]
                """;
        Compiled compiled = compile(source);
        IrModule module = new IrModule();
        var map = AstCompiler.compile(compiled.ast.model(), compiled.scope, module, true);
        assertEquals(Format.TargetGroup, map.getAnalysis().getFormat(findConcrete(compiled, "h")));

        Set<String> instances = enumerateChoco(compiled, ClaferOption.Default, true);
        assertEquals(1, instances.size());
        assertMatchesZ3AcrossOptions(source, true);
    }

    @Test(timeout = 10000)
    public void benchmarkVmPackingHostedMinimumServers() throws Exception {
        Compiled compiled = compile(VM_PACKING_HOSTED);
        ClaferOptimizer optimizer = ClaferCompiler.compile(
                compiled.ast.model(), compiled.scope, compiled.ast.objectives());
        optimizer.limitTime(5000);
        assertTrue("Expected optimal solution", optimizer.find());
        assertArrayEquals(new int[]{5}, optimizer.optimalValues());
        InstanceModel inst = optimizer.instance();

        Map<String, Integer> vmRam = new HashMap<>();
        Map<String, Integer> vmStorage = new HashMap<>();
        List<InstanceClafer> servers = new ArrayList<>();
        for (InstanceClafer top : inst.getTopClafers()) {
            String name = top.getType().getName();
            if (name.startsWith("vm")) {
                vmRam.put(name, (Integer) childByName(top, "VM__ram").getRef());
                vmStorage.put(name, (Integer) childByName(top, "VM__storage").getRef());
            } else if (name.startsWith("srv")) {
                servers.add(top);
            }
        }
        assertEquals(5, servers.size());
        assertEquals(11, vmRam.size());

        Set<String> seenVms = new HashSet<>();
        for (InstanceClafer srv : servers) {
            int capRam = (Integer) childByName(srv, "Server__ram").getRef();
            int capStorage = (Integer) childByName(srv, "Server__storage").getRef();
            int usedRam = 0;
            int usedStorage = 0;
            for (InstanceClafer child : srv.getChildren()) {
                if ("hosted".equals(child.getType().getName())) {
                    String vmName = ((InstanceClafer) child.getRef()).getType().getName();
                    assertTrue("VM hosted twice: " + vmName, seenVms.add(vmName));
                    usedRam += vmRam.get(vmName);
                    usedStorage += vmStorage.get(vmName);
                }
            }
            assertTrue("RAM exceeded on " + srv.getType().getName(), usedRam <= capRam);
            assertTrue("Storage exceeded on " + srv.getType().getName(), usedStorage <= capStorage);
        }
        assertEquals(vmRam.keySet(), seenVms);
    }

    @Test(timeout = 10000)
    public void benchmarkBackupHostedOptimize() throws Exception {
        Compiled compiled = compile(BACKUP_HOSTED);
        ClaferOptimizer optimizer = ClaferCompiler.compile(
                compiled.ast.model(), compiled.scope, compiled.ast.objectives());
        optimizer.limitTime(5000);
        assertTrue("Expected optimal solution", optimizer.find());
        assertArrayEquals(new int[]{5}, optimizer.optimalValues());
        InstanceModel inst = optimizer.instance();

        Map<String, Integer> fileSize = new HashMap<>();
        List<InstanceClafer> disks = new ArrayList<>();
        for (InstanceClafer top : inst.getTopClafers()) {
            String name = top.getType().getName();
            if (name.startsWith("file")) {
                fileSize.put(name, (Integer) childByName(top, "size").getRef());
            } else if (name.startsWith("disk")) {
                disks.add(top);
            }
        }
        assertEquals(5, disks.size());
        assertEquals(13, fileSize.size());

        Set<String> seenFiles = new HashSet<>();
        for (InstanceClafer disk : disks) {
            int cap = (Integer) childByName(disk, "capacity").getRef();
            int used = 0;
            for (InstanceClafer child : disk.getChildren()) {
                if ("stored".equals(child.getType().getName())) {
                    String fileName = ((InstanceClafer) child.getRef()).getType().getName();
                    assertTrue("File stored twice: " + fileName, seenFiles.add(fileName));
                    used += fileSize.get(fileName);
                }
            }
            assertTrue("Capacity exceeded on " + disk.getType().getName(), used <= cap);
        }
        assertEquals(fileSize.keySet(), seenFiles);
    }

    private static InstanceClafer childByName(InstanceClafer parent, String name) {
        for (InstanceClafer child : parent.getChildren()) {
            if (name.equals(child.getType().getName())) {
                return child;
            }
        }
        throw new AssertionError("Missing child " + name + " in " + parent);
    }

    private static int countExprs(IrModule module, Class<?> target) {
        int[] count = {0};
        var traverser = new org.clafer.ir.IrTraverser<Void>() {
            @Override
            public Void visit(IrTernary ir, Void a) {
                if (target.isInstance(ir)) count[0]++;
                return super.visit(ir, a);
            }

            @Override
            public Void visit(IrJoinRelation ir, Void a) {
                if (target.isInstance(ir)) count[0]++;
                return super.visit(ir, a);
            }
        };
        traverser.traverse(module, null);
        return count[0];
    }
}
