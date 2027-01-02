package org.clafer.frontend;

import java.math.BigInteger;
import java.nio.file.*;
import java.util.*;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.compiler.ClaferOption;
import org.clafer.compiler.ReachedLimitException;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstException;
import org.clafer.ast.analysis.InsufficientScopeException;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.z3.*;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;
import static org.junit.Assume.assumeTrue;
import static org.clafer.frontend.Ir.*;

/** Feasibility and independent witness validation on the shared static fragment. */
@RunWith(Parameterized.class)
public class Z3StaticConformanceTest {
    @Parameterized.Parameter public Path file;
    @Parameterized.Parameters(name = "{0}") public static List<Object[]> files() throws Exception {
        Path directory = Path.of(System.getProperty("clafer.dir", "../../clafer"), "test/positive");
        if (!Files.isDirectory(directory)) return List.of();
        try (var files = Files.list(directory)) {
            return files.filter(p -> p.toString().endsWith(".cfr") && !p.toString().endsWith(".des.cfr")
                    && !p.toString().endsWith(".core.cfr")).sorted().map(p -> new Object[]{p}).toList();
        }
    }
    private static final SourceSpan S = SourceSpan.at(1, 1);
    private static Exp bin(BinaryOp op, Exp a, Exp b) { return new Binary(S, op, List.of(a, b)); }
    private static Exp name(String uid) { return new NameExp(S, uid); }
    private static ToIr.Result model(ToIr.Result source, Ir.Model model) {
        return new ToIr.Result(model, source.diagnostics(), source.errors(), source.scopes(), source.files(), source.names());
    }
    private static boolean temporal(Node node) {
        return node instanceof Temporal || node instanceof Anchor || node instanceof Pattern || node instanceof Transition
                || Core.children(node).stream().anyMatch(Z3StaticConformanceTest::temporal);
    }
    private static void declarations(List<Element> elements, Map<String, ClaferDecl> out) {
        for (Element e : elements) if (e instanceof ClaferDecl d) { out.put(d.name().text(), d); declarations(d.elements(), out); }
    }

    private void trace(String stage) {
        if (Boolean.getBoolean("z3.conformance.verbose")) System.out.println(file.getFileName() + ": " + stage);
    }
    @Test(timeout = 120000) public void agreesOnSatisfiabilityAndDecodedWitness() throws Exception {
        trace("frontend");
        ToIr.Result read = ToIr.read(file.toString());
        assertEquals(file + ": " + read.messages(), List.of(), read.messages());
        assumeTrue("Temporal solving belongs to phase 4", read.model().options().traceLength().isEmpty() && !temporal(read.model()));
        // Objectives are deliberately erased for this feasibility comparison, never optimized here.
        var m = read.model();
        read = model(read, new Ir.Model(m.span(), m.options(), m.elements(), List.of(), List.of()));
        var choco = ToAst.toAst(read.model());
        if (!choco.diagnostics().isEmpty()) assertTrue(choco.diagnostics().toString(),
                choco.diagnostics().stream().allMatch(d -> d.message().contains("does not solve real")
                        || d.message().contains("does not solve double")));
        assumeTrue("Choco-solver does not implement real/double", choco.diagnostics().isEmpty());
        var scopes = read.scopes().orElseThrow();
        var scope = ScopeFile.parse(scopes.scopeFile(), "conformance.cfr-scope").applyTo(Scope.builder().toScope(), choco.model());
        trace("Choco-solver feasibility");
        boolean expected;
        try {
            var search = ClaferCompiler.compile(choco.model(), scope);
            search.limitTime(10000);
            expected = search.find();
            assertFalse("Choco-solver comparison was inconclusive", search.getInternalSolver().isStopCriterionMet());
        } catch (InsufficientScopeException e) {
            expected = false;
        } catch (AstException e) {
            if (!e.getMessage().startsWith("Cannot satisfy the cycle")) throw e;
            expected = false;
        }
        var options = new Z3Options(Map.of(), BigInteger.valueOf(scopes.intLow()), BigInteger.valueOf(scopes.intHigh()),
                10000, 0, 10000, true, false);
        trace("Z3 feasibility");
        try (var z3 = new Z3Backend(read, options)) {
            var solution = z3.nextInstance();
            assertEquals(file.toString(), expected, solution != null);
            if (solution != null) {
                trace("witness validation");
                Ir.Model pinned = pin(read.model(), solution.model());
                var candidate = ToAst.toAst(pinned);
                assertEquals(candidate.diagnostics().toString(), List.of(), candidate.diagnostics());
                var candidateScope = ScopeFile.parse(scopes.scopeFile(), "candidate.cfr-scope")
                        .applyTo(Scope.builder().toScope(), candidate.model());
                boolean valid = validWitness(candidate.model(), candidateScope);
                assertTrue("Decoded Z3 witness violates Choco-solver constraints: " + solution, valid);
            }
        }
    }

    static boolean validWitness(AstModel model, Scope scope) {
        // Choose the witness-to-atom bijection before exploring source references.
        // All source and pinning constraints remain in force.
        Set<AstClafer> selectors = new LinkedHashSet<>();
        model.getChildren().stream().filter(c -> c.getName().startsWith("$z3_witness_"))
                .forEach(selectors::add);
        // Named witness selectors can interact badly with full symmetry ordering;
        // basic symmetry can in turn be costly on dense reference graphs. Try both
        // search strategies within the existing total witness budget. Neither drops
        // a source or pinning constraint, and a timeout never counts as agreement.
        var strategies = List.of(ClaferOption.Default, ClaferOption.Default.basicSymmetryBreaking());
        for (int i = 0; i < strategies.size(); i++) {
            var checker = ClaferCompiler.compile(model, scope, strategies.get(i).setBranchingPriority(selectors));
            checker.limitTime(i == 0 ? 10000 : 50000);
            try { return checker.find(); }
            catch (ReachedLimitException timeout) { if (i == strategies.size() - 1) throw timeout; }
        }
        throw new AssertionError("No witness strategy executed");
    }

    /** Pins the entire decoded tree without depending on either solver's atom numbering. */
    static Ir.Model pin(Ir.Model model, ClaferModel instance) {
        Map<String, ClaferDecl> declarations = new LinkedHashMap<>(); declarations(model.elements(), declarations);
        List<Clafer> objects = instance.traverse();
        Map<Id, Exp> locals = new HashMap<>();
        List<Element> elements = new ArrayList<>(model.elements());
        for (int i = 0; i < objects.size(); i++) {
            Clafer c = objects.get(i);
            String uid = "$z3_witness_" + i;
            assertFalse(declarations.containsKey(uid));
            locals.put(c.id(), new Dref(S, name(uid)));
            // A reference is a symbolic object selector, avoiding exponential expansion
            // of one existential binder per object while permitting every atom renaming.
            elements.add(new ClaferDecl(S, false, List.of(), new Card(S, 0, Card.Unbounded), new Name(S, uid),
                    Optional.empty(), Optional.of(new RefDecl(S, true, new Name(S, c.uid()))), new Card(S, 1, 1),
                    Optional.empty(), Optional.empty(), List.of(), Optional.empty()));
        }
        List<Exp> clauses = new ArrayList<>();
        for (ClaferDecl type : declarations.values()) {
            if (type.isAbstract()) continue;
            List<Clafer> typed = objects.stream().filter(c -> c.uid().equals(type.name().text())).toList();
            clauses.add(bin(BinaryOp.EQ, new Unary(S, UnaryOp.CARD, name(type.name().text())), new IntLit(S, typed.size())));
            for (int i = 0; i < typed.size(); i++) for (int j = i + 1; j < typed.size(); j++)
                clauses.add(bin(BinaryOp.NE, locals.get(typed.get(i).id()), locals.get(typed.get(j).id())));
        }
        for (Clafer c : objects) {
            Exp local = locals.get(c.id());
            for (Clafer child : c.children()) clauses.add(bin(BinaryOp.EQ, new ParentOf(S, locals.get(child.id())), local));
            if (c.value() != null) {
                Exp value = switch (c.value()) {
                    case BigIntValue i -> new IntLit(S, i.value().longValueExact());
                    case IntValue i -> new IntLit(S, i.value());
                    case DecimalValue d -> new DecimalLit(S, d.text());
                    case StringValue s -> new StringLit(S, "\"" + s.value().replace("\\", "\\\\").replace("\"", "\\\"")
                            .replace("\n", "\\n").replace("\t", "\\t") + "\"");
                    case AliasValue a -> locals.get(a.alias());
                    default -> throw new AssertionError("Not a shared primitive: " + c.value());
                };
                clauses.add(bin(BinaryOp.EQ, new Dref(S, local), value));
            }
        }
        Exp body = clauses.isEmpty() ? bin(BinaryOp.EQ, new IntLit(S, 1), new IntLit(S, 1))
                : clauses.size() == 1 ? clauses.getFirst() : new Binary(S, BinaryOp.AND, clauses);
        elements.add(new Constraint(S, body, Optional.empty()));
        return new Ir.Model(model.span(), model.options(), elements, List.of(), List.of());
    }
}
