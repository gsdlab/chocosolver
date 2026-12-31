package org.clafer.frontend;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import java.util.List;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Test;

/**
 * Tests surface syntax, {@link SyntaxPrinter} round-trips, explicit IR round-trips,
 * type rules, error diagnostics, and Alloy code generation for {@code inverse(r)},
 * {@code closure(r)}, and {@code rclosure(r)}.
 */
public class RelationalOperatorsTest {

    private static ToIr.Result compileOk(String source) {
        ToIr.Result r = ToIr.toIr(source);
        assertEquals(r.messages().toString(), List.of(), r.messages());
        return r;
    }

    private static String compileError(String source) {
        ToIr.Result r = ToIr.toIr(source);
        assertFalse("Expected compile error for:\n" + source, r.messages().isEmpty());
        return String.join("\n", r.messages());
    }

    @Test
    public void syntaxPrinterRoundTripsRelationalCalls() {
        String source = """
                abstract Person
                    friend -> Person *
                    [ all p : Person | p in this.inverse(friend) ]
                    [ some this.inverse(friend).friend ]
                    [ this not in this.closure(friend) ]
                    [ this in this.rclosure(friend) ]
                    [ some this.closure(friend ++ inverse(friend)) ]
                    [ #closure(Person.friend) >= 0 ]
                """;
        ClaferParser.Result first = ClaferParser.parse(source);
        assertEquals(first.diagnostics().toString(), List.of(), first.diagnostics());
        String printed = SyntaxPrinter.print(first.model());
        assertTrue(printed, printed.contains("inverse(friend)"));
        assertTrue(printed, printed.contains("closure(friend)"));
        assertTrue(printed, printed.contains("rclosure(friend)"));
        assertTrue(printed, printed.contains("closure(friend ++ inverse(friend))"));

        ClaferParser.Result second = ClaferParser.parse(printed, true);
        assertEquals(second.diagnostics().toString(), List.of(), second.diagnostics());
        assertEquals(printed, SyntaxPrinter.print(second.model()));
    }

    @Test
    public void explicitIrRoundTripsRelationalOperators() {
        String source = """
                abstract Node
                    succ -> Node ?
                A : Node
                B : Node
                [ B in A.closure(succ) ]
                [ A in B.inverse(succ) ]
                [ A in A.rclosure(succ) ]
                [ #closure(Node.succ) >= 1 ]
                """;
        ToIr.Result ir = compileOk(source);
        String explicit = ExplicitPrinter.print(ir.model());
        assertTrue(explicit, explicit.contains("^"));
        assertTrue(explicit, explicit.contains("~"));
        assertTrue(explicit, explicit.contains("*"));

        ExplicitParser.Result reparsed = ExplicitParser.parse(explicit);
        assertEquals(reparsed.diagnostics().toString(), List.of(), reparsed.diagnostics());
        assertEquals(explicit, ExplicitPrinter.print(reparsed.model()));
    }

    @Test
    public void relationalCallNamesAreNotReservedWords() {
        // Clafers named inverse, closure, and rclosure remain valid, including before a parenthesized expression.
        String source = """
                inverse ?
                closure ?
                rclosure ?
                x -> integer = 1
                [ inverse (x = 1) ]
                [ closure && rclosure ]
                """;
        compileOk(source);
    }

    @Test
    public void rejectsPrimitiveReferences() {
        String intErr = compileError("""
                abstract Person
                    age -> integer
                P : Person
                [ some P.inverse(age) ]
                """);
        assertTrue(intErr, intErr.contains("primitive reference"));

        String strErr = compileError("""
                abstract Person
                    name -> string
                P : Person
                [ some P.closure(name) ]
                """);
        assertTrue(strErr, strErr.contains("primitive reference"));

        String bvErr = compileError("""
                abstract Reg
                    bits -> bv8
                R : Reg
                [ some R.rclosure(bits) ]
                """);
        assertTrue(bvErr, bvErr.contains("primitive reference"));
    }

    @Test
    public void rejectsNonRelationsAndTopLevelClafers() {
        String topErr = compileError("""
                abstract Person
                P : Person
                [ some P.inverse(Person) ]
                """);
        assertTrue(topErr, topErr.contains("not a binary relation"));

        String topRefErr = compileError("""
                abstract Node -> Node ?
                A : Node
                [ some A.closure(Node) ]
                """);
        assertTrue(topRefErr, topRefErr.contains("Node.dref"));

        String litErr = compileError("""
                A
                [ some inverse(1) ]
                """);
        assertTrue(litErr, litErr.contains("binary relation"));

        String localErr = compileError("""
                abstract Person
                P : Person
                [ all x : Person | some x.inverse(x) ]
                """);
        assertTrue(localErr, localErr.contains("not a binary relation"));
    }

    @Test
    public void rejectsIncompatibleClosureDomainAndRange() {
        String err1 = compileError("""
                abstract Service
                    machine -> Machine
                abstract Machine
                S : Service
                M : Machine
                [ M in S.closure(Service.machine) ]
                """);
        assertTrue(err1, err1.contains("compatible domain and range"));

        String err2 = compileError("""
                abstract Service
                    machine -> Machine
                abstract Machine
                S : Service
                M : Machine
                [ M in S.rclosure(Service.machine) ]
                """);
        assertTrue(err2, err2.contains("compatible domain and range"));
    }

    @Test
    public void rejectsWrongArityAmbiguousRelationAndSetRelationMismatch() {
        String arityErr = compileError("""
                abstract Node
                    a -> Node ?
                    b -> Node ?
                N : Node
                [ some N.closure(a, b) ]
                """);
        assertTrue(arityErr, arityErr.contains("1 argument") && arityErr.contains("++"));

        String ambErr = compileError("""
                abstract Service
                    host -> Machine
                abstract Task
                    host -> Machine
                abstract Machine
                S : Service
                T : Task
                M : Machine
                [ some M.inverse(host) ]
                """);
        assertTrue(ambErr, ambErr.contains("ambiguous") && ambErr.contains("Service.host")
                && ambErr.contains("Task.host"));

        String setRelErr = compileError("""
                abstract Person
                    friend -> Person *
                A : Person
                [ A in closure(Person.friend) ]
                """);
        assertTrue(setRelErr, setRelErr.contains("binary relation"));

        String joinErr = compileError("""
                abstract Person
                    friend -> Person *
                Car
                P : Person
                [ some Car.closure(Person.friend) ]
                """);
        assertTrue(joinErr, joinErr.contains("Cannot join"));

        // Regression (#315 review blocker 4): `<:` binds looser than `++`, so unparenthesized
        // `N1 <: succ ++ N2 <: succ` parses as `(N1 <: (succ ++ N2)) <: succ` and must be rejected.
        String precErr = compileError("""
                abstract Node
                    succ -> Node *
                N1 : Node
                N2 : Node
                N3 : Node
                [ N3 in N2.closure(N1 <: succ ++ N2 <: succ) ]
                """);
        assertTrue(precErr, precErr.contains("parenthesize") && precErr.contains("'<:'"));

        String mixedPrecErr = compileError("""
                abstract Node
                    succ -> Node *
                N1 : Node
                N2 : Node
                N3 : Node
                [ N3 in N2.closure(succ :> N1 ++ N2 <: succ) ]
                """);
        assertTrue(mixedPrecErr, mixedPrecErr.contains("parenthesize") && mixedPrecErr.contains("'<:'"));

        // Disjoint subclafer domains must be rejected by the resolver for relation `--`, `**`, `<:`, and joins.
        String disjointInterErr = compileError("""
                abstract Node
                N1 : Node
                    s1 -> Node *
                N2 : Node
                    s2 -> Node *
                [ some N1.closure(s1 ** s2) ]
                """);
        assertTrue(disjointInterErr, disjointInterErr.contains("compatible domain and range"));

        String disjointDiffErr = compileError("""
                abstract Node
                N1 : Node
                    s1 -> Node *
                N2 : Node
                    s2 -> Node *
                [ some N1.closure(s1 -- s2) ]
                """);
        assertTrue(disjointDiffErr, disjointDiffErr.contains("compatible domain and range"));

        String disjointDomErr = compileError("""
                abstract Node
                N1 : Node
                    s1 -> Node *
                N2 : Node
                [ some N1.closure(N2 <: s1) ]
                """);
        assertTrue(disjointDomErr, disjointDomErr.contains("Cannot restrict domain"));

        String disjointJoinErr = compileError("""
                abstract Node
                    t -> N3 ?
                N1 : Node
                N3 : Node
                [ some N1.inverse(t) ]
                """);
        assertTrue(disjointJoinErr, disjointJoinErr.contains("Cannot join"));
    }

    @Test
    public void alloyGeneratorTranslatesStaticAndTemporalRelationalOperators() throws Exception {
        String staticModel = """
                abstract Node
                    succ -> Node ?
                A : Node
                B : Node
                [ B in A.closure(succ) ]
                [ A in B.inverse(succ) ]
                [ A in A.rclosure(succ) ]
                """;
        ToIr.Result staticIr = compileOk(staticModel);
        String staticAls = AlloyGenerator.generate(staticIr.model(), Map.of(), 4, false, false);
        assertTrue(staticAls, staticAls.contains("~("));
        assertTrue(staticAls, staticAls.contains("^("));
        assertTrue(staticAls, staticAls.contains("<: iden"));

        String temporalModel = """
                abstract final Node
                    succ -> Node ?
                A : Node
                B : Node
                [ initially (no A.closure(succ)) ]
                [ eventually (B in A.closure(succ) && A in B.inverse(succ) && A in A.rclosure(succ)) ]
                """;
        ToIr.Result temporalIr = compileOk(temporalModel);
        String temporalAls = AlloyGenerator.generate(temporalIr.model(), Map.of(), 4, false, false);
        assertTrue(temporalAls, temporalAls.contains("~("));
        assertTrue(temporalAls, temporalAls.contains("^("));
        assertTrue(temporalAls, temporalAls.contains("<: iden"));
    }
}
