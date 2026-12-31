package org.clafer.frontend;

import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class IndexFoldTest {
    private static void compiles(String source) {
        var parsed = ClaferParser.parse(source);
        assertEquals(source, List.of(), parsed.diagnostics());
        String printed = SyntaxPrinter.print(parsed.model());
        var roundTrip = ClaferParser.parse(printed, true);
        assertEquals(printed, List.of(), roundTrip.diagnostics());
        assertEquals(printed, SyntaxPrinter.print(roundTrip.model()));
        var ir = ToIr.toIr(source);
        assertEquals(source, List.of(), ir.messages());
        String explicit = ExplicitPrinter.print(ir.model(), false);
        assertEquals(explicit, List.of(), ToIr.toIr(explicit).messages());
    }

    @Test public void nestedDependentRangesAndTemplateParameters() {
        compiles("""
                abstract Grid<N>
                  c[N][N] ?
                  [ all i in 0..N-1 | some j in (i + 1)..N-1 | c[i][j] ]
                g : Grid<3>
                for i in 0..2
                  [ some j in 0..i | g.c[i][j] ]
                [ (sum i in -2..2 | i * i) = 10 ]
                [ (sum i in 1..3 | (sum j in 1..i | j)) = 10 ]
                """);
    }

    @Test public void emptyRangesSkipTheirBodiesAndBindersShadowLexically() {
        compiles("""
                A
                c[2] ?
                [ all i in 2..1 | missing[i] ]
                [ !(some i in 2..1 | missing[i]) ]
                [ (sum i in 2..1 | missing[i]) = 0 ]
                for i in 0..1
                  [ all i in i..i | c[i] ]
                  [ all j in 0..1 | some j : A | j = A ]
                  [ all j in 0..1 | let j = A in j = A ]
                """);
    }

    @Test public void existingQuantifiersAndAggregatesRemainDistinct() {
        compiles("A 2\n[ some a : A | a = A ]\n[ sum a : A where some a | 1 = 2 ]\n"
                + "[ some A ]\n[ sum i in 0..2 | 1 = 3 ]\n");
        // Unary `sum` followed by membership `in` must not be captured by index-fold lookahead,
        // and SyntaxPrinter's parenthesized round-trip must re-parse cleanly (#308 review).
        compiles("x -> integer\nxs -> integer 2\n[ sum xs in x ]\n[ (sum xs) in x ]\n");
        // A later `..` in the same expression must not trick lookahead into reading `sum xs in` as a fold.
        compiles("x -> integer\nxs -> integer 2\nc[3] ?\n[ sum xs in x && all i in 0..2 | c[i] ]\n");
    }

    @Test public void repeatedUnarySumMembershipDoesNotBacktrackExponentially() {
        StringBuilder conjuncts = new StringBuilder("x -> integer\nxs -> integer 2\n[ ");
        for (int i = 0; i < 24; i++) {
            if (i > 0) conjuncts.append(" && ");
            conjuncts.append("sum xs in x");
        }
        conjuncts.append(" ]\n");

        StringBuilder nested = new StringBuilder("x -> integer\nxs -> integer 2\n[ ");
        for (int i = 0; i < 24; i++) nested.append("(sum xs in ");
        nested.append("x");
        for (int i = 0; i < 24; i++) nested.append(")");
        nested.append(" ]\n");

        long startNanos = System.nanoTime();
        var parsedConjuncts = ClaferParser.parse(conjuncts.toString());
        assertEquals(List.of(), parsedConjuncts.diagnostics());
        var parsedNested = ClaferParser.parse(nested.toString());
        assertEquals(List.of(), parsedNested.diagnostics());
        long elapsedMs = (System.nanoTime() - startNanos) / 1_000_000L;
        assertTrue("expected memoized lookahead to parse in < 5000 ms, took " + elapsedMs + " ms",
                elapsedMs < 5_000L);
    }

    @Test public void boundsMustBeStaticAndExpansionIsBounded() {
        for (String source : List.of("n -> integer\n[ all i in 0..n | i = i ]\n",
                "[ all i in 0..100000 | i = i ]\n",
                "[ all i in 0..400 | all j in 0..400 | i = j ]\n",
                "[ all this in 0..1 | this = 0 ]\n",
                "[ all i in 0..1.5 | i = 0 ]\n")) {
            assertFalse(source, ToIr.toIr(source).messages().isEmpty());
        }
    }

    @Test public void longEndpointDoesNotOverflowTheLoop() {
        compiles("[ all i in 9223372036854775807..9223372036854775807 | i = i ]\n");
    }
}
