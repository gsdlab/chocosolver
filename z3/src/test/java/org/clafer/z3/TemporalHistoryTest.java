package org.clafer.z3;

import com.microsoft.z3.*;
import java.util.*;
import org.clafer.frontend.*;
import org.clafer.frontend.Ir.*;
import org.junit.Test;
import static org.junit.Assert.*;

/** Independent Boolean recurrence oracle: no calls into the encoder's temporal algorithms. */
public class TemporalHistoryTest {
    private static final SourceSpan S = SourceSpan.at(1, 1);
    private record Formula(TemporalOp op, Formula a, Formula b, String atom) {
        Exp ir() {
            return op == null ? new QuantifiedSet(S, org.clafer.frontend.Ir.Quantifier.SOME, new NameExp(S, atom))
                    : new Temporal(S, op, b == null ? List.of(a.ir()) : List.of(a.ir(), b.ir()));
        }
    }
    private static Formula atom(String name) { return new Formula(null, null, null, name); }
    private static Formula temporal(TemporalOp op, Formula a, Formula b) { return new Formula(op, a, b, null); }
    private static Formula random(Random random, int depth) {
        if (depth == 0 || random.nextInt(4) == 0) return atom(random.nextBoolean() ? "a" : "b");
        var op = TemporalOp.values()[random.nextInt(TemporalOp.values().length)];
        return temporal(op, random(random, depth - 1), op.arity() == 2 ? random(random, depth - 1) : null);
    }
    private static List<Formula> formulas() {
        var all = new ArrayList<Formula>();
        for (TemporalOp outer : TemporalOp.values()) for (TemporalOp inner : TemporalOp.values()) {
            Formula child = temporal(inner, atom("a"), inner.arity() == 2 ? atom("b") : null);
            all.add(temporal(outer, child, outer.arity() == 2 ? atom("b") : null));
        }
        var r = new Random(0xC1AFEF);
        for (int i = 0; i < 30; i++) all.add(random(r, 5));
        return all;
    }
    private static int physical(int time, int length, int loop) {
        return time < length ? time : loop + (time - loop) % (length - loop);
    }
    private static boolean[] oracle(Formula f, boolean[][] word, int loop, int horizon) {
        boolean[] result = new boolean[horizon];
        int length = word.length, period = length - loop;
        if (f.op() == null) {
            for (int t = 0; t < horizon; t++) {
                boolean[] state = word[physical(t, length, loop)];
                result[t] = state[0] && state[f.atom().equals("a") ? 1 : 2];
            }
            return result;
        }
        boolean[] a = oracle(f.a(), word, loop, horizon);
        boolean[] b = f.b() == null ? a : oracle(f.b(), word, loop, horizon);
        boolean past = Set.of(TemporalOp.PREVIOUS, TemporalOp.ONCE, TemporalOp.HISTORICALLY,
                TemporalOp.SINCE, TemporalOp.TRIGGERED).contains(f.op());
        if (past) {
            for (int t = 0; t < horizon; t++) {
                boolean p = word[physical(t, length, loop)][0];
                boolean before = t > 0 && result[t - 1];
                result[t] = switch (f.op()) {
                    case PREVIOUS -> t > 0 && word[physical(t - 1, length, loop)][0] && a[t - 1];
                    case ONCE -> p && (a[t] || before);
                    case HISTORICALLY -> !p || a[t] && (t == 0 || before);
                    case SINCE -> p && (b[t] || a[t] && before);
                    case TRIGGERED -> !p || b[t] && (a[t] || t == 0 || before);
                    default -> throw new AssertionError();
                };
            }
        } else {
            // Least/greatest fixed point over a generous periodic tail. This differs
            // from the encoder's witness enumeration and its minimal history depth.
            boolean greatest = f.op() == TemporalOp.G || f.op() == TemporalOp.W;
            Arrays.fill(result, greatest);
            boolean changed;
            do {
                changed = false;
                for (int t = horizon - 1; t >= 0; t--) {
                    int next = t + 1 == horizon ? horizon - period : t + 1;
                    boolean p = word[physical(t, length, loop)][0];
                    boolean value = switch (f.op()) {
                        case X -> !word[physical(next, length, loop)][0] || a[next];
                        case F -> !p || a[t] || result[next];
                        case G -> !p || a[t] && result[next];
                        case U, W -> !p || b[t] || a[t] && result[next];
                        default -> throw new AssertionError();
                    };
                    changed |= value != result[t]; result[t] = value;
                }
            } while (changed);
        }
        return result;
    }

    @Test public void everyShortWordAndLoopMatchesHistoryRecurrences() throws Exception {
        var input = ToIr.toIr("P ?\n  a ?\n  b ?\n  C ?\n");
        var lowering = new GuardedLowering();
        var core = lowering.lower(input, true);
        List<Formula> formulas = formulas();
        int depth = formulas.stream().mapToInt(f -> TemporalFormula.pastDepth(f.ir(), lowering)).max().orElseThrow();
        try (var ctx = new Context()) {
            for (int length = 1; length <= 3; length++) {
                List<SlotAllocator> frames = new ArrayList<>();
                for (int t = 0; t < length; t++) frames.add(new SlotAllocator(ctx, core, input.scopes().orElseThrow(),
                        Z3Options.DEFAULT, true, t, frames.isEmpty() ? null : frames.getFirst(), Set.of()));
                var self = frames.getFirst().slots.stream().filter(s -> s.declaration().name().text().equals("C")).findFirst().orElseThrow();
                var env = new ExpressionEncoder.Environment(self, Map.of());
                Expr<?>[] symbols = frames.stream().flatMap(f -> f.slots.stream()).map(SlotAllocator.Slot::alive).toArray(Expr<?>[]::new);
                for (int loop = 0; loop < length; loop++) {
                    var encoder = new TemporalFormula(ctx, frames, new NumericEncoding(ctx, 2), lowering, loop, depth);
                    var encoded = formulas.stream().map(f -> encoder.evaluate(f.ir(), env, 0, true).terms().getFirst().value()).toList();
                    for (int bits = 0; bits < 1 << (3 * length); bits++) {
                        boolean[][] word = new boolean[length][3];
                        for (int t = 0; t < length; t++) for (int v = 0; v < 3; v++) word[t][v] = (bits & (1 << (3 * t + v))) != 0;
                        List<Expr<?>> values = new ArrayList<>();
                        for (int t = 0; t < length; t++) for (var slot : frames.get(t).slots) {
                            boolean value = word[t][0] && switch (slot.declaration().name().text()) {
                                case "a" -> word[t][1]; case "b" -> word[t][2]; default -> true;
                            };
                            values.add(ctx.mkBool(value));
                        }
                        Expr<?>[] assignment = values.toArray(Expr<?>[]::new);
                        for (int i = 0; i < formulas.size(); i++) {
                            boolean expected = oracle(formulas.get(i), word, loop, 72)[0];
                            var actual = encoded.get(i).substitute(symbols, assignment).simplify();
                            assertTrue("Not concrete: " + actual, actual.isTrue() || actual.isFalse());
                            assertEquals("length=" + length + ", loop=" + loop + ", word=" + bits + ", formula=" + formulas.get(i),
                                    expected, actual.isTrue());
                        }
                    }
                }
            }
        }
    }
}
