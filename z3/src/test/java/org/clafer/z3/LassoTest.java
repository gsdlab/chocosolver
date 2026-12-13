package org.clafer.z3;

import java.util.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class LassoTest {
    private record Word(List<Integer> states, int loop) {
        int at(int time) { return states.get(time < states.size() ? time
                : loop + (time - loop) % (states.size() - loop)); }
    }
    @Test public void canonicalEqualityMatchesIndependentInfiniteWordComparison() {
        List<Word> words = new ArrayList<>();
        for (int length = 1; length <= 5; length++) for (int bits = 0; bits < 1 << length; bits++) {
            List<Integer> states = new ArrayList<>();
            for (int t = 0; t < length; t++) states.add((bits >> t) & 1);
            for (int loop = 0; loop < length; loop++) words.add(new Word(states, loop));
        }
        for (Word a : words) for (Word b : words) {
            boolean same = true;
            // Past both prefixes, the pair repeats within the product of cycle lengths.
            int bound = Math.max(a.loop, b.loop) + (a.states.size() - a.loop) * (b.states.size() - b.loop);
            for (int t = 0; t < bound; t++) if (a.at(t) != b.at(t)) { same = false; break; }
            assertEquals(a + " / " + b, same, Lasso.canonical(a.states, a.loop).equals(Lasso.canonical(b.states, b.loop)));
        }
    }
    @Test public void repeatedStatesCanHaveDifferentFutures() {
        assertNotEquals(Lasso.canonical(List.of(1, 0, 1), 2), Lasso.canonical(List.of(1, 0, 1), 1));
        assertEquals(Lasso.canonical(List.of(1, 0), 0), Lasso.canonical(List.of(1, 0, 1), 1));
    }
}
