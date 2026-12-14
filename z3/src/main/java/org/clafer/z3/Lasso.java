package org.clafer.z3;

import java.util.List;

/** Unique shortest prefix and primitive cycle of an ultimately periodic word. */
record Lasso<T>(List<T> states, int loop) {
    Lasso { states = List.copyOf(states); }

    static <T> Lasso<T> canonical(List<T> states, int loop) {
        if (loop < 0 || loop >= states.size()) throw new IllegalArgumentException("Invalid lasso loop");
        int cycle = states.size() - loop;
        int period = cycle;
        for (int candidate = 1; candidate < cycle; candidate++) {
            if (cycle % candidate != 0) continue;
            boolean repeats = true;
            for (int i = loop + candidate; i < states.size() && repeats; i++)
                repeats = states.get(i).equals(states.get(loop + (i - loop) % candidate));
            if (repeats) { period = candidate; break; }
        }
        // A repeated state by itself is not enough: the entire periodic suffix
        // must agree. This preserves transient visits with different futures.
        int prefix = loop;
        while (prefix > 0 && states.get(prefix - 1).equals(states.get(prefix - 1 + period))) prefix--;
        return new Lasso<>(states.subList(0, prefix + period), prefix);
    }
}
