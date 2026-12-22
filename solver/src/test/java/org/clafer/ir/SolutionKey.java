package org.clafer.ir;

import java.util.List;
import java.util.Objects;

/** An immutable solution snapshot with a hash that distinguishes nested positions. */
final class SolutionKey {
    private final Object value;
    private final int hash;

    SolutionKey(Object value) {
        this.value = value;
        this.hash = hash(value);
    }

    private static int hash(Object value) {
        if (!(value instanceof List<?> list)) return Objects.hashCode(value);
        int hash = 1;
        for (Object element : list) hash = 31 * hash + hash(element);
        // List.hashCode's polynomial gives matrix entries on the same anti-diagonal
        // the same weight. Mix at each list boundary to break those collisions.
        hash ^= hash >>> 16;
        hash *= 0x85ebca6b;
        hash ^= hash >>> 13;
        hash *= 0xc2b2ae35;
        return hash ^ (hash >>> 16);
    }

    @Override public int hashCode() {
        return hash;
    }

    @Override public boolean equals(Object other) {
        return other instanceof SolutionKey key && Objects.equals(value, key.value);
    }

    @Override public String toString() {
        return String.valueOf(value);
    }
}
