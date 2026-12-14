package org.clafer.ir;

import gnu.trove.set.hash.TIntHashSet;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.junit.Test;
import static org.junit.Assert.*;

public class SolutionKeyTest {
    @Test public void matrixTranspositionsDoNotShareTheOldPolynomialHash() {
        var a = List.of(List.of(0, 1), List.of(2, 0));
        var b = List.of(List.of(0, 2), List.of(1, 0));
        assertEquals(a.hashCode(), b.hashCode());
        assertNotEquals(new SolutionKey(a).hashCode(), new SolutionKey(b).hashCode());
        assertNotEquals(new SolutionKey(a), new SolutionKey(b));
    }

    @Test public void nestedMatrixSnapshotsRetainEveryDistinctSolution() {
        Set<SolutionKey> values = new HashSet<>();
        Set<Integer> hashes = new HashSet<>();
        // All 3x3 matrices over {0,1,2}: the randomized sort test's shape,
        // without depending on its random generator or a wall-clock threshold.
        int count = 19683;
        for (int n = 0; n < count; n++) {
            var key = new SolutionKey(matrix(n));
            assertTrue(values.add(key));
            hashes.add(key.hashCode());
        }
        assertTrue("nested-list hashes should not collapse distinct positions", hashes.size() > count * 99 / 100);
        for (int n = count - 1; n >= 0; n--) assertTrue(values.remove(new SolutionKey(matrix(n))));
        assertTrue(values.isEmpty());
    }

    private static List<List<Integer>> matrix(int value) {
        List<List<Integer>> rows = new ArrayList<>();
        for (int row = 0; row < 3; row++) {
            List<Integer> cells = new ArrayList<>();
            for (int column = 0; column < 3; column++) {
                cells.add(value % 3);
                value /= 3;
            }
            rows.add(cells);
        }
        return rows;
    }

    @Test public void equalityStillChecksValuesEvenWhenHashesCollide() {
        // Equal String hashes deliberately force the slow equality path.
        var a = new SolutionKey(List.of("Aa"));
        var b = new SolutionKey(List.of("BB"));
        assertEquals(a.hashCode(), b.hashCode());
        Set<SolutionKey> values = new HashSet<>(List.of(a, b));
        assertEquals(2, values.size());
        assertTrue(values.remove(new SolutionKey(List.of("Aa"))));
        assertFalse(values.remove(new SolutionKey(List.of("Aa"))));
        assertTrue(values.remove(new SolutionKey(List.of("BB"))));
        assertTrue(values.isEmpty());
    }

    @Test public void setOrderAndListImplementationDoNotChangeEquality() {
        var a = new SolutionKey(List.of(new TIntHashSet(new int[]{1, 2, 3}), List.of(4, true)));
        var b = new SolutionKey(new ArrayList<>(List.of(new TIntHashSet(new int[]{3, 2, 1}),
                new ArrayList<>(List.of(4, true)))));
        assertEquals(a, b);
        assertEquals(a.hashCode(), b.hashCode());
        assertNotEquals(new SolutionKey(List.of(List.of(1), List.of(2))),
                new SolutionKey(List.of(List.of(1, 2))));
    }
}
