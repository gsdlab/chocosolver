package org.clafer.domain;

import java.util.stream.IntStream;
import org.junit.Test;
import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;

public class DomainAdditionTest {
    @Test(timeout = 10000) public void largeFragmentedSumRetainsEveryHoleInEitherOrder() {
        int[] sparse = IntStream.range(-10000, 10000).map(i -> 4 * i).toArray();
        int[] expected = IntStream.of(sparse).flatMap(i -> IntStream.of(i, i + 1)).toArray();
        Domain large = Domains.enumDomain(sparse);
        Domain small = Domains.boundDomain(0, 1);
        assertArrayEquals(expected, large.add(small).getValues());
        assertArrayEquals(expected, small.add(large).getValues());
    }

    @Test public void unevenFragmentedOperandsMatchExplicitPairwiseSums() {
        int[] left = {-17, -16, -9, -3, -2, 4, 11, 12, 13};
        int[] right = {-5, -4, 2, 3};
        int[] expected = IntStream.of(left).flatMap(x -> IntStream.of(right).map(y -> x + y))
                .distinct().sorted().toArray();
        Domain a = Domains.enumDomain(left), b = Domains.enumDomain(right);
        assertArrayEquals(expected, a.add(b).getValues());
        assertArrayEquals(expected, b.add(a).getValues());
        assertEquals(Domains.EmptyDomain, a.add(Domains.EmptyDomain));
        assertEquals(a.offset(-3), a.add(Domains.constantDomain(-3)));
    }
}
