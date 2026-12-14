package org.clafer.domain;

import java.util.stream.IntStream;
import org.junit.Test;
import org.clafer.common.IntegerRangeException;
import static org.junit.Assert.assertThrows;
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

    @Test public void wideSumsKeepTheirBoundsWithoutWrapping() {
        Domain term = Domains.boundDomain(-100000001, 100000000);
        Domain sum = Domains.constantDomain(0);
        for (int i = 0; i < 21; i++) sum = sum.add(term);
        assertEquals(-2100000021, sum.getLowBound());
        assertEquals(2100000000, sum.getHighBound());
        Domain wide = sum;
        assertThrows(IntegerRangeException.class, () -> wide.add(term));
        assertThrows(IntegerRangeException.class, () -> term.add(wide));
    }

    @Test public void additionRejectsOverflowAtBothEndsAndInOffsets() {
        assertThrows(IntegerRangeException.class, () ->
                Domains.boundDomain(1000000000, 1100000000).add(Domains.boundDomain(1, 1100000000)));
        assertThrows(IntegerRangeException.class, () ->
                Domains.boundDomain(-1100000000, -1000000000).add(Domains.boundDomain(-1100000000, -1)));
        assertThrows(IntegerRangeException.class, () ->
                Domains.constantDomain(Integer.MAX_VALUE - 1).offset(1));
        assertThrows(IntegerRangeException.class, () ->
                Domains.constantDomain(Integer.MIN_VALUE).offset(-1));
        assertEquals(Domains.EmptyDomain, Domains.EmptyDomain.offset(Integer.MAX_VALUE));
        assertEquals(Domains.enumDomain(0, 2),
                Domains.enumDomain(Integer.MIN_VALUE, Integer.MIN_VALUE + 2).offset(2147483648L));
        assertEquals(Domains.constantDomain(Integer.MIN_VALUE),
                Domains.constantDomain(Integer.MIN_VALUE + 1).offset(-1));
    }
}
