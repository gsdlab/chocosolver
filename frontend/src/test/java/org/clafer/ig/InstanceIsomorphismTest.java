package org.clafer.ig;

import java.util.ArrayList;
import java.util.List;
import org.junit.Test;
import static org.junit.Assert.*;

public class InstanceIsomorphismTest {
    private static ClaferModel graph(int[] targets, int[] labels) {
        List<ClaferModel.Clafer> vertices = new ArrayList<>();
        for (int i = 0; i < targets.length; i++) {
            vertices.add(new ClaferModel.Clafer(new ClaferModel.Id("node", labels[i]), "node",
                    new ClaferModel.AliasValue(new ClaferModel.Id("node", labels[targets[i]])), List.of()));
        }
        return new ClaferModel(vertices);
    }

    @Test
    public void exactMatchingDistinguishesGraphsWithIdenticalRefinementColors() {
        int[] identity = {0, 1, 2, 3, 4, 5};
        int[] sixCycle = {1, 2, 3, 4, 5, 0};
        int[] twoTriangles = {1, 2, 0, 4, 5, 3};
        var seen = new InstanceIsomorphism(false);
        assertTrue(seen.add(graph(sixCycle, identity)));
        assertTrue(seen.add(graph(twoTriangles, identity)));
        assertFalse(seen.add(graph(sixCycle, new int[]{5, 3, 1, 4, 0, 2})));
        assertFalse(seen.add(graph(twoTriangles, new int[]{5, 3, 1, 4, 0, 2})));
        seen.clear();
        assertTrue(seen.add(graph(sixCycle, identity)));
    }

    @Test
    public void fixedIdentitiesPreserveExplicitAtomNames() {
        var seen = new InstanceIsomorphism(true);
        int[] targets = {0, 0};
        assertTrue(seen.add(graph(targets, new int[]{0, 1})));
        assertTrue(seen.add(graph(targets, new int[]{1, 0})));
        assertFalse(seen.add(graph(targets, new int[]{0, 1})));
    }

    @Test
    public void referenceValueKindsAndStringsAreExact() {
        var seen = new InstanceIsomorphism(false);
        for (ClaferModel.Value value : new ClaferModel.Value[]{null,
                new ClaferModel.IntValue(0), new ClaferModel.StringValue("0"),
                new ClaferModel.StringValue("reference"), new ClaferModel.StringValue("IntValue[value=0]"),
                new ClaferModel.StringValue("|parent0:[0]:\nabsent")}) {
            var model = new ClaferModel(List.of(new ClaferModel.Clafer(
                    new ClaferModel.Id("node", 0), "node", value, List.of())));
            assertTrue(seen.add(model));
            assertFalse(seen.add(model));
        }
    }
}
