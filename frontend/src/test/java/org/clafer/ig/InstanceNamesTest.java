package org.clafer.ig;

import java.util.*;
import org.junit.Test;
import static org.junit.Assert.*;
import org.clafer.ig.ClaferModel.*;
import org.clafer.ig.InstanceNames.Declaration;

public class InstanceNamesTest {
    private static Declaration d(String uid, String ident, String parent, String sup, boolean abs, int high) {
        return new Declaration(uid, ident, parent, sup, abs, high, false);
    }
    private static Declaration d(String uid, String parent, int high) {
        return d(uid, uid, parent, null, false, high);
    }
    private static Sugarer.Naming naming(Declaration... declarations) {
        Map<String, Sugarer.ClaferInfo> infos = new HashMap<>();
        for (Declaration d : declarations) infos.put(d.uid(), new Sugarer.ClaferInfo(d.ident(), d.superUid(), null));
        return new Sugarer.Naming(infos, s -> s, false, false, Map.of(), new InstanceNames.Schema(List.of(declarations)));
    }
    private static Clafer c(String uid, int id, Value value, Clafer... children) {
        return new Clafer(new Id(uid, id), uid, value, List.of(children));
    }
    private static ClaferModel model(Clafer... nodes) { return new ClaferModel(List.of(nodes)); }
    private static Clafer find(ClaferModel model, String uid) {
        return model.traverse().stream().filter(c -> c.uid().equals(uid)).findFirst().orElseThrow();
    }

    @Test public void optionalInheritedBranchDoesNotRenameExistingProperty() {
        var names = naming(d("Feature", "Feature", null, null, true, -1), d("cost", "Feature", 1),
                d("Rack", "Rack", null, "Feature", false, 1), d("Bell", "Bell", null, "Feature", false, 1));
        var first = Sugarer.sugarInstance(names, model(c("Rack", 0, null, c("cost", 9, new IntValue(34)))));
        var next = Sugarer.sugarInstance(names, model(c("Rack", 3, null, c("cost", 0, new IntValue(35))),
                c("Bell", 0, null, c("cost", 1, new IntValue(4)))));
        assertEquals("Rack__cost", find(first, "cost").name());
        assertEquals("Rack__cost", find(next, "cost").name());
        assertEquals("Rack\n  cost -> 34\n", first.toString());
        assertTrue(SolutionView.showSolutionDiff(s -> s, 2, new Solution.Instance(first), new Solution.Instance(next))
                .contains("~   Rack__cost -> 35"));
    }

    @Test public void siblingNumbersAreLocalAndReservedWhenOnlyOneExists() {
        var names = naming(d("box", null, 2), d("wheel", "box", 2), d("cost", "wheel", 1));
        var shown = Sugarer.sugarInstance(names, model(c("box", 6, null,
                c("wheel", 90, null, c("cost", 91, new IntValue(2)))),
                c("box", 8, null, c("wheel", 100, null, c("cost", 101, new IntValue(3))))));
        var costs = shown.traverse().stream().filter(c -> c.uid().equals("cost")).map(Clafer::name).toList();
        assertEquals(List.of("box$1__wheel$1__cost", "box$2__wheel$1__cost"), costs);
        assertEquals("wheel$1", find(shown, "wheel").localName());
    }

    @Test public void traceReplacementReappearanceAndForkPreserveNames() {
        var names = naming(d("x", null, 1));
        var original = List.of(model(c("x", 9, new IntValue(1))), model(), model(c("x", 2, new IntValue(2))),
                model(c("x", 9, new IntValue(3))));
        var shown = Sugarer.sugarStates(names, original);
        assertEquals("x$1", find(shown.get(0), "x").name());
        assertEquals("x$2", find(shown.get(2), "x").name());
        assertEquals("x$1", find(shown.get(3), "x").name());
        var fork = Sugarer.sugarStates(names, List.of(original.get(0), original.get(1), model(c("x", 0, new IntValue(7)))));
        assertEquals(shown.get(0), fork.get(0));
        assertEquals("x$2", find(fork.get(2), "x").name());
    }

    @Test public void referenceCyclesAndDeclarationMetadataRemainSeparate() {
        var names = naming(d("left", null, 1), d("right", null, 1),
                d("leftRef", "r", "left", null, false, 1), d("rightRef", "r", "right", null, false, 1));
        var raw = model(c("left", 0, null, c("leftRef", 0, new AliasValue(new Id("right", 0)))),
                c("right", 0, null, c("rightRef", 0, new AliasValue(new Id("left", 0)))));
        var shown = Sugarer.sugarInstance(names, raw);
        assertEquals("left__r", find(shown, "leftRef").name());
        assertEquals(new AliasValue(new Id("right", 0)), find(shown, "leftRef").value());
        String json = JsonGenerator.generateJSON(shown, uid -> new JsonGenerator.Info(uid, null, null, 1, 1));
        assertTrue(json.contains("\"uid\":\"left__r\",\"declarationUid\":\"leftRef\""));
        assertEquals(raw.topLevel().getFirst().id(), shown.topLevel().getFirst().identity());
    }

    @Test public void recursiveContainmentNeedsNoSchemaUnrolling() {
        var names = naming(d("Node", "Node", null, null, true, -1),
                d("rootNode", "rootNode", null, "Node", false, 1),
                d("child", "child", "Node", "Node", false, 1), d("cost", "Node", 1));
        var shown = Sugarer.sugarInstance(names, model(c("rootNode", 0, null,
                c("cost", 0, new IntValue(1)), c("child", 0, null, c("cost", 1, new IntValue(2))))));
        var costs = shown.traverse().stream().filter(c -> c.uid().equals("cost")).map(Clafer::name).toList();
        assertEquals(List.of("rootNode__cost", "rootNode__child__cost"), costs);
    }

    @Test public void authoredDelimitersCannotCollideWithPathsOrOrdinals() {
        var names = naming(d("a", null, 1), d("b", "a", 1), d("a__b", null, 1), d("a$1", null, 1));
        var shown = Sugarer.sugarInstance(names, model(c("a", 0, null, c("b", 0, null)),
                c("a__b", 0, null), c("a$1", 0, null)));
        assertEquals("a%5F%5Fb", find(shown, "a__b").name());
        assertEquals("a%241", find(shown, "a$1").name());
        assertEquals("total_cost", InstanceNames.escape("total_cost"));
        assertEquals("%5Fa%5F", InstanceNames.escape("_a_"));
    }

    @Test public void stringValuesAreNotParsedAsInstanceNamesInDiffs() {
        var names = naming(d("x", null, 2));
        var before = Sugarer.sugarInstance(names, model(c("x", 0, new StringValue("price$1"))));
        var after = Sugarer.sugarInstance(names, model(c("x", 0, new StringValue("price$2"))));
        String diff = SolutionView.showSolutionDiff(s -> s, 2, new Solution.Instance(before), new Solution.Instance(after));
        assertTrue(diff.contains("- x$1 -> price$1"));
        assertTrue(diff.contains("+ x$1 -> price$2"));
        assertFalse(diff.contains("~"));
    }

    @Test public void parentChangeAcrossAbsenceIsRejected() {
        var names = naming(d("p", null, 2), d("x", "p", 1));
        assertThrows(IllegalStateException.class, () -> Sugarer.sugarStates(names, List.of(
                model(c("p", 0, null, c("x", 0, null))), model(), model(c("p", 1, null, c("x", 0, null))))));
    }
    @Test public void anonymousDiffPreservesContainmentAndReferenceCorrelations() {
        var names = naming(d("box", null, 2), d("x", "box", 1), d("y", "box", 1), d("r", null, 1));
        var before = Sugarer.sugarInstance(names, model(
                c("box", 0, null, c("x", 0, new IntValue(1)), c("y", 0, new IntValue(1))),
                c("box", 1, null, c("x", 1, new IntValue(2)), c("y", 1, new IntValue(2))),
                c("r", 0, new AliasValue(new Id("box", 0)))));
        var after = Sugarer.sugarInstance(names, model(
                c("box", 0, null, c("x", 0, new IntValue(1)), c("y", 0, new IntValue(2))),
                c("box", 1, null, c("x", 1, new IntValue(2)), c("y", 1, new IntValue(1))),
                c("r", 0, new AliasValue(new Id("box", 0)))));
        String diff = SolutionView.showSolutionDiff(s -> s, 2, new Solution.Instance(before), new Solution.Instance(after));
        assertTrue(diff, diff.contains("-   box$1__y -> 1"));
        assertTrue(diff, diff.contains("+   box$1__y -> 2"));
        assertFalse(diff, diff.contains("~"));
    }

    @Test public void diffTypesDoNotDependOnRawIdentityOrdinal() {
        var base = naming(d("P", "P", null, null, true, -1), d("Y", "Y", null, "P", false, 1));
        var names = new Sugarer.Naming(base.clafers(), base.toUid(), false, true, Map.of(), base.schema());
        var before = Sugarer.sugarInstance(names, model(c("Y", 0, new IntValue(1))));
        var after = Sugarer.sugarInstance(names, model(c("Y", 0, new IntValue(2))));
        assertTrue(SolutionView.showSolutionDiff(s -> s, 2, new Solution.Instance(before), new Solution.Instance(after))
                .contains("~ Y : P -> 2"));
    }

    @Test public void descendingBackendSiblingsDisplayInAscendingOrdinalOrder() {
        var names = naming(d("a", null, 1), d("w", null, 4), d("b", null, 1));
        var raw = model(c("a", 0, null), c("w", 3, null), c("w", 2, null), c("w", 1, null), c("w", 0, null), c("b", 0, null));
        var named = Sugarer.sugarInstance(names, raw);
        assertEquals(List.of("a", "w$1", "w$2", "w$3", "w$4", "b"),
                named.topLevel().stream().map(Clafer::name).toList());
    }

    @Test public void repeatedNamingAcrossManyDeclarationsReusesQualificationComputations() {
        int declCount = 300;
        var decls = new InstanceNames.Declaration[declCount];
        var rawTop = new Clafer[declCount];
        for (int i = 0; i < declCount; i++) {
            decls[i] = d("f" + i, null, 1);
            rawTop[i] = c("f" + i, 0, null);
        }
        var names = naming(decls);
        var raw = model(rawTop);
        assertEquals(0, names.schema().qualifyComputations());
        Sugarer.sugarInstance(names, raw);
        assertEquals("one static computation per declaration shape", declCount, names.schema().qualifyComputations());
        Sugarer.sugarStates(names, List.of(raw));
        assertEquals("one additional computation per temporal shape", 2 * declCount, names.schema().qualifyComputations());

        // Repeated solutions create fresh naming maps but must reuse the schema's cached work.
        // Count computations rather than elapsed time: test JVMs may compete for the same CPUs.
        for (int i = 0; i < 10; i++) {
            var named = Sugarer.sugarInstance(names, raw);
            var temporal = Sugarer.sugarStates(names, List.of(raw)).getFirst();
            assertEquals(declCount, named.topLevel().size());
            assertEquals(declCount, temporal.topLevel().size());
            for (int j = 0; j < declCount; j++) {
                assertEquals("f" + j, named.topLevel().get(j).name());
                assertEquals("f" + j + "$1", temporal.topLevel().get(j).name());
            }
        }
        assertEquals("warm static and temporal naming must not recompute qualification",
                2 * declCount, names.schema().qualifyComputations());
    }

}
