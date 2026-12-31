package org.clafer.frontend;

import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloyStaticFinalityTest {
    private static String compile(String source) throws Exception {
        var input = ToIr.toIr(source);
        assertEquals(input.messages().toString(), List.of(), input.messages());
        return AlloyGenerator.generate(input.model(), input.scopes().orElseThrow().clafers(), 3, false, false);
    }

    private String generate(String source) throws Exception {
        var result = ToIr.toIr("//# OPTIONS --trace-length=3\n" + source);
        assertEquals(List.of(), result.messages());
        return AlloyGenerator.generate(result.model(), result.scopes().orElseThrow().clafers(),
                3, true, false);
    }

    private void field(String code, String name, boolean mutable) {
        assertTrue(code, code.contains(name + " : set "));
        assertEquals(code, mutable, code.contains("var " + name + " : set "));
    }

    @Test public void staticContainmentAndOwnReferencesNeedNoTemporalFinalityFacts() throws Exception {
        String code = compile("final feature ?\nfinal system\n  final choice -> integer ?\n");
        assertFalse(code, code.contains("before "));
        assertFalse(code, code.contains("after "));
        assertTrue(code, code.contains("choice_ref : set Int"));
        assertFalse(code, code.contains("var choice_ref"));
    }

    @Test public void inheritedMutableReferenceKeepsStabilityFact() throws Exception {
        String code = compile("abstract Ref -> integer\nfinal fixed : Ref\nchanging : Ref ?\n");
        assertFalse(code, code.contains("before "));
        assertTrue(code, code.contains("after "));
        assertTrue(code, code.contains("var Ref_ref"));
    }

    @Test public void dynamicParentKeepsBothPresenceDirections() throws Exception {
        String code = compile("container ?\n  final child ?\n");
        assertTrue(code, code.contains("before "));
        assertTrue(code, code.contains("after "));
    }

    @Test public void explicitPastConstraintsAndFinaltargetSurvive() throws Exception {
        String code = compile("final feature ?\n[ previous (some feature) ]\n");
        assertTrue(code, code.contains("before "));
        code = compile("target ?\nfinaltarget link -> target ?\n");
        assertTrue(code, code.contains("before "));
        assertTrue(code, code.contains("after "));
    }

    @Test public void abstractFinalChildrenFollowMutableConcreteParents() throws Exception {
        String code = generate("abstract final Box\n  final p ?\nOwner ?\n  A : Box ?\n");
        field(code, "r_p", true);
        field(code, "r_A", true);
    }

    @Test public void abstractAndChildReferencesFollowMutableConcreteParents() throws Exception {
        String code = generate("abstract final Box -> integer\n  final p -> integer ?\n"
                + "Owner ?\n  A : Box ?\n");
        field(code, "Box_ref", true);
        field(code, "r_p", true);
        field(code, "p_ref", true);
    }

    @Test public void everyTransitiveConcreteSubtypeMustBeStatic() throws Exception {
        String code = generate("abstract final Box\n  final p ?\nabstract Mid : Box\n"
                + "final Fixed\n  A : Box ?\nOwner ?\n  B : Mid ?\n");
        field(code, "r_A", false);
        field(code, "r_B", true);
        field(code, "r_p", true);
    }

    @Test public void staticAbstractPoolsPropagateToFinalDescendants() throws Exception {
        String code = generate("abstract final Box -> integer\n  final p -> integer ?\n"
                + "    final q ?\nabstract Mid : Box\nfinal Owner\n  A : Mid ?\nB : Box ?\n");
        for (String name : List.of("r_A", "r_B", "r_p", "r_q", "Box_ref", "p_ref")) {
            field(code, name, false);
        }
    }

    @Test public void inheritedContainmentDoesNotBootstrapStaticFinality() throws Exception {
        String code = generate("abstract final Box\n  final p ?\nabstract Container\n"
                + "  final owner\n    A : Box ?\nRoot : Container ?\n");
        field(code, "r_owner", true);
        field(code, "r_A", true);
        field(code, "r_p", true);
    }

    @Test public void staticAbstractPoolDoesNotFreezeItsMutableReference() throws Exception {
        String code = generate("abstract Box -> integer\n  final p ?\nfinal A : Box ?\n");
        field(code, "r_A", false);
        field(code, "r_p", false);
        field(code, "Box_ref", true);
    }
}
