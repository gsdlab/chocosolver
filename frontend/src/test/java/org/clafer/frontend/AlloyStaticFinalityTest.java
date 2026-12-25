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
        code = compile("target ?\nfinaltarget ref -> target ?\n");
        assertTrue(code, code.contains("before "));
        assertTrue(code, code.contains("after "));
    }
}
