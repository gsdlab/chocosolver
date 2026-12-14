package org.clafer.alloy.solve;

import edu.mit.csail.sdg.parser.CompModule;
import kodkod.ast.Expression;
import org.junit.Test;
import static org.junit.Assert.assertNotNull;

/**
 * Checks that an explicitly requested performance candidate is on the classpath.
 * Bounds and parser regressions live with the patch in Alloy PR #355; see the
 * pinned upstream test link in alloy/patches/README.md.
 */
public class AlloyPerformanceRegressionTest {
    @Test public void requestedCandidateIsActuallyLoaded() throws Exception {
        if (Boolean.getBoolean("clafer.alloy.performanceCandidate")) {
            assertNotNull(CompModule.class.getDeclaredField("resolvedFieldsByName"));
            assertNotNull(Class.forName("kodkod.instance.PardinusBounds$SymbolicStructures")
                    .getDeclaredMethod("resolveStatic", Expression.class, java.util.Map.class, java.util.Map.class));
        }
    }
}
