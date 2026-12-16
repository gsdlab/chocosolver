package org.clafer.frontend;

import java.io.File;
import java.io.IOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertTrue;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import org.junit.runners.Parameterized.Parameter;
import org.junit.runners.Parameterized.Parameters;

/** Compare scopes against the pinned compiler capture without executing Haskell. */
@RunWith(Parameterized.class)
public class ScopeConformanceTest {

    @Parameter(0)
    public String name;

    @Parameter(1)
    public File model;

    @Parameters(name = "{0}")
    public static List<Object[]> models() {
        List<Object[]> parameters = new ArrayList<>();
        File[] positive = new File(ClaferParserConformanceTest.clafer(), "test/positive").listFiles(
                (d, n) -> n.endsWith(".cfr") && !n.endsWith(".des.cfr") && !n.endsWith(".core.cfr"));
        if (positive != null) {
            Arrays.sort(positive);
            for (File f : positive) {
                parameters.add(new Object[]{f.getName(), f});
            }
        }
        return parameters;
    }

    private File expected() throws IOException, InterruptedException {
        return new File(ClaferParserConformanceTest.clafer(), "test/cli/rich/" + name + ".properties");
    }

    @Test
    public void testScopeFile() throws IOException, InterruptedException {
        File expected = expected();
        assertTrue("Missing frozen scope reference: " + expected, expected.isFile());
        ToIr.Result result = ToIr.read(model.getPath());
        assertEquals(List.of(), result.messages());
        assertEquals(FrozenCommandConformanceTest.read(expected.toPath()).getProperty("artifact.des.cfr-scope"),
                result.scopes().orElseThrow().scopeFile());
    }

    @Test
    public void testSomeModels() {
        assertTrue("Missing frozen positive models", new File(ClaferParserConformanceTest.clafer(), "test/positive").isDirectory());
        assertEquals(true, models().size() > 200);
    }
}
