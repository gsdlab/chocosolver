package org.clafer.frontend;

import java.io.File;
import java.util.Arrays;
import java.util.List;
import java.util.ArrayList;
import java.util.HashSet;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;

/** Every accepted corpus model must still resolve and have unique UIDs after flattening. */
@RunWith(Parameterized.class)
public class FlattenInheritanceConformanceTest {
    @Parameterized.Parameter public File file;

    @Parameterized.Parameters(name = "{0}")
    public static List<Object[]> models() {
        File[] files = new File(ClaferParserConformanceTest.clafer(), "test/positive")
                .listFiles((d, n) -> n.endsWith(".cfr") && !n.endsWith(".des.cfr") && !n.endsWith(".core.cfr"));
        List<Object[]> result = new ArrayList<>();
        if (files != null) {
            Arrays.sort(files);
            for (File f : files) result.add(new Object[]{f});
        }
        return result;
    }

    @Test public void flatteningPreservesWellTypedness() {
        ModelFiles files = ModelFiles.read(file.getPath(), List.of());
        ToIr.Result original = ToIr.toIr(files);
        assertTrue(original.messages().toString(), original.messages().isEmpty());
        ModelOptions o = files.options();
        var flags = new HashSet<>(o.others());
        flags.add("-i");
        var flattened = ToIr.toIr(new ModelFiles(files.files(), new ModelOptions(o.core(), o.traceLength(),
                o.minInt(), o.maxInt(), o.decimalDigits(), o.simpleScopes(), o.imports(), flags), files.errors()));
        assertTrue(flattened.messages().toString(), flattened.messages().isEmpty());
        var uids = flattened.names().clafers().stream().map(Symbols.ClaferSymbol::uid).toList();
        assertEquals(uids.size(), new HashSet<>(uids).size());
    }
}
