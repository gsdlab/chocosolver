package org.clafer.alloy.solve;

import java.util.List;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.ToIr;
import org.junit.Test;
import static org.junit.Assert.*;

public class ConstraintsTest {
    @Test public void constraintLabelsRetainSupplementaryCharactersAndClosingParentheses() throws Exception {
        for (String value : List.of("ab", "żż", "😀😀", "e\u0301😀")) {
            String expression = "s = \"" + value + "\" && (s != \"c\")";
            var labels = labels(ModelFiles.of("model.cfr", "s -> string\n[ " + expression + " ]\n"));
            assertEquals(List.of(expression), labels.stream().map(Constraints.ConstraintInfo::syntax).toList());
            assertEquals("model.cfr:2:3", labels.getFirst().position());
        }
    }

    @Test public void tabsAfterEmojiAndImportedSourcePositionsUseCodePointColumns() throws Exception {
        var files = new ModelFiles(List.of(
                new ModelFiles.ModelFile("lib.cfr", "s -> string\n/* 😀 */\t[ s = \"😀\"\t&& s != \"c\" ]\n"),
                new ModelFiles.ModelFile("model.cfr", "A\n")),
                org.clafer.frontend.ModelOptions.of(""), List.of());
        var labels = labels(files);
        assertEquals(List.of("s = \"😀\"       && s != \"c\""),
                labels.stream().map(Constraints.ConstraintInfo::syntax).toList());
        assertEquals("lib.cfr:2:11", labels.getFirst().position());
        assertTrue(labels.getFirst().isOnLine(2));
        assertFalse(labels.getFirst().isOnLine(3));
        assertEquals("/* 😀 */ [ s = \"😀\"       && s != \"c\" ]", Constraints.text(files).get(1));
    }

    @Test public void multilineConstraintsKeepTheirFullFinalLine() throws Exception {
        String expression = "s = \"😀\"\n    && s != \"ż😀\"";
        var labels = labels(ModelFiles.of("model.cfr", "s -> string\n[ " + expression + " ]\n"));
        assertEquals(List.of(expression + "\n"), labels.stream().map(Constraints.ConstraintInfo::syntax).toList());
        assertTrue(labels.getFirst().isOnLine(2));
        assertTrue(labels.getFirst().isOnLine(3));
        assertFalse(labels.getFirst().isOnLine(4));
    }

    private static List<Constraints.ConstraintInfo> labels(ModelFiles files) throws Exception {
        var ir = ToIr.toIr(files);
        assertEquals(List.of(), ir.messages());
        var translation = AlloyGenerator.translate(ir.model(), ir.scopes().orElseThrow().clafers(), 2);
        var mapping = translation.mapping().stream()
                .filter(m -> m.kind() == AlloyGenerator.Kind.CONSTRAINT).limit(1).toList();
        return Constraints.parseConstraints(files, Map.of(), mapping).stream()
                .map(c -> ((Constraints.UserConstraint) c).constraintInfo()).toList();
    }
}
