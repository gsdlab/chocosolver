package org.clafer.cli;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.javascript.Javascript;
import org.clafer.javascript.JavascriptFile;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

public class ChocoEscapesTest {
    @Rule public TemporaryFolder temporary = new TemporaryFolder();

    private JavascriptFile read(String source) throws Exception {
        Path path = Files.writeString(temporary.newFile().toPath(), source);
        return Frontend.readWithJava(path.toFile(), List.of());
    }

    private int solutions(JavascriptFile file) {
        var solver = ClaferCompiler.compile(file.getModel(), file.getScope(), file.getOption());
        int count = 0;
        while (solver.find()) {
            assertTrue("Unexpectedly many solutions", ++count < 20);
        }
        return count;
    }

    @Test public void constraintsUseTheNativeDeclarations() throws Exception {
        assertEquals(1, solutions(read("A\n[choco|Constraint(some(global($A)));|]\n")));
        assertEquals(0, solutions(read("A\n[choco|Constraint(none(global($A)));|]\n")));
        assertEquals(0, solutions(read("//# OPTIONS --keep-unused\nabstract T\nA : T\n[choco|Constraint(none(global($T)));|]\n")));
        assertEquals(1, solutions(read("abstract Unused\nA\n[choco|var B = Clafer('B').extending($Unused).withCard(1,1); Constraint(some(global($Unused)));|]\n")));
        assertEquals(0, solutions(read("A\n  child\nB\n  child\n[choco|Constraint(none(global($A__child)));|]\n")));
    }

    @Test public void importsExecuteOnceInOneProgramAfterAllDeclarationsExist() throws Exception {
        Path directory = temporary.newFolder().toPath();
        Files.writeString(directory.resolve("lib.cfr"), "[choco|var target = |]\n");
        Files.writeString(directory.resolve("middle.cfr"), "//# OPTIONS --import=lib.cfr\n[choco|$A;\nvar added = Clafer('added').withCard(1,1);|]\n");
        Path model = Files.writeString(directory.resolve("model.cfr"),
                "//# OPTIONS --import=middle.cfr --import=lib.cfr\nA\n[choco|Constraint(none(global(target)));|]\n");
        var file = Frontend.readWithJava(model.toFile(), List.of());
        assertEquals(2, file.getModel().getChildren().size());
        assertEquals(0, solutions(file));
    }

    @Test public void scopesObjectivesAssertionsAndPriorityExtendRatherThanReplace() throws Exception {
        var file = read("A ?\n[ lone A ]\n<< maximize #A >>\nassert [ lone A ]\n"
                + "[choco|$B = Clafer('B').withCard(0,2); scope({$A:2,$B:2}); intRange(-3,4);"
                + "stringLength(9); max(card(global($B))); assert(some(global($B))); branchingPriority([[$A],[$B]]);|]\n");
        assertTrue(file.hasChocoEscapes());
        assertEquals(2, file.getObjectives().length);
        assertEquals(2, file.getAssertions().length);
        assertEquals(2, file.getOption().getBranchingPriority().length);
        assertEquals(-3, file.getScope().getIntLow());
        assertEquals(4, file.getScope().getIntHigh());
        assertEquals(9, file.getScope().getStringLength());
        assertEquals(6, solutions(file));
        // Same contract as the legacy generated JavaScript, including additions.
        var legacy = Javascript.readModel("$A=Clafer('A').withCard(0,1); Constraint(lone(global($A)));"
                + "$B=Clafer('B').withCard(0,2); scope({$A:2,$B:2}); intRange(-3,4);");
        assertEquals(solutions(legacy), solutions(file));
    }

    @Test public void commentsAndOtherBackendsAreNotExecuted() throws Exception {
        var file = read("A\n// [choco|invalid();|]\n[alloy|invalid();|]\n");
        assertFalse(file.hasChocoEscapes());
        assertEquals(1, solutions(file));
        assertEquals(1, solutions(read("A\n[choco|var note = 'Unicode: 😀';|]\n")));
    }

    @Test public void letModelsRunWithoutLegacySubstitution() throws Exception {
        assertEquals(0, solutions(read("A\n[ let x = A in some x ]\n[choco|Constraint(none(global($A)));|]\n")));
    }

    @Test public void importedRuntimeErrorsRetainTheirSourceAndNeverRetryHaskell() throws Exception {
        Path directory = temporary.newFolder().toPath();
        Files.writeString(directory.resolve("lib.cfr"), "// 😀\r\n[choco|\r\n\tmissingEscapeFunction();\r\n|]\r\n");
        Path path = Files.writeString(directory.resolve("model.cfr"), "//# OPTIONS --import=lib.cfr\nA\n");
        try {
            Frontend.read(path.toFile(), Main.optionParser().parse(), System.out);
            fail("Expected a script error");
        } catch (ChocoEscapes.Failure e) {
            assertTrue(e.getMessage(), e.getMessage().contains("lib.cfr:3:"));
            assertTrue(e.getMessage(), e.getMessage().contains("missingEscapeFunction"));
            assertFalse(e.getMessage(), e.getMessage().contains("Clafer compilation failed"));
        }
    }

    @Test public void runtimeLineSharedByBlocksListsThePossibleSourceFragments() throws Exception {
        try {
            read("A\n[choco|var a = 1;|]\n[choco|missingEscapeFunction();|]\n");
            fail("Expected a runtime error");
        } catch (ChocoEscapes.Failure e) {
            assertTrue(e.getMessage(), e.getMessage().contains("shared script line"));
            assertTrue(e.getMessage(), e.getMessage().contains(":2:8"));
            assertTrue(e.getMessage(), e.getMessage().contains(":3:8"));
        }
    }

    @Test public void syntaxErrorsHaveNativeLocations() throws Exception {
        try {
            read("A\n[choco|\nvar broken = ;\n|]\n");
            fail("Expected a script syntax error");
        } catch (ChocoEscapes.Failure e) {
            assertTrue(e.getMessage(), e.getMessage().contains(":3:"));
            assertTrue(e.getMessage(), e.getMessage().contains("Choco-solver escape"));
        }
        try {
            read("A\n[choco|var broken = 1 +|]\n[choco||]\n");
            fail("Expected an EOF script syntax error");
        } catch (ChocoEscapes.Failure e) {
            assertTrue(e.getMessage(), e.getMessage().contains(":2:"));
            assertFalse(e.getMessage(), e.getMessage().contains(":3:"));
        }
    }
}
