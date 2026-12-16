package org.clafer.alloy.solve;

import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Solution;
import org.clafer.ig.SolutionView;
import org.junit.Test;
import static org.junit.Assert.*;

public class AlloySolutionImporterTest {
    private static final String SOURCE = "abstract Base\nBox : Base\n  count -> integer\n  text -> string\n"
            + "  target -> Box\n[ Box.count = 3 ]\n[ Box.text = \"hello\\nworld\" ]\n";

    // A legacy static encoding, independently of the Java generator's synthetic root.
    private static final String LEGACY = "abstract sig Base {}\none sig Box extends Base { "
            + "r_count: one count, r_text: one text, r_target: one target }\n"
            + "one sig count { count_ref: one Int }\none sig text { text_ref: one Int }\n"
            + "one sig target { target_ref: one Box }\nfact { count.count_ref = 3 and text.text_ref = 0 }\n"
            + "run {} for 4 Int\n";

    private static String solve(String alloy) throws Exception {
        var session = new AlloySession();
        session.load(alloy);
        session.resolve();
        return session.next().orElseThrow();
    }

    private static AlloySolutionImporter.Imported read(String source, String xml, boolean uids, boolean types) throws Exception {
        var model = ToIr.toIr(source);
        assertTrue(model.messages().toString(), model.messages().isEmpty());
        return AlloySolutionImporter.read(model, xml, uids, types);
    }

    @Test public void legacyStaticImportsContainmentReferencesStringsAndTypes() throws Exception {
        String xml = solve(LEGACY);
        var imported = read(SOURCE, xml, false, true);
        assertTrue(imported.solution() instanceof Solution.Instance);
        String text = SolutionView.solutionText(imported.solution());
        assertTrue(text, text.contains("Box : Base"));
        assertTrue(text, text.contains("count -> 3"));
        assertTrue(text, text.contains("target -> Box"));
        var json = read(SOURCE, xml, true, false);
        String output = JsonGenerator.solutionJSON(json.solution(), json.infos()::get);
        assertTrue(output, output.contains("\"value\":\"hello\\nworld\""));
        assertTrue(output, output.contains("\"uid\":\"Box$1\""));
        assertTrue(output, output.contains("\"super\":\"Base\""));
        assertTrue(SolutionView.solutionDot(imported.solution()).contains("digraph"));
        // Import is decoding, even when a constraint has changed since saving the witness.
        assertEquals(imported.solution(), read(SOURCE + "[ no Box ]\n", xml, false, true).solution());
    }

    @Test public void rootedStaticIgnoresInverseParentRelations() throws Exception {
        String xml = solve("one sig root { r_Box: one Box }\none sig Box { p_Box: one root, r_count: one count }\n"
                + "one sig count { p_count: one Box, count_ref: one Int }\n"
                + "fact { count.count_ref = 3 }\nrun {} for 4 Int\n");
        var imported = read("Box\n  count -> integer\n", xml, true, false);
        var instance = (Solution.Instance) imported.solution();
        assertEquals(1, instance.model().topLevel().size());
        assertEquals("Box$1", instance.model().topLevel().getFirst().name());
        assertEquals(1, instance.model().topLevel().getFirst().children().size());
    }

    @Test public void temporalXmlRetainsStatesLoopAndAtomIdentity() throws Exception {
        String source = "//# OPTIONS --tl=3\nA ?\n[ initially (no A && X some A) ]\n";
        var model = ToIr.toIr(source);
        assertTrue(model.messages().toString(), model.messages().isEmpty());
        String xml = solve(AlloyGenerator.translate(model.model(), model.scopes().orElseThrow().clafers(), 3).code());
        var imported = read(source, xml, true, false);
        var trace = (Solution.Trace) imported.solution();
        assertTrue(trace.states().size() >= 2);
        assertTrue(trace.states().getFirst().topLevel().isEmpty());
        assertEquals("A$1", trace.states().get(1).topLevel().getFirst().name());
        assertTrue(trace.loopState() >= 0 && trace.loopState() < trace.states().size());
        assertTrue(xml, xml.contains("looplength=\"" + (trace.states().size() - trace.loopState()) + "\""));
        String json = JsonGenerator.solutionJSON(imported.solution(), imported.infos()::get);
        assertTrue(json, json.startsWith("{\"states\":"));
    }

    @Test public void malformedOrMismatchedXmlIsRejected() throws Exception {
        String valid = solve("one sig A { r_B: one B }\none sig B {}\nrun {}\n");
        for (String xml : List.of("<alloy/>", "<other/>", "<alloy>",
                "<!DOCTYPE alloy [<!ENTITY x SYSTEM 'file:///not-readable'>]><alloy>&x;</alloy>",
                valid.replace("this/A", "this/Unknown"),
                valid.replace("label=\"B$0\"", "label=\"A$0\""),
                valid.replace("<instance ", "<instance tracelength=\"1\" looplength=\"9\" "),
                valid.replace("<types>", "<types><type ID=\"0\"/>"))) {
            try {
                read("A\n  B\n", xml, false, false);
                fail("Invalid XML accepted: " + xml);
            } catch (IllegalArgumentException expected) {
                assertFalse(expected.getMessage().isBlank());
            }
        }
    }
}
