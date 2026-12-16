package org.clafer.frontend;

import java.math.BigInteger;
import java.nio.file.*;
import java.util.*;
import java.util.regex.Pattern;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.alloy.solve.AlloySession;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.ig.Solution;
import org.clafer.z3.*;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.junit.runners.Parameterized;
import static org.junit.Assert.*;
import static org.clafer.frontend.Ir.*;

/** Feasibility, assertions, and independently checked infinite words on the shared fragment. */
@RunWith(Parameterized.class)
public class Z3TemporalConformanceTest {
    @Parameterized.Parameter public Path file;
    @Parameterized.Parameters(name = "{0}") public static List<Object[]> files() throws Exception {
        Path directory = Path.of(System.getProperty("clafer.dir", "../../clafer"), "test/positive");
        if (!Files.isDirectory(directory)) return List.of();
        String selected = System.getProperty("z3.temporal.filter", ".*");
        try (var files = Files.list(directory)) {
            return files.filter(p -> p.getFileName().toString().startsWith("tmp_")
                    && p.toString().endsWith(".cfr") && !p.toString().endsWith(".des.cfr")
                    && !p.toString().endsWith(".core.cfr") && p.getFileName().toString().matches(selected))
                    .sorted().map(p -> new Object[]{p}).toList();
        }
    }
    private void progress(String stage) {
        if (Boolean.getBoolean("z3.conformance.verbose")) System.out.println(file.getFileName() + ": " + stage);
    }
    @Test(timeout = 120000) public void agreesOnSatisfiabilityAssertionsAndDecodedTrace() throws Exception {
        ToIr.Result read = ToIr.read(file.toString());
        assertEquals(read.messages().toString(), List.of(), read.messages());
        assertTrue("Temporal objectives require a time policy", read.model().objectives().isEmpty());
        var scopes = read.scopes().orElseThrow();
        int length = Integer.getInteger("z3.temporal.length", 3);
        var translation = AlloyGenerator.translate(read.model(), scopes.clafers(), length);
        int bits = Math.max(4, 65 - Long.numberOfLeadingZeros(Math.max(translation.maxInt(), 7)));
        BigInteger high = BigInteger.ONE.shiftLeft(bits - 1).subtract(BigInteger.ONE), low = high.negate().subtract(BigInteger.ONE);
        var alloy = alloy(translation.code(), bits, length);
        progress("Alloy feasibility");
        boolean expected = alloy.next().isPresent();
        progress("Z3 feasibility");
        try (var z3 = new Z3Backend(read, new Z3Options(Map.of(), low, high, 30000, 0, 10000, true, false, 256, length))) {
            var trace = z3.nextTrace();
            assertEquals(file.toString(), expected, trace != null);
            if (trace != null) {
                progress("witness validation");
                String pinned = translation.code() + pin(read.model(), translation, trace);
                assertTrue("Alloy rejects the decoded Z3 trace: " + trace,
                        alloy(pinned, bits, length).next().isPresent());
            }
            progress("assertions");
            var actual = z3.checkAssertions();
            assertEquals(translation.assertions().size(), actual.size());
            for (int i = 0; i < actual.size(); i++) {
                var assertion = translation.assertions().get(i);
                boolean counterexample = alloy.check(assertion.name()).isPresent();
                assertEquals(assertion.toString(), counterexample ? Z3Backend.AssertionStatus.COUNTEREXAMPLE
                        : Z3Backend.AssertionStatus.HOLDS, actual.get(i).status());
                if (actual.get(i).witness() instanceof Solution.Trace witness) {
                    var checked = alloy(translation.code() + pin(read.model(), translation, witness), bits, length);
                    assertTrue("Z3 counterexample must also refute the Alloy assertion", checked.check(assertion.name()).isPresent());
                }
            }
        }
    }

    static AlloySession alloy(String text, int bits, int length) throws Exception {
        var session = new AlloySession();
        session.load(text);
        session.setBitwidth(bits);
        if (session.isDynamic()) session.setMaxTraceLength(length);
        session.resolve();
        return session;
    }
    private static void declarations(List<Element> elements, Map<String, ClaferDecl> result) {
        for (Element e : elements) if (e instanceof ClaferDecl d) {
            result.put(d.name().text(), d); declarations(d.elements(), result);
        }
    }
    private static boolean subtype(String child, String ancestor, Map<String, ClaferDecl> declarations) {
        for (ClaferDecl d = declarations.get(child); d != null;
                d = d.superName().map(n -> declarations.get(n.text())).orElse(null)) {
            if (d.name().text().equals(ancestor)) return true;
        }
        return false;
    }
    private static String conjunction(List<String> clauses) { return clauses.isEmpty() ? "no none" : String.join(" and ", clauses); }
    private static String union(List<String> values) { return values.isEmpty() ? "none" : String.join(" + ", values); }
    private static String after(String formula, int steps) { return "after (".repeat(steps) + formula + ")".repeat(steps); }

    /** Pin all observable relations and their period, allowing only a consistent atom renaming.
     * Initial state equalities plus equality to the L-th successor forever from k specify
     * the entire infinite word, independently of Alloy's chosen representation of its loop. */
    static String pin(Ir.Model model, AlloyGenerator.Translation translation, Solution.Trace trace) {
        Map<String, ClaferDecl> declarations = new LinkedHashMap<>();
        declarations(ToCore.toCore(model).elements(), declarations);
        Map<String, String> names = translation.alloyNames();
        Map<String, String> uids = new HashMap<>();
        declarations.keySet().forEach(uid -> uids.put(names.getOrDefault(uid, uid), uid));
        Map<Id, Clafer> identities = new LinkedHashMap<>();
        trace.states().forEach(state -> state.traverse().forEach(c -> identities.putIfAbsent(c.id(), c)));
        Map<Id, String> variables = new LinkedHashMap<>();
        identities.keySet().forEach(id -> variables.put(id, "z3atom" + variables.size()));
        List<String> binders = new ArrayList<>();
        for (Clafer c : identities.values()) {
            List<String> subtypes = declarations.keySet().stream().filter(uid -> !uid.equals(c.uid())
                    && subtype(uid, c.uid(), declarations)).map(uid -> names.getOrDefault(uid, uid)).toList();
            String type = names.getOrDefault(c.uid(), c.uid());
            if (!subtypes.isEmpty()) type = "(" + type + " - (" + union(subtypes) + "))";
            binders.add(variables.get(c.id()) + " : " + type);
        }
        List<String> clauses = new ArrayList<>(), fields = new ArrayList<>();
        var variableList = new ArrayList<>(variables.values());
        for (int i = 0; i < variableList.size(); i++) for (int j = i + 1; j < variableList.size(); j++)
            clauses.add(variableList.get(i) + " != " + variableList.get(j));
        var matcher = Pattern.compile("\\b(r_\\w+|\\w+_ref)\\s*:\\s*set\\b").matcher(translation.code());
        while (matcher.find()) fields.add(matcher.group(1));
        for (int t = 0; t < trace.states().size(); t++) {
            var objects = trace.states().get(t).traverse();
            Map<Id, Id> parents = new HashMap<>();
            objects.forEach(c -> c.children().forEach(child -> parents.put(child.id(), c.id())));
            List<String> state = new ArrayList<>();
            for (String field : fields) {
                boolean reference = field.endsWith("_ref");
                String owner = reference ? field.substring(0, field.length() - 4) : field.substring(2);
                String uid = uids.get(owner);
                assertNotNull("Unknown generated field " + field, uid);
                List<String> tuples = new ArrayList<>();
                for (Clafer c : objects) if (subtype(c.uid(), uid, declarations)) {
                    String atom = variables.get(c.id());
                    if (reference) {
                        assertNotNull(c.value());
                        String value = switch (c.value()) {
                            case IntValue i -> Integer.toString(i.value());
                            case BigIntValue i -> i.value().toString();
                            case AliasValue a -> variables.get(a.alias());
                            case StringValue s -> Integer.toString(translation.strings().entrySet().stream()
                                    .filter(e -> e.getValue().equals(s.value())).findFirst().orElseThrow().getKey());
                            default -> throw new AssertionError("Not an Alloy primitive: " + c.value());
                        };
                        tuples.add(atom + " -> (" + value + ")");
                    } else tuples.add(parents.containsKey(c.id()) ? variables.get(parents.get(c.id())) + " -> " + atom
                            : "root -> " + atom);
                }
                String visible = reference ? "(alive_" + owner + " <: " + field + ")" : field;
                state.add(tuples.isEmpty() ? "no " + visible : visible + " = (" + union(tuples) + ")");
            }
            clauses.add(after("(" + conjunction(state) + ")", t));
        }
        List<String> periodic = new ArrayList<>();
        int period = trace.states().size() - trace.loopState();
        for (String field : fields) {
            String visible = field.endsWith("_ref")
                    ? "(alive_" + field.substring(0, field.length() - 4) + " <: " + field + ")" : field;
            periodic.add(visible + " = (" + visible + ")" + "'".repeat(period));
        }
        clauses.add(after("always (" + conjunction(periodic) + ")", trace.loopState()));
        return "\nfact Z3DecodedTrace { " + (binders.isEmpty() ? "" : "some " + String.join(", ", binders) + " | ")
                + String.join("\n and ", clauses) + "\n}\n";
    }
}
