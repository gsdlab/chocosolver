package org.clafer.alloy.solve;

import java.io.IOException;
import java.io.StringReader;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Set;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.AliasValue;
import org.clafer.ig.ClaferModel.Clafer;
import org.clafer.ig.ClaferModel.Id;
import org.clafer.ig.ClaferModel.IntValue;
import org.clafer.ig.ClaferModel.Value;
import org.clafer.ig.Solution;
import org.clafer.ig.Sugarer;
import org.clafer.ig.Sugarer.Naming;
import org.w3c.dom.Element;
import org.w3c.dom.Node;
import org.xml.sax.InputSource;
import org.xml.sax.SAXException;

/**
 * A solution from Alloy's XML, as claferIG reads it: {@code Solution.hs}
 * (the sigs and fields of each state), {@code ClaferModel.hs} (the tree of
 * the clafers), named by {@link Sugarer}.
 */
public final class AlloyXml {

    private AlloyXml() {
    }

    private static final Set<String> BUILTINS = Set.of("Int", "seq/Int", "univ", "String");

    private enum FieldKind {
        REFERENCE, CONTAINMENT, PARENT, UNKNOWN
    }

    private static FieldKind classifyField(String label, Set<String> clafers) {
        if (label.endsWith("_ref") && clafers.contains(label.substring(0, label.length() - 4))) {
            return FieldKind.REFERENCE;
        }
        if (label.startsWith("r_") && clafers.contains(label.substring(2))) {
            return FieldKind.CONTAINMENT;
        }
        if (label.startsWith("p_") && clafers.contains(label.substring(2))) {
            return FieldKind.PARENT;
        }
        return FieldKind.UNKNOWN;
    }

    private static boolean isReferenceField(String label, Set<String> clafers) {
        FieldKind kind = classifyField(label, clafers);
        if (kind != FieldKind.UNKNOWN) {
            return kind == FieldKind.REFERENCE;
        }
        return label.endsWith("_ref") && !label.startsWith("r_") && !label.startsWith("p_");
    }

    private static boolean isContainmentField(String label, Set<String> clafers) {
        FieldKind kind = classifyField(label, clafers);
        if (kind != FieldKind.UNKNOWN) {
            return kind == FieldKind.CONTAINMENT;
        }
        return label.startsWith("r_");
    }

    // ----------------------------------------------------------------------
    // Solution.hs
    // ----------------------------------------------------------------------
    private record Sig(String label, int id, List<String> atoms) {
    }

    private record Field(String label, int toType, List<String[]> tuples) {
    }

    private record Instance(List<Sig> sigs, List<Field> fields) {
    }

    private static Element parse(String xml) {
        try {
            DocumentBuilderFactory f = DocumentBuilderFactory.newInstance();
            f.setExpandEntityReferences(false);
            f.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
            f.setAttribute(javax.xml.XMLConstants.ACCESS_EXTERNAL_DTD, "");
            f.setAttribute(javax.xml.XMLConstants.ACCESS_EXTERNAL_SCHEMA, "");
            var builder = f.newDocumentBuilder();
            builder.setErrorHandler(new org.xml.sax.helpers.DefaultHandler());
            return builder.parse(new InputSource(new StringReader(xml))).getDocumentElement();
        } catch (ParserConfigurationException | SAXException | IOException e) {
            throw new IllegalArgumentException("Not Alloy's XML of a solution: " + e.getMessage(), e);
        }
    }

    private static List<Element> children(Element e, String tag) {
        List<Element> out = new ArrayList<>();
        for (Node n = e.getFirstChild(); n != null; n = n.getNextSibling()) {
            if (n instanceof Element c && c.getTagName().equals(tag)) {
                out.add(c);
            }
        }
        return out;
    }

    private static Instance parseInstance(Element instance) {
        List<Sig> sigs = new ArrayList<>();
        for (Element s : children(instance, "sig")) {
            List<String> atoms = children(s, "atom").stream().map(a -> a.getAttribute("label")).toList();
            sigs.add(new Sig(s.getAttribute("label"), Integer.parseInt(s.getAttribute("ID")), atoms));
        }
        List<Field> fields = new ArrayList<>();
        for (Element f : children(instance, "field")) {
            List<Element> typeGroups = children(f, "types");
            int toType = Integer.parseInt(children(typeGroups.get(0), "type").get(1).getAttribute("ID"));
            List<String[]> tuples = new ArrayList<>();
            for (Element t : children(f, "tuple")) {
                List<Element> atoms = children(t, "atom");
                tuples.add(new String[]{atoms.get(0).getAttribute("label"), atoms.get(1).getAttribute("label")});
            }
            fields.add(new Field(f.getAttribute("label"), toType, tuples));
        }
        return new Instance(sigs, fields);
    }

    // ----------------------------------------------------------------------
    // ClaferModel.hs
    // ----------------------------------------------------------------------
    private sealed interface TreeNode {

        Id id();
    }

    private record ClaferNode(Id id, int type) implements TreeNode {
    }

    private record ValueNode(Id id, int type) implements TreeNode {
    }

    private static final class FamilyTree {

        final TreeMap<Id, TreeNode> roots = new TreeMap<>();
        final Map<Id, List<TreeNode>> descendants = new HashMap<>();

        List<TreeNode> children(Id parent) {
            return descendants.getOrDefault(parent, List.of());
        }
    }

    private static Id labelAsId(String label) {
        int i = label.indexOf('$');
        return i < 0 ? new Id(label, 0) : new Id(label.substring(0, i), Integer.parseInt(label.substring(i + 1)));
    }

    private static FamilyTree buildFamilyTree(Instance solution, List<Field> fields, Set<String> clafers) {
        FamilyTree tree = new FamilyTree();
        for (Sig s : solution.sigs()) {
            if (BUILTINS.contains(s.label())) {
                continue;
            }
            for (String a : s.atoms()) {
                Id id = labelAsId(a);
                tree.roots.put(id, new ClaferNode(id, s.id()));
            }
        }
        // the fields and their tuples in order: foldr of the prepending addChild
        for (Field f : fields) {
            boolean value = isReferenceField(f.label(), clafers);
            for (String[] t : f.tuples()) {
                Id from = labelAsId(t[0]);
                Id to = labelAsId(t[1]);
                TreeNode child = value ? new ValueNode(to, f.toType()) : new ClaferNode(to, f.toType());
                if (child instanceof ClaferNode) {
                    tree.roots.remove(to);
                }
                tree.descendants.computeIfAbsent(from, k -> new ArrayList<>()).add(child);
            }
        }
        return tree;
    }

    /**
     * The instance in a state of a trace of a dynamic model. The sigs of a
     * dynamic model are pools of atoms, which exist in every state; the clafers
     * that exist in the state are those reachable from the root through their
     * containment relations ({@code r_c0_name}). The parent relations
     * ({@code p_c0_name}) of the atoms are static, and do not belong to the
     * tree.
     */
    private static ClaferModel buildStateModel(Instance solution, Set<String> clafers) {
        List<Field> fields = solution.fields().stream()
                .filter(f -> isContainmentField(f.label(), clafers) || isReferenceField(f.label(), clafers))
                .toList();
        FamilyTree tree = buildFamilyTree(solution, fields, clafers);
        return buildClafers(solution, tree, tree.children(new Id("root", 0)));
    }

    private static ClaferModel buildClaferModel(Instance solution, Set<String> clafers) {
        FamilyTree tree = buildFamilyTree(solution, solution.fields(), clafers);
        return buildClafers(solution, tree, new ArrayList<>(tree.roots.values()));
    }

    private static ClaferModel buildClafers(Instance solution, FamilyTree tree, List<TreeNode> nodes) {
        int intType = solution.sigs().stream().filter(s -> s.label().equals("Int")).findFirst()
                .orElseThrow(() -> new IllegalStateException("Missing Int sig")).id();
        List<Clafer> clafers = new ArrayList<>();
        for (TreeNode n : nodes) {
            if (n instanceof ClaferNode c) {
                clafers.add(buildClafer(c, tree, intType));
            }
        }
        return new ClaferModel(removeDups(clafers));
    }

    private static Clafer buildClafer(ClaferNode node, FamilyTree tree, int intType) {
        List<Clafer> claferChildren = new ArrayList<>();
        LinkedHashSet<Value> values = new LinkedHashSet<>();
        for (TreeNode child : tree.children(node.id())) {
            switch (child) {
                case ClaferNode c -> claferChildren.add(buildClafer(c, tree, intType));
                case ValueNode v -> values.add(v.type() == intType
                        ? new IntValue(Integer.parseInt(v.id().name())) : new AliasValue(v.id()));
            }
        }
        if (values.size() > 1) {
            throw new IllegalStateException("Received more than one value " + values);
        }
        return new Clafer(node.id(), node.id().name(), values.isEmpty() ? null : values.iterator().next(),
                claferChildren);
    }

    // removeDups: a clafer that appears again later is left out here; the result is reversed, as the
    // compiler's accumulator gives it
    private static List<Clafer> removeDups(List<Clafer> ms) {
        List<Clafer> acc = new ArrayList<>();
        for (int i = 0; i < ms.size(); i++) {
            Clafer m = ms.get(i);
            if (ms.subList(i + 1, ms.size()).contains(m)) {
                continue;
            }
            acc.add(0, new Clafer(m.id(), m.uid(), m.value(), removeDups(m.children())));
        }
        return acc;
    }

    // ----------------------------------------------------------------------
    // ClaferIG.xmlToSolution
    // ----------------------------------------------------------------------
    /**
     * The instance of a static model, or the trace of a dynamic model.
     */
    public static Solution toSolution(String xml, boolean dynamic, Naming naming) {
        return toSolution(parse(xml), dynamic, naming);
    }

    private static Solution toSolution(Element alloy, boolean dynamic, Naming naming) {
        List<Element> instances = children(alloy, "instance");
        Set<String> clafers = naming.clafers().keySet();
        if (!dynamic) {
            Instance instance = parseInstance(instances.get(0));
            // The Java solver shares the rooted encoding with temporal models, but its
            // static relations are immutable. Parent fields are inverse containment,
            // not children. Keep accepting legacy static XML without that synthetic root.
            boolean rooted = instance.sigs().stream().anyMatch(s -> s.label().equals("this/root"));
            ClaferModel model = rooted ? buildStateModel(instance, clafers) : buildClaferModel(instance, clafers);
            return new Solution.Instance(Sugarer.sugarInstance(naming, model));
        }
        // the state to which its last state loops back: Alloy gives the length of the trace and of its loop
        int loopState = 0;
        if (!instances.isEmpty() && instances.get(0).hasAttribute("tracelength")
                && instances.get(0).hasAttribute("looplength")) {
            loopState = Integer.parseInt(instances.get(0).getAttribute("tracelength"))
                    - Integer.parseInt(instances.get(0).getAttribute("looplength"));
        }
        List<ClaferModel> states = instances.stream().map(i -> buildStateModel(parseInstance(i), clafers)).toList();
        return new Solution.Trace(Sugarer.sugarStates(naming, states), loopState);
    }

    /** Read a saved witness, validating the XML shape and names without solving its constraints. */
    public static Solution importSolution(String xml, boolean dynamic, Naming naming) {
        Element alloy = parse(xml);
        try {
            require(alloy.getTagName().equals("alloy"), "expected an <alloy> document");
            List<Element> states = children(alloy, "instance");
            require(!states.isEmpty(), "the document contains no instance");
            require(dynamic || states.size() == 1, "a static model cannot import a multi-state trace");
            for (Element state : states) validateInstance(state, dynamic, naming);
            Element first = states.getFirst();
            if (first.hasAttribute("tracelength") || first.hasAttribute("looplength")) {
                require(first.hasAttribute("tracelength") && first.hasAttribute("looplength"),
                        "both tracelength and looplength attributes are required");
                int length = Integer.parseInt(first.getAttribute("tracelength"));
                int loop = Integer.parseInt(first.getAttribute("looplength"));
                require(length == states.size(), "trace length does not match the number of states");
                require(loop >= 1 && loop <= length, "invalid trace loop length");
            }
            return toSolution(alloy, dynamic, naming);
        } catch (IllegalArgumentException | IllegalStateException e) {
            throw new IllegalArgumentException("Cannot import Alloy solution: " + e.getMessage(), e);
        }
    }

    private static void require(boolean condition, String message) {
        if (!condition) throw new IllegalArgumentException(message);
    }

    private static void validateInstance(Element state, boolean dynamic, Naming naming) {
        Map<Integer, String> types = new HashMap<>();
        Set<String> atoms = new HashSet<>();
        Set<Integer> ids = new HashSet<>();
        Set<String> clafers = naming.clafers().keySet();
        boolean rooted = false;
        for (Element sig : children(state, "sig")) {
            int id = Integer.parseInt(sig.getAttribute("ID"));
            require(ids.add(id), "duplicate signature ID " + id);
            String label = sig.getAttribute("label");
            types.put(id, label);
            boolean builtin = BUILTINS.contains(label);
            String name = label.startsWith("this/") ? label.substring(5) : label;
            rooted |= label.equals("this/root");
            require(builtin || name.equals("root") || clafers.contains(name),
                    "signature " + label + " is not in the supplied Clafer model");
            for (Element atom : children(sig, "atom")) {
                String value = atom.getAttribute("label");
                if (!builtin) {
                    Id parsed = labelAsId(value);
                    require(parsed.ordinal() >= 0 && parsed.name().equals(name),
                            "unknown Clafer atom " + value);
                }
                atoms.add(value);
            }
        }
        require(types.containsValue("Int"), "missing Int signature");
        require(!dynamic || rooted, "temporal solutions require the synthetic root signature");
        require(!rooted || atoms.contains("root$0"), "missing root atom");
        Map<String, Set<String>> children = new HashMap<>();
        for (Element field : children(state, "field")) {
            int id = Integer.parseInt(field.getAttribute("ID"));
            require(ids.add(id), "duplicate signature or field ID " + id);
            String label = field.getAttribute("label");
            FieldKind kind = classifyField(label, clafers);
            require(kind != FieldKind.UNKNOWN, "unsupported field " + label);
            boolean ref = kind == FieldKind.REFERENCE;
            boolean parent = kind == FieldKind.PARENT;
            List<Element> alternatives = children(field, "types");
            require(!alternatives.isEmpty(), "expected at least one binary type for field " + label);
            Boolean targetsInt = null;
            for (Element alternative : alternatives) {
                List<Element> columns = children(alternative, "type");
                require(columns.size() == 2, "expected a binary field: " + label);
                int from = Integer.parseInt(columns.get(0).getAttribute("ID"));
                int to = Integer.parseInt(columns.get(1).getAttribute("ID"));
                require(types.containsKey(from) && types.containsKey(to), "unknown field type: " + label);
                boolean isInt = types.get(to).equals("Int");
                require(targetsInt == null || targetsInt == isInt, "inconsistent field target types: " + label);
                targetsInt = isInt;
            }
            for (Element tuple : children(field, "tuple")) {
                List<Element> values = children(tuple, "atom");
                require(values.size() == 2, "expected a binary tuple in " + label);
                String a = values.get(0).getAttribute("label"), b = values.get(1).getAttribute("label");
                require(atoms.contains(a), "unknown source atom " + a);
                if (ref && Boolean.TRUE.equals(targetsInt)) Integer.parseInt(b);
                else require(atoms.contains(b), "unknown target atom " + b);
                if (!ref && !(rooted && parent)) children.computeIfAbsent(a, k -> new HashSet<>()).add(b);
            }
        }
        Set<String> done = new HashSet<>();
        for (String atom : children.keySet()) checkAcyclic(atom, children, new HashSet<>(), done);
    }

    private static void checkAcyclic(String atom, Map<String, Set<String>> children, Set<String> path, Set<String> done) {
        if (done.contains(atom)) return;
        require(path.add(atom), "cyclic containment at " + atom);
        for (String child : children.getOrDefault(atom, Set.of())) checkAcyclic(child, children, path, done);
        path.remove(atom);
        done.add(atom);
    }

}
