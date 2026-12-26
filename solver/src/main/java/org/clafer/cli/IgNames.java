package org.clafer.cli;

import java.io.File;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import joptsimple.OptionSet;
import org.clafer.ast.AstAbstractClafer;
import org.clafer.ast.AstClafer;
import org.clafer.ast.AstConcreteClafer;
import org.clafer.ast.AstModel;
import org.clafer.ast.AstRef;
import org.clafer.ast.Card;
import org.clafer.frontend.ToIr;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.InstanceNames;
import org.clafer.ig.InstanceText;
import org.clafer.ig.Sugarer;
import org.clafer.instance.InstanceClafer;
import org.clafer.instance.InstanceModel;
import org.clafer.javascript.JavascriptFile;

/** Adapts Choco instances and declaration metadata to the shared presentation names. */
final class IgNames {

    private final Sugarer.Naming naming;
    private final Map<String, JsonGenerator.Info> infos;

    private IgNames(Sugarer.Naming naming, Map<String, JsonGenerator.Info> infos) {
        this.naming = naming;
        this.infos = infos;
    }

    /**
     * The names of the model's instances, with the clafers as the IR has
     * them when the Java frontend reads the model, otherwise as the Choco
     * model has them.
     */
    static IgNames of(File file, JavascriptFile javascriptFile, OptionSet options) {
        Map<String, JsonGenerator.Info> infos = fromAst(javascriptFile.getModel());
        Optional<ToIr.Result> source = ir(file, options);
        // Native escapes can mutate existing declarations. Only their source spelling
        // comes from the frontend; structure and type metadata come from the actual AST.
        source.ifPresent(ir -> JsonGenerator.infos(ir.names().clafers()).forEach((uid, sourceInfo) ->
            infos.computeIfPresent(uid, (key, actual) -> new JsonGenerator.Info(sourceInfo.ident(),
                    actual.superUid(), actual.reference(), actual.cardMin(), actual.cardMax()))));
        List<InstanceNames.Declaration> declarations = new ArrayList<>();
        for (AstClafer c : Utils.getAllModelClafers(javascriptFile.getModel())) {
            if (!infos.containsKey(c.getName())) continue;
            JsonGenerator.Info info = infos.get(c.getName());
            AstClafer parent = c.getParent();
            declarations.add(new InstanceNames.Declaration(c.getName(), info.ident(),
                    parent == null || parent.getName().startsWith("#") ? null : parent.getName(),
                    info.superUid(), c instanceof AstAbstractClafer, info.cardMax(), false));
        }
        InstanceNames.Schema schema = new InstanceNames.Schema(declarations);
        Map<String, Sugarer.ClaferInfo> clafers = new HashMap<>();
        infos.forEach((uid, i) -> clafers.put(uid, new Sugarer.ClaferInfo(i.ident(), i.superUid(),
                i.reference())));
        // JSON and --useuids use qualified presentation names.
        boolean useUids = options.has("useuids") || options.has("json");
        return new IgNames(new Sugarer.Naming(clafers, uid -> uid, useUids,
                options.has("addtypes") && !options.has("json"), Map.of(), schema),
                infos);
    }

    /**
     * The model as the Java frontend reads it, if it reads it without errors.
     */
    static Optional<ToIr.Result> ir(File file, OptionSet options) {
        if (!file.getName().endsWith(".cfr") || options.has("haskell-frontend")) {
            return Optional.empty();
        }
        try {
            if (Utils.isExplicitModel(file, options)) {
                return Optional.empty();
            }
            ToIr.Result ir = ToIr.toIr(CompilerOptions.read(file, options));
            return ir.messages().isEmpty() ? Optional.of(ir) : Optional.empty();
        } catch (Exception e) {
            return Optional.empty();
        }
    }

    // the clafers of a model that the Java frontend does not read (an explicit or .js model, or one
    // that the Haskell compiler compiles): the name is the UID without the compiler's prefix
    private static Map<String, JsonGenerator.Info> fromAst(AstModel model) {
        Map<String, JsonGenerator.Info> out = new HashMap<>();
        for (AstAbstractClafer a : model.getAbstracts()) {
            add(a, out);
        }
        for (AstConcreteClafer c : model.getChildren()) {
            add(c, out);
        }
        return out;
    }

    private static void add(AstClafer c, Map<String, JsonGenerator.Info> out) {
        if (c.getName().startsWith("#")) {
            c.getChildren().forEach(x -> add(x, out));
            return;
        }
        String uid = c.getName();
        String ident = uid.contains("__") ? uid.substring(uid.lastIndexOf("__") + 2)
                : uid.replaceFirst("^c[0-9]+_", "");
        String superUid = c.hasSuperClafer() && !c.getSuperClafer().getName().startsWith("#")
                ? c.getSuperClafer().getName() : null;
        String reference = null;
        if (c.hasRef()) {
            AstRef ref = c.getRef();
            String target = ref.getTargetType().getName();
            reference = target.equals("int") ? "integer" : target;
        }
        int low = 1;
        int high = 1;
        if (c instanceof AstConcreteClafer cc) {
            Card card = cc.getCard();
            low = card.getLow();
            high = card.hasHigh() ? card.getHigh() : -1;
        } else {
            low = 0;
            high = -1;
        }
        out.put(uid, new JsonGenerator.Info(ident, superUid, reference, low, high));
        for (AstConcreteClafer child : c.getChildren()) {
            add(child, out);
        }
    }

    /**
     * @return what the JSON has of a clafer, by its UID
     */
    JsonGenerator.Info info(String uid) {
        return infos.get(uid);
    }

    String text(ClaferModel named, OptionSet options) {
        return text(named, options, options.has("prettify"));
    }

    String text(ClaferModel named, OptionSet options, boolean prettify) {
        return prettify || options.has("useuids") || options.has("all")
                ? named.toString() : InstanceText.formal(named, this::info);
    }

    /**
     * The instance with shared presentation names.
     */
    ClaferModel name(InstanceModel instance) {
        List<ClaferModel.Clafer> top = new ArrayList<>();
        for (InstanceClafer c : instance.getTopClafers()) {
            top.add(raw(c));
        }
        return Sugarer.sugarInstance(naming, new ClaferModel(top));
    }

    // each instance by the UID of its clafer and its number among the instances of that clafer
    private static ClaferModel.Id id(InstanceClafer c) {
        return new ClaferModel.Id(c.getType().getName(), c.getId());
    }

    private static ClaferModel.Clafer raw(InstanceClafer c) {
        ClaferModel.Value value = null;
        if (c.hasRef()) {
            Object ref = c.getRef();
            value = switch (ref) {
                case InstanceClafer r -> new ClaferModel.AliasValue(id(r));
                case Integer i -> new ClaferModel.IntValue(i);
                case BigDecimal d -> new ClaferModel.DecimalValue(d);
                default -> new ClaferModel.StringValue(ref.toString());
            };
        }
        List<ClaferModel.Clafer> children = new ArrayList<>();
        for (InstanceClafer child : c.getChildren()) {
            children.add(raw(child));
        }
        return new ClaferModel.Clafer(id(c), c.getType().getName(), value, children);
    }
}
