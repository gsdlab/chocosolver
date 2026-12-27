package org.clafer.alloy.solve;

import java.util.LinkedHashMap;
import java.util.Map;
import org.clafer.alloy.AlloyGenerator;
import org.clafer.frontend.Core;
import org.clafer.frontend.ToIr;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Solution;
import org.clafer.ig.Sugarer;

/** Decode stored Alloy XML using the original model's names and string literals; never run a solver. */
public final class AlloySolutionImporter {
    private AlloySolutionImporter() {}

    public record Imported(Solution solution, Map<String, JsonGenerator.Info> infos) {}

    public static Imported read(ToIr.Result model, String xml, boolean useUids, boolean addTypes) throws Exception {
        if (!model.messages().isEmpty()) throw new IllegalArgumentException(String.join("\n", model.messages()));
        var translation = AlloyGenerator.translate(model.model(), model.scopes().orElseThrow().clafers(),
                model.model().options().traceLength().orElse(10));
        Map<String, String> names = translation.alloyNames();
        Map<String, String> uids = new LinkedHashMap<>();
        names.forEach((uid, alloy) -> uids.put(alloy, uid));
        Map<String, Sugarer.ClaferInfo> infos = new LinkedHashMap<>();
        for (var c : model.names().clafers()) {
            String name = names.getOrDefault(c.uid(), c.uid());
            infos.put(name, new Sugarer.ClaferInfo(c.name(),
                    c.superClafer().map(s -> names.getOrDefault(s.uid(), s.uid())).orElse(null),
                    c.reference().flatMap(r -> r.primitive()).orElse(null)));
        }
        var naming = new Sugarer.Naming(infos, name -> uids.getOrDefault(name, name), useUids, addTypes,
                translation.strings(), org.clafer.ig.InstanceNames.Schema.of(model.names().clafers()));
        boolean temporal = model.model().options().traceLength().isPresent() || Core.firstTemporal(model.model()).isPresent();
        return new Imported(AlloyXml.importSolution(xml, temporal, naming), JsonGenerator.infos(model.names().clafers()));
    }
}
