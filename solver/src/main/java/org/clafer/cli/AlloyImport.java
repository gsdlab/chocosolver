package org.clafer.cli;

import java.io.File;
import java.nio.file.Files;
import java.util.List;
import joptsimple.OptionSet;
import org.clafer.alloy.solve.AlloySolutionImporter;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.SolutionView;

/** The saved-solution CLI path is independent of backend selection and solver initialization. */
final class AlloyImport {
    private AlloyImport() {}

    static void run(File model, OptionSet options) throws Exception {
        String backend = (String) options.valueOf("backend");
        if (!List.of("auto", "alloy").contains(backend))
            throw new IllegalArgumentException("--alloysolution requires --backend auto or alloy");
        for (String flag : List.of("repl", "all", "n", "v", "moo", "search", "scope", "scope-file", "savedir",
                "prettify", "decimal-digits", "maxint", "minint", "bitwidth", "tl", "diff", "noprint", "timeout",
                "time", "dataFile", "z3-improvement-limit", "z3-temporal-objectives", "z3-encoding-timeout",
                "z3-max-slots", "z3-enumerate-all")) {
            if (options.has(flag)) throw new IllegalArgumentException("--" + flag + " cannot be used with --alloysolution");
        }
        if (options.has("json") && options.has("dot")) {
            throw new IllegalArgumentException("--json and --dot cannot be used together");
        }
        if (!model.getName().endsWith(".cfr") || options.has("haskell-frontend") || Utils.isExplicitModel(model, options))
            throw new IllegalArgumentException("--alloysolution requires a rich .cfr model and the Java frontend");
        File file = (File) options.valueOf("alloysolution");
        if (!Files.exists(file.toPath())) {
            throw new IllegalArgumentException("Alloy solution file does not exist: " + file.getPath());
        }
        if (Files.isDirectory(file.toPath())) {
            throw new IllegalArgumentException("Alloy solution path is a directory: " + file.getPath());
        }
        var source = Temporal.load(model, options);
        if (!source.messages().isEmpty()) throw new IllegalArgumentException(String.join("\n", source.messages()));
        var imported = AlloySolutionImporter.read(source, Files.readString(file.toPath()),
                options.has("useuids") || options.has("json"), options.has("addtypes") && !options.has("json"));
        String result = options.has("json") ? JsonGenerator.solutionJSON(imported.solution(), imported.infos()::get)
                : options.has("dot") ? SolutionView.solutionDot(imported.solution())
                : SolutionView.solutionText(imported.solution());
        Frontend.reportWarnings(source, System.err);
        // Decode completely before touching the destination, including when it already exists.
        if (!result.endsWith("\n")) result += "\n";
        if (options.has("output")) Files.writeString(((File) options.valueOf("output")).toPath(), result);
        else System.out.print(result);
    }
}
