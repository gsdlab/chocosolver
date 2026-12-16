package org.clafer.cli;

import java.io.File;
import java.io.IOException;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Optional;
import joptsimple.OptionSet;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.ModelOptions;

/** Source compiler options shared by solver selection, compilation, metadata and reloads. */
final class CompilerOptions {
    private CompilerOptions() {}
    private static final List<String> FLAGS = List.of("i", "l", "c", "f");

    static boolean requested(OptionSet options) {
        return options.has("ss") || FLAGS.stream().anyMatch(options::has);
    }

    static void validate(File file, OptionSet options) throws IOException {
        if (!requested(options)) return;
        if (!file.getName().endsWith(".cfr") || options.has("haskell-frontend") || Utils.isExplicitModel(file, options))
            throw new IllegalArgumentException("Compiler options require a rich .cfr model and the Java frontend");
        if (options.has("ss")) simpleScopes(options);
    }

    private static boolean simpleScopes(OptionSet options) {
        return switch (options.valueOf("ss").toString().toLowerCase(Locale.ROOT)) {
            case "simple" -> true;
            case "none" -> false;
            default -> throw new IllegalArgumentException("--ss/--scope-strategy must be none or simple; full is not supported by the Java compiler");
        };
    }

    static ModelFiles read(File file, OptionSet options) {
        List<String> imports = options.valuesOf("import").stream().map(Object::toString).toList();
        ModelFiles files = ModelFiles.read(file.getPath(), imports, p -> Optional.empty(), Frontend.restrictions(options));
        return apply(files, options);
    }

    static ModelFiles apply(ModelFiles files, OptionSet options) {
        ModelOptions original = files.options();
        var flags = new LinkedHashSet<>(original.others());
        for (String flag : FLAGS) if (options.has(flag)) flags.add("-" + flag);
        var merged = new ModelOptions(original.core(), original.traceLength(), original.minInt(), original.maxInt(),
                original.decimalDigits(), options.has("ss") ? simpleScopes(options) : original.simpleScopes(),
                original.imports(), java.util.Set.copyOf(flags));
        // Keep the source files intact: diagnostic positions still refer to the user's source.
        return new ModelFiles(files.files(), merged, files.errors());
    }
}
