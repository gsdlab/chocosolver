package org.clafer.cli;

import java.io.File;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import joptsimple.OptionSet;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferOption;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.Scopes;
import org.clafer.frontend.ToIr;
import org.clafer.javascript.JavascriptFile;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;

/**
 * Reads a {@code .cfr} model that is not an explicit model: with the Java
 * frontend ({@link ToIr}, then {@link ToAst}) in this JVM. Java diagnostics and
 * failures are final; compilation is never retried with another frontend.
 * <p>
 * The imports are read as the compiler reads them, URLs included, with the
 * restrictions of {@code --import-root}, {@code --public-imports} and
 * {@code --import-base} ({@link ModelFiles.ImportOptions}).
 * <p>
 * The model's scopes are those of its explicit model's scope file
 * ({@link org.clafer.frontend.Scopes}), as the compiler writes them with
 * {@code -m clafer --meta-data}.
 */
public final class Frontend {

    static final String LegacyFrontendMessage = "--haskell-frontend has been retired. Remove it to compile .cfr with Java; "
            + "existing .js input remains supported. For historical behavior, use a separate legacy Clafer release.";

    private Frontend() {
    }

    /**
     * A model that cannot be read.
     */
    public static class ModelException extends Exception {

        private static final long serialVersionUID = 1L;

        public ModelException(String message) {
            super(message);
        }
    }

    /**
     * Reads a {@code .cfr} model with the Java frontend, without a fallback.
     *
     * @param file the model
     * @param imports the imports of the command line
     * @return the model, with the scopes of its explicit model's scope file
     * @throws ModelException with the errors of the model, each at its
     * position in its file
     */
    public static JavascriptFile readWithJava(File file, List<String> imports) throws ModelException {
        return readWithJava(file, imports, ModelFiles.ImportOptions.Default);
    }

    /**
     * Reads a {@code .cfr} model with the Java frontend, without a fallback.
     *
     * @param file the model
     * @param imports the imports of the command line
     * @param restrictions the restrictions of the imports
     * @return the model, with the scopes of its explicit model's scope file
     * @throws ModelException with the errors of the model, each at its
     * position in its file
     */
    public static JavascriptFile readWithJava(File file, List<String> imports, ModelFiles.ImportOptions restrictions)
            throws ModelException {
        return readWithJava(file, imports, restrictions, null);
    }

    private static JavascriptFile readWithJava(File file, List<String> imports,
            ModelFiles.ImportOptions restrictions, PrintStream warnings) throws ModelException {
        return readWithJava(file, ModelFiles.read(file.getPath(), imports, p -> Optional.empty(), restrictions), warnings);
    }

    private static JavascriptFile readWithJava(File file, ModelFiles files, PrintStream warnings) throws ModelException {
        return readWithJava(file, files, warnings, null, null);
    }

    private static JavascriptFile readWithJava(File file, ModelFiles files, PrintStream warnings,
            int[] scopeRange, OptionSet options) throws ModelException {
        ToIr.Result ir = ToIr.toIr(files);
        if (warnings != null) reportWarnings(ir, warnings);
        List<String> errors = ir.messages();
        if (errors.isEmpty()) {
            ToAst.Result built = ToAst.toAst(ir.model());
            // a construct that ToAst refuses can be reached twice, e.g., in a set expression
            errors = built.diagnostics().stream().map(ir.files()::format).distinct().toList();
            if (errors.isEmpty()) {
                var opts = ir.files().options();
                var ranges = ir.scopes().orElseThrow();
                var integers = new Utils.IntegerBounds(ranges.intLow(), ranges.intHigh(),
                        opts.minInt().isPresent(), opts.maxInt().isPresent());
                boolean usableSourceRange = ranges.intLow() <= ranges.intHigh()
                        && ranges.intLow() >= Integer.MIN_VALUE && ranges.intHigh() <= Integer.MAX_VALUE;
                if (!usableSourceRange) {
                    integers = Utils.resolveIntegerBounds(scopeRange == null ? ranges.intLow() : scopeRange[0],
                            scopeRange == null ? ranges.intHigh() : scopeRange[1],
                            scopeRange != null || opts.minInt().isPresent(),
                            scopeRange != null || opts.maxInt().isPresent(), options);
                }
                // Preserve the compiler's other defaults, including multiplication bounds.
                // An empty or unrepresentable source range has no usable multiplication default; in that case
                // derive it from the corrected final range instead of constructing an invalid Scope.
                var initial = usableSourceRange ? ranges
                        : new Scopes(ranges.clafers(), integers.low(), integers.high(),
                                ranges.stringLength(), ranges.decimalDigits());
                Scope scope = ScopeFile.parse(initial.scopeFile(), file.getPath() + "-scope")
                        .applyTo(Scope.builder().toScope(), built.model());
                scope = integers.applyTo(scope.toBuilder()).toScope();
                JavascriptFile escaped = ChocoEscapes.apply(files, new JavascriptFile(built.model(), scope,
                        ClaferOption.Default, built.objectives(), built.assertions(), true));
                // Escapes can change the source scope. Scope-file and CLI overrides still come last.
                scope = escaped.getScope();
                var effective = Utils.resolveIntegerBounds(scopeRange == null ? scope.getIntLow() : scopeRange[0],
                        scopeRange == null ? scope.getIntHigh() : scopeRange[1],
                        scopeRange != null || scope.isIntLowExplicit(),
                        scopeRange != null || scope.isIntHighExplicit(), options);
                return new JavascriptFile(escaped.getModel(), effective.applyTo(scope.toBuilder()).toScope(),
                        escaped.getOption(), escaped.getObjectives(), escaped.getAssertions(),
                        escaped.hasIntRange(), escaped.hasChocoEscapes());
            }
        }
        throw new ModelException(String.join("\n", errors));
    }

    /**
     * Reads a {@code .cfr} model.
     *
     * @param file the model
     * @param options the command line
     * @param out command output stream, retained for API compatibility
     * @return the model, its scopes, objectives and assertions
     * @throws ModelException with the errors of the model
     */
    public static JavascriptFile read(File file, OptionSet options, PrintStream out)
            throws ModelException, IOException {
        List<String> imports = new ArrayList<>();
        for (Object i : options.valuesOf("import")) {
            imports.add(i.toString());
        }
        if (options.has("haskell-frontend")) {
            throw new ModelException(LegacyFrontendMessage);
        }
        try {
            File scopePath = Utils.scopeFile(file, options);
            int[] range = scopePath == null ? null
                    : ScopeFile.parse(Files.readString(scopePath.toPath()), scopePath.getPath()).intRange();
            return readWithJava(file, CompilerOptions.read(file, options), System.err, range, options);
        } catch (org.clafer.ast.AstException e) {
            throw new ModelException(e.getMessage());
        } catch (RuntimeException e) {
            throw new ModelException("The Java frontend failed on the model: " + e);
        }
    }

    static void reportWarnings(ToIr.Result ir, PrintStream out) {
        ir.warnings().forEach(w -> out.println("Warning: " + ir.files().format(w)));
    }

    /**
     * The restrictions of the imports of the command line.
     */
    static ModelFiles.ImportOptions restrictions(OptionSet options) {
        List<String> roots = new ArrayList<>();
        for (Object root : options.valuesOf("import-root")) {
            roots.add(root.toString());
        }
        Optional<String> base = options.has("import-base")
                ? Optional.of(options.valueOf("import-base").toString()) : Optional.empty();
        return new ModelFiles.ImportOptions(roots, options.has("public-imports"), base, true);
    }

}
