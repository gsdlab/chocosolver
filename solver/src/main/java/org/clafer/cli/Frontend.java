package org.clafer.cli;

import java.io.File;
import java.io.IOException;
import java.io.PrintStream;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import joptsimple.OptionSet;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferOption;
import org.clafer.frontend.ClaferExecutable;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.ToIr;
import org.clafer.javascript.Javascript;
import org.clafer.javascript.JavascriptFile;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;

/**
 * Reads a {@code .cfr} model that is not an explicit model: with the Java
 * frontend ({@link ToIr}, then {@link ToAst}) in this JVM. Java diagnostics and
 * failures are final; compilation is never retried with another frontend.
 * With explicit {@code --haskell-frontend}, the Haskell compiler
 * ({@code clafer -k -m choco}) writes a {@code .js} file which is read with Rhino.
 * That compiler is {@link ClaferExecutable#find()}: {@code clafer} next to
 * {@code clafersg.jar}, as in Clafer Tools, or on the {@code PATH}.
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
        ToIr.Result ir = ToIr.toIr(files);
        if (warnings != null) reportWarnings(ir, warnings);
        List<String> errors = ir.messages();
        if (errors.isEmpty()) {
            ToAst.Result built = ToAst.toAst(ir.model());
            // a construct that ToAst refuses can be reached twice, e.g., in a set expression
            errors = built.diagnostics().stream().map(ir.files()::format).distinct().toList();
            if (errors.isEmpty()) {
                Scope scope = ScopeFile.parse(ir.scopes().orElseThrow().scopeFile(), file.getPath() + "-scope")
                        .applyTo(Scope.builder().toScope(), built.model());
                return ChocoEscapes.apply(files, new JavascriptFile(built.model(), scope,
                        ClaferOption.Default, built.objectives(), built.assertions(), true));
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
            return haskell(file, options);
        }
        try {
            return readWithJava(file, CompilerOptions.read(file, options), System.err);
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

    /**
     * Compiles the model with the Haskell compiler and reads its {@code .js}
     * file, next to the model.
     *
     * @throws ModelException with the compiler's output, if it does not
     * compile the model or cannot be run
     */
    private static JavascriptFile haskell(File file, OptionSet options) throws ModelException, IOException {
        String fileName = file.getPath();
        File jsFile = new File(fileName.substring(0, fileName.lastIndexOf('.')) + ".js");
        jsFile.delete();
        List<String> command = new ArrayList<>(List.of(ClaferExecutable.find(), "-k", "-m", "choco"));
        for (Object i : options.valuesOf("import")) {
            command.add("--import=" + i);
        }
        for (Object root : options.valuesOf("import-root")) {
            command.add("--import-root=" + root);
        }
        if (options.has("public-imports")) {
            command.add("--public-imports");
        }
        if (options.has("import-base")) {
            command.add("--import-base=" + options.valueOf("import-base"));
        }
        command.add(fileName);
        String output;
        int exitValue;
        try {
            Process compiler = new ProcessBuilder(command).redirectErrorStream(true).start();
            output = new String(compiler.getInputStream().readAllBytes());
            exitValue = compiler.waitFor();
        } catch (IOException e) {
            throw new ModelException("Could not run the Clafer compiler (clafer): " + e.getMessage());
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new ModelException("The Clafer compiler (clafer) was interrupted");
        }
        // clafer exits with 0 also when the model has no Choco output (e.g., temporal operators)
        if (exitValue != 0 || !jsFile.exists()) {
            throw new ModelException(output.strip() + "\nClafer compilation failed. Aborting...");
        }
        try {
            return Javascript.readModel(jsFile);
        } catch (IOException e) {
            throw e;
        } catch (Exception e) {
            throw new ModelException("Unhandled compilation error occured. Please report this problem.\n"
                    + e.getMessage());
        }
    }
}
