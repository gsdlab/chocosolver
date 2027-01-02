package org.clafer.cli;

import java.io.File;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.function.UnaryOperator;
import org.clafer.ig.Backend;
import org.clafer.ig.JsonGenerator;
import org.clafer.ig.Repl;
import org.clafer.z3.Z3Backend;

/**
 * The Z3 REPL with the scope commands of the Choco-solver and Alloy REPLs, which the web tools send
 * whichever backend {@code --backend auto} chooses: {@code S}/{@code SetGlobalScope},
 * {@code I}/{@code IncGlobalScope}, {@code s}/{@code setScope}, {@code i}/{@code incScope},
 * {@code m}/{@code maxInt}/{@code maxint} and {@code v}/{@code saveScopes}. A change reads the
 * model again with the new scopes, as {@code r} does.
 */
final class ScopedRepl implements Backend {

    private final Z3Backend backend;
    private final Z3Cli.ReplScopes overrides;
    private final String scopesFile;
    private final int initialGlobal;

    ScopedRepl(Z3Backend backend, Z3Cli.ReplScopes overrides, File model, int initialGlobal) {
        this.initialGlobal = initialGlobal;
        this.backend = backend;
        this.overrides = overrides;
        String path = model.getPath();
        int dot = path.lastIndexOf('.');
        this.scopesFile = (dot > path.lastIndexOf(File.separatorChar) ? path.substring(0, dot) : path) + ".cfr-scope";
    }

    @Override
    public boolean command(Repl.Io io, String input, List<String> words, Repl.Context context) throws Exception {
        if (words.isEmpty()) {
            return backend.command(io, input, words, context);
        }
        String name = words.get(0);
        switch (name) {
            case "S", "SetGlobalScope" -> {
                Integer n = words.size() == 2 ? natural(words.get(1)) : null;
                if (n == null) {
                    io.out().println("The format of the command is: 'S <integer>'");
                } else {
                    change(io, () -> overrides.global = n, "Global scope = " + n);
                }
            }
            case "I", "IncGlobalScope" -> {
                Integer n = words.size() == 1 ? Integer.valueOf(1) : words.size() == 2 ? integer(words.get(1)) : null;
                if (n == null) {
                    io.out().println("The format of the command is: 'I <integer?>'");
                } else {
                    int global = Math.max(0, globalScope() + n);
                    change(io, () -> overrides.global = global, "Global scope = " + global);
                }
            }
            case "s", "setScope" -> {
                Integer n = words.size() == 3 ? natural(words.get(2)) : null;
                if (n == null) {
                    io.out().println("The format of the command is: 's <claferUID> <integer>'");
                } else if (known(io, words.get(1))) {
                    change(io, () -> overrides.clafers.put(words.get(1), n), words.get(1) + " scope = " + n);
                }
            }
            case "i", "incScope" -> {
                Integer n = words.size() == 2 ? Integer.valueOf(1) : words.size() == 3 ? integer(words.get(2)) : null;
                if (n == null) {
                    io.out().println("The format of the command is: 'i <claferUID> <integer?>'");
                } else if (known(io, words.get(1))) {
                    int scope = (int) Math.max(0, backend.scopes().get(words.get(1)) + n);
                    change(io, () -> overrides.clafers.put(words.get(1), scope), words.get(1) + " scope = " + scope);
                }
            }
            case "m", "maxInt", "maxint" -> {
                Integer n = words.size() == 2 ? natural(words.get(1)) : null;
                if (n == null) {
                    io.out().println("The format of the command is: 'm <integer>'");
                } else {
                    change(io, () -> overrides.maxInt = n, "Max Integer: " + n);
                }
            }
            case "v", "saveScopes" -> {
                List<ClaferNameScopePair> pairs = new ArrayList<>();
                pairs.add(new ClaferNameScopePair("", globalScope()));
                backend.scopes().forEach((uid, scope) -> pairs.add(new ClaferNameScopePair(uid, Math.toIntExact(scope))));
                Collections.sort(pairs);
                Utils.produceScopeFile(pairs, scopesFile);
            }
            default -> {
                return backend.command(io, input, words, context);
            }
        }
        return true;
    }

    private int globalScope() {
        return overrides.global != null ? overrides.global : initialGlobal;
    }

    private boolean known(Repl.Io io, String uid) {
        if (backend.scopes().containsKey(uid)) {
            return true;
        }
        io.out().println("The model has no clafer " + uid);
        return false;
    }

    private interface Change {

        void apply();
    }

    // applies the change and reads the model again, or undoes it if the model cannot be read so
    private void change(Repl.Io io, Change change, String done) throws Exception {
        Integer global = overrides.global;
        Integer maxInt = overrides.maxInt;
        Map<String, Integer> clafers = Map.copyOf(overrides.clafers);
        change.apply();
        try {
            backend.command(io, "r", List.of("r"), null);
        } catch (Exception e) {
            overrides.global = global;
            overrides.maxInt = maxInt;
            overrides.clafers.clear();
            overrides.clafers.putAll(clafers);
            throw e;
        }
        io.out().println(done);
    }

    private static Integer integer(String s) {
        try {
            return Integer.valueOf(s);
        } catch (NumberFormatException e) {
            return null;
        }
    }

    private static Integer natural(String s) {
        Integer n = integer(s);
        return n == null || n < 0 ? null : n;
    }

    @Override
    public String help() {
        return backend.help() + "S N (SetGlobalScope), I [N] (IncGlobalScope), s UID N (setScope), i UID [N] (incScope),"
                + " maxint N, saveScopes\n";
    }

    @Override public boolean isDynamic() { return backend.isDynamic(); }
    @Override public String prompt() { return backend.prompt(); }
    @Override public void start(Repl.Io io) throws Exception { backend.start(io); }
    @Override public Shown next(Repl.Io io) throws Exception { return backend.next(io); }
    @Override public Shown fork(Repl.Io io, int state) throws Exception { return backend.fork(io, state); }
    @Override public Shown nextConfiguration(Repl.Io io) throws Exception { return backend.nextConfiguration(io); }
    @Override public void check(Repl.Io io, Integer line, Repl.Displayer display) throws Exception { backend.check(io, line, display); }
    @Override public void unknown(Repl.Io io, String input) { backend.unknown(io, input); }
    @Override public int number(Repl.Context context) { return backend.number(context); }
    @Override public String show(int n, Shown shown) { return backend.show(n, shown); }
    @Override public UnaryOperator<String> names() { return backend.names(); }
    @Override public JsonGenerator.Info jsonInfo(String uid) { return backend.jsonInfo(uid); }
    @Override public String modelFileName() { return backend.modelFileName(); }
    @Override public void quit() { backend.quit(); }
}
