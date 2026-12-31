# `clafer-ls` — Clafer Language Server

`clafer-ls` (Maven module `lsp/`, artifact `org.clafer:clafer-language-server`)
is a [Language Server Protocol](https://microsoft.github.io/language-server-protocol/)
server for Clafer built on [Eclipse LSP4J](https://github.com/eclipse-lsp4j/lsp4j).
It is used by [clafer-vscode](https://github.com/gsdlab/clafer-vscode) and works
with any editor that has an LSP client.

## Running

The server communicates over JSON-RPC on `stdin`/`stdout` (`--stdio` is accepted):

```sh
clafer-ls --stdio
# or directly via JAR:
java -jar clafer-ls.jar --stdio
```

## Capabilities

Using the Java frontend, `clafer-ls` analyzes open `.cfr` documents and their
imported files on every edit and provides:

* **Diagnostics:** Syntax, resolution, and warning diagnostics at exact UTF-16 character positions (errors in an imported file are also surfaced on line 1 of the importing model).
* **Document outline:** Document symbols, even while the model contains errors.
* **Navigation & hover:** Go to definition, find references, and hover for clafers as well as quantifier and `let` local variables.
* **Completion:** Names in scope, and after `.`, the children of the resolved path.
* **Rename:** Rename clafers or local variables (refuses reserved keywords and colliding names).

## Building & Packaging

`mvn package` produces
`lsp/target/clafer-language-server-<version>-jar-with-dependencies.jar`. Running
`make install to=<target path>` (or assembling a release archive with
[release/package.py](../release/package.py)) installs it alongside `clafersg.jar`
as `clafer-ls.jar` with the `clafer-ls` launcher script.
