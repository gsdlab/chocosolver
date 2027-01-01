# Preparing a deployment for cutover

`preflight.py` inspects an extracted Java candidate and explicitly selected configuration files. It does not migrate an installation, alter settings, execute deployment scripts, invoke configured compilers, publish a release or restart services. The maintainer owns those deployment actions. The utility and the report can be used locally alongside their private parent repository; no access to that repository is required by CI.

Requires Python 3.11+. Run from this checkout, in the account/container environment that will actually run the tools:

```sh
python3 deployment/preflight.py --tools /opt/clafer-java-candidate \
  --vscode /path/to/Code/User/settings.json \
  --vscode /path/to/project/.vscode/settings.json \
  --sublime '/path/to/Clafer Tools.sublime-settings' \
  --web /path/to/ClaferIDE/Server/config.json \
  --backends /path/to/ClaferIDE/Server/Backends/backends.json \
  --deployment-file /path/to/clafer-tools/Dockerfile \
  --wiki-compiler /opt/clafer-java-candidate/claferc \
  --check-runtime --require-diagrams
```

Supply only applicable options; repeat file options for the other applications, user/workspace layers, Compose files, service units or scripts. `.code-workspace` settings and language-specific editor overrides are inspected too. JSON comments and trailing commas are accepted. No home-directory discovery or recursive scan occurs. `--wiki-compiler` takes the service's intended `CLAFERC` value, which is an executable path, not a shell command or JAR.

`--format json` writes a versioned report to stdout for local capture. Findings identify the file and setting/line plus the required action; configuration values, file snippets and subprocess output are not copied into the report. Reports still identify installation paths, so review them before publishing. Exit 0 means the selected inspection found no outstanding items, 1 means blockers or maintainer review remain, and 2 means invalid utility arguments. Every report explicitly leaves deployment retirement undeclared.

## What the checks establish

- Bundle file hashes agree with its manifest; compiler, solver, language server, Alloy validator, Ecore converter and platform launchers are present. This checks internal consistency, not the origin/authenticity of an archive. Verify the release checksum separately.
- Explicit legacy compiler selections and retired Choco-solver/AlloyLtl export or Haskell frontend flags are identified. Existing `.js` input and selecting Choco-solver remain supported.
- Editor tool directories are compared with the selected bundle. Layers are reported independently; the utility does not reproduce editor precedence or prove the consumer code has been upgraded. Missing explicit settings and server PATH resolution need maintainer review.
- Backend configurations identify generated-JavaScript consumers and optional claferIG dependencies. Retaining claferIG requires a matching separate legacy installation; changing static Alloy to a different solver is a semantic decision.
- With `--check-runtime`, only Java property/version and optional Graphviz version probes run, with timeouts. Use `--java` to select the intended runtime. This does not test native solver library loading; the release archive checks do that.
- Deployment text inspection identifies likely references but cannot interpret includes, shell expansion, Docker build stages, generated commands or live service environments. Those files always retain a manual-review finding. Variables and foreign/relative paths are not silently treated as verified paths. No configured wrapper is run.

## Maintainer handoff

1. Merge the reviewed Java/compiler consumer migrations and prepare one candidate with the reviewed consumer versions. Keep the old installation separate for deliberate legacy use or rollback.
2. Run preflight against the actual user, workspace and service files. Save its report locally. Resolve each finding in the relevant deployment repository; preserve unrelated settings and existing models/outputs.
3. Repeat preflight inside the target service/container environment. Run strict retirement and the integration tests of the `clafer-tools` repository against the final candidate. Gitit still needs its Haskell host; its Java adapter must not depend on the Haskell Clafer compiler.
4. The maintainer chooses whether each optional claferIG integration stays on a separate legacy deployment. Only then should they publish/install the candidate, restart the affected services and check their real workflows. Keep the previous service configuration available for rollback until the new deployment is accepted.

This preparation does not ask other contributors to migrate the maintainer's deployment or require them to share private configurations. A clean inspection is useful evidence for the selected inputs, not a declaration that every consumer or installation has migrated.

The [upgrade acceptance suite](../ci/upgrade/README.md) rehearses the user/workspace setting changes with retained legacy files in disposable directories; it runs the Java tools, not an editor. Its results supplement, rather than perform, the deployment steps above.
