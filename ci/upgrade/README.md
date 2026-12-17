# Upgrade acceptance with existing settings

This suite simulates the maintainer's migration inside disposable directories. It never opens a real user profile, modifies a deployed installation, or implements an automatic settings migration. The maintainer remains responsible for the actual changes described in the [deployment handoff](../../deployment/README.md).

The same real VS Code profile and workspace are reused through these stages:

1. Start with persisted legacy compiler/tool-directory settings and custom user/workspace preferences. The extension must leave them unchanged. A retained legacy installation contains tripwire commands; it is not a running historical release.
2. Simulate changing only the user compiler, tool directory and arguments. The real editor must still resolve the old workspace argument override. Preflight must flag that override. The packaged compiler/solver must reject the retired requests without modifying existing source or output artifacts.
3. Explicitly update the workspace layer too. Preflight must find no remaining items for these selected settings. The editor must use the selected Java bundle even with legacy tools earlier on PATH, show native errors, recover on correction and validate with the bundled Alloy tool.
4. Restart the editor with the same settings and directories. Compilation must still work. Retained `.js` input and native `.cfr` input must solve; unrelated preferences, old installation files and candidate bundle contents must remain intact.

A Java subprocess positive control proves the compiler tripwire works before the scenarios run. The report requires a fresh successful result from every editor stage and records that no deployment has been migrated. Logs are retained on failure. Consumer checkout, archive and bundle integrity checks prevent testing an unintended editor or mixed installation.

The full editor workflow (`.github/workflows/upgrade-acceptance.yml`) runs manually via `workflow_dispatch` on Linux, Windows and Apple Silicon so it can be executed on the release candidate alongside strict retirement and combined release acceptance. The Java-side checks (`--no-editor`) run on every push and pull request in the main `verify` job. Both invoke the archive's `claferc` and `clafersg` launchers (`.cmd` via `cmd /c` on Windows) rather than `java -jar` directly. It builds one candidate per platform and tests an extracted archive. The real editor is pinned in `consumer.json`; changing that pin requires rerunning the full suite. The legacy and partial stages inspect settings without invoking the deliberately selected old compiler. Retired-command errors are exercised through the packaged CLIs; migrated editor stages exercise real compilation. Sublime UI hosting and private service/container upgrades are outside this suite.

## Run locally

Build/package the candidate with the legacy-command cutover, and check out the pinned VS Code revision. Install its locked npm dependencies. Provide Java 21+, Node 24, Python 3.11+, and Xvfb on Linux. Then run:

```sh
python3 ci/upgrade/verify.py --archive /path/to/clafer-tools-java-0.6.1.tar.gz \
  --sha256 THE_VERIFIED_ARCHIVE_SHA256 --vscode /path/to/pinned-clafer-vscode \
  --report target/upgrade/report.json
```

To run only the Java-side checks without a VS Code checkout or Node/Xvfb, pass `--no-editor` and omit `--vscode`:

```sh
python3 ci/upgrade/verify.py --no-editor --archive /path/to/clafer-tools-java-0.6.1.tar.gz \
  --sha256 THE_VERIFIED_ARCHIVE_SHA256 --report target/upgrade/report.json
```

Run the full suite alongside strict retirement and combined release acceptance on the final release candidate. It establishes the described upgrade path and preserved data; it does not certify arbitrary wrappers, all editor versions, every historical release, or the maintainer's private deployment. No Haskell compiler is required, installed or invoked.
