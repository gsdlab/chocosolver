# Upgrade acceptance with existing settings

This suite simulates the maintainer's migration inside disposable directories. It never opens a real user profile, modifies a deployed installation, or implements an automatic settings migration. The maintainer remains responsible for the actual changes described in the [deployment handoff](../../deployment/README.md).

The same persisted settings files and workspace are reused through these stages:

1. Start with persisted legacy compiler/tool-directory settings and custom user/workspace preferences. A retained legacy installation contains tripwire commands; it is not a running historical release. Preflight must flag the legacy settings.
2. Simulate changing only the user compiler, tool directory and arguments. Preflight must flag the remaining workspace argument override. The packaged compiler/solver must reject the retired requests without modifying existing source or output artifacts.
3. Explicitly update the workspace layer too. Preflight must find no remaining items for these selected settings.
4. Retained `.js` input and native `.cfr` input must solve; old installation files and candidate bundle contents must remain intact.

A Java subprocess positive control proves the compiler tripwire works before the scenarios run. The report records that no deployment has been migrated. Archive and bundle integrity checks prevent testing a mixed installation.

The checks run on every push and pull request in the main `verify` job, on Linux, Windows and Apple Silicon. They invoke the archive's `claferc` and `clafersg` launchers (`.cmd` via `cmd /c` on Windows) rather than `java -jar` directly, on an extracted archive. Editors are not run here: they test the tools in their own CI, and together in the integration CI of the `clafer-tools` repository. Private service/container upgrades are outside this suite.

## Run locally

Build/package the candidate, then, with Java 21+ and Python 3.11+:

```sh
python3 ci/upgrade/verify.py --archive /path/to/clafer-tools-java-0.6.1.tar.gz \
  --sha256 THE_VERIFIED_ARCHIVE_SHA256 --report target/upgrade/report.json
```

It establishes the described upgrade path and preserved data; it does not certify arbitrary wrappers, every historical release, or the maintainer's private deployment. No Haskell compiler is required, installed or invoked.
