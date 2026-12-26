# Working on chocosolver (`claferc`, `clafersg`, `clafer-ls`)

This repository (`gsdlab/chocosolver`) is a Java 21 Maven multi-module project:

- `frontend/` — Clafer parser, resolver, scope analyzer, and `claferc` CLI (`org.clafer:clafer-frontend`)
- `alloy/` — Alloy 6 / Kodkod backend (`org.clafer:clafer-alloy`)
- `z3/` — Z3 backend for static, optimization, and temporal/k-induction solving (`org.clafer:clafer-z3`)
- `solver/` — Choco backend and `clafersg` CLI/REPL (`org.clafer:clafersg`)
- `lsp/` — Clafer language server `clafer-ls` (`org.clafer:clafer-language-server`)
- `release/` and `ci/` — zero-dependency Python 3.12 packaging, changelog, and verification scripts

## Changelog (Required for Pull Requests)

**Do NOT edit `CHANGES.md` directly in regular pull requests.** Direct edits to `CHANGES.md` cause merge conflicts across parallel branches and are rejected by CI (`.github/workflows/changelog.yml`).

Instead, for every PR with user-visible changes, add a new fragment file in `changelog.d/`:

```text
changelog.d/<slug>.<category>.md
```

- **`<slug>`**: lowercase ASCII letters, digits, and hyphens only (`^[a-z0-9][a-z0-9-]*$`). Prefix with the GitHub issue number when applicable (for example, `changelog.d/189-decimal-double-diagnostic.frontend.md`).
- **`<category>`** (must be one of):
  - `z3` — The Z3 backend
  - `alloy` — The Alloy backend
  - `choco` — The Choco backend
  - `frontend` — The language and frontend (`claferc`, parser, resolver, types, scopes)
  - `lsp` — The language server (`clafer-ls`)
  - `cli` — Shared `clafersg` CLI/REPL, JSON/DOT output, `--backend auto`
  - `release` — Release, packaging, CI, benchmarks, docs, contributor tooling
  - `other` — Anything that does not fit above
- **Content**: write a concise, user-facing Markdown paragraph (no `#` headings). Mention `(fixes #NNN)` if fixing an issue. Do **not** hardcode the PR number — `release/changelog.py build` links the squash-merge PR number automatically from git history.
- **Do not delete or modify other PRs' fragments** under `changelog.d/`.
- **Internal-only PRs** (pure refactors, typo fixes, or CI tweaks with no user-visible effect): either add a `.release.md` fragment or ask a maintainer to add the `no-changelog` label to the PR.

Verify your PR locally before pushing (works on committed and uncommitted/untracked files):

```sh
python3 release/changelog.py check --base <base-branch>
```

For example, `--base release-0-6-2` or `--base master`. See [changelog.d/README.md](changelog.d/README.md) for full details and examples.

### Assembling `CHANGES.md` Before a Release (Maintainers)

Before cutting a release (on a PR labeled `release` or a `release-*` branch merging into `master`):

```sh
python3 release/changelog.py build --date "<Month Day, Year>"
# or: make changelog DATE="Dec 30, 2026"
```

This groups all fragments in `changelog.d/` into `CHANGES.md`, auto-links their PR numbers from git history, and deletes the fragment files. You can preview first with `--dry-run` and edit `CHANGES.md` afterward for final release polish. Release PRs fail CI if any unreleased fragment remains in `changelog.d/`.

## Build and Verification

- Build and test everything: `mvn -B -ntp verify`
- Test a single module (faster during iteration): `mvn -B -ntp -pl <module> -am test` (e.g. `-pl z3 -am`, `-pl frontend -am`, `-pl alloy -am`, `-pl solver -am`, `-pl lsp -am`)
- Run release Python unit tests (including changelog tooling): `python3 -m unittest discover -s release -p 'test_*.py'`
- Verify CI release/conformance scripts: see [.github/workflows/ci.yml](.github/workflows/ci.yml)
