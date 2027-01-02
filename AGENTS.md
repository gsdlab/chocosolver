# Working on clafer-java, formerly chocosolver (`claferc`, `clafersg`, `clafer-ls`)

This repository (`gsdlab/clafer-java`) is a Java 21 Maven multi-module project:

- `frontend/` — Clafer parser, resolver, scope analyzer, and `claferc` CLI (`org.clafer:clafer-frontend`)
- `alloy/` — Alloy 6 / Kodkod backend (`org.clafer:clafer-alloy`)
- `z3/` — Z3 backend for static, optimization, and temporal/k-induction solving (`org.clafer:clafer-z3`)
- `solver/` — Choco-solver backend and `clafersg` CLI/REPL (`org.clafer:clafersg`)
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
  - `choco` — The Choco-solver backend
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

## Pull Requests, Stacking, and Merging

`master` and `release-*` are protected by a repository ruleset requiring **1 approving review** (retained across pushes) and the **`verify (ubuntu-latest)`** and **`Changelog fragment`** GitHub Actions checks (Organization Admins may bypass for version bumps and release commits).

### Opening & Flagging PRs

- **Create feature branches directly in `gsdlab/clafer-java`** (not personal forks) whenever you have push access, so native GitHub stacking, automatic base retargeting, and branch auto-deletion on merge work automatically.
- **Cross-platform CI flag:** If a PR touches native libraries, OS-specific paths/shells, Maven/packaging plugins (`pom.xml`, `release/`), or `.github/workflows/`, prepend this banner to the PR description:
  ```markdown
  > **CI requirement:** Must pass GitHub CI across Linux, macOS, and Windows.
  ```
  Otherwise, passing Linux CI (`verify (ubuntu-latest)` + the reviewer's Linux CI run) is sufficient; do not block merges on cancelled or unavailable macOS runners.

### Stacking Dependent PRs

- Stack PRs that conflict in code or tests linearly: PR `1/N` targets the release/default branch (`release-0-6-2` or `master`), and PR `i/N` targets PR `(i-1)`'s branch directly on `gsdlab/clafer-java` with a short top banner stating the merge order.
- **Advancing after a squash-merge (CRITICAL):** When the lower PR `#A` is squash-merged into `<target>`, **never run `git merge <target>` into the upper PR `#B`** — a 3-way merge against a squashed commit can silently duplicate code without reporting a conflict. Always replay only `#B`'s commits with `--onto`:
  ```sh
  git fetch upstream
  git rebase --onto upstream/<target> <old-A-head-sha>
  git push --force-with-lease
  ```
  Then retarget `#B` to `<target>` (if not auto-retargeted) and delete any temporary `stack/pr-<A>` mirror branch.

### Post-Approval Refresh & Merge Rule

Approvals stay valid after pushes, so before merging an approved PR compare the new head against the reviewer's approved `commit_id`:

```sh
# Latest approving review commit
gh api repos/gsdlab/clafer-java/pulls/<PR>/reviews \
  --jq '[.[] | select(.state=="APPROVED")] | last | {user: .user.login, commit_id}'

# Replay the approved commit onto <new-base> in memory and compare trees
# (handles pure rebases cleanly without hunk-line/context false positives;
# still produces a tree when only CHANGES.md conflicts):
T=$(git merge-tree --write-tree <new-base> <approved-sha> | head -1)
git diff --quiet "$T" HEAD -- . ':!CHANGES.md' ':!changelog.d' && echo fast-path || echo re-test

# To inspect what changed on a rebased commit series:
git range-diff <old-base>..<approved-sha> <new-base>..HEAD -- ':!CHANGES.md' ':!changelog.d'
```

- **Fast path (merge directly):** No post-approval push was needed, **or** the refresh changed only `CHANGES.md` / `changelog.d/*` (`fast-path` above), **and** `verify (ubuntu-latest)` and `Changelog fragment` are green on the new head (plus full Linux/macOS/Windows matrix if flagged cross-platform) → squash-merge directly.
- **Re-test path (wait before merging):** Any post-approval push or rebase onto a moved base touches a non-changelog file → push, comment with the non-changelog delta since `<approved_sha>`, and wait for reviewer confirmation / automated re-test before merging.

## Documentation

- Keep `README.md` as a concise landing page (overview, installation, quick start, and documentation index). Do **not** append per-PR feature descriptions, full `--help` dumps, or CI details directly to `README.md`.
- Put user-facing documentation in the appropriate guide under `docs/` (`docs/cli.md`, `docs/java-api.md`, `docs/language-and-backends.md`, `docs/web-backends.md`, `docs/z3.md`) or the relevant module doc (`lsp/README.md`, `frontend/*.md`, `release/README.md`), and add a link to `README.md`'s documentation table if you create a new guide.

- Keep Z3 encoding algorithms and conformance-test details in `z3/README.md`; keep user-visible semantics, proof qualifications, CLI/API behavior, and limits in the packaged `docs/z3.md` guide.

## Build and Verification

- Build and test everything: `mvn -B -ntp verify`
- Test a single module (faster during iteration): `mvn -B -ntp -pl <module> -am test` (e.g. `-pl z3 -am`, `-pl frontend -am`, `-pl alloy -am`, `-pl solver -am`, `-pl lsp -am`)
- Run release Python unit tests (including changelog tooling): `python3 -m unittest discover -s release -p 'test_*.py'`
- Verify CI release/conformance scripts: see [.github/workflows/ci.yml](.github/workflows/ci.yml)
