# Changelog Fragments

To avoid merge conflicts across parallel pull requests, regular PRs do **not** edit
`CHANGES.md` directly. Instead, each PR adds one standalone fragment file in this
directory, and maintainers assemble and remove all fragments right before a release.

## Adding a Fragment (Regular PRs)

Create a new Markdown file directly inside `changelog.d/`:

```text
changelog.d/<slug>.<category>.md
```

- **`<slug>`**: lowercase ASCII letters, digits, and hyphens only (`^[a-z0-9][a-z0-9-]*$`).
  Start with the issue number when there is one (for example, `189-decimal-double-diagnostic`).
- **`<category>`**: one of the following:

| Category | Section in `CHANGES.md` | Scope |
|---|---|---|
| `z3` | The Z3 backend | Z3 solving, k-induction, Spacer/CHC, Pareto optimization, Z3 flags |
| `alloy` | The Alloy backend | Alloy/Kodkod solving, symmetry breaking, native MiniSat libs, traces |
| `choco` | The Choco-solver backend | Choco-solver IR/compiler/propagators, search strategies, linear/set constraints |
| `frontend` | The language and frontend | Clafer syntax/semantics, parser, resolver, scopes, `claferc` |
| `lsp` | The language server | `clafer-ls` diagnostics, hover, completion, navigation, rename |
| `cli` | clafersg and CLI | Shared `clafersg` CLI/REPL, JSON/DOT output, `--backend auto` |
| `release` | Release, packaging, and tests | Packaging, launchers, Docker, CI, benchmarks, docs, tooling |
| `other` | Other changes | Anything that does not fit cleanly above |

### Format and Style

- Write one concise, user-facing Markdown paragraph (no `#` headings). A leading `* ` or
  `- ` bullet is optional; `release/changelog.py build` normalizes formatting automatically.
- Include `(fixes #NNN)` if the PR fixes a GitHub issue.
- Do **not** hardcode the PR number: `release/changelog.py build` extracts the PR number
  automatically from the squash-merge commit that introduced the fragment.

Example (`changelog.d/189-decimal-double-diagnostic.frontend.md`):

```markdown
Frontend and LSP type-mismatch diagnostics explain the `decimal` vs `double` literal
distinction, surfacing the reference target type and hinting that `double` literals
require scientific notation while `decimal` literals omit the exponent (fixes #189).
```

### Local Verification

Check your PR locally before pushing (includes both committed and uncommitted files):

```sh
python3 release/changelog.py check --base <base-branch>
```

For purely internal changes with no user-visible impact, a maintainer can add the
`no-changelog` label to the PR instead of requiring a fragment.

## Assembling `CHANGES.md` Before Release (Maintainers)

Preview the assembled `CHANGES.md` without modifying files:

```sh
python3 release/changelog.py build --date "<Month Day, Year>" --dry-run
```

Assemble all fragments into `CHANGES.md` and delete the fragment files:

```sh
python3 release/changelog.py build --date "<Month Day, Year>"
# or: make changelog DATE="Dec 30, 2026"
```

Use `--date today` to format the current UTC date (or `SOURCE_DATE_EPOCH`).
Edit `CHANGES.md` for any final release polish, then open a release PR with the `release`
label (or merge a `release-*` branch into `master`). CI verifies that no unreleased
fragments remain in `changelog.d/` on release PRs.
