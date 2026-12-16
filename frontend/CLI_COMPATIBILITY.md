# Native compiler CLI compatibility

`claferc` accepts `-c` / `--check-duplicates` and `--check-afm` (also `--afm`)
on the command line as well as in model options. Checks apply to the complete
model, including imports. Grouped short options work, e.g. `-cso`.
Presentation options are harmless when another output mode is selected; a model
configured for HTML can still compile to explicit or Alloy output natively.

`-l` / `--no-layout` reads braces directly and ignores indentation. It does not
imply `--skip-resolver`: ordinary authored names still resolve. `--explicit`
continues to imply no layout, UID names and no scope inference. HTML, graphs,
JSON and source diagnostics use the same parsing mode.

`-v` / `--validate` validates all prepared outputs before writing artifacts or
printing model code. This also works for stdin and console output, without
looking for a stale file from a previous compilation:

* Explicit rich/core models recompile in Java and must reproduce the same
  explicit model, ignoring provenance comments and normalizing an implicit
  default trace length when lowering introduces temporal formulas.
* Simplified/CVL DOT is checked by Graphviz (`dot` on `PATH`).
* Alloy is checked by `alloy6.2.0.jar` in `--tooldir=DIR` (default `.`), using
  the current Java runtime. As in the Haskell compiler, this executes the Alloy
  commands; a counterexample is not a tool failure. Validation fails on a tool
  error, missing validator or timeout. Arguments are passed directly, including
  paths containing spaces.
* JSON and HTML have no external validator, matching the compiler's behavior.

The compatibility reference is
[ClaferArgs.hs](https://github.com/gsdlab/clafer/blob/5d4901a563832caddb648af3516fe7f792c1acc7/src/Language/Clafer/ClaferArgs.hs)
and `runValidate` in
[Language.Clafer](https://github.com/gsdlab/clafer/blob/5d4901a563832caddb648af3516fe7f792c1acc7/src/Language/Clafer.hs).
Native validation intentionally checks in-memory results before publishing them;
it does not depend on the Haskell compiler, and graph validation need not save SVG.

## Remaining fallback boundaries

The historical experimental layout option (`--nl`)
and legacy Choco JavaScript generation (`-m choco`) still
need separate compatibility decisions or ports. These paths remain explicit fallback boundaries.

`--numeric-version` prints the same version and build date as `-V`, without
`claferc v`. Mode names are case-insensitive, including `-m HTML`, combined
modes and file `//# OPTIONS` lines. Repeated aliases select each mode once.
Ecore conversion (`-e`/`--ecore2clafer`) still delegates to Haskell and is
covered by the retirement fallback inventory.

## Native inheritance flattening

`-i` / `--flatten-inheritance` works on the command line and in model options,
including combined outputs, JSON, core output, metadata and source maps. Concrete
specializations copy their inherited members and constraints, resolving each copy
in its new context. Copy UIDs use the original UID followed by `__2`, `__3`, etc.,
skipping existing names; source positions and authored names are retained.

The copy naming/order reference is
[ResolverInheritance.hs](https://github.com/gsdlab/clafer/blob/160d8512/src/Language/Clafer/Intermediate/ResolverInheritance.hs).
This is deliberately conservative rather than byte-for-byte legacy flattening:
recursive families, referenced abstract types/members (including internal
references to abstract descendants), capture-prone external references, enums,
nested abstract types, shadowed members, and abstract references, initializers,
transitions, goals, assertions or explicit multiplicities retain inheritance. Their ancestors and abstract
specializations also retain it. Expanding those cases needs additional identity
and expression rewriting; retaining the hierarchy preserves their semantics and
does not invoke Haskell. In particular, the legacy flattener can drop an inherited
reference and reject a copied constraint; Java preserves the reference hierarchy
and resolves copied constraints against the new parent.

## Native diagnostics

Unknown options/modes, ambiguous long-option prefixes, missing or malformed values,
invalid scope strategies, and multiple input files fail with a native usage error and
`--help` guidance. File-option errors identify the source file. Unique prefixes of
long options are accepted (matching cmdargs, e.g., `--self`, `--add-com`, `--cons`,
`--meta`, `--num`, `--trace=5`); exact names take precedence over longer options with
the same prefix (such as `--import`). Boolean values retain cmdargs forms
(`true/false`, `yes/no`, `on/off`, `1/0`, case-insensitive), and scope-strategy
names are case-insensitive. Recognized legacy requests (including unique prefixes of
legacy long options) still forward the original arguments, but a malformed argument
cannot be hidden by an earlier legacy flag. The legacy set includes Ecore conversion,
experimental layout, Choco JavaScript, the historical AlloyLtl mode, and
cmdargs-specific formatted help such as `--help=html` (plain `--help` is native).

Unsupported Alloy constructs fail natively for both individual and combined
outputs. Java returns failure even where Haskell printed “output unavailable”
and returned success without an artifact. Diagnostics use the original file/line/column when the generator knows
the failing node, including imported declarations. No output artifacts are
published and stdin requests behave the same way. Haskell is not a numeric
fallback for Alloy. The solver's explicit Haskell frontend and error-recovery
policy are unchanged and remain in the retirement inventory.
