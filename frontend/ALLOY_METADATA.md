# Alloy metadata and source maps

`claferc -m alloy --meta-data model.cfr` writes `model.cfr-map` (names and UIDs)
and `model.cfr-scope` (non-default inferred solver scopes). Scope names are source
UIDs, even when Alloy needs renamed identifiers. Unused abstracts follow `-k`.
Combined explicit output retains its separate `.des.cfr-scope` or `.core.cfr-scope`.

`-a` / `--alloy-mapping` writes two sidecars from the same Alloy generation:

* `.map` keeps the Haskell compiler's textual list of `(Span, IrTrace)` values,
  including expression, lower/upper/exact cardinality and group-cardinality traces.
  Keyword group cardinalities retain their trace too; the older generator could
  lose it while joining text chunks. Its coordinates refer to generated Alloy **before** the statistics comment,
  matching the old compiler. Expression IDs are opaque and local to this map.
* `.map.json` is a versioned direct source map. `version` is `1`; `mappings` contains
  `kind`, `id`, `group`, `uid`, `alloy` and `source`. `alloy` has one-based `start`
  and exclusive `end` line/column positions in the actual `.als` artifact,
  including its statistics comment. Expression spans cover complete generated
  expressions, including their enclosing grouping parentheses. Unlike `.map`,
  they do not trim brackets from either end independently; a span can be used
  directly for highlighting or reading the generated expression. Cardinality
  traces likewise retain their complete generated region. `source` has the original `file`, `start`
  and `end`, including imported files; it is `null` for synthetic code with no
  source location. Cardinalities name the source `uid`; expressions have `uid: null`.

The `.map` format follows the compiler's
[Concat.hs](https://github.com/gsdlab/clafer/blob/5d4901a563832caddb648af3516fe7f792c1acc7/src/Language/Clafer/Generator/Concat.hs)
and the scope contract follows
[JSONMetaData.hs](https://github.com/gsdlab/clafer/blob/5d4901a563832caddb648af3516fe7f792c1acc7/src/Language/Clafer/JSONMetaData.hs).
Source-map IDs need not match rich/core model JSON IDs: Alloy lowers and renames its
own model. Use the direct source locations when relating an Alloy expression to
original source text.

Sidecars are files even with console output. Combining Alloy with HTML or other
native modes preserves the Alloy map instead of overwriting it with an empty
map from a later output mode. All outputs are prepared before writing; unsupported
Alloy requests retain whole-request fallback without partial Java artifacts.

Raw `[alloy| ... |]` bodies have `AlloyEscape` entries in `.map.json`, with
`escapeN` identities local to that output and spans excluding the delimiters.
The legacy `.map` omits those entries, as Haskell does, while its subsequent
positions include the inserted text. See [Alloy escapes](ALLOY_ESCAPES.md).
