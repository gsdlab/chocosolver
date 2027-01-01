# Native Alloy escapes

`claferc -m alloy` inserts the body of each `[alloy| ... |]` block after
`open util/integer` and before the generated `pred show`. Bodies are copied
verbatim, each followed by a newline, in the order of the concatenated model:
imports first, then the importing file. This matches `genAlloyEscapes` in the
[pinned Haskell Alloy generator](https://github.com/gsdlab/clafer/blob/5d4901a563832caddb648af3516fe7f792c1acc7/src/Language/Clafer/Generator/AlloyLtl.hs).
The fixture in `src/test/resources/alloy-escapes` compares generated code and
legacy mapping against that compiler.

The lexer distinguishes actual blocks from text inside comments, string
literals and Choco-solver escapes. An unterminated block is a Clafer source error.
Alloy syntax/type errors inside a complete block are checked by Alloy, through
`--validate` or the Alloy solver. Ordinary generation retains the raw code even
if Alloy would reject it, as the Haskell generator does.

Escapes work with stdin, imported files, combined output modes and
`clafersg --backend alloy` for temporal models. The Alloy backend retains them when regenerating
captured-let expressions after scope changes. Raw commands retain their order;
the backend's existing first-command selection is unchanged.

Raw code is not rewritten when Clafer names are normalized for Alloy, and is
not analyzed to discover references to otherwise-unused abstract clafers. Use
Alloy's generated names and `-k` when a block needs such an abstract. The direct
Alloy backend already retains unused abstracts. Choco-solver/Z3 do not translate Alloy
blocks; `[choco| ... |]` is still a separate legacy compatibility path.

With `-a`, `.map.json` has `AlloyEscape` regions pointing to the original raw
bodies, including imported files. Other mappings account for the inserted text
and any statistics header. The legacy `.map` has no synthetic expression IDs
for raw Alloy, matching Haskell. Raw blocks likewise do not become removable
Clafer constraints in the solver's unsat-core/near-miss interface.

For Java integrations, `AlloyGenerator.escapes(source)` extracts the ordered
bodies and original spans. Pass them to the `generate`, `compile` or `translate`
overload accepting escapes. Existing IR-only overloads retain their behavior;
an IR by itself does not contain the source tokens.
