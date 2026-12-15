# HTML, model diagrams and ClaferWiki

The Java frontend renders the source model before lowering, using resolved
declaration identities for HTML anchors and graph links. It supports temporal
syntax as well as static models. This is model presentation; solution diagrams
remain the responsibility of `clafersg --dot`.

## Compiler interface

| Request | Output |
| --- | --- |
| `claferc -m html model.cfr` | `model.html`, an HTML fragment |
| `claferc -m html --self-contained model.cfr` | A complete HTML document with embedded CSS |
| `claferc -m graph model.cfr` | `model.dot`, the simplified model diagram |
| `claferc -m cvlgraph model.cfr` | `model.cvl.dot`, the CVL diagram |

`-o` prints outputs; `-s` suppresses console statistics. Explicit, Alloy, [model JSON](MODEL_JSON.md), HTML,
graph and CVL modes can be combined by repeating `-m`. Local and URL imports use the existing frontend import policy;
HTML identifies each file and links to declarations across files. `--meta-data`
also writes the name map. The default output mode remains Alloy. Requests that
use unsupported modes or compiler options retain the existing Haskell forwarding
behavior. Alloy metadata and [source maps](ALLOY_METADATA.md) are generated natively. A combined request compiles once,
prints statistics once, and prepares all outputs before writing any files.
Console output follows the compiler's order: Alloy, JSON, explicit, HTML, graph, CVL.
Explicit output with metadata retains its own scope file alongside the shared
name map. With errors, a requested HTML report is still produced; solver and
explicit artifacts are not generated.

HTML retains the compiler's CSS classes and UID links. `--add-comments` includes
escaped comments and the `//#` presentation directives. With `--add-graph`,
`//# GRAPH` embeds the simplified diagram, `//# CVLGRAPH` embeds the CVL diagram,
and `//# SUMMARY` embeds the simplified diagram and statistics. `//# STATS`
embeds statistics. Directives must occupy their own lines. Embedding a requested
diagram requires `dot` on `PATH`; failure is reported, with no compiler fallback.

Simplified diagrams group nested concrete declarations into their containing
node, with their source in its tooltip. Inheritance and reference edges use the
resolved model. Reference edges are transparent by default; `--sr` (also
`--show-references`) makes them visible. CVL diagrams show individual choices,
multiplicities, constraints, assertions and objectives.

A model error returns a failing status and still writes HTML with escaped
source and diagnostic tooltips. Invalid models do not produce diagrams. File
read/import failures are reported before rendering.

## Wiki protocol, version 1

`claferc --wiki` takes no other arguments. It reads UTF-8 Clafer source from
stdin and writes exactly one JSON object to stdout. Separate page blocks with
a line containing `//# FRAGMENT` at column one. This line is reserved by the
protocol. End each block with a newline before inserting a separator.

All blocks compile as one model, so forward references between blocks work.
The input must contain the complete model: imports are rejected without reading
files or making network requests. The protocol never invokes Haskell, Graphviz
or a solver. It returns DOT for the caller to render when needed.

| Field | Meaning |
| --- | --- |
| `version` | Integer `1`; clients must reject unsupported versions |
| `ok` | Whether compilation succeeded |
| `fragments` | Ordered HTML blocks, including empty blocks |
| `html` | HTML blocks joined by `<!-- # FRAGMENT /-->` |
| `document` | Complete HTML download, including CSS |
| `statistics` | Plain text model statistics, empty on failure |
| `graph`, `cvlgraph` | DOT diagrams, empty on failure |
| `css` | Stylesheet for the HTML fragments |
| `diagnostics` | Objects with `line`, `column`, `endLine`, `endColumn`, `message` |
| `errors` | Errors without source spans |

Diagnostic positions are one-based in the concatenated input, including
separator lines, and use the frontend's tab-expanded columns. Error HTML
retains the fragment boundaries. Exit status is `0` for success, `1` for model
errors with usable error HTML, and `2` for an input I/O failure. Clients must
validate the JSON version, fragment count and agreement of `ok` with the exit
status. A transport failure must not be mistaken for an empty model.

The ClaferWiki adapter runs one process per page, uses `CLAFERC` as an executable
path (default `claferc`), and decodes this response. Gitit remains a Haskell
application, but no longer links the Haskell Clafer compiler library. It renders
only the diagrams requested by the page, keeps the reference visibility toggle,
and saves the source and standalone HTML downloads. Compiler/Graphviz failures
are displayed on the page; processes have a bounded execution time.

## Compatibility and checks

The source contracts are the Haskell compiler's
[`Html.hs`](https://github.com/gsdlab/clafer/blob/5d4901a563832caddb648af3516fe7f792c1acc7/src/Language/Clafer/Generator/Html.hs),
[`Graph.hs`](https://github.com/gsdlab/clafer/blob/5d4901a563832caddb648af3516fe7f792c1acc7/src/Language/Clafer/Generator/Graph.hs)
and the ClaferWiki page-block interface. The CSS is retained under its original
MIT license. Output whitespace and the standalone HTML header are normalized,
so byte-for-byte HTML/DOT equality is not a compatibility requirement.

Empty trailing fragments and balanced markup across nested fragment boundaries
are retained. Graphs use resolved identities instead of relying on the old
`c_` UID prefix. Reference unions retain their named targets, enums are included,
and the CVL directive embeds its own notation. These are intentional corrections
to limitations of the older generators.

Tests cover cross-fragment and imported-file links, diagnostic locations,
escaping, balanced markup, both graph notations, Graphviz rendering and native
CLI execution with an unavailable Haskell executable. When the compiler's
regression corpus is available, checks also cover its accepted models and the
wiki example's established anchors. The wiki repository has adapter tests for
protocol failures and integration with the Java executable.
