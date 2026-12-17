# Choco JavaScript export consumer audit

Audited 2026-12-16 for compiler retirement (refreshed against `release-0-6-1` at
`249692ab` after the editor, web, and solver migration PRs merged). `-m choco`
generates a JavaScript model; it is distinct from selecting the Choco solver,
reading an existing `.js` model, or running a `[choco| ... |]` escape.

## Recommendation

Keep JavaScript input and the frozen reference models. Do not remove the
`compiler-choco-javascript` fallback entry or claim export parity yet. **No
current release consumer requests `-m choco` by default:** the web applications
already consume `.cfr`, both VS Code and Sublime now default to `claferc`
without `-m choco`, and `clafersg` no longer generates `.js` automatically for
Choco escapes or frontend error retries.

A native exporter is therefore not required for any current release application
or for the migrated web/editor **solving** path. What remains is **explicit**
`-m choco` usage (persisted user editor settings that still name `choco`, the
MPS example, `ClaferChocoSoo`, and older wrappers), explicit
`--haskell-frontend` in `clafersg`, the optional benchmark runner and Haskell
reference regeneration, plus outdated documentation. The editors are now only a
migration-notes item for user settings that still request `choco`.

Before retiring the export contract itself, make an explicit compatibility
decision for explicit export users: provide a native exporter, or document an
intentional retirement with access to the legacy compiler. This audit changes
neither the export behavior nor `.js` input support. It does not infer that
external users no longer need the format.

## Current applications

| Consumer | What the audited source does | Consequence and next action |
| --- | --- | --- |
| VS Code | On `release-0-6-1` after [clafer-vscode#9](https://github.com/gsdlab/clafer-vscode/pull/9) merged, [default settings](https://github.com/gsdlab/clafer-vscode/blob/8b96e53a197e249cdfa2d9ede87528e2d126c47a/package.json) set `clafer.compiler` to `"claferc"` and `clafer.arguments` to `["-m", "alloy", "-m", "html", "--self-contained", "-m", "clafer"]` (no `choco`); [instance commands](https://github.com/gsdlab/clafer-vscode/blob/8b96e53a197e249cdfa2d9ede87528e2d126c47a/extension.js) pass `.cfr` directly to `clafersg`. | No default export dependency remains. Cover persisted user settings that still specify `choco` (or select legacy `"clafer"`) in migration notes. |
| Sublime / ClaferToolsST | On `release-0-6-1` after [ClaferToolsST#11](https://github.com/gsdlab/ClaferToolsST/pull/11) merged, [default build settings](https://github.com/gsdlab/ClaferToolsST/blob/9310b15a11ac22ad4427172e12125f86ef87606c/Clafer%20Tools.sublime-settings) set `"compiler": "claferc"` and `"clafer_args": ["-m", "alloy", "-m", "clafer", "-m", "html", "--self-contained"]` (no `choco`); [build and instance commands](https://github.com/gsdlab/ClaferToolsST/blob/9310b15a11ac22ad4427172e12125f86ef87606c/clafer_tools.py) default to `claferc` (with explicit `"clafer"` for legacy Haskell) and pass `.cfr` directly to `clafersg`. | No default export dependency remains. Cover persisted user settings that still specify `-m choco` in `clafer_args` (or select legacy `"clafer"`) in migration notes. |
| ClaferIDE | On `release-0-6-1` ([ClaferIDE#28](https://github.com/gsdlab/ClaferIDE/pull/28) and [#29](https://github.com/gsdlab/ClaferIDE/pull/29) merged), the [Choco backend](https://github.com/gsdlab/ClaferIDE/blob/1f1fdba6a69783468969ba4320a7b10245c9d68d/Server/Backends/backends.json) accepts `clafer_source`; [compiler formats](https://github.com/gsdlab/ClaferIDE/blob/1f1fdba6a69783468969ba4320a7b10245c9d68d/Server/Formats/formats.json) do not request Choco JavaScript. | No generated `.js` dependency. Java-default compilation and workflow verification are merged. |
| ClaferConfigurator | On `release-0-6-1` ([ClaferConfigurator#20](https://github.com/gsdlab/ClaferConfigurator/pull/20) and [#21](https://github.com/gsdlab/ClaferConfigurator/pull/21) merged), the [Choco backend](https://github.com/gsdlab/ClaferConfigurator/blob/05d8a26095f0fe180ea8ca51b066fac3412d36a9/Server/Backends/backends.json) accepts `clafer_source`; [compiler formats](https://github.com/gsdlab/ClaferConfigurator/blob/05d8a26095f0fe180ea8ca51b066fac3412d36a9/Server/Formats/formats.json) do not request Choco JavaScript. | No generated `.js` dependency. Java-default compilation and workflow verification are merged. |
| ClaferMooVisualizer | On `release-0-6-1` ([ClaferMooVisualizer#37](https://github.com/gsdlab/ClaferMooVisualizer/pull/37) and [#38](https://github.com/gsdlab/ClaferMooVisualizer/pull/38) merged), the [Choco backend](https://github.com/gsdlab/ClaferMooVisualizer/blob/aff2464caadab3f11885f93cdceca7559a60ebaf/Server/Backends/backends.json) accepts `clafer_source`; [compiler formats](https://github.com/gsdlab/ClaferMooVisualizer/blob/aff2464caadab3f11885f93cdceca7559a60ebaf/Server/Formats/formats.json) do not request Choco JavaScript. Its result cache uses the rich explicit model, including imports. | No generated `.js` dependency. Java-default compilation and workflow verification are merged. |
| Shared web platform | After [CommonPlatform#17](https://github.com/gsdlab/ClaferToolsUICommonPlatform/pull/17) merged to `master`, [backend dispatch](https://github.com/gsdlab/ClaferToolsUICommonPlatform/blob/87f55953cbc73260781095c42002d903d26d1643/common_lib.js) defaults compilation to Java (`claferc`) and uses the selected format; temporal detection reads rich explicit output. | No generated `.js` dependency. Preserve source dispatch and import restrictions. |
| ClaferWiki | Rendering still uses the Haskell compiler API on `release-0-6-1` at the [release adapter](https://github.com/gsdlab/claferwiki/blob/1a3b45acd1a962713ae650d66376c0a9edc080de/src/Network/Gitit/Plugin/ClaferWiki.hs), requesting only `Html`, `Graph`, and `CVLGraph`. | No `.js` consumer was found in its source. [claferwiki#30](https://github.com/gsdlab/claferwiki/pull/30) (open) moves rendering to `claferc --wiki`. The Gitit host itself still uses Haskell. |

Both editors and all three web applications now default to Java compilation
without `-m choco` on their current release branches, and
[installation coverage](https://github.com/gsdlab/chocosolver/pull/124) is merged
to verify the installed Java tools and consumer integrations (with
`claferwiki#30` still open for the wiki adapter itself).

## Compatibility and development consumers

| Consumer | Evidence | Treatment |
| --- | --- | --- |
| `clafersg` and the JavaScript API | [CLI dispatch](../solver/src/main/java/org/clafer/cli/Utils.java) and [Rhino model reader](../solver/src/main/java/org/clafer/javascript/Javascript.java) accept existing and handwritten JavaScript. | Retain input/API support independently of the exporter. Reading an existing file does not invoke Haskell. |
| Solver frontend recovery and Choco escapes | Merged [#121](https://github.com/gsdlab/chocosolver/pull/121) runs escapes natively; merged [#125](https://github.com/gsdlab/chocosolver/pull/125) removes automatic Haskell retries. | Automatic `.js` generation for solving is eliminated. The explicit `--haskell-frontend` option still generates `.js` and remains the other entry in `ci/retirement-fallbacks.json`, needing a separate retirement decision. |
| Java conformance fixtures | [CfrConformanceTest](../solver/src/test/java/org/clafer/frontend/CfrConformanceTest.java), [ExplicitCoreTest](../solver/src/test/java/org/clafer/frontend/ExplicitCoreTest.java) and [ExplicitRoundTripTest](../solver/src/test/java/org/clafer/frontend/ExplicitRoundTripTest.java) read `.js.reg` artifacts. | Retain the frozen independent oracle merged in [#123](https://github.com/gsdlab/chocosolver/pull/123). Reading fixtures is not a runtime export dependency; refreshing the Haskell reference remains an explicit maintenance operation. |
| Haskell regression generation | [Positive-suite compilation](https://github.com/gsdlab/clafer/blob/83085855355374e5c3769912b60ede83a4c9c7f3/test/Makefile) requests `-m=choco`; [regression comparison](https://github.com/gsdlab/clafer/blob/83085855355374e5c3769912b60ede83a4c9c7f3/test/diff-regressions.sh) includes `.js`. | Keep in the legacy reference environment. A Java-only build must not regenerate these references with the implementation it is testing. |
| Optional benchmarks | [Search-strategy runner](../solver/src/test/benchmark/run.sh) generates `.js` and identifies objectives in it; [frontend comparison](../benchmarking/frontend-speed/run.sh) measures the Haskell compiler and JavaScript loading. | The strategy runner needs direct native input or pre-generated fixtures before it becomes Java-only (tracked by open [#130](https://github.com/gsdlab/chocosolver/pull/130)). The comparison deliberately requires Haskell and should remain an optional legacy experiment. Neither belongs in the Java-only release gate. |
| ClaferChocoIG | [Its CLI](https://github.com/gsdlab/ClaferChocoIG/blob/a90d4c73982518511d7165c839d65b428cd817c9/src/main/java/Main.java) invokes `clafer -k -m choco`; the [README](https://github.com/gsdlab/ClaferChocoIG/blob/a90d4c73982518511d7165c839d65b428cd817c9/README.md) says the project was discontinued and merged into chocosolver at 0.4.2. | Document replacement by `clafersg`; do not use this discontinued wrapper to justify a new exporter for the current UI. |
| ClaferChocoSoo | [The 0.3.5 workflow](https://github.com/gsdlab/ClaferChocoSoo/blob/ff0713d90cc0973b5d09622c67f2f4529abd9be5/README.md) compiles `.cfr` to `.js`; [its Java entry point](https://github.com/gsdlab/ClaferChocoSoo/blob/ff0713d90cc0973b5d09622c67f2f4529abd9be5/src/main/java/Main.java) reads that file through the JavaScript API. | A genuine historical export consumer. Preserve an explicit legacy path or document migration to current `clafersg` optimization; do not claim its old binary accepts native source. |
| MPS example | [The demo build configuration](https://github.com/gsdlab/claferMPS/blob/871b414c0f62140683e39ddbeebaa8f84e72f481/code/languages/org.clafer.mps/solutions/org.clafer.example/models/org/clafer/sandbox/demo.mps) requests `-m choco`. | Audit/replace this configuration before claiming MPS migration. The request alone does not establish that a current UI reads the output. |
| Case studies | [Current instructions](https://github.com/gsdlab/ClaferCaseStudies/blob/034a07892a29803a94289f1b51491fd467a340c0/README.md) use `.cfr` directly and describe the `.js` workflow as backward compatibility. | Keep source-based acceptance tests. The legacy reproduction instructions do not require automatic export in the new distribution. |
| Documentation and modeling guidance | [Wiki command documentation](https://github.com/gsdlab/clafermodelwikidata/blob/4db861841e9f65b58e6ebdf83ddf38f6b6dcb9b3/ClaferTools/CommandLineArguments.page) still shows `-m choco` examples (lines 85 and 108) and states at [line 93](https://github.com/gsdlab/clafermodelwikidata/blob/4db861841e9f65b58e6ebdf83ddf38f6b6dcb9b3/ClaferTools/CommandLineArguments.page#L93) that `model.js` is "the input of the Choco-based tools (`clafersg`, ClaferMooVisualizer, ClaferConfigurator; `clafersg` solves a `.cfr` file itself, with its Java frontend)", which is no longer accurate for the web tools. Modeling guidance on `release-0-6-1` ([clafer-skills#4](https://github.com/gsdlab/clafer-skills/pull/4) merged, [SKILL.md](https://github.com/gsdlab/clafer-skills/blob/527ef69fb39102e9809e06a3652cbd4561da54bb/skills/clafer-modeling/SKILL.md#L340)) already defaults to `claferc`/`clafersg` and directs users not to generate `-m choco` before solving `.cfr`; only the 0.6.0 `main` branch ([SKILL.md](https://github.com/gsdlab/clafer-skills/blob/5c540f0c30a2a305f8dee7569493be7e7a965d30/skills/clafer-modeling/SKILL.md#L17)) still advertises it. This repository also had obsolete `accepted_format: choco` web examples. | Update the wiki page (both the `-m choco` examples and the line 93 description of `model.js` for the web tools) and release `clafer-skills` `release-0-6-1` as part of cutover. The examples in this PR now select `clafer_source`; the historical changelogs remain unchanged. |

The audit also inspected [ClaferMooStandalone](https://github.com/gsdlab/claferMooStandalone/blob/ee8316c8b2017533500cde5b153543c55f746348/2012-models-clafermultiobjective-data-generator/spl_datagenerator/ConstraintProgramming.py) and [ClaferSMT](https://github.com/gsdlab/ClaferSMT/blob/d8240b4503107641d62f7f913ebe50a88182d9a3/src/common/Common.py). Their Choco-related
text is not evidence of this JavaScript export contract: the former has a
separate historical `.choco` constraint format, and ClaferSMT's compiler path
requests Python output. General JavaScript application code and browser libraries
were not counted as model consumers.

## Release implications and scope

A separate Java-only bundle can serve migrated `.cfr` workflows and retain the
`.js` reader without providing a native exporter. It must document that explicit
`claferc -m choco` requests, persisted user editor settings that still name
`choco`, explicit `--haskell-frontend` selection, and historical wrappers still
require compatibility work. Do not install a `clafer` alias that implies full
compatibility or silently replace an existing legacy installation. Include the
Java Ecore converter (invoked natively by `claferc` since
[#122](https://github.com/gsdlab/chocosolver/pull/122)) and Alloy validator
where those features are advertised; they are separate from Choco export.

The audit inspected public release branches where present, otherwise public
default branches, plus any still-open migration PRs noted above. Source links
pin the inspected revisions. The private `clafer-tools` parent repository,
deployed server configurations, user-edited editor settings, and external
scripts were not available for inspection. Their owners need to confirm the
remaining export contract before it can be removed. Static Alloy/claferIG
migration is a separate phase and is not certified by this audit.
