# Choco JavaScript export consumer audit

Audited 2026-12-16 for compiler retirement. `-m choco` generates a JavaScript
model; it is distinct from selecting the Choco solver, reading an existing `.js`
model, or running a `[choco| ... |]` escape.

## Recommendation

Keep JavaScript input and the frozen reference models. Do not remove the
`compiler-choco-javascript` fallback entry or claim export parity yet. Current
interactive solving does not need generated JavaScript, but default compilation
in both VS Code and Sublime still requests it at the audited release revisions.
VS Code has a pending migration; Sublime needs one. Older wrappers and optional
benchmark/reference-generation workflows also consume exported models.

A native exporter is therefore not a prerequisite for the migrated web/editor
**solving** path. Before retiring the export contract itself, migrate the current
editor defaults and make an explicit compatibility decision for export users:
provide a native exporter, or document an intentional retirement with access to
the legacy compiler. This audit changes neither the export behavior nor `.js`
input support. It does not infer that external users no longer need the format.

## Current applications

| Consumer | What the audited source does | Consequence and next action |
| --- | --- | --- |
| VS Code | [Default compiler arguments](https://github.com/gsdlab/clafer-vscode/blob/1456f017882a5855ce7f1fcf6cfa96ccce79cf96/package.json) request `choco`; [instance commands](https://github.com/gsdlab/clafer-vscode/blob/1456f017882a5855ce7f1fcf6cfa96ccce79cf96/extension.js) pass `.cfr` directly to `clafersg`. | [clafer-vscode#9](https://github.com/gsdlab/clafer-vscode/pull/9) selects `claferc` and removes the default export. Existing user settings can still explicitly request it and must be covered by migration notes. |
| Sublime / ClaferToolsST | [Default build arguments](https://github.com/gsdlab/ClaferToolsST/blob/88ad38af71bda14c9d304119ee42688f197baa41/Clafer%20Tools.sublime-settings) include `-m choco`; [build and instance commands](https://github.com/gsdlab/ClaferToolsST/blob/88ad38af71bda14c9d304119ee42688f197baa41/clafer_tools.py) invoke `clafer` for compilation and `clafersg --file <source>.cfr` for solving. | A current compiler-retirement blocker, not a solver dependency. Add Java compiler selection, remove the default export, preserve validation/tool-directory arguments, and test custom legacy settings. No migration PR was open at audit time. |
| ClaferIDE | [Choco backend](https://github.com/gsdlab/ClaferIDE/blob/d0b0507540b8ef17249d5706fad5759f62ec6b9b/Server/Backends/backends.json) accepts `clafer_source`; [compiler formats](https://github.com/gsdlab/ClaferIDE/blob/d0b0507540b8ef17249d5706fad5759f62ec6b9b/Server/Formats/formats.json) do not request Choco JavaScript. | No generated `.js` dependency in this path. Its [compiler migration PR](https://github.com/gsdlab/ClaferIDE/pull/28) is still needed for Java-default compilation. |
| ClaferConfigurator | [Choco backend](https://github.com/gsdlab/ClaferConfigurator/blob/f11fe7da5bd53faa0c002cbc6b45cfc139fb92df/Server/Backends/backends.json) accepts `clafer_source`; [compiler formats](https://github.com/gsdlab/ClaferConfigurator/blob/f11fe7da5bd53faa0c002cbc6b45cfc139fb92df/Server/Formats/formats.json) do not request Choco JavaScript. | No generated `.js` dependency in this path. Its [compiler migration PR](https://github.com/gsdlab/ClaferConfigurator/pull/20) is still needed for Java-default compilation. |
| ClaferMooVisualizer | [Choco backend](https://github.com/gsdlab/ClaferMooVisualizer/blob/243c99ecda0c2983dfc79dcaa79c38569ca4eb53/Server/Backends/backends.json) accepts `clafer_source`; [compiler formats](https://github.com/gsdlab/ClaferMooVisualizer/blob/243c99ecda0c2983dfc79dcaa79c38569ca4eb53/Server/Formats/formats.json) do not request Choco JavaScript. Its result cache uses the rich explicit model, including imports. | No generated `.js` dependency in this path. Its [compiler migration PR](https://github.com/gsdlab/ClaferMooVisualizer/pull/37) is still needed for Java-default compilation. |
| Shared web platform | [Backend dispatch](https://github.com/gsdlab/ClaferToolsUICommonPlatform/blob/e7528627787829d4c343c7ece52cc3631e4d48ed/common_lib.js) uses the selected format; temporal detection reads rich explicit output. | Preserve source dispatch and import restrictions. [CommonPlatform#17](https://github.com/gsdlab/ClaferToolsUICommonPlatform/pull/17) changes compiler selection; it does not require a new JavaScript exporter. |
| ClaferWiki | Rendering uses the compiler API at the [release adapter](https://github.com/gsdlab/claferwiki/blob/091fd5f7d8606f1853af12cc0734a7fb9c018a01/src/Network/Gitit/Plugin/ClaferWiki.hs). | No `.js` consumer was found in its source. [claferwiki#30](https://github.com/gsdlab/claferwiki/pull/30) moves rendering to `claferc --wiki`. The Gitit host itself still uses Haskell. |

The web configurations already use `.cfr` on their release branches; the pending
migration PRs concern which compiler produces the other artifacts. In contrast,
VS Code's default compilation still requests `.js` until its migration lands.
[Installation coverage](https://github.com/gsdlab/chocosolver/pull/124) exercises
the proposed consumer revisions, not a claim that those PRs are merged.

## Compatibility and development consumers

| Consumer | Evidence | Treatment |
| --- | --- | --- |
| `clafersg` and the JavaScript API | [CLI dispatch](../solver/src/main/java/org/clafer/cli/Utils.java) and [Rhino model reader](../solver/src/main/java/org/clafer/javascript/Javascript.java) accept existing and handwritten JavaScript. | Retain input/API support independently of the exporter. Reading an existing file does not invoke Haskell. |
| Solver frontend recovery and Choco escapes | [#121](https://github.com/gsdlab/chocosolver/pull/121) runs escapes natively; [#125](https://github.com/gsdlab/chocosolver/pull/125) removes automatic Haskell retries. | These pending PRs eliminate automatic generation for solving. The explicit `--haskell-frontend` option still generates `.js` and needs a separate retirement decision. |
| Java conformance fixtures | [CfrConformanceTest](../solver/src/test/java/org/clafer/frontend/CfrConformanceTest.java), [ExplicitCoreTest](../solver/src/test/java/org/clafer/frontend/ExplicitCoreTest.java) and [ExplicitRoundTripTest](../solver/src/test/java/org/clafer/frontend/ExplicitRoundTripTest.java) read `.js.reg` artifacts. | Retain the frozen independent oracle from [#123](https://github.com/gsdlab/chocosolver/pull/123). Reading fixtures is not a runtime export dependency; refreshing the Haskell reference remains an explicit maintenance operation. |
| Haskell regression generation | [Positive-suite compilation](https://github.com/gsdlab/clafer/blob/83085855355374e5c3769912b60ede83a4c9c7f3/test/Makefile) requests `-m=choco`; [regression comparison](https://github.com/gsdlab/clafer/blob/83085855355374e5c3769912b60ede83a4c9c7f3/test/diff-regressions.sh) includes `.js`. | Keep in the legacy reference environment. A Java-only build must not regenerate these references with the implementation it is testing. |
| Optional benchmarks | [Search-strategy runner](../solver/src/test/benchmark/run.sh) generates `.js` and identifies objectives in it; [frontend comparison](../benchmarking/frontend-speed/run.sh) measures the Haskell compiler and JavaScript loading. | The strategy runner needs direct native input or pre-generated fixtures before it becomes Java-only. The comparison deliberately requires Haskell and should remain an optional legacy experiment. Neither belongs in the Java-only release gate. |
| ClaferChocoIG | [Its CLI](https://github.com/gsdlab/ClaferChocoIG/blob/a90d4c73982518511d7165c839d65b428cd817c9/src/main/java/Main.java) invokes `clafer -k -m choco`; the [README](https://github.com/gsdlab/ClaferChocoIG/blob/a90d4c73982518511d7165c839d65b428cd817c9/README.md) says the project was discontinued and merged into chocosolver at 0.4.2. | Document replacement by `clafersg`; do not use this discontinued wrapper to justify a new exporter for the current UI. |
| ClaferChocoSoo | [The 0.3.5 workflow](https://github.com/gsdlab/ClaferChocoSoo/blob/ff0713d90cc0973b5d09622c67f2f4529abd9be5/README.md) compiles `.cfr` to `.js`; [its Java entry point](https://github.com/gsdlab/ClaferChocoSoo/blob/ff0713d90cc0973b5d09622c67f2f4529abd9be5/src/main/java/Main.java) reads that file through the JavaScript API. | A genuine historical export consumer. Preserve an explicit legacy path or document migration to current `clafersg` optimization; do not claim its old binary accepts native source. |
| MPS example | [The demo build configuration](https://github.com/gsdlab/claferMPS/blob/871b414c0f62140683e39ddbeebaa8f84e72f481/code/languages/org.clafer.mps/solutions/org.clafer.example/models/org/clafer/sandbox/demo.mps) requests `-m choco`. | Audit/replace this configuration before claiming MPS migration. The request alone does not establish that a current UI reads the output. |
| Case studies | [Current instructions](https://github.com/gsdlab/ClaferCaseStudies/blob/034a07892a29803a94289f1b51491fd467a340c0/README.md) use `.cfr` directly and describe the `.js` workflow as backward compatibility. | Keep source-based acceptance tests. The legacy reproduction instructions do not require automatic export in the new distribution. |
| Documentation and modeling guidance | [Wiki command examples](https://github.com/gsdlab/clafermodelwikidata/blob/4db861841e9f65b58e6ebdf83ddf38f6b6dcb9b3/ClaferTools/CommandLineArguments.page) and [modeling guidance](https://github.com/gsdlab/clafer-skills/blob/220dec0b3a7aced1e00584222b874235b210b6ef/skills/clafer-modeling/SKILL.md) still advertise export. This repository also had obsolete `accepted_format: choco` web examples. | Update user guidance as part of cutover. The examples in this PR now select `clafer_source`; the historical changelogs remain unchanged. |

The audit also inspected [ClaferMooStandalone](https://github.com/gsdlab/claferMooStandalone/blob/ee8316c8b2017533500cde5b153543c55f746348/2012-models-clafermultiobjective-data-generator/spl_datagenerator/ConstraintProgramming.py) and [ClaferSMT](https://github.com/gsdlab/ClaferSMT/blob/d8240b4503107641d62f7f913ebe50a88182d9a3/src/common/Common.py). Their Choco-related
text is not evidence of this JavaScript export contract: the former has a
separate historical `.choco` constraint format, and ClaferSMT's compiler path
requests Python output. General JavaScript application code and browser libraries
were not counted as model consumers.

## Release implications and scope

A separate Java-only bundle can serve migrated `.cfr` workflows and retain the
`.js` reader without providing a native exporter. It must document that
`claferc -m choco`, explicit legacy frontend selection, unmigrated editor defaults,
and historical wrappers still require compatibility work. Do not install a
`clafer` alias that implies full compatibility or silently replace an existing
legacy installation. Include the Java Ecore converter and Alloy validator where
those features are advertised; they are separate from Choco export.

The audit inspected public release branches where present, otherwise public
default branches, plus the linked pending migration revisions. Source links pin
the inspected revisions. The private `clafer-tools` parent repository, deployed
server configurations, user-edited editor settings, and external scripts were
not available for inspection. Their owners need to confirm the remaining export
contract before it can be removed. Static Alloy/claferIG migration is a separate
phase and is not certified by this audit.
