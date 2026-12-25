# Frozen Clafer reference

`clafer/` preserves the inputs and regression artifacts from [gsdlab/clafer at 160d8512](https://github.com/gsdlab/clafer/tree/160d8512936e6fa20afc4f85b53a4f17b891f344), plus parse trees and CLI results captured with that Haskell compiler. Its MIT license is included. Java does not generate these expectations.

Maven uses this corpus by default. Parser, scope and CLI comparisons run without a Haskell installation or sibling checkout. The existing `.js.reg` tests compare native translation with the frozen Haskell-generated model using the Java solver; the Z3/Alloy witness checks remain independent semantic checks. CI verifies fixture integrity, completeness and actual execution. Missing captures fail instead of silently skipping.

The CLI capture covers rich/core explicit output, metadata, provenance, experimental layout (`--nl -m clafer -so`) and the Alloy temporal generator on every positive input, including static inputs. Properties files contain the reference status, stdout and artifacts; absent artifact keys mean no file was written. Normalization only removes temporary directory prefixes and converts captured CLI line endings to LF. Authored inputs retain their original bytes. `ExperimentalLayoutConformanceTest` checks the frozen experimental-layout results in normal builds; `LiveExperimentalLayoutConformanceTest` retains the optional live comparison.

## Intentional differences

Compatibility does not mean reproducing bugs. Raw observations remain unchanged; corrected behavior belongs in an explicit semantic assertion with an explanation and source/model reference.

* The Haskell Alloy generator can return success while reporting unsupported decimal/real/double/product constructs and producing no artifact. The frozen test checks native rejection of the same backend limitation, rather than requiring that misleading CLI success. Native CLI diagnostics are covered separately by the diagnostics feature tests.
* `parent_of_top_level.cfr` differs only in redundant parentheses around an atomic `alive_*` relation. That case normalizes those parentheses on both sides; it does not relax other expressions or other models.
* Experimental-layout comparisons require identical output for successful reference compilations and native rejection of malformed layouts. Diagnostic text is not compared for rejected inputs: the Haskell resolver can report positions in rewritten text or crash, while Java reports original source positions.
* The snapshot does not declare a legacy compiler crash to be correct language behavior. Any such case requires a separately justified acceptance/rejection expectation.
* `parent_navigation.cfr` now preserves `this.parent.claferC.parent`, which the frozen compiler reduced to `this.parent`. `ParentNavigationTest.correctedReference` changes only that exact expected path and its Alloy translation, leaving the capture untouched and every other character checked. The same rewrite was unsound for optional children ([gsdlab/clafer#148](https://github.com/gsdlab/clafer/issues/148)); backend regressions check empty children and unions of parents against relational navigation.

* `let_binding.cfr` now uses native Alloy `let` for bindings used only in the same state. `FrozenCommandConformanceTest` compares its Alloy output with the explicit optimized golden in `frontend/src/test/resources/alloy-let/let_binding.als`; the original capture and all other artifacts remain checked unchanged. `LetCaptureTest` checks singleton and native-let encoding, and `LetBackendConformanceTest` checks capture-time values, strict definedness, shadowing and absent objects against the other backends. This follows the singleton/native-let branches and their correctness argument in [clafer-compiler-lean](https://github.com/kbak/clafer-compiler-lean/blob/b15dfa007e6a0387e9fad136c1060f8cfbd5500d/ClaferCompiler/Correctness/Behavioral/Full/ExpressionsFormulaBinders.lean), with captured-value and unused-RHS definedness from [clafer-semantics](https://github.com/kbak/clafer-semantics/blob/0e1c67be6a51b2b391bdba37967b60dc888f0c8d/Clafer/Behavioral/LetCapture.lean).

Keep semantic checks for let capture, reference equality, temporal witnesses, Unicode and other intentional fixes. Do not replace them with equality to legacy output. Future corrections should add targeted regression cases and describe why the reference differs; fixing Haskell itself can happen independently.

## Reproducing or extending the reference

Build the pinned Haskell compiler and compile its `test/print-parse-trees.hs` against the same sources and packages. Then run `ci/reference/capture.py --source CHECKOUT --compiler CLAFER --parser-oracle PARSER --output NEW_DIRECTORY`. Capture requires an unchanged checkout of the pinned revision and refuses to overwrite an existing reference. Review the inputs, output changes and intentional differences before replacing any fixtures. Update the source pin and verification policy explicitly for a new reference revision.

`python ci/reference/verify.py reference/clafer` verifies the recorded inventory and all capture categories. Optional live comparisons are available with `-Dclafer.live=true`; they are supplementary and never update the frozen expectations. `-Dclafer.dir` may select another complete captured corpus, including its parse trees and CLI captures.
