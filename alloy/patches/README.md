# Alloy performance benchmarks

The historical Alloy 6.2.0 compatibility patches and builder now live in
[the Alloy fork](https://github.com/kbak/org.alloytools.alloy/tree/0a5c2c5a5add724c5d3b5956b735eef7fdb21748/clafer-benchmarks/alloy-6.2.0).
That pinned version includes build instructions, source/version checks, and the
patches used for these measurements. It is separate from
[the upstream Alloy proposal](https://github.com/AlloyTools/org.alloytools.alloy/pull/355).
Normal clafersg builds continue to use the published Alloy dependency.

On the archived Linux model, parsing through the first nonempty solution took
about 138 seconds with published Alloy 6.2.0 and 14.4 seconds with the candidate,
with unchanged constraints and the same resulting CNF. See the
[matched comparison](results.md#matched-linux-release-comparison) for the timing
boundary, repetitions, solver settings, and limitations. The results and raw
measurements remain here; the builder is no longer maintained in clafersg.

The bounds, parser, and enumeration regressions live in
[Alloy's submitted test suite](https://github.com/kbak/org.alloytools.alloy/blob/7e28295d7d1a784d40e34f3b1c2e0414dddd196e/org.alloytools.alloy.core/src/test/java/org/alloytools/alloy/core/AlloyPerformanceRegressionTest.java).
Clafer retains the candidate-loading check and its backend integration and
temporal differential tests. The relocated builder produces identical JAR
contents to the original and still rejects mismatched published inputs.
