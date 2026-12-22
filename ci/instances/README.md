# Complete instance-set comparisons

These tools adapt the sibling-sorted formal-output comparison from
[Frank Zeyda's Sigil-Logic baseline work](https://github.com/Sigil-Logic/chocosolver/commit/f66654fb5806aa7420d497c24d010d45f593dbdf)
to the current `clafersg` CLI. They compare the instances themselves, so a changed
solution cannot hide behind an unchanged count. The old solver's frozen baseline
is not used.

The accompanying MIT license reproduces the original fork's license text.
That source did not include a copyright line; the attribution above identifies
the original author and commit.

Capture each finite model with `--output` after checking that the solver exited
successfully and reported exhaustive enumeration. Do not use a solution cap,
timeout, prettified output, JSON, or an incomplete optimization run. Pass the
reported counts separately, so a file truncated between complete blocks is also
rejected:

```sh
python ci/instances/compare.py expected.txt actual.txt --expected-count 2 --actual-count 2
```

Enumeration order and sibling order are ignored. Parent-child structure, values,
instance IDs and reference targets are preserved. This is not a graph-isomorphism
check: runs with renamed IDs require separate review. A successful comparison
cannot prove exhaustion; that requires the solver's successful completion report.
Use `--kind Counterexample` for complete formal counterexample dumps.

CI runs parser/comparator tests and checks an exhaustive finite model with the
packaged solver. Missing, malformed, mismatched and truncated captures fail.
