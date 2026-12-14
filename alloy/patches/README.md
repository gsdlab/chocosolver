# Alloy performance patches

The Linux translation regression appears with Alloy 6.0's temporal integration.
Alloy 5.1 translates and finds a nonempty configuration in about 4.1 seconds;
6.0 takes about 93.9 seconds on the same archived input and current machine.
Parsing is measured separately. The [results](results.md) distinguish this
release regression from the older parser cost and document the corrected runs.

Upstream draft: [Speed up static bounds and field lookup](https://github.com/AlloyTools/org.alloytools.alloy/pull/355).
The proposal is independent of the Z3 backend and has not been adopted by an
upstream release.

## Changes and semantic conditions

`symbolic-bounds.patch` changes Pardinus's symbolic-bound evaluation. The
published implementation constructs a complete one-state temporal instance for
every lower/upper evaluation, copying all relations and their tuples each time.
The candidate evaluates expressions without temporal operators as static
expressions and supplies only the relation mappings they reference. It retains
the entire universe, integer bounds, and the mapping precedence for complemented
and reified relations. Mutable relations without temporal operators can be
evaluated in a static instance, as the existing Evaluator API permits. Built-in
relation predicates (`acyclic`, function and total ordering) still undergo the
original temporal translator's validation: predicates involving mutable relations
remain rejected even without an explicit temporal operator. Expressions with
temporal operators follow the original evaluation path.

This relies on relational evaluation reading only referenced relations, the
universe, and integer mappings. Neither the resolution order nor the additional
constraints generated from resolved bounds changes. The tests cover products,
intersection, difference/complement polarity, transitive closure, dependency
chains, reification, cloning and rebinding, full-universe constants, integers,
mutable relations, primed expressions, non-exact bounds' additional constraints,
nested difference polarity, and temporal splitting/merging.

`field-lookup.patch` indexes declared fields by name while Alloy resolves
function bodies, assertions, facts, and commands. It preserves module, signature,
and field order and applies the existing visibility and overload rules. The
index is built after all ordinary, defined and metadata fields exist, and is
cleared in a `finally` block. Declaration checking and later expression parsing
use current fields directly, so extending a parsed signature remains supported.
Metadata fields use their existing separate resolution path and are excluded
from this index. Unindexed lookups skip inaccessible signatures and allocate a
result list only when a matching field exists. Tests cover overloads, earlier
field declarations, defined fields, appended facts, aliases, transitive/private
imports, metadata and user fields with the same name, and adding fields after
successful or failed resolution.

The patches target the published Maven 6.2.0 source artifacts. Their source
revision differs from the GitHub `v6.2.0` tag; the tag's parser has a different
API. `upstream.json` pins the matching sources and classes. The original upstream
license notices remain in the generated sources and JARs.

Sources:

- [Alloy 6 temporal integration](https://github.com/AlloyTools/org.alloytools.alloy/commit/5a684db6c4cba0b5f3b745199e5db902456d62cf)
- [Pardinus symbolic bounds](https://github.com/AlloyTools/org.alloytools.alloy/blob/fcd83b2758196f5f8f8f8fb9c537322e7bda5e9a/org.alloytools.pardinus.core/src/main/java/kodkod/instance/PardinusBounds.java)
- [Evaluator's static and temporal paths](https://github.com/AlloyTools/org.alloytools.alloy/blob/fcd83b2758196f5f8f8f8fb9c537322e7bda5e9a/org.alloytools.pardinus.core/src/main/java/kodkod/engine/Evaluator.java)
- [Parser field lookup](https://github.com/AlloyTools/org.alloytools.alloy/blob/fcd83b2758196f5f8f8f8fb9c537322e7bda5e9a/org.alloytools.alloy.core/src/main/java/edu/mit/csail/sdg/parser/CompModule.java)

## Build an isolated candidate

Build the normal application with Java 21, then run:

```sh
python3 alloy/patches/build.py --fetch \
  --sources target/alloy-source-cache \
  --output target/alloy-performance
```

This checks the published source and class versions, verifies the exact patched
source contents, compiles them, and creates `target/alloy-performance/clafersg-alloy-performance.jar`.
Use it as the application JAR, or pass it to the benchmark runner with `--jar`.
The builder rejects mismatched inputs and existing output directories. Repeated
builds can reuse the source cache without `--fetch`.

The normal Maven dependency declarations continue to select published Alloy
6.2.0. The standalone candidate makes the upstream fixes reviewable and usable
without replacing the local Maven cache. Production adoption needs an upstream
release containing the fixes or an explicitly maintained patched dependency.
No new Alloy options or weakened model constraints are required.

For an isolated reactor check, `--artifact-repository` accepts a Maven cache
containing the original dependencies and additionally emits patched copies of
the two dependency JARs into the output's `artifacts` directory. Use those
copies only in a separate test cache. Do not install modified JARs over published
coordinates in a shared cache or publish them as upstream artifacts.

## Validation

The bounds, parser and Alloy enumeration regressions are maintained in
[the upstream test suite](https://github.com/kbak/org.alloytools.alloy/blob/7e28295d7d1a784d40e34f3b1c2e0414dddd196e/org.alloytools.alloy.core/src/test/java/org/alloytools/alloy/core/AlloyPerformanceRegressionTest.java)
submitted with [Alloy PR #355](https://github.com/AlloyTools/org.alloytools.alloy/pull/355).
That PR is still awaiting upstream review; the link pins the submitted tests.

Clafer retains only `requestedCandidateIsActuallyLoaded` in
`AlloyPerformanceRegressionTest`. When checking a candidate, set
`-Dclafer.alloy.performanceCandidate=true` to verify that the patched classes
are actually loaded. The backend integration and temporal differential tests
remain part of Clafer's own suite.

The full reactor build and tests passed with the patched dependencies, and the
separate upstream Alloy build passed with the added regressions. Those tests
include complete static and temporal enumeration with inference enabled and
disabled. Direct Pardinus checks and upstream example timings are described with
their baseline failures and coverage limits in the
[validation report](results.md#upstream-validation).

Performance runs use unchanged models, scopes, integer widths, overflow settings,
and explicit solver options. All timings are cold-process measurements and
include a separate parse/setup phase. The Linux root must be nonempty; results
from a precompiled Alloy file do not include Clafer compilation. The dissertation's
historical timing boundary remains unknown.
