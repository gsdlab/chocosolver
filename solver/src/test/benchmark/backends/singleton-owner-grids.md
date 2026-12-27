# Shared abstract Boolean grids

Issue [#298](https://github.com/gsdlab/chocosolver/issues/298) compares the
inline and shared-row forms of the Game of Life Garden-of-Eden model in
[ClaferCaseStudies](https://github.com/gsdlab/ClaferCaseStudies/tree/master/PlainClafer/SatSmtByExample/cellular-automata).
The constraint bodies and integer scope must be identical when comparing them.

The specialized representation applies only to optional, non-inheriting leaves
without references or nested declarations, with sufficient scope for one slot
per owner. Every possible concrete owner must be a mandatory singleton. Slot
`i` belongs to owner `i`, and its membership is a Boolean. This is a canonical
renaming of child identities in a static instance: each owner can contain at
most one such child, and every possible membership pattern still fits the scope.
References to children and parent navigation use the same mapping.

Optional/repeated owners, insufficient scopes, explicit object constants,
and reference-bearing or nested children keep the general representation.
Temporal trace identities are unaffected; this optimization is in the static
Choco compiler only.

`SingletonOwnerGridTest` checks exact solution counts against inline grids,
slice cardinalities, incoming references, parent navigation, and fallback cases.
The full Garden-of-Eden proof is a manual performance workload, not a timed CI
assertion. The prerequisite union-cardinality optimization is PR #297.
