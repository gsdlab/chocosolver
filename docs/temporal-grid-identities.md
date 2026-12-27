Temporal grids and identity scopes
=================================

Issue #299 compares these declarations:

```clafer
abstract Row
  c[2] ?
final r[2] : Row
```

```clafer
final r[2]
  c[2] ?
```

They describe the same possible single-state Boolean grids. Their inferred
**temporal identity scopes differ**. In the shared version each inherited child
has a declaration-wide scope of two, enough to serve both row instances. In the
inline version each separately declared child has scope one. Cardinality `?`
limits simultaneous presence under a parent; it does not limit the number of
distinct identities used over the entire trace.

For the two-tick reproducer in #299, the shared version therefore has five
identity traces and four visible grid histories. When `r[0].c[0]` is present in
both ticks, one trace preserves its identity and another replaces it. The inline
version cannot replace that child because its scope is one. The extra trace is
not a child moving between parents: candidate identities already have fixed
parents in `SlotAllocator`.

Z3 trace enumeration uses a single identity bijection across all states. It
removes consistent atom renamings, while preserving replacement and reappearance
behaviors. This contract is tested by `Z3TemporalEnumerationTest` and
`SharedAbstractTraceTest`. Pinning every optional child of a final parent to one
slot would remove valid replacement behaviors and could turn constraints that
require replacement into false UNSAT results. `final` on a parent does not imply
`final` on its mutable children.

When the intended model requires identity preservation between the initial and
next state whenever the cell is present in both, state that explicitly:

```clafer
[ initially (all old : r[0].c[0] |
    X (some r[0].c[0] => r[0].c[0] = old)) ]
```

That constraint gives four traces for the shared reproducer. It constrains
adjacent-state persistence; it does not require reuse after an intervening
absence. Inline declarations also give four traces here, because of their
smaller inferred per-declaration identity bounds. Choose either representation
with those scope consequences in mind. Counting only visible grids requires an
explicit projection that forgets identity history; it is not the default trace
equivalence.
