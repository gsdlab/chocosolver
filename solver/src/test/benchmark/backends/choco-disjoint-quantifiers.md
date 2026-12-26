# Choco quantification over an empty disjoint binding domain

The eShopTaxRulesDead disagreement recorded in the [backend comparison](performance-refresh.md)
and [release tracker #85](https://github.com/gsdlab/chocosolver/issues/85) reduces to:

```clafer
A
[ all disj x; y : A | x != y ]
```

No scope file or special options are needed. `A` has exactly one instance and an
inferred scope of one. There cannot be two distinct bindings, so the universal
constraint is vacuously true. Choco previously reported no instances; Z3 and
Alloy accept the model. The same problem affects `no` and `lone` over an empty
binding domain.

Choco's set-domain compilation returned a special failure marker when it could
not assign distinct objects to all locals. Quantifier compilation interpreted
that marker as false for every quantifier. It now returns an empty list of
bindings, letting each quantifier apply its usual identity:

| Quantifier | Result with no bindings |
| --- | --- |
| `all`, `no`, `lone` | true |
| `some`, `one` | false |

The scalar path had a related error: it assigned the same singleton to every
local even with `disj`. For example, `some disj x; y : this | x = y` inside a
mandatory `A` could be accepted. Multiple disjoint locals now have no bindings
on this path too. Ordinary quantification without `disj` still permits repeated
bindings.

This follows the [formal constraint semantics](https://github.com/gsdlab/clafer-semantics/blob/main/docs/constraint-denotation.md):
a universal over an empty domain is true, and the body has definedness obligations
only for actual domain members. It does not relax definedness for any admitted
binding.

## Dissertation model

The original model's affected constraint is:

```clafer
[ all disj x; y : EnumerationLiteral | x.name != y.name ]
```

The shared frontend infers an `EnumerationLiteral` scope of one. The Choco
compiler rejected this constraint before search, regardless of optimization or
symmetry settings. With the fix, the complete eShopTaxRulesDead model is SAT on
Choco under the same inferred declaration scopes and integer bounds `-128..127`,
matching Z3. The original comparison also found SAT with both Alloy encodings.
The only source adaptation is the benchmark preparation's existing migration of
legacy primitive-reference colons to arrows.

The reproducer above is self-contained; access to the dissertation archive is not
needed to reproduce the bug. Regression tests also retain the original shape
with an inherited string attribute and singleton abstract extent.

## Regression coverage

An independent count of possible bindings checks all five quantifiers over empty,
singleton and larger domains, both with and without `disj`, with true and false
bodies. Choco's optimization and symmetry modes agree with those expectations and
Z3. Additional Alloy comparisons cover singleton, optional and inherited-string
cases. Complete small-domain enumeration checks which cardinalities remain
allowed as a domain grows, including genuinely contradictory uniqueness constraints.

## Performance controls

Three fresh-JVM before/after trials per workload compared the fix with
`release-0-6-1` at `8776196a`. Trials ran sequentially after verification finished,
with version order alternating between rounds and model order shuffled. The
pinned sources, scopes, integer bounds, Java 21, 4 GiB heap and 32 MiB stack
match the [case-study control setup](choco-domain-addition.md). These are medians
of whole-process seconds on the same WSL2 host:

| Workload | Before | With the fix |
| --- | ---: | ---: |
| doorLocks, 300 instances | 7.179 | 7.079 |
| driverPowerWindow, 300 instances | 4.523 | 4.573 |
| Driver, complete Pareto front | 5.024 | 5.024 |
| AADL_Complete, complete Pareto front | 2.319 | 2.319 |

Every trial retained its requested result count, including all six Driver and
seven AADL optimal instances. No material slowdown appeared in these controls;
this is not a claim about all workloads. The
[individual measurements](choco-disjoint-quantifiers-controls.csv) retain all
repetitions and search progress timings.
