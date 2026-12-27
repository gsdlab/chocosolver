Compile-time index folds
========================

Use `some i in lo..hi | predicate`, `all i in lo..hi | predicate`, or
`sum i in lo..hi | expression` inside expressions. For example:

```clafer
c[3] ?
[ some i in 0..2 | c[i] ]
[ !(all i in 0..2 | c[i]) ]
[ (sum i in 1..3 | i * i) = 14 ]
```

Bounds are inclusive compile-time integers. Template parameters and enclosing
static loop/fold variables may occur in bounds, including dependent ranges such
as `all i in 0..2 | some j in (i + 1)..2 | ...`. The binder is scoped to its
body; bounds see the enclosing scope. A nested binder with the same name shadows
the outer one.

An empty range expands to false for `some`, true for `all`, and integer zero for
`sum`, without evaluating or resolving the body. Nonempty folds expand to balanced
ordinary disjunctions, conjunctions, or arithmetic additions before type checking,
and use the same definedness rules as those expressions. Repeated summands are
retained. The existing compile-time expansion limit also applies to fold terms.

Boolean fold bodies extend through the following expression. A sum body has
arithmetic precedence, like a filtered aggregate; parentheses delimit its use in
a larger expression. Ordinary `some x : T | ...`, unary `sum values`, and filtered
`sum x : T where predicate | body` retain their existing meanings.
