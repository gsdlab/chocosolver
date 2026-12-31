# Disjunctive scheduling

Issue [#303](https://github.com/gsdlab/chocosolver/issues/303) provides flat and
abstract-operation versions of the same 10×10 job-shop feasibility problem at
makespan 842. Both forms now solve through the default Choco CLI in approximately
3–4 seconds locally, including frontend compilation. The previous encoding and
search exceed the issue's 30-second budget. Timings are machine dependent.

The compiler recognizes unconditional pairs of the form
`a + durationA <= b || b + durationB <= a`, with fixed positive integer durations.
It groups mutually adjacent activities into cliques and posts redundant
capacity-one cumulative constraints. Every pair in a group must be present;
connected components alone are insufficient. Existing constraints remain posted.
Recognition happens before bounds propagation can eliminate already-decided pairs,
and the resulting variables are mapped through the compiler's coalescing step.
Greedy clique covering avoids exponential maximal-clique enumeration.

For satisfaction problems under the default search settings, models consisting
only of integer difference comparisons, binary ordering disjunctions, and integer
registrations can enable Choco's lazy clause generation. Resource-order Booleans are searched first with weighted-degree/conflict search
and bounded Luby restarts until the first solution, after which restarts are
cleared so complete enumeration never revisits reported solutions.
This restriction avoids enabling learning on Clafer propagators that lack conflict
explanations. Explicit search choices, branching priorities, optimization, and
assertion checking retain their existing search paths. Other models may still
benefit from the redundant scheduling constraints.

The small regression models compare complete solution sets with direct non-overlap
predicates, exercise negative start times and forced restarts, and check guarded
orders, missing clique edges, nonpositive durations, duplicate pairs, insufficient
horizons, and explicit search preferences. They do not use elapsed-time assertions.

The scheduling API is from
[Choco 6.0.2](https://github.com/chocoteam/choco-solver/blob/v6.0.2/solver/src/main/java/org/chocosolver/solver/constraints/ISchedulingFactory.java).
The compiler uses the complete integer search APIs; the specialized `setTimes`
search documented there is incomplete in general and is not used.
