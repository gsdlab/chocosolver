open util/integer

// imported
pred helper { some A }

 fact Escape { helper } 
pred show {}
run show for 1 but 10 steps

one sig root
{ var r_A : set A }
fact { always (one root.@r_A) }
fact { always (always (some alive_A)) }


abstract sig Base
{}
fun alive_Base : set Base { alive_A }

sig A extends Base
{ p_A : lone root }
fun alive_A : set A { root.@r_A }
fact { always ~@r_A in @p_A }


