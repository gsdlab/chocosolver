// Replace block
fact { always (((!(some root)) || (after (!(no root)))) || (some (alive_a.@r_b).@r_e)) }
// With block
fact { always ((some root and after no root) implies (some (alive_a.@r_b).@r_e)) }
