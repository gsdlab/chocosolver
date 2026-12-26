// Remove block
fact { all self_ : a | always (self_ in alive_a implies (all  a_1 : (self_ & alive_a) | after (a_1 in (alive_a)))) }
fact { all self_ : a | always (self_ in alive_a implies (all  a_1 : (self_ & alive_a) | (not before not (!(some root))) || (before (a_1 in (alive_a))))) }
// Remove block
fact { all self_ : b | always (self_ in alive_b implies (all  b_1 : (self_ & alive_b) | after (not some self_.(@p_b :> alive_a) or (b_1 in ((self_.(@p_b :> alive_a)).@r_b))))) }
fact { all self_ : b | always (self_ in alive_b implies (all  b_1 : (self_ & alive_b) | (not before (some self_.(@p_b :> alive_a) and not (!(some self_.(@p_b :> alive_a))))) || (before (some self_.(@p_b :> alive_a) and (b_1 in ((self_.(@p_b :> alive_a)).@r_b)))))) }
