// Remove block
fact { all self_ : a | always (self_ in alive_a implies (all  a_1 : (self_ & alive_a) | after (a_1 in (alive_a)))) }
fact { all self_ : a | always (self_ in alive_a implies (all  a_1 : (self_ & alive_a) | (not before not (!(some root))) || (before (a_1 in (alive_a))))) }
