// Remove block
fact { all self_ : e | always (self_ in alive_e implies (all  e_1 : (self_ & alive_e) | after (e_1 in (alive_e)))) }
fact { all self_ : e | always (self_ in alive_e implies (all  e_1 : (self_ & alive_e) | (not before not (!(some root))) || (before (e_1 in (alive_e))))) }
// Remove block
fact { all self_ : f | always (self_ in alive_f implies (all  f_1 : (self_ & alive_f) | after (not some self_.(@p_f :> alive_e) or (f_1 in ((self_.(@p_f :> alive_e)).@r_f))))) }
fact { all self_ : f | always (self_ in alive_f implies (all  f_1 : (self_ & alive_f) | (not before (some self_.(@p_f :> alive_e) and not (!(some self_.(@p_f :> alive_e))))) || (before (some self_.(@p_f :> alive_e) and (f_1 in ((self_.(@p_f :> alive_e)).@r_f)))))) }
