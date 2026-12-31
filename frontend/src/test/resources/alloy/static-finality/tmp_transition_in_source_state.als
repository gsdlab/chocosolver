// Remove block
fact { all self_ : sm | always (self_ in alive_sm implies (all  sm_1 : (self_ & alive_sm) | after (sm_1 in (alive_sm)))) }
fact { all self_ : sm | always (self_ in alive_sm implies (all  sm_1 : (self_ & alive_sm) | (not before not (!(some root))) || (before (sm_1 in (alive_sm))))) }
