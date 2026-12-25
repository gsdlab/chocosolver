// Remove block
fact { all self_ : mode | always (self_ in alive_mode implies (all  mode_1 : (self_ & alive_mode) | after (mode_1 in (alive_mode)))) }
fact { all self_ : mode | always (self_ in alive_mode implies (all  mode_1 : (self_ & alive_mode) | (not before not (!(some root))) || (before (mode_1 in (alive_mode))))) }
fact { all self_ : mode | always (self_ in alive_mode implies (all  mode_1 : (self_ & alive_mode) | all  mode_2 : mode_1.@mode_ref | after ((some mode_1.@mode_ref) => (mode_2 in (mode_1.@mode_ref))))) }
