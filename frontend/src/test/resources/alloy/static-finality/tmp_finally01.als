// Replace block
fact { all self_ : b | always (self_ in alive_b implies (((!(some (self_ & alive_b))) || (after (not some self_.(@p_b :> alive_a) or (!(no (self_ & alive_b)))))) || (some self_.@r_e))) }
// With block
fact { all self_ : b | always (self_ in alive_b implies ((some (self_ & alive_b) and after no (self_ & alive_b)) implies (some self_.@r_e))) }
