// Replace block
fact { all self_ : A | always (self_ in alive_A implies ((((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (!(some self_.@r_b))) || (((!(some (self_ & alive_A))) || (after (!(no (self_ & alive_A))))) || (some self_.@r_c)))) }
fact { all self_ : A | always (self_ in alive_A implies (((((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (!(some self_.@r_b))) || (((!(some (self_ & alive_A))) || (after (!(no (self_ & alive_A))))) || (some self_.@r_c))) && ((((!(some (self_ & alive_A))) || (after (!(no (self_ & alive_A))))) || (!(some self_.@r_c))) || (((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (some self_.@r_b))))) }
// With block
fact { all self_ : A | always (self_ in alive_A implies ((((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (!(some self_.@r_b))) || ((some (self_ & alive_A) and after no (self_ & alive_A)) implies (some self_.@r_c)))) }
fact { all self_ : A | always (self_ in alive_A implies (((((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (!(some self_.@r_b))) || ((some (self_ & alive_A) and after no (self_ & alive_A)) implies (some self_.@r_c))) && (((some (self_ & alive_A) and after no (self_ & alive_A)) implies (!(some self_.@r_c))) || (((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (some self_.@r_b))))) }
// Replace block
fact { all self_ : A | always (self_ in alive_A implies (((some self_.@r_b) => (((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (some self_.@r_c))) && ((no self_.@r_b) => (((!(some (self_ & alive_A))) || (after (!(no (self_ & alive_A))))) || (some self_.@r_c))))) }
// With block
fact { all self_ : A | always (self_ in alive_A implies (((some self_.@r_b) => (((!(some (self_ & alive_A))) || (before (some (self_ & alive_A)))) || (some self_.@r_c))) && ((no self_.@r_b) => ((some (self_ & alive_A) and after no (self_ & alive_A)) implies (some self_.@r_c))))) }
// Replace block
fact { all self_ : A | always (self_ in alive_A implies (!(((self_.@r_n).@n_ref) = ((some self_.@r_b) => 1 else ((((some (self_ & alive_A)) && (after (no (self_ & alive_A)))) => (some self_.@r_c)) => 2 else 3))))) }
// With block
fact { all self_ : A | always (self_ in alive_A implies (!(((self_.@r_n).@n_ref) = ((some self_.@r_b) => 1 else (((some (self_ & alive_A) and after no (self_ & alive_A)) implies (some self_.@r_c)) => 2 else 3))))) }
