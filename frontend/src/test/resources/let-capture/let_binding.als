/*
All clafers: 6 | Abstract: 0 | Concrete: 6 | Reference: 5
Constraints: 6
Goals: 0
Global scope: 2..*
Can skip name resolver: yes
*/
open util/integer
pred show {}
run show for 1 but 2 xs, 10 steps

one sig root
{ var r_xs : set xs
, var r_a : set a
, var r_b : set b
, var r_A : set A
, var r_ys : set ys }
{ always (all disj x, y : this.@r_xs | (x.@xs_ref) != (y.@xs_ref))
  always (all disj x, y : this.@r_ys | (x.@ys_ref) != (y.@ys_ref)) }
fact { always (2 <= #(root.@r_xs)) }
fact { always (#(root.@r_xs) <= 2) }
fact { always (one root.@r_a) }
fact { always (one root.@r_b) }
fact { always (one root.@r_A) }
fact { always (some  capture_2, capture_3 : ((alive_xs)) + 0 | (((capture_2 + capture_3) - 0) = ((alive_xs))) && ((#((capture_2 + capture_3) - 0)) = 2)) }
fact { always (some  capture_5 : (((alive_a.@a_ref).plus[(alive_b.@b_ref)])) + root | (((capture_5 - root) & Int) = (((alive_a.@a_ref).plus[(alive_b.@b_ref)]))) && (((capture_5 - root) & Int) > 2)) }
fact { always (some  capture_7 : ((alive_A.@r_v)) + 0 | ((capture_7 - 0) = ((alive_A.@r_v))) && (((capture_7 - 0).@v_ref) = 3)) }
fact { always (some  capture_10 : ((alive_a)) + 0 | ((capture_10 - 0) = ((alive_a))) && (some  capture_11 : ((alive_ys)) + 0 | ((capture_11 - 0) = ((alive_ys))) && ((#(capture_11 - 0)) = 1))) }
fact { always (some  capture_13 : ((alive_a)) + 0 | ((capture_13 - 0) = ((alive_a))) && (all  capture_14 : alive_ys | ((capture_13 - 0).@a_ref) = (capture_14.@ys_ref))) }
fact { always (some  capture_16 : ((alive_a)) + 0 | ((capture_16 - 0) = ((alive_a))) && (some  capture_17 : alive_ys | (capture_17.@ys_ref) = 4)) }


sig xs
{ p_xs : lone root
, var xs_ref : set Int }
{ always (this in alive_xs implies (one this.@xs_ref))
  always (this not in alive_xs implies no this.@xs_ref) }
fun alive_xs : set xs { root.@r_xs }
fact { always ~@r_xs in @p_xs }


sig a
{ p_a : lone root
, var a_ref : set Int }
{ always (this in alive_a implies (one this.@a_ref))
  always (this not in alive_a implies no this.@a_ref) }
fun alive_a : set a { root.@r_a }
fact { always ~@r_a in @p_a }


sig b
{ p_b : lone root
, var b_ref : set Int }
{ always (this in alive_b implies (one this.@b_ref))
  always (this not in alive_b implies no this.@b_ref) }
fun alive_b : set b { root.@r_b }
fact { always ~@r_b in @p_b }


sig A
{ p_A : lone root
, var r_v : set v }
fun alive_A : set A { root.@r_A }
fact { always ~@r_A in @p_A }

fact { all self_ : A | always (self_ in alive_A implies (one self_.@r_v)) }


sig v
{ p_v : lone A
, var v_ref : set Int }
{ always (this in alive_v implies (one this.@v_ref))
  always (this not in alive_v implies no this.@v_ref) }
fun alive_v : set v { A.@r_v }
fact { always ~@r_v in @p_v
  always @r_v.univ in alive_A }


sig ys
{ p_ys : lone root
, var ys_ref : set Int }
{ always (this in alive_ys implies (one this.@ys_ref))
  always (this not in alive_ys implies no this.@ys_ref) }
fun alive_ys : set ys { root.@r_ys }
fact { always ~@r_ys in @p_ys }


