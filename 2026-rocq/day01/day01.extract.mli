
type ('a, 'b) prod =
| Pair of 'a * 'b



val add : int -> int -> int

module Nat :
 sig
  val eq_dec : int -> int -> bool
 end

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type keyValue = (int, int) prod

val find : keyValue list -> int -> keyValue

val removeKey : keyValue list -> int -> keyValue list

val stateChange : keyValue list -> int -> keyValue list

val solver : int list -> keyValue list
