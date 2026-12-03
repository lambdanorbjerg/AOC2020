
type ('a, 'b) prod =
| Pair of 'a * 'b



(** val add : int -> int -> int **)

let rec add = ( + )

module Nat =
 struct
  (** val eq_dec : int -> int -> bool **)

  let rec eq_dec = ( = )
 end

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b::l0 -> fold_left f l0 (f a0 b)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x::l0 -> if f x then x::(filter f l0) else filter f l0

type keyValue = (int, int) prod

(** val find : keyValue list -> int -> keyValue **)

let rec find mapping key =
  match mapping with
  | [] -> Pair (key, 0)
  | k0::tail ->
    let Pair (k, v) = k0 in
    if Nat.eq_dec k key then Pair (k, v) else find tail key

(** val removeKey : keyValue list -> int -> keyValue list **)

let removeKey mapping key =
  filter (fun elem ->
    let Pair (k, _) = elem in if Nat.eq_dec k key then false else true)
    mapping

(** val stateChange : keyValue list -> int -> keyValue list **)

let stateChange mapping key =
  let Pair (oldKey, oldVal) = find mapping key in
  (Pair (oldKey,
  (add oldVal ((fun x -> x + 1) 0))))::(removeKey mapping oldKey)

(** val solver : int list -> keyValue list **)

let solver lst =
  fold_left stateChange lst []
