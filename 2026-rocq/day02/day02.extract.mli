
type ('a, 'b) prod =
| Pair of 'a * 'b

val snd : ('a1, 'a2) prod -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list

val add : int -> int -> int

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

type color =
| R
| O
| Y
| G
| B
| V

val colorEQ : color -> color -> bool

val distance : color -> color -> int

val stateChange : (color, int) prod -> color -> (color, int) prod

val count_colors : color list -> color -> int

val initList : int -> 'a1 -> 'a1 list

val reorder : color list -> color list

val solver' : color list -> int
