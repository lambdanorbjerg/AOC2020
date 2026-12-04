
type 'a option =
| Some of 'a
| None

type ('a, 'b) prod =
| Pair of 'a * 'b



val add : int -> int -> int

val sub : int -> int -> int

module Nat :
 sig
  val eqb : int -> int -> bool

  val leb : int -> int -> bool

  val ltb : int -> int -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type forrest = (int, int) prod list

val equals : (int, int) prod -> (int, int) prod -> bool

val treeFinder : forrest -> (int, int) prod -> bool

val tryBuildSquareAngle : forrest -> (int, int) prod -> int -> int -> bool

val offsetTrees : (int, int) prod -> (int, int) prod -> (int, int) prod option

val boolToNat : bool -> int

val gridAligned : (int, int) prod option -> bool

val angleSquaresForrestOffsets : forrest -> (int, int) prod -> int

val gridAlignedSquaresForrestOffsets : forrest -> (int, int) prod -> int

val squaresForrest : forrest -> int

val angleSquaresForrest : forrest -> int

val solution' : forrest -> int
