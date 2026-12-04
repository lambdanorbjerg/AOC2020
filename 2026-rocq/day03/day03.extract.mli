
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

type forrest = (int, int) prod list

val equals : (int, int) prod -> (int, int) prod -> bool

val treeFinder : forrest -> (int, int) prod -> bool

val squareExists : forrest -> (int, int) prod -> int -> bool

val tryBuildSquareAngle : forrest -> (int, int) prod -> int -> int -> bool

val offsetTrees : (int, int) prod -> (int, int) prod -> (int, int) prod option

val oneToN : int -> int list

val boolToNat : bool -> int

val angleSquaresForrestOffsets : forrest -> (int, int) prod -> int

val squaresFromTree : forrest -> (int, int) prod -> int -> int

val squaresForrest : forrest -> int

val angleSquaresForrest : forrest -> int

val removeLineSquares : forrest -> int
