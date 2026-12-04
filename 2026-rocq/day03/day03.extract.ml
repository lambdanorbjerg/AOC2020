
type 'a option =
| Some of 'a
| None

type ('a, 'b) prod =
| Pair of 'a * 'b



(** val add : int -> int -> int **)

let rec add = ( + )

(** val sub : int -> int -> int **)

let rec sub n m =
  (fun zero succ n -> if n=0 then zero () else succ (n-1))
    (fun _ -> n)
    (fun k ->
    (fun zero succ n -> if n=0 then zero () else succ (n-1))
      (fun _ -> n)
      (fun l -> sub k l)
      m)
    n

module Nat =
 struct
  (** val eqb : int -> int -> bool **)

  let rec eqb = ( = )

  (** val leb : int -> int -> bool **)

  let rec leb = ( <= )

  (** val ltb : int -> int -> bool **)

  let ltb = ( < )
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a::l0 -> (f a)::(map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b::l0 -> fold_left f l0 (f a0 b)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x::l0 -> if f x then x::(filter f l0) else filter f l0

type forrest = (int, int) prod list

(** val equals : (int, int) prod -> (int, int) prod -> bool **)

let equals t t' =
  let Pair (x, y) = t in
  let Pair (x', y') = t' in if Nat.eqb x x' then Nat.eqb y y' else false

(** val treeFinder : forrest -> (int, int) prod -> bool **)

let rec treeFinder forrest0 tree =
  match forrest0 with
  | [] -> false
  | head::tail -> if equals head tree then true else treeFinder tail tree

(** val tryBuildSquareAngle :
    forrest -> (int, int) prod -> int -> int -> bool **)

let tryBuildSquareAngle forrest0 tree aOffset bOffset =
  let Pair (x, y) = tree in
  if Nat.ltb x bOffset
  then false
  else if Nat.ltb (add x aOffset) bOffset
       then false
       else if if treeFinder forrest0 (Pair ((add x aOffset),
                    (add y bOffset)))
               then treeFinder forrest0 (Pair ((sub x bOffset),
                      (add y aOffset)))
               else false
            then treeFinder forrest0 (Pair ((sub (add x aOffset) bOffset),
                   (add (add y bOffset) aOffset)))
            else false

(** val offsetTrees :
    (int, int) prod -> (int, int) prod -> (int, int) prod option **)

let offsetTrees t t' =
  let Pair (x, y) = t in
  let Pair (x', y') = t' in
  if Nat.leb x x'
  then if Nat.leb y y'
       then if if Nat.eqb x x' then Nat.eqb y y' else false
            then None
            else Some (Pair ((sub x' x), (sub y' y)))
       else None
  else None

(** val boolToNat : bool -> int **)

let boolToNat = function
| true -> (fun x -> x + 1) 0
| false -> 0

(** val gridAligned : (int, int) prod option -> bool **)

let gridAligned = function
| Some p ->
  let Pair (_, n) = p in
  ((fun zero succ n -> if n=0 then zero () else succ (n-1))
     (fun _ -> true)
     (fun _ -> false)
     n)
| None -> false

(** val angleSquaresForrestOffsets : forrest -> (int, int) prod -> int **)

let angleSquaresForrestOffsets forrest0 t =
  fold_left add
    (map boolToNat
      (map (fun offset ->
        match offset with
        | Some y -> let Pair (a, b) = y in tryBuildSquareAngle forrest0 t a b
        | None -> false) (map (fun t' -> offsetTrees t t') forrest0)))
    0

(** val gridAlignedSquaresForrestOffsets :
    forrest -> (int, int) prod -> int **)

let gridAlignedSquaresForrestOffsets forrest0 t =
  fold_left add
    (map boolToNat
      (map (fun offset ->
        match offset with
        | Some y -> let Pair (a, b) = y in tryBuildSquareAngle forrest0 t a b
        | None -> false)
        (filter gridAligned (map (fun t' -> offsetTrees t t') forrest0))))
    0

(** val squaresForrest : forrest -> int **)

let squaresForrest forrest0 =
  fold_left add (map (gridAlignedSquaresForrestOffsets forrest0) forrest0) 0

(** val angleSquaresForrest : forrest -> int **)

let angleSquaresForrest forrest0 =
  fold_left add (map (angleSquaresForrestOffsets forrest0) forrest0) 0

(** val solution' : forrest -> int **)

let solution' forrest0 =
  sub (angleSquaresForrest forrest0) (squaresForrest forrest0)
