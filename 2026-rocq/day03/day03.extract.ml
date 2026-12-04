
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

(** val squareExists : forrest -> (int, int) prod -> int -> bool **)

let squareExists forrest0 tree size =
  let Pair (x, y) = tree in
  if if treeFinder forrest0 (Pair ((add x size), y))
     then treeFinder forrest0 (Pair (x, (add y size)))
     else false
  then treeFinder forrest0 (Pair ((add x size), (add y size)))
  else false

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

(** val oneToN : int -> int list **)

let rec oneToN n =
  (fun zero succ n -> if n=0 then zero () else succ (n-1))
    (fun _ -> [])
    (fun n0 -> ((fun x -> x + 1) n0)::(oneToN n0))
    n

(** val boolToNat : bool -> int **)

let boolToNat = function
| true -> (fun x -> x + 1) 0
| false -> 0

(** val angleSquaresForrestOffsets : forrest -> (int, int) prod -> int **)

let angleSquaresForrestOffsets forrest0 t =
  fold_left add
    (map boolToNat
      (map (fun offset ->
        match offset with
        | Some y -> let Pair (a, b) = y in tryBuildSquareAngle forrest0 t a b
        | None -> false) (map (fun t' -> offsetTrees t t') forrest0)))
    0

(** val squaresFromTree : forrest -> (int, int) prod -> int -> int **)

let squaresFromTree forrest0 tree atMost =
  fold_left add
    (map boolToNat
      (map (fun size -> squareExists forrest0 tree size) (oneToN atMost)))
    0

(** val squaresForrest : forrest -> int **)

let squaresForrest forrest0 =
  fold_left add
    (map (fun tree ->
      squaresFromTree forrest0 tree ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
        ((fun x -> x + 1) ((fun x -> x + 1)
        0)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
      forrest0)
    0

(** val angleSquaresForrest : forrest -> int **)

let angleSquaresForrest forrest0 =
  fold_left add
    (map (fun tree -> angleSquaresForrestOffsets forrest0 tree) forrest0) 0

(** val removeLineSquares : forrest -> int **)

let removeLineSquares forrest0 =
  sub (angleSquaresForrest forrest0) (squaresForrest forrest0)


  

open Printf

let rec args (lineNumber : int) = 
  match In_channel.input_line stdin with
  | Some line -> Seq.append 
                  (Seq.mapi (fun i c -> if c == '#' then Pair (lineNumber, i) else Pair (-10, -10)) (String.to_seq line)) 
                  (args (lineNumber + 1 ))
  | None -> Seq.empty
;;

let nice () = 
  (args 0) 
  |> Seq.filter(fun (Pair (a,b)) -> a <> -10) 
  |> List.of_seq
  |> List.iter (fun (Pair (k, v)) -> printf "%d, %d; \n" k v )
;;

let ()  = 
  (args 0) 
  |> Seq.filter(fun (Pair (a,b)) -> a <> -10) 
  |> List.of_seq 
  |> removeLineSquares
  |> printf "%d \n"
;;