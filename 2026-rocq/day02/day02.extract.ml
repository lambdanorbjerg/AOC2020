
type ('a, 'b) prod =
| Pair of 'a * 'b

(** val snd : ('a1, 'a2) prod -> 'a2 **)

let snd = function
| Pair (_, y) -> y

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a::l1 -> a::(app l1 m)

(** val add : int -> int -> int **)

let rec add = ( + )

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b::l0 -> fold_left f l0 (f a0 b)

type color =
| R
| O
| Y
| G
| B
| V

(** val colorEQ : color -> color -> bool **)

let colorEQ a b =
  match a with
  | R -> (match b with
          | R -> true
          | _ -> false)
  | O -> (match b with
          | O -> true
          | _ -> false)
  | Y -> (match b with
          | Y -> true
          | _ -> false)
  | G -> (match b with
          | G -> true
          | _ -> false)
  | B -> (match b with
          | B -> true
          | _ -> false)
  | V -> (match b with
          | V -> true
          | _ -> false)

(** val distance : color -> color -> int **)

let distance start terminal =
  match start with
  | R ->
    (match terminal with
     | R ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) ((fun x -> x + 1) 0)))))
     | O -> (fun x -> x + 1) 0
     | Y -> (fun x -> x + 1) ((fun x -> x + 1) 0)
     | G -> (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) 0))
     | B ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         0)))
     | V ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) 0)))))
  | O ->
    (match terminal with
     | R ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) 0))))
     | O ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) ((fun x -> x + 1) 0)))))
     | Y -> (fun x -> x + 1) 0
     | G -> (fun x -> x + 1) ((fun x -> x + 1) 0)
     | B -> (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) 0))
     | V ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         0))))
  | Y ->
    (match terminal with
     | R ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         0)))
     | O ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) 0))))
     | Y ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) ((fun x -> x + 1) 0)))))
     | G -> (fun x -> x + 1) 0
     | B -> (fun x -> x + 1) ((fun x -> x + 1) 0)
     | V -> (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) 0)))
  | G ->
    (match terminal with
     | R -> (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) 0))
     | O ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         0)))
     | Y ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) 0))))
     | G ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) ((fun x -> x + 1) 0)))))
     | B -> (fun x -> x + 1) 0
     | V -> (fun x -> x + 1) ((fun x -> x + 1) 0))
  | B ->
    (match terminal with
     | R -> (fun x -> x + 1) ((fun x -> x + 1) 0)
     | O -> (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) 0))
     | Y ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         0)))
     | G ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) 0))))
     | B ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) ((fun x -> x + 1) 0)))))
     | V -> (fun x -> x + 1) 0)
  | V ->
    (match terminal with
     | R -> (fun x -> x + 1) 0
     | O -> (fun x -> x + 1) ((fun x -> x + 1) 0)
     | Y -> (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) 0))
     | G ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         0)))
     | B ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) 0))))
     | V ->
       (fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1) ((fun x -> x + 1)
         ((fun x -> x + 1) ((fun x -> x + 1) 0))))))

(** val stateChange : (color, int) prod -> color -> (color, int) prod **)

let stateChange state next =
  let Pair (current, counter) = state in
  Pair (next, (add counter (distance current next)))

(** val count_colors : color list -> color -> int **)

let rec count_colors l x =
  match l with
  | [] -> 0
  | y::tl ->
    let n = count_colors tl x in if colorEQ y x then (fun x -> x + 1) n else n

(** val initList : int -> 'a1 -> 'a1 list **)

let rec initList count elem =
  (fun zero succ n -> if n=0 then zero () else succ (n-1))
    (fun _ -> [])
    (fun n -> elem::(initList n elem))
    count

(** val reorder : color list -> color list **)

let reorder lst =
  app (initList (count_colors lst R) R)
    (app (initList (count_colors lst V) V)
      (app (initList (count_colors lst B) B)
        (app (initList (count_colors lst G) G)
          (app (initList (count_colors lst Y) Y)
            (initList (count_colors lst O) O)))))

(** val solver' : color list -> int **)

let solver' lst =
  snd (fold_left stateChange (reorder lst) (Pair (R, 0)))


open Printf

let char_to_color (c : char) =
  match c with
  | 'r' -> R
  | 'o' -> O
  | 'y' -> Y
  | 'g' -> G
  | 'b' -> B
  | 'v' -> V
  |_ -> R
;;
  
  let args = 
In_channel.input_all stdin |> 
  String.to_seq 
  |> List.of_seq 
  |> 
  List.map (char_to_color);;

let () = 
  let solution = solver' args
  in printf "%d \n" solution

