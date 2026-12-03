From Stdlib Require Import PeanoNat.
From Stdlib Require Import List.
Import ListNotations.

From Stdlib Require Extraction.
Set Extraction Output Directory "./day02".
Extraction Language OCaml.
Extract Inductive nat => "int"
  [ "0" "(fun x -> x + 1)" ]
  "(fun zero succ n -> if n=0 then zero () else succ (n-1))".

Extract Inductive sumbool => "bool" ["true" "false"].
Extract Inductive bool => "bool" [ "true" "false" ].
Extract Inductive bool => "bool" [ "true" "false" ].
Extract Inductive list => "list" [ "[]" "(::)" ].

Extract Constant plus => "( + )".
Extract Constant mult => "( * )".
Extract Constant Nat.modulo => "( mod )".
Extract Constant Stdlib.Arith.PeanoNat.Nat.eq_dec => "( = )".

Inductive color : Type :=
    | R | O | Y | G | B | V.

Definition colorEQ (a b : color) : bool :=
    match (a,b) with
    | (R,R) => true
    | (O,O) => true
    | (Y,Y) => true
    | (G,G) => true
    | (B,B) => true
    | (V,V) => true
    | _ => false
    end.

Definition distance (start: color) (terminal: color) : nat := 
    match (start, terminal) with
    | (R, O) => 1
    | (R, Y) => 2
    | (R, G) => 3
    | (R, B) => 4
    | (R, V) => 5
    | (R, R) => 6
    | (O, O) => 6
    | (O, Y) => 1
    | (O, G) => 2
    | (O, B) => 3
    | (O, V) => 4
    | (O, R) => 5
    | (Y, O) => 5
    | (Y, Y) => 6
    | (Y, G) => 1
    | (Y, B) => 2
    | (Y, V) => 3
    | (Y, R) => 4
    | (G, O) => 4
    | (G, Y) => 5
    | (G, G) => 6
    | (G, B) => 1
    | (G, V) => 2
    | (G, R) => 3
    | (B, O) => 3
    | (B, Y) => 4
    | (B, G) => 5
    | (B, B) => 6
    | (B, V) => 1
    | (B, R) => 2
    | (V, O) => 2
    | (V, Y) => 3
    | (V, G) => 4
    | (V, B) => 5
    | (V, V) => 6
    | (V, R) => 1
    end.

Definition stateChange (state: (color * nat)) (next: color) : (color * nat) :=
    match state with
    | (current, counter) =>
        (next, counter + (distance current next))
    end.

 Fixpoint count_colors (l : list color) (x : color) : nat :=
    match l with
      | [] => 0
      | y :: tl =>
        let n := count_colors tl x in
        if colorEQ y x then S n else n
    end.

Fixpoint initList {A} (count : nat) (elem: A ): list A := 
    match count with
    | 0 => []
    | S n => elem :: (initList n elem)
    end.

Definition reorder (lst : list color) : list color :=
    (initList (count_colors lst R) R) ++
    (initList (count_colors lst V) V) ++
    (initList (count_colors lst B) B) ++
    (initList (count_colors lst G) G) ++
    (initList (count_colors lst Y) Y) ++
    (initList (count_colors lst O) O)
    .

Definition solver (lst : list color) : nat :=  
    snd (fold_left stateChange lst (R, 0)) .


Definition solver' (lst : list color) : nat :=  
    snd (fold_left stateChange (reorder lst) (R, 0)) .

Extraction "day02.extract.ml" solver'.