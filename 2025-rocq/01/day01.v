From Stdlib Require Import PeanoNat.
From Stdlib Require Import List.
Import ListNotations.

From Stdlib Require Extraction.
Set Extraction Output Directory "./01".
Extraction Language OCaml.


Inductive Rotation  : Type :=
    R (n: nat) | 
    L (n: nat) .

Inductive State : Type :=
    state (dir: nat) (passes: nat).

Definition advance (rotation: Rotation) (sta: State) : State :=
    match rotation with 
    | R (delta) => match sta with
        | state curDir pass => 
            let val := (curDir + delta) mod 100 in
            (state 
                (val) 
                (if (val =? 0) then (pass + 1) else (pass))) 
        end
    | L (delta) => match sta with
        | state curDir pass => 
            let val := (curDir + (10000 - delta)) mod 100 in
            (state 
                (val) 
                (if (val =? 0) then (pass + 1) else (pass))) 
        end
    end.

Fixpoint foldAdvance (s: State) (rs : list Rotation) : State :=
    match rs with
    | nil => s
    | h :: t => foldAdvance (advance h s) (t) 
    end.


(* todo: Specify the program semantics, and prove progress and soundness*)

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

Extraction "day01.extract.ml" foldAdvance.
