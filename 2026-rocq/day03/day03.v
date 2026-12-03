From Stdlib Require Import PeanoNat.
From Stdlib Require Import List.
Import ListNotations.

From Stdlib Require Extraction.
Set Extraction Output Directory "./day03".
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

