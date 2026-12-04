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
Extract Constant Bool.eqb => "( = )".
Extract Constant Nat.eqb => "( = )".
Extract Constant Nat.ltb => "( < )".
Extract Constant Nat.leb => "( <= )".

Definition forrest : Type := list (nat * nat).

Definition equals (t t' : (nat*nat)) : bool :=
    match (t, t') with
    | ((x,y),(x', y')) => andb (x =? x') (y =? y')
    end.

Fixpoint treeFinder (forrest: forrest) (tree : (nat*nat)) : bool :=
    match forrest with
      | [] => false
      | head :: tail => if equals head tree then true else treeFinder tail tree
      end.

Definition tryBuildSquare (forrest : forrest) (tree : (nat * nat)) (size : nat) : bool :=
    match tree with 
    | (x, y) => 
        andb 
        (andb 
            (treeFinder forrest (x+size, y)) 
            (treeFinder forrest (x, y+size))) 
            (treeFinder forrest (x+size, y+size) )
    end.


Definition tryBuildSquareAngle
    (forrest : forrest) 
    (tree: (nat * nat)) 
    (aOffset: nat) 
    (bOffset: nat) : bool :=
        match tree with 
        | (x, y) => 
            if (x <? bOffset) then false else
            if (x+aOffset <? bOffset) then false else
            (andb 
            (andb 
                (treeFinder forrest (x+aOffset, y+bOffset)) 
                (treeFinder forrest (x-bOffset, y+aOffset))) 
                (treeFinder forrest (x+aOffset-bOffset, y+bOffset+aOffset) ))
        end.

Definition offsetTrees (t t': (nat* nat)) : option (nat * nat) :=
    match (t, t') with
    | ((x, y), (x', y' )) =>
        match (x <=? x') with
        | true => match (y <=? y') with
                    | true => match andb (x =? x') (y =? y') with
                                | true => None
                                | false => Some (x' - x, y' - y) 
                                end
                    | false => None
                    end
        | false =>  None
        end
    end.

Definition boolToNat (b: bool) : nat :=
    match b with
    | true => 1
    | false => 0
    end.

Definition gridAligned (offset: option (nat * nat)) : bool :=
    match offset with
    | Some (a,0) => true
    | _ => false 
    end.

Definition angleSquaresForrestOffsets forrest t :=
    fold_left (plus) 
        (map boolToNat
        (map (fun offset => 
            match offset with
            | Some (a,b) => tryBuildSquareAngle forrest t a b
            | None => false
            end)
            (map (fun t' => offsetTrees t t') forrest))) 
    0.

Definition gridAlignedSquaresForrestOffsets forrest t :=
    fold_left (plus) 
        (map boolToNat
        (map (fun offset => 
            match offset with
            | Some (a,b) => tryBuildSquareAngle forrest t a b
            | None => false
            end)
            (filter gridAligned 
            (map (fun t' => offsetTrees t t') forrest))) )
    0.

Definition squaresForrest (forrest : forrest) : nat:=
    fold_left (plus) (map (gridAlignedSquaresForrestOffsets forrest) forrest) 0.

Definition angleSquaresForrest (forrest : forrest) : nat:=
    fold_left (plus) (map (angleSquaresForrestOffsets forrest) forrest) 0.

Definition solution (forrest : forrest) : nat :=
    squaresForrest (forrest).

Definition solution' (forrest : forrest) : nat :=
    angleSquaresForrest (forrest) - squaresForrest (forrest).

Extraction "day03.extract.ml" solution'.