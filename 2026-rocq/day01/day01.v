From Stdlib Require Import PeanoNat.
From Stdlib Require Import List.
Import ListNotations.

From Stdlib Require Extraction.
Set Extraction Output Directory "./day01".
Extraction Language OCaml.

Definition KeyValue : Type := (nat * nat).

Definition ValueKey : Type := (nat * list nat).

Fixpoint find (mapping : list KeyValue) (key : nat ) : KeyValue :=
    match mapping with
    | (k, v) :: tail  => if PeanoNat.Nat.eq_dec k key then (k,v) else (find tail key)
    | [] => (key, 0)
    end.

Definition removeKey (mapping: list KeyValue) (key: nat) : list KeyValue :=
    filter (fun elem  => 
        match elem with 
        | (k,v) => if Nat.eq_dec k key then false else true end) 
        mapping.

Definition stateChange (mapping : list KeyValue) (key : nat ) : list KeyValue :=
    match (find mapping key) with 
        | (oldKey, oldVal) => (oldKey, oldVal + 1 ) :: (removeKey mapping oldKey)
    end.

Definition solver (lst: list nat) : list KeyValue :=
    fold_left (stateChange) lst [].

Definition xHead lst :=
    match head lst with
    | None => 0
    | Some x => x
    end.

Inductive solver_spec : list nat -> list KeyValue -> Prop :=
    | empty_numbers : solver_spec [] []
    | repeat_number kv kv' h t n :
        solver_spec (t) (kv) ->
        find kv h = (h, n) -> 
        In (h, S n) kv' -> 
        solver_spec (h :: t) (kv')
    .

Lemma Soundness: 
    forall l result,
    solver l = result -> solver_spec l result.
Proof.
    intros.
    induction l.
    - induction result.
        -- constructor.
        -- discriminate.
    -induction result.
        -- admit.
        -- destruct a0.   
     

Lemma Completeness: 
    forall l result,
    solver_spec l result -> solver l = result.
Proof.
    intros.
    induction H.
    - unfold solver. trivial.
    -  admit.

Compute solver [1;2;1].

Lemma spec_example':
    solver_spec [] [].
Proof.
    constructor.
Qed.

Lemma spec_example'':
    solver_spec [1] [(1, 1)].
Proof.
    assert ([(1, 1)]  = (1, 0 + 1) :: []).
    - trivial.
    - rewrite H. apply repeat_number with (kv := []) (h := 1) (t := []) (n := 0).
        -- constructor.
        -- trivial.
        -- simpl. left. trivial.
Qed. 

Compute solver [1;2].

Lemma spec_example''':
    solver_spec [1;2] [(1, 1); (2, 1)].
Proof.
    apply repeat_number with (kv := [(2, 1)]) (h := 1) (t := [2]) (n := 0).
    - apply repeat_number with (kv := []) (h := 2) (t := []) (n := 0).
        -- constructor.
        -- simpl. trivial.
    -- trivial.
    Admitted.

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

Extraction "day01.extract.ml" solver.