(** * List implementations of the [AdjGraph] interfaces

    [AdjGraph.Make] is proved against the specs [Key], [SetSig] and
    [MapSig], whose laws are axioms of the module types. Implementing them
    here, with lists, shows the axioms are consistent: [NatGraph] is the
    model applied to these, and its law instances depend on no axiom
    ([Print Assumptions NatGraph.cons_laws] reports a closed context).

    These are simple rather than fast; the OCaml library uses balanced
    trees instead (see AdjGraph.v). *)

From Stdlib Require Import List PeanoNat.
Import ListNotations.
From Fungi.spec Require Import Graph.
From Fungi.model Require Import AdjGraph.

Module NatKey <: Key.
  Definition t := nat.
  Definition eq_dec := Nat.eq_dec.
End NatKey.

(** Sets as lists, possibly with duplicates; [elements] removes them. *)
Module ListSet (K : Key) <: SetSig with Definition elt := K.t.
  Definition elt := K.t.
  Definition t := list K.t.

  Definition empty : t := [].
  Definition add (x : elt) (s : t) : t := x :: s.
  Definition remove (y : elt) (s : t) : t :=
    filter (fun x => if K.eq_dec x y then false else true) s.
  Definition mem (x : elt) (s : t) : bool := if in_dec K.eq_dec x s then true else false.
  Definition elements (s : t) : list elt := nodup K.eq_dec s.

  Lemma mem_empty x : mem x empty = false.
  Proof. reflexivity. Qed.

  Lemma mem_add x y s : mem x (add y s) = true <-> x = y \/ mem x s = true.
  Proof.
    unfold mem, add.
    destruct (in_dec K.eq_dec x (y :: s)) as [H|H], (in_dec K.eq_dec x s) as [H'|H'];
      simpl in H; intuition congruence.
  Qed.

  Lemma mem_remove x y s : mem x (remove y s) = true <-> x <> y /\ mem x s = true.
  Proof.
    unfold mem, remove.
    destruct (in_dec K.eq_dec x (filter _ s)) as [H|H], (in_dec K.eq_dec x s) as [H'|H'];
      rewrite filter_In in H; destruct (K.eq_dec x y); intuition congruence.
  Qed.

  Lemma elements_spec x s : In x (elements s) <-> mem x s = true.
  Proof.
    unfold elements, mem. rewrite nodup_In.
    destruct (in_dec K.eq_dec x s); intuition congruence.
  Qed.

  Lemma elements_nodup s : NoDup (elements s).
  Proof. apply NoDup_nodup. Qed.
End ListSet.

(** Maps as association lists; [add] shadows earlier bindings. *)
Module ListMap (K : Key) <: MapSig with Definition key := K.t.
  Definition key := K.t.
  Definition t (A : Type) := list (K.t * A).

  Definition empty {A : Type} : t A := [].
  Definition add {A : Type} (k : key) (v : A) (m : t A) : t A := (k, v) :: m.
  Fixpoint find {A : Type} (k : key) (m : t A) : option A :=
    match m with
    | [] => None
    | (k', v) :: m' => if K.eq_dec k k' then Some v else find k m'
    end.
  Definition remove {A : Type} (k : key) (m : t A) : t A :=
    filter (fun '(k', _) => if K.eq_dec k' k then false else true) m.
  Definition keys {A : Type} (m : t A) : list key := nodup K.eq_dec (map fst m).

  Lemma find_empty A k : find k (@empty A) = None.
  Proof. reflexivity. Qed.

  Lemma find_add_eq A k (v : A) m : find k (add k v m) = Some v.
  Proof. simpl. destruct (K.eq_dec k k); [reflexivity | contradiction]. Qed.

  Lemma find_add_neq A k k' (v : A) m : k <> k' -> find k (add k' v m) = find k m.
  Proof. intro H. simpl. destruct (K.eq_dec k k'); [contradiction | reflexivity]. Qed.

  Lemma find_remove_eq A k (m : t A) : find k (remove k m) = None.
  Proof.
    induction m as [| [k' v] m IH]; [reflexivity |]. unfold remove in *. cbn.
    destruct (K.eq_dec k' k) as [-> | Hne]; [exact IH |].
    cbn. destruct (K.eq_dec k k') as [E | _]; [congruence | exact IH].
  Qed.

  Lemma find_remove_neq A k k' (m : t A) : k <> k' -> find k (remove k' m) = find k m.
  Proof.
    intro H. induction m as [| [k'' v] m IH]; [reflexivity |]. unfold remove in *. cbn.
    destruct (K.eq_dec k'' k') as [-> | Hne].
    - destruct (K.eq_dec k k') as [E | _]; [contradiction | exact IH].
    - cbn. destruct (K.eq_dec k k''); [reflexivity | exact IH].
  Qed.

  Lemma keys_spec A k (m : t A) : In k (keys m) <-> find k m <> None.
  Proof.
    unfold keys. rewrite nodup_In. induction m as [| [k' v] m IH]; simpl.
    - split; [contradiction | intro H; apply H; reflexivity].
    - destruct (K.eq_dec k k') as [-> | Hne].
      + split; [discriminate | intros _; left; reflexivity].
      + rewrite <- IH. split; [intros [E | H]; [congruence | exact H] | intro H; right; exact H].
  Qed.

  Lemma keys_nodup A (m : t A) : NoDup (keys m).
  Proof. apply NoDup_nodup. Qed.
End ListMap.

(** The model over [nat] vertices, with every law proved outright. *)
Module NatSet   := ListSet NatKey.
Module NatMap   := ListMap NatKey.
Module NatGraph := AdjGraph.Make NatKey NatSet NatMap.
