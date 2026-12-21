(** * Priority queues: the model of a Fibonacci heap

    A priority queue holds elements, possibly the same one more than once,
    and gives back a least one first. Its model is the bag of its elements: a
    list, in which the order does not matter, so that two bags are the same
    when one is a permutation of the other.

    Each operation of a heap is specified by what it does to the bag
    (spec/FibHeap.v):
    - [pq_empty]: no elements;
    - [pq_insert x b]: [b] with [x] too;
    - [pq_merge b1 b2]: the elements of both;
    - [pq_delete_min m b]: [b] without one [m], where [m] is a least element
      of [b], as [is_min] says;
    - [pq_decrease x y b]: [b] with one [x] replaced by [y].

    The order is a boolean [leb] (less or equal), total and transitive, but
    not antisymmetric: two different elements may have the same priority, as
    two vertices at the same distance do. So a bag may have several least
    elements, and [is_min] holds of each of them. Removing one [x] needs to
    know which elements are [x]: that is [eqb], which is the equality of
    elements, not of priorities. *)

From Stdlib Require Import List Bool Permutation Sorted.
Import ListNotations.

Section Model.
  Context {A : Type}.

  (** The priority order: [leb x y] when [x] may come out before [y]. *)
  Variable leb : A -> A -> bool.

  (** The equality of elements. *)
  Variable eqb : A -> A -> bool.

  (** [leb] as a relation, for [Sorted]. *)
  Definition pq_le (x y : A) : Prop := leb x y = true.

  (** [is_min m b]: [m] is in [b], and comes before or with every element of
      [b]. *)
  Definition is_min (m : A) (b : list A) : Prop :=
    In m b /\ forall y, In y b -> leb m y = true.

  (** [remove_one x b]: [b] without its first [x]; [b] if it has none. *)
  Fixpoint remove_one (x : A) (b : list A) : list A :=
    match b with
    | []     => []
    | y :: b => if eqb y x then b else y :: remove_one x b
    end.

  (** ** The operations on the model *)

  Definition pq_empty : list A := [].
  Definition pq_insert (x : A) (b : list A) : list A := x :: b.
  Definition pq_merge (b1 b2 : list A) : list A := b1 ++ b2.
  Definition pq_delete_min (m : A) (b : list A) : list A := remove_one m b.
  Definition pq_decrease (x y : A) (b : list A) : list A := y :: remove_one x b.

  (** ** Removing an element *)

  Section Remove.
    Hypothesis eqb_spec : forall x y, eqb x y = true <-> x = y.

    Lemma remove_one_perm x b : In x b -> Permutation b (x :: remove_one x b).
    Proof.
      induction b as [| y b IH]; cbn; [contradiction |].
      destruct (eqb y x) eqn:E.
      - apply eqb_spec in E as ->. intros _. reflexivity.
      - intros [-> | Hin].
        + rewrite (proj2 (eqb_spec x x) eq_refl) in E. discriminate.
        + rewrite (IH Hin) at 1. apply perm_swap.
    Qed.

    Lemma remove_one_not_in x b : ~ In x b -> remove_one x b = b.
    Proof.
      induction b as [| y b IH]; cbn; intro Hn; [reflexivity |].
      destruct (eqb y x) eqn:E.
      - apply eqb_spec in E as ->. exfalso. apply Hn. left. reflexivity.
      - rewrite IH; [reflexivity |]. intro Hin. apply Hn. right. exact Hin.
    Qed.

    (** If adding [y] to [b] gives the bag that adding [x] to [b'] does, and [x]
        is in [b], then [b'] is [b] with one [x] replaced by [y]. *)
    Lemma swap_decrease x y b b' :
      In x b -> Permutation (y :: b) (x :: b') -> Permutation b' (pq_decrease x y b).
    Proof.
      intros Hin Hp. unfold pq_decrease.
      apply (Permutation_cons_inv (a := x)). symmetry.
      rewrite perm_swap, <- (remove_one_perm x b Hin). exact Hp.
    Qed.
  End Remove.

  (** ** Least elements *)

  Section Order.
    Hypothesis leb_total : forall x y, leb x y = true \/ leb y x = true.
    Hypothesis leb_trans : forall x y z, leb x y = true -> leb y z = true -> leb x z = true.

    Lemma leb_refl x : leb x x = true.
    Proof. destruct (leb_total x x); assumption. Qed.

    (** Two least elements of a bag have the same priority. *)
    Lemma is_min_same m m' b : is_min m b -> is_min m' b -> leb m m' = true /\ leb m' m = true.
    Proof. intros [Hm Hmb] [Hm' Hmb']. split; [apply Hmb, Hm' | apply Hmb', Hm]. Qed.

    Lemma is_min_perm m b b' : Permutation b b' -> is_min m b -> is_min m b'.
    Proof.
      intros Hp [Hin Hle]. split.
      - exact (Permutation_in _ Hp Hin).
      - intros y Hy. apply Hle. exact (Permutation_in _ (Permutation_sym Hp) Hy).
    Qed.

    (** The first element of a sorted list is a least one. *)
    Lemma sorted_is_min m l : Sorted pq_le (m :: l) -> is_min m (m :: l).
    Proof.
      intro Hs. apply Sorted_StronglySorted in Hs; [| intros x y z; exact (leb_trans x y z)].
      inversion Hs as [| ? ? _ Hall]; subst. split; [left; reflexivity |].
      intros y [<- | Hy]; [apply leb_refl |]. rewrite Forall_forall in Hall. exact (Hall y Hy).
    Qed.
  End Order.
End Model.
