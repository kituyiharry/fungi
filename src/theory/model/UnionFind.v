(** * Partitions: the model of a union-find

    A union-find holds elements in disjoint classes: each element is in one
    class, and [union] joins two classes into one. Its model is the relation
    "in the same class": [R a b] when [a] and [b] are both held and in the same
    class. [R a a] says that [a] is held at all.

    Each operation of a union-find is specified by what it does to the
    relation (spec/UnionFind.v):
    - [part_empty]: nothing is related;
    - [part_add x R]: [R], and [x] in a class of its own if it is new;
    - [part_union x y R]: [R], with the classes of [x] and [y] joined.

    The relations these build are partial equivalences, symmetric and
    transitive ([per_empty], [per_add], [per_union]): the classes of a
    partition of the elements that are held. *)

From Stdlib Require Import Setoid.

Section Model.
  Context {A : Type}.

  (** A relation on the elements: the classes, as "in the same class". *)
  Definition rel : Type := A -> A -> Prop.

  (** No elements, so no classes. *)
  Definition part_empty : rel := fun _ _ => False.

  (** [part_add x R]: [R], with [x] related to itself: a class of its own if
      [x] was not held, and [R] again if it was. *)
  Definition part_add (x : A) (R : rel) : rel := fun a b => R a b \/ (a = x /\ b = x).

  (** [part_union x y R]: [R], and everything in the class of [x] related to
      everything in the class of [y]. If [x] or [y] is not held, that is [R]. *)
  Definition part_union (x y : A) (R : rel) : rel :=
    fun a b => R a b \/ (R a x /\ R y b) \/ (R a y /\ R x b).

  (** A partial equivalence: the classes of a partition of the elements [a]
      with [R a a]. *)
  Definition per (R : rel) : Prop :=
    (forall a b, R a b -> R b a) /\ (forall a b c, R a b -> R b c -> R a c).

  Lemma per_empty : per part_empty.
  Proof. split; unfold part_empty; tauto. Qed.

  Lemma per_add x R : per R -> per (part_add x R).
  Proof.
    intros [Hs Ht]. unfold part_add. split.
    - intros a b [H | [-> ->]]; [left; exact (Hs _ _ H) | right; split; reflexivity].
    - intros a b c Hab Hbc. destruct Hab as [Hab | [Ha Hb]], Hbc as [Hbc | [Hb' Hc]].
      + left. exact (Ht _ _ _ Hab Hbc).
      + subst. left. exact Hab.
      + subst. left. exact Hbc.
      + subst. right. split; reflexivity.
  Qed.

  Lemma per_union x y R : per R -> per (part_union x y R).
  Proof.
    intros [Hs Ht]. unfold part_union. split.
    - intros a b [H | [[Hax Hyb] | [Hay Hxb]]].
      + left. exact (Hs _ _ H).
      + right. right. split; apply Hs; assumption.
      + right. left. split; apply Hs; assumption.
    - intros a b c Hab Hbc.
      destruct Hab as [Hab | [[Hax Hyb] | [Hay Hxb]]];
      destruct Hbc as [Hbc | [[Hbx Hyc] | [Hby Hxc]]].
      + left. exact (Ht _ _ _ Hab Hbc).
      + right. left. split; [exact (Ht _ _ _ Hab Hbx) | exact Hyc].
      + right. right. split; [exact (Ht _ _ _ Hab Hby) | exact Hxc].
      + right. left. split; [exact Hax | exact (Ht _ _ _ Hyb Hbc)].
      + right. left. split; [exact Hax | exact Hyc].
      + left. exact (Ht _ _ _ Hax Hxc).
      + right. right. split; [exact Hay | exact (Ht _ _ _ Hxb Hbc)].
      + left. exact (Ht _ _ _ Hay Hyc).
      + right. right. split; [exact Hay | exact Hxc].
  Qed.

  (** Joining the classes of two related elements changes nothing. *)
  Lemma part_union_same x y R : per R -> R x y -> forall a b, part_union x y R a b <-> R a b.
  Proof.
    intros [Hs Ht] Hxy a b. unfold part_union. split; [| tauto].
    intros [H | [[Hax Hyb] | [Hay Hxb]]]; [exact H | |].
    - exact (Ht _ _ _ (Ht _ _ _ Hax Hxy) Hyb).
    - exact (Ht _ _ _ (Ht _ _ _ Hay (Hs _ _ Hxy)) Hxb).
  Qed.
End Model.
