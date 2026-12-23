(** * Matchings, and Hall's condition: what they are

    A matching of [g] is a list of pairs [(l, r)], each along an edge
    [l -> r] of [g], in which no vertex is twice on the left, nor twice on
    the right ([matching]). It {e saturates} a list of vertices [ls] when
    each of them is on the left of a pair ([saturates]).

    On a bipartite graph, with [ls] one side of it, these are the usual
    matchings that cover [ls]. On any graph, it is a system of distinct
    representatives: each vertex of [ls] gets a successor of its own. The
    two sides need not be apart: a vertex may be on the left of one pair
    and on the right of another.

    Hall's condition on [ls] ([hall_condition]): any [k] vertices of [ls]
    have [k] successors or more, between them. A list [t] that holds every
    successor of the vertices of [s] is one that [covers] them, so it is
    said this way: any [s], with no vertex twice, taken from [ls], and any
    [t] that covers [s], [t] is as long as [s] at least. Then [deficient]:
    [s] and [t] that break it.

    [matching_hall]: a matching that saturates [ls] gives Hall's condition,
    as each vertex of [s] has a successor of its own. Hall's theorem is the
    other way: Augment.v proves it ([hall_theorem]), with an algorithm that
    finds the matching, or [s] and [t] that are [deficient]. *)

From Stdlib Require Import List Lia.
Import ListNotations.
From Fungi.spec Require Import Graph.

(** ** Definitions *)

Section Defs.
  Context {V G : Type} `{GraphOps V G}.

  (** [ms] is a matching of [g]: its pairs [(l, r)] are edges [l -> r], and
      no vertex is twice on either side. *)
  Record matching (g : G) (ms : list (V * V)) : Prop := {
    match_edge  : forall l r, In (l, r) ms -> edge g l r;
    match_left  : NoDup (map fst ms);
    match_right : NoDup (map snd ms)
  }.

  (** Each vertex of [ls] is on the left of a pair of [ms]. *)
  Definition saturates (ms : list (V * V)) (ls : list V) : Prop :=
    forall l, In l ls -> exists r, In (l, r) ms.

  (** [t] holds every successor of each vertex of [s]. *)
  Definition covers (g : G) (s t : list V) : Prop :=
    forall l r, In l s -> edge g l r -> In r t.

  (** Hall's condition: any vertices [s] of [ls] have as many successors
      between them as they are, or more. *)
  Definition hall_condition (g : G) (ls : list V) : Prop :=
    forall s t, NoDup s -> incl s ls -> covers g s t -> length s <= length t.

  (** [s] and [t] break Hall's condition: [s], vertices of [ls], have their
      successors in [t], which is shorter. *)
  Definition deficient (g : G) (ls s t : list V) : Prop :=
    NoDup s /\ incl s ls /\ NoDup t /\ covers g s t /\ length t < length s.
End Defs.

(** ** Pairs *)

Section Pairs.
  Context {V : Type}.

  (** With no left vertex twice, a left vertex has one pair. *)
  Lemma nodup_fst_pair (ms : list (V * V)) l r r' :
    NoDup (map fst ms) -> In (l, r) ms -> In (l, r') ms -> r = r'.
  Proof.
    induction ms as [| [a b] ms IH]; cbn; intros Hn H1 H2; [destruct H1 |].
    inversion Hn as [| ? ? Ha Hn']; subst.
    destruct H1 as [E1 | H1], H2 as [E2 | H2].
    - congruence.
    - injection E1 as -> ->. exfalso. apply Ha. apply in_map_iff. exists (l, r'). auto.
    - injection E2 as -> ->. exfalso. apply Ha. apply in_map_iff. exists (l, r). auto.
    - exact (IH Hn' H1 H2).
  Qed.

  (** With no right vertex twice, a right vertex has one pair. *)
  Lemma nodup_snd_pair (ms : list (V * V)) l l' r :
    NoDup (map snd ms) -> In (l, r) ms -> In (l', r) ms -> l = l'.
  Proof.
    induction ms as [| [a b] ms IH]; cbn; intros Hn H1 H2; [destruct H1 |].
    inversion Hn as [| ? ? Ha Hn']; subst.
    destruct H1 as [E1 | H1], H2 as [E2 | H2].
    - congruence.
    - injection E1 as -> ->. exfalso. apply Ha. apply in_map_iff. exists (l', r). auto.
    - injection E2 as -> ->. exfalso. apply Ha. apply in_map_iff. exists (l, r). auto.
    - exact (IH Hn' H1 H2).
  Qed.
End Pairs.

(** ** A matching gives Hall's condition *)

Section Easy.
  Context {V G : Type} `{GraphOps V G}.

  (* The partners of [s], each once, one for each vertex of [s]. *)
  Lemma partners_exist (ms : list (V * V)) s : NoDup (map snd ms) -> NoDup s ->
    (forall l, In l s -> exists r, In (l, r) ms) ->
    exists rs, NoDup rs /\ length rs = length s /\ forall r, In r rs -> exists l, In l s /\ In (l, r) ms.
  Proof.
    intros Hr. induction s as [| l s IH]; intros Hs Hm.
    { exists []. split; [constructor |]. split; [reflexivity | intros r []]. }
    inversion Hs as [| ? ? Hl Hs']; subst.
    destruct IH as (rs & Hn & Hlen & Hin); [exact Hs' | intros x Hx; apply Hm; now right |].
    destruct (Hm l (or_introl eq_refl)) as [r Hlr].
    exists (r :: rs). split; [| split].
    - constructor; [| exact Hn]. intro Hr'. destruct (Hin r Hr') as (l' & Hl' & Hl'r).
      rewrite (nodup_snd_pair ms l l' r Hr Hlr Hl'r) in Hl. contradiction.
    - cbn. now rewrite Hlen.
    - intros x [<- | Hx]; [exists l; split; [now left | exact Hlr] |].
      destruct (Hin x Hx) as (l' & Hl' & E). exists l'. split; [now right | exact E].
  Qed.

  (** A matching that saturates [ls] gives Hall's condition on [ls]. *)
  Theorem matching_hall (g : G) ms ls : matching g ms -> saturates ms ls -> hall_condition g ls.
  Proof.
    intros Hm Hsat s t Hs Hsl Hcov.
    destruct (partners_exist ms s (match_right g ms Hm) Hs (fun l Hl => Hsat l (Hsl l Hl)))
      as (rs & Hn & Hlen & Hin).
    rewrite <- Hlen. apply NoDup_incl_length; [exact Hn |].
    intros r Hr. destruct (Hin r Hr) as (l & Hl & Hlr).
    exact (Hcov l r Hl (match_edge g ms Hm l r Hlr)).
  Qed.

  (** So no matching saturates [ls] when [ls] has a deficient part. *)
  Corollary deficient_no_matching (g : G) ls s t : deficient g ls s t ->
    forall ms, matching g ms -> ~ saturates ms ls.
  Proof.
    intros (Hs & Hsl & _ & Hcov & Hlt) ms Hm Hsat.
    pose proof (matching_hall g ms ls Hm Hsat s t Hs Hsl Hcov). lia.
  Qed.
End Easy.
