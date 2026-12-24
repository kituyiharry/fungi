(** * Strongly connected components: what they are

    Two vertices are strongly connected when each can be reached from the
    other, along edges, in zero steps or more: [strong g x y], with
    [clos_refl_trans] of [edge], as GraphPath.v has it ([reachable_rt]). It
    is an equivalence on the vertices, and its classes are the strongly
    connected components. In the spec's words, [x] reaches [y] when [y] is
    [reachable] from [x] ([reaches_reachable], [strong_reachable]).

    [components g cs]: [cs] lists the components of [g], each as the list of
    its vertices, and in an order that every edge follows:
    - every vertex of [g] is in one list of [cs] exactly once, and no list
      is empty;
    - two vertices of one list are strongly connected;
    - an edge from a vertex of a list goes to a vertex of the same list or
      of one after it ([comps_forward]).

    The last is what makes each list a whole component, not part of one:
    along a walk, the lists only go forward, so a walk from [x] to [y] and
    one back put them in the same list. So:
    - [components_spec]: two vertices are in the same list exactly when they
      are strongly connected;
    - [components_unique]: two such lists of components have the same
      components, each with the same vertices, maybe in another order;
    - [components_gequiv]: it does not matter how the graph is stored.

    The order of [cs] is a topological order of the components: the graph
    with one vertex for each, and an edge between two when an edge of [g]
    goes from one to the other, has no cycle, and its edges go forward. *)

From Stdlib Require Import List Relation_Operators Operators_Properties Permutation Lia.
Import ListNotations.
From Fungi.spec Require Import Graph GraphEquiv GraphPath.

(** ** Definitions *)

Section Defs.
  Context {V G : Type} `{GraphOps V G}.

  (** [reaches g x y]: [y] can be reached from [x] along edges, in zero
      steps or more. *)
  Definition reaches (g : G) : V -> V -> Prop := clos_refl_trans V (edge g).

  (** [strong g x y]: [x] and [y] can each be reached from the other. *)
  Definition strong (g : G) (x y : V) : Prop := reaches g x y /\ reaches g y x.

  (** Every edge from a list of [cs] goes to that list or one after it. *)
  Definition comps_forward (g : G) (cs : list (list V)) : Prop :=
    forall c1 c c2, cs = c1 ++ c :: c2 ->
      forall x y, In x c -> edge g x y -> In y c \/ In y (concat c2).

  (** [cs] lists the strongly connected components of [g], in an order that
      every edge follows. *)
  Record components (g : G) (cs : list (list V)) : Prop := {
    comp_nonempty : forall c, In c cs -> c <> [];
    comp_nodup    : NoDup (concat cs);
    comp_vertex   : forall x, vertex g x <-> In x (concat cs);
    comp_strong   : forall c x y, In c cs -> In x c -> In y c -> strong g x y;
    comp_forward  : comps_forward g cs
  }.

  (** [x] and [y] are in the same list of [cs]. *)
  Definition same_comp (cs : list (list V)) (x y : V) : Prop :=
    exists c, In c cs /\ In x c /\ In y c.
End Defs.

(** ** Reaching *)

Section Reach.
  Context {V G : Type} `{GraphLaws V G}.
  Implicit Types (g : G) (x y z : V).

  Lemma reaches_refl g x : reaches g x x.
  Proof. apply rt_refl. Qed.

  Lemma reaches_edge g x y : edge g x y -> reaches g x y.
  Proof. apply rt_step. Qed.

  Lemma reaches_trans g x y z : reaches g x y -> reaches g y z -> reaches g x z.
  Proof. apply rt_trans. Qed.

  (** [reaches] is the spec's [reachable], from one start (GraphPath.v). *)
  Lemma reaches_reachable g x y : reaches g x y <-> reachable g [x] y.
  Proof. symmetry. apply reachable_one. Qed.

  (** So two vertices are strongly connected when each is reachable from
      the other. *)
  Lemma strong_reachable g x y : strong g x y <-> reachable g [x] y /\ reachable g [y] x.
  Proof. unfold strong. rewrite !reaches_reachable. reflexivity. Qed.

  Lemma strong_refl g x : strong g x x.
  Proof. split; apply reaches_refl. Qed.

  Lemma strong_sym g x y : strong g x y -> strong g y x.
  Proof. intros [Ha Hb]. split; assumption. Qed.

  Lemma strong_trans g x y z : strong g x y -> strong g y z -> strong g x z.
  Proof. intros [Ha Hb] [Hc Hd]. split; eapply reaches_trans; eassumption. Qed.

  (** What a vertex reaches is a vertex. *)
  Lemma reaches_vertex g x y : wf g -> vertex g x -> reaches g x y -> vertex g y.
  Proof.
    intros Hwf Hx Hr. induction Hr as [x y He | x | x y z _ IH1 _ IH2]; auto.
    exact (edge_vertex_r g x y Hwf He).
  Qed.

  (** A walk, one edge at a time from its start. *)
  Lemma reaches_ind_l g (P : V -> Prop) y :
    P y -> (forall x z, edge g x z -> reaches g z y -> P z -> P x) ->
    forall x, reaches g x y -> P x.
  Proof.
    intros Hy Hstep x Hr. apply clos_rt_rt1n in Hr. clear -Hy Hstep Hr.
    induction Hr as [| x z y' He Hr IH]; [exact Hy |].
    exact (Hstep x z He (clos_rt1n_rt _ _ _ _ Hr) (IH Hy Hstep)).
  Qed.

  (** A walk, one edge at a time to its end. *)
  Lemma reaches_ind_r g (P : V -> Prop) x :
    P x -> (forall y z, reaches g x y -> edge g y z -> P y -> P z) ->
    forall y, reaches g x y -> P y.
  Proof.
    intros Hx Hstep y Hr. apply clos_rt_rtn1 in Hr. clear -Hx Hstep Hr.
    induction Hr as [| z y He Hr IH]; [exact Hx |].
    exact (Hstep z y (clos_rtn1_rt _ _ _ _ Hr) He IH).
  Qed.
End Reach.

(** ** Lists without repeats *)

Section Lists.
  Context {A : Type}.

  (** A list without repeats is cut at an element in one way only. *)
  Lemma nodup_split_eq (l a1 a2 b1 b2 : list A) (x : A) :
    NoDup l -> l = a1 ++ x :: a2 -> l = b1 ++ x :: b2 -> a1 = b1 /\ a2 = b2.
  Proof.
    intros Hn -> E. revert b1 E Hn. induction a1 as [| a a1 IH]; intros [| b b1] E Hn; cbn in E |- *.
    - injection E as E2. auto.
    - injection E as -> E2. exfalso. inversion Hn as [| ? ? Hx _].
      apply Hx. rewrite E2. apply in_app_iff. right. left. reflexivity.
    - injection E as -> E2. exfalso. inversion Hn as [| ? ? Hx _].
      apply Hx, in_app_iff. right. left. reflexivity.
    - injection E as -> E2. inversion Hn as [| ? ? _ Hn']. destruct (IH b1 E2 Hn') as [-> ->]. auto.
  Qed.

  (** In a list without repeats, [x] at or after [y] and [y] at or after
      [x] is [x = y]. *)
  Lemma nodup_both_after (l a1 a2 b1 b2 : list A) (x y : A) :
    NoDup l -> l = a1 ++ x :: a2 -> l = b1 ++ y :: b2 ->
    In y (x :: a2) -> In x (y :: b2) -> x = y.
  Proof.
    intros Hn E1 E2 [-> | Hy] Hx; [reflexivity |].
    destruct (in_split _ _ Hy) as (c1 & c2 & ->).
    assert (E3 : l = (a1 ++ x :: c1) ++ y :: c2) by (rewrite E1, <- app_assoc; reflexivity).
    destruct (nodup_split_eq l b1 b2 _ _ y Hn E2 E3) as [-> ->].
    destruct Hx as [-> | Hx]; [reflexivity |].
    exfalso. rewrite E1 in Hn. apply NoDup_remove_2 in Hn. apply Hn.
    apply in_app_iff. right. apply in_app_iff. right. right. exact Hx.
  Qed.
End Lists.

(** No vertex is in two lists of [cs]. *)
Lemma nodup_comps_apart {A : Type} (cs : list (list A)) c1 c c2 x :
  NoDup (concat cs) -> cs = c1 ++ c :: c2 -> In x c -> ~ In x (concat c2).
Proof.
  intros Hn -> Hx Hx2. rewrite concat_app in Hn. cbn in Hn.
  apply NoDup_app_remove_l in Hn. destruct (in_split _ _ Hx) as (a & b & ->).
  rewrite <- app_assoc in Hn. cbn in Hn. apply NoDup_remove_2 in Hn.
  apply Hn, in_app_iff. right. apply in_app_iff. right. exact Hx2.
Qed.

(** ** The lists are the components *)

Section Spec.
  Context {V G : Type} `{GraphLaws V G}.
  Implicit Types (g : G) (x y : V) (cs : list (list V)).

  (** Along a walk, the lists only go forward. *)
  Lemma reach_forward g cs : comps_forward g cs ->
    forall c1 (c : list V) c2 x y, cs = c1 ++ c :: c2 -> In x c -> reaches g x y ->
    In y c \/ In y (concat c2).
  Proof.
    intros Hf c1 c c2 x y E Hx Hr. revert y Hr.
    apply (reaches_ind_r g (fun y => In y c \/ In y (concat c2)) x); [now left |].
    intros y z _ He IH. destruct IH as [Hy | Hy].
    - exact (Hf c1 c c2 E y z Hy He).
    - apply in_concat in Hy as (c' & Hc' & Hy).
      destruct (in_split _ _ Hc') as (d1 & d2 & ->).
      assert (E' : cs = (c1 ++ c :: d1) ++ c' :: d2) by (rewrite E, <- app_assoc; reflexivity).
      right. rewrite concat_app. cbn. apply in_app_iff.
      destruct (Hf _ _ _ E' y z Hy He) as [Hz | Hz]; right; apply in_app_iff; auto.
  Qed.

  (** Two vertices are in the same list exactly when they are strongly
      connected. *)
  Theorem components_spec g cs x y : components g cs -> vertex g x ->
    same_comp cs x y <-> strong g x y.
  Proof.
    intros Hc Hx. split.
    - intros (c & Hin & Hxc & Hyc). exact (comp_strong g cs Hc c x y Hin Hxc Hyc).
    - intros [Hxy Hyx].
      apply (comp_vertex g cs Hc), in_concat in Hx as (c & Hin & Hxc).
      destruct (in_split _ _ Hin) as (c1 & c2 & E).
      destruct (reach_forward g cs (comp_forward g cs Hc) c1 c c2 x y E Hxc Hxy) as [Hy | Hy].
      + exists c. auto.
      + exfalso. apply in_concat in Hy as (c' & Hc' & Hyc').
        destruct (in_split _ _ Hc') as (d1 & d2 & ->).
        assert (E' : cs = (c1 ++ c :: d1) ++ c' :: d2) by (rewrite E, <- app_assoc; reflexivity).
        apply (nodup_comps_apart cs c1 c (d1 ++ c' :: d2) x (comp_nodup g cs Hc) E Hxc).
        rewrite concat_app. cbn. rewrite !in_app_iff.
        destruct (reach_forward g cs (comp_forward g cs Hc) _ c' d2 y x E' Hyc' Hyx); auto.
  Qed.
End Spec.

(** ** There is one way to cut a graph into components *)

(** Two lists without a repeat between them. *)
Lemma nodup_app_apart {A : Type} (l1 l2 : list A) x : NoDup (l1 ++ l2) -> In x l1 -> ~ In x l2.
Proof.
  intros Hn Hx Hx2. destruct (in_split _ _ Hx) as (a & b & ->).
  rewrite <- app_assoc in Hn. cbn in Hn. apply NoDup_remove_2 in Hn.
  apply Hn, in_app_iff. right. apply in_app_iff. right. exact Hx2.
Qed.

(** A list of [cs] has no repeat. *)
Lemma nodup_concat_in {A : Type} (cs : list (list A)) c : NoDup (concat cs) -> In c cs -> NoDup c.
Proof.
  intros Hn Hc. destruct (in_split _ _ Hc) as (c1 & c2 & ->).
  rewrite concat_app in Hn. cbn in Hn. apply NoDup_app_remove_l in Hn.
  exact (NoDup_app_remove_r _ _ Hn).
Qed.

(** Two lists of [cs] with a vertex in common are the same list. *)
Lemma nodup_concat_same {A : Type} (cs : list (list A)) c c' x :
  NoDup (concat cs) -> In c cs -> In c' cs -> In x c -> In x c' -> c = c'.
Proof.
  intros Hn Hc Hc' Hx Hx'. destruct (in_split _ _ Hc) as (c1 & c2 & E).
  rewrite E in Hc'. apply in_app_iff in Hc' as [H1 | [-> | H2]]; [| reflexivity |].
  - exfalso. rewrite E, concat_app in Hn. cbn in Hn.
    apply (nodup_app_apart _ _ x Hn); [apply in_concat; eauto | apply in_app_iff; now left].
  - exfalso. exact (nodup_comps_apart cs c1 c c2 x Hn E Hx (proj2 (in_concat _ _) (ex_intro _ c' (conj H2 Hx')))).
Qed.

Section Unique.
  Context {V G : Type} `{GraphLaws V G}.

  (** Each component of one list of components is one of another, with the
      same vertices, maybe in another order. *)
  Theorem components_unique (g : G) cs1 cs2 : wf g ->
    components g cs1 -> components g cs2 ->
    forall c, In c cs1 -> exists c', In c' cs2 /\ Permutation c c'.
  Proof.
    intros Hwf K1 K2 c Hc.
    destruct c as [| x c0] eqn:Ec; [exfalso; exact (comp_nonempty g cs1 K1 [] Hc eq_refl) |].
    rewrite <- Ec in Hc |- *.
    assert (Hx : In x c) by (rewrite Ec; left; reflexivity).
    assert (Hvx : vertex g x) by (apply (comp_vertex g cs1 K1), in_concat; eauto).
    pose proof Hvx as Hx2. apply (comp_vertex g cs2 K2), in_concat in Hx2 as (c' & Hc' & Hxc').
    exists c'. split; [exact Hc' |].
    apply NoDup_Permutation.
    - exact (nodup_concat_in cs1 c (comp_nodup g cs1 K1) Hc).
    - exact (nodup_concat_in cs2 c' (comp_nodup g cs2 K2) Hc').
    - intro z. split; intro Hz.
      + pose proof (comp_strong g cs1 K1 c x z Hc Hx Hz) as Hs.
        apply (components_spec g cs2 x z K2 Hvx) in Hs as (c'' & Hc'' & Hx'' & Hz'').
        rewrite (nodup_concat_same cs2 c' c'' x (comp_nodup g cs2 K2) Hc' Hc'' Hxc' Hx''). exact Hz''.
      + pose proof (comp_strong g cs2 K2 c' x z Hc' Hxc' Hz) as Hs.
        apply (components_spec g cs1 x z K1 Hvx) in Hs as (c'' & Hc'' & Hx'' & Hz'').
        rewrite (nodup_concat_same cs1 c c'' x (comp_nodup g cs1 K1) Hc Hc'' Hx Hx''). exact Hz''.
  Qed.
End Unique.

(** It does not matter how the graph is stored. *)
Theorem components_gequiv {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
  (g1 : G1) (g2 : G2) (cs : list (list V)) :
  gequiv g1 g2 -> components g1 cs <-> components g2 cs.
Proof.
  intros [Hv He].
  assert (Hr : forall x y, reaches g1 x y <-> reaches g2 x y).
  { intros x y. split; induction 1 as [x y E | x | x y z _ IH1 _ IH2];
      try (apply rt_step, He, E); try apply rt_refl; exact (rt_trans _ _ _ _ _ IH1 IH2). }
  assert (Hs : forall x y, strong g1 x y <-> strong g2 x y)
    by (intros x y; unfold strong; rewrite !Hr; tauto).
  split; intros [Hne Hn Hvc Hst Hf]; constructor; auto.
  - intro x. rewrite <- Hv. apply Hvc.
  - intros c x y Hc Hx Hy. apply Hs, (Hst c x y Hc Hx Hy).
  - intros c1 c c2 E x y Hx Hxy. apply (Hf c1 c c2 E x y Hx), He, Hxy.
  - intro x. rewrite Hv. apply Hvc.
  - intros c x y Hc Hx Hy. apply Hs, (Hst c x y Hc Hx Hy).
  - intros c1 c c2 E x y Hx Hxy. apply (Hf c1 c c2 E x y Hx), He, Hxy.
Qed.
