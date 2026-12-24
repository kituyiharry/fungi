(** * Flow networks: flows, cuts, and the max-flow min-cut theorem

    A network is a list of vertices [vs], a capacity [c u v] for each pair
    of vertices, a source [s] and a sink [t]. Here it is any function: the
    algorithms (Augmenting.v) take the capacities from the weights of a
    graph, and the matchings (Bipartite flow, Unit.v) build one.

    - A flow [f] gives each pair a value: it is [feasible] when each is at
      least [zero] and at most its capacity, and what comes into each vertex
      but [s] and [t] goes out of it ([outflow f v = inflow f v]). Its
      [value] is what leaves [s], less what comes back.
    - A cut is the vertices [S] on the side of [s]: [s] in it, [t] not. Its
      capacity ([cut_cap]) is that of the pairs from it to the rest.
    - The [residual] capacity of [u -> v] is how much more can go from [u]
      to [v]: what [u -> v] still has room for, and what goes from [v] to
      [u], which can be sent back.

    What is proved, for any capacities, with weights that are an ordered
    commutative group ([LawfulPathGroupSig], Johnson.v):
    - [flow_across]: the value of a flow is what crosses any cut forwards,
      less what crosses it backwards;
    - [weak_duality]: so it is at most the capacity of any cut;
    - [cut_certificate]: if no pair from a cut to the rest has any residual
      capacity left, the flow's value is the capacity of that cut, and no
      flow has more ([certificate_max]). That is the max-flow min-cut
      theorem, in the form the algorithms use: when they stop, the vertices
      they can still reach make the cut.

    [Sums] has the sums over a list that these need. *)

From Stdlib Require Import List Bool Lia Permutation.
Import ListNotations.
From Fungi.spec Require Import Graph.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Import Walks Johnson.

Module Sums (W : LawfulPathGroupSig).
  Module GF := Johnson.GroupFacts W.

  Local Notation "x <=w y" := (W.leb x y = true) (at level 70, no associativity).

  (** ** The group *)

  (** [neg x]: [zero - x]. *)
  Definition neg (x : W.t) : W.t := W.sub W.zero x.

  Lemma neg_add_l x : W.add (neg x) x = W.zero.
  Proof. apply W.sub_add. Qed.

  Lemma sub_neg x y : W.sub x y = W.add x (neg y).
  Proof.
    apply (GF.add_cancel _ _ y). rewrite W.sub_add, <- W.add_assoc, neg_add_l, W.add_0_r.
    reflexivity.
  Qed.

  Lemma neg_add x y : neg (W.add x y) = W.add (neg x) (neg y).
  Proof.
    apply (GF.add_cancel _ _ (W.add x y)). rewrite neg_add_l.
    rewrite <- W.add_assoc, (W.add_comm x y), (W.add_assoc (neg y) y x), neg_add_l, W.add_0_l,
      neg_add_l. reflexivity.
  Qed.

  Lemma neg_zero : neg W.zero = W.zero.
  Proof. apply GF.sub_self. Qed.

  Lemma add_sub x y : W.sub (W.add x y) y = x.
  Proof. apply (GF.add_cancel _ _ y). rewrite W.sub_add. reflexivity. Qed.

  Lemma sub_0_r x : W.sub x W.zero = x.
  Proof. rewrite sub_neg, neg_zero, W.add_0_r. reflexivity. Qed.

  (** [(a + b) - (a + b')] is [b - b']. *)
  Lemma sub_add_cancel_l a b b' : W.sub (W.add a b) (W.add a b') = W.sub b b'.
  Proof.
    rewrite !sub_neg, neg_add, (W.add_comm (neg a) (neg b')), W.add_assoc,
      <- (W.add_assoc a b (neg b')), (W.add_comm (W.add a (W.add b (neg b'))) (neg a)),
      W.add_assoc, neg_add_l, W.add_0_l.
    reflexivity.
  Qed.

  (** *** The order *)

  Lemma le_add a b c d : a <=w b -> c <=w d -> W.add a c <=w W.add b d.
  Proof.
    intros H1 H2. apply W.leb_trans with (W.add b c); [exact (W.add_leb_mono _ _ _ H1) |].
    rewrite !(W.add_comm b). exact (W.add_leb_mono _ _ _ H2).
  Qed.

  (** [x - y <= x] when [zero <= y]. *)
  Lemma sub_le x y : W.zero <=w y -> W.sub x y <=w x.
  Proof.
    intro H. apply (W.add_leb_cancel _ _ y). rewrite W.sub_add.
    rewrite <- (W.add_0_r x) at 1. rewrite (W.add_comm x y), (W.add_comm x W.zero).
    exact (W.add_leb_mono _ _ _ H).
  Qed.

  (** [zero <= y - x] when [x <= y]. *)
  Lemma sub_nonneg x y : x <=w y -> W.zero <=w W.sub y x.
  Proof. intro H. apply (W.add_leb_cancel _ _ x). rewrite W.sub_add, W.add_0_l. exact H. Qed.

  (** [y - x] is [zero] only if [x] is [y]. *)
  Lemma sub_zero_eq x y : W.sub y x = W.zero -> y = x.
  Proof. intro E. rewrite <- (W.sub_add y x), E, W.add_0_l. reflexivity. Qed.

  (** Two values of at least [zero] whose sum is at most [zero] are both
      [zero]. *)
  Lemma nonneg_sum_zero a b :
    W.zero <=w a -> W.zero <=w b -> W.add a b <=w W.zero -> a = W.zero /\ b = W.zero.
  Proof.
    intros Ha Hb H.
    assert (a <=w W.zero).
    { apply W.leb_trans with (W.add a b); [| exact H].
      rewrite <- (W.add_0_r a) at 1. rewrite !(W.add_comm a). exact (W.add_leb_mono _ _ _ Hb). }
    assert (Ea : a = W.zero) by (apply W.leb_antisym; assumption).
    subst a. rewrite W.add_0_l in H. split; [reflexivity |]. apply W.leb_antisym; assumption.
  Qed.

  (** ** Sums *)

  Section Sum.
    Context {A : Type}.
    Implicit Types (l : list A) (h k : A -> W.t).

    (** [sum l h]: the sum of [h x] over [l]. *)
    Definition sum l h : W.t := fold_right (fun x acc => W.add (h x) acc) W.zero l.

    Lemma sum_nil h : sum [] h = W.zero.
    Proof. reflexivity. Qed.

    Lemma sum_cons x l h : sum (x :: l) h = W.add (h x) (sum l h).
    Proof. reflexivity. Qed.

    Lemma sum_app l1 l2 h : sum (l1 ++ l2) h = W.add (sum l1 h) (sum l2 h).
    Proof.
      induction l1 as [| x l1 IH]; cbn; [rewrite W.add_0_l; reflexivity |].
      unfold sum in *. rewrite IH, W.add_assoc. reflexivity.
    Qed.

    Lemma sum_ext l h k : (forall x, In x l -> h x = k x) -> sum l h = sum l k.
    Proof.
      induction l as [| x l IH]; intro E; [reflexivity |]. rewrite !sum_cons, (E x (or_introl eq_refl)).
      rewrite IH; [reflexivity |]. intros y Hy. apply E. right. exact Hy.
    Qed.

    Lemma sum_zero l h : (forall x, In x l -> h x = W.zero) -> sum l h = W.zero.
    Proof.
      intro E. rewrite (sum_ext l h (fun _ => W.zero) E).
      induction l as [| x l IH]; [reflexivity |]. rewrite sum_cons, IH, W.add_0_l; [reflexivity |].
      intros y Hy. apply E. right. exact Hy.
    Qed.

    Lemma sum_add l h k : sum l (fun x => W.add (h x) (k x)) = W.add (sum l h) (sum l k).
    Proof.
      induction l as [| x l IH]; [rewrite !sum_nil, W.add_0_l; reflexivity |].
      rewrite !sum_cons, IH, <- !W.add_assoc. f_equal.
      rewrite !W.add_assoc, (W.add_comm (k x)). reflexivity.
    Qed.

    Lemma sum_neg l h : sum l (fun x => neg (h x)) = neg (sum l h).
    Proof.
      induction l as [| x l IH]; [rewrite !sum_nil, neg_zero; reflexivity |].
      rewrite !sum_cons, IH, neg_add. reflexivity.
    Qed.

    Lemma sum_sub l h k : sum l (fun x => W.sub (h x) (k x)) = W.sub (sum l h) (sum l k).
    Proof.
      rewrite (sum_ext l _ (fun x => W.add (h x) (neg (k x)))) by (intros; apply sub_neg).
      rewrite sum_add, sum_neg, sub_neg. reflexivity.
    Qed.

    Lemma sum_le l h k : (forall x, In x l -> h x <=w k x) -> sum l h <=w sum l k.
    Proof.
      induction l as [| x l IH]; intro H; [apply GF.leb_refl |]. rewrite !sum_cons.
      apply le_add; [apply H; left; reflexivity |]. apply IH. intros y Hy. apply H. right. exact Hy.
    Qed.

    Lemma sum_nonneg l h : (forall x, In x l -> W.zero <=w h x) -> W.zero <=w sum l h.
    Proof.
      intro H. replace W.zero with (sum l (fun _ => W.zero)) at 1 by (apply sum_zero; reflexivity).
      apply sum_le. exact H.
    Qed.

    (** Split by a test: those that pass it, and the others. *)
    Lemma sum_filter l h (p : A -> bool) :
      sum l h = W.add (sum (filter p l) h) (sum (filter (fun x => negb (p x)) l) h).
    Proof.
      induction l as [| x l IH]; [rewrite !sum_nil, W.add_0_l; reflexivity |]. cbn [filter].
      rewrite sum_cons, IH. destruct (p x); cbn [negb]; rewrite ?sum_cons.
      - rewrite W.add_assoc. reflexivity.
      - rewrite !W.add_assoc, (W.add_comm (h x)). reflexivity.
    Qed.

    Lemma sum_perm l l' h : Permutation l l' -> sum l h = sum l' h.
    Proof.
      induction 1 as [| x l l' _ IH | x y l | l l' l'' _ IH1 _ IH2]; [reflexivity | | | congruence].
      - rewrite !sum_cons, IH. reflexivity.
      - rewrite !sum_cons, !W.add_assoc, (W.add_comm (h y)). reflexivity.
    Qed.

    (** Only [a] counts in [l], which has it once. *)
    Lemma sum_single l h a :
      NoDup l -> In a l -> (forall x, In x l -> x <> a -> h x = W.zero) -> sum l h = h a.
    Proof.
      induction l as [| x l IH]; intros Hnd Ha E; [destruct Ha |]. inversion Hnd as [| ? ? Hx Hnd']; subst.
      rewrite sum_cons. destruct Ha as [<- | Ha].
      - rewrite (sum_zero l h), W.add_0_r; [reflexivity |].
        intros y Hy. apply E; [right; exact Hy |]. intros ->. exact (Hx Hy).
      - rewrite (E x (or_introl eq_refl)), W.add_0_l by (intros ->; exact (Hx Ha)).
        apply IH; [exact Hnd' | exact Ha |]. intros y Hy. apply E. right. exact Hy.
    Qed.

    (** The sum over [l] is the one over [m], when [m] has the elements of
        [l] at which [h] is not [zero], each once. *)
    Lemma sum_support `{DecEq A} l m h :
      NoDup l -> NoDup m -> incl m l -> (forall x, In x l -> ~ In x m -> h x = W.zero) ->
      sum l h = sum m h.
    Proof.
      intros Hl Hk Hkl E.
      set (p := fun x => if in_dec dec_eq x m then true else false).
      rewrite (sum_filter l h p), (sum_zero (filter (fun x => negb (p x)) l)), W.add_0_r.
      - apply sum_perm. apply NoDup_Permutation; [apply NoDup_filter; exact Hl | exact Hk |].
        intro x. rewrite filter_In. unfold p. destruct (in_dec dec_eq x m) as [Hx | Hx].
        + split; [intros _; exact Hx | intros _; split; [exact (Hkl x Hx) | reflexivity]].
        + split; [intros [_ F]; discriminate F | intro F; contradiction].
      - intros x Hx. apply filter_In in Hx as [Hx Hp]. apply E; [exact Hx |].
        unfold p in Hp. destruct (in_dec dec_eq x m); [discriminate Hp | assumption].
    Qed.
  End Sum.

  (** Sums over two lists can be taken in either order. *)
  Lemma sum_swap {A B : Type} (l1 : list A) (l2 : list B) (h : A -> B -> W.t) :
    sum l1 (fun x => sum l2 (h x)) = sum l2 (fun y => sum l1 (fun x => h x y)).
  Proof.
    induction l1 as [| x l1 IH].
    - rewrite sum_nil. symmetry. apply sum_zero. reflexivity.
    - rewrite sum_cons, IH. cbn [sum fold_right]. symmetry.
      exact (sum_add l2 (h x) (fun y => sum l1 (fun x0 => h x0 y))).
  Qed.
End Sums.

(** ** Networks *)

Module Network (W : LawfulPathGroupSig).
  Include Sums W.

  Local Notation "x <=w y" := (W.leb x y = true) (at level 70, no associativity).

  Section Spec.
    Context {V : Type}.
    Variables (vs : list V) (c : V -> V -> W.t) (s t : V).
    Implicit Types (f : V -> V -> W.t) (S : V -> bool) (u v : V).

    (** What leaves [v], and what comes into it. *)
    Definition outflow f v : W.t := sum vs (fun u => f v u).
    Definition inflow f v : W.t := sum vs (fun u => f u v).

    (** A flow: within the capacities, and kept at every vertex but the
        source and the sink. *)
    Record feasible f : Prop := {
      feasible_nonneg : forall u v, W.zero <=w f u v;
      feasible_cap    : forall u v, f u v <=w c u v;
      feasible_kept   : forall v, In v vs -> v <> s -> v <> t -> outflow f v = inflow f v
    }.

    (** What leaves the source, less what comes back to it. *)
    Definition value f : W.t := W.sub (outflow f s) (inflow f s).

    (** How much more can go from [u] to [v]: the room left on [u -> v],
        and what goes from [v] to [u], which can be sent back. *)
    Definition residual f u v : W.t := W.add (W.sub (c u v) (f u v)) (f v u).

    (** The vertices of a cut [S], and the others. *)
    Definition inside S : list V := filter S vs.
    Definition outside S : list V := filter (fun v => negb (S v)) vs.

    (** The capacity of the pairs from the cut to the others. *)
    Definition cut_cap S : W.t := sum (inside S) (fun u => sum (outside S) (c u)).

    (** A cut: the source in it, the sink not. *)
    Definition is_cut S : Prop := S s = true /\ S t = false.

    Hypotheses (Hnd : NoDup vs) (Hs : In s vs).

    (** The value of a flow is what crosses a cut forwards, less what
        crosses it backwards. Only the conservation of the flow is used. *)
    Lemma flow_across f S :
      (forall v, In v vs -> v <> s -> v <> t -> outflow f v = inflow f v) -> is_cut S ->
      value f = W.sub (sum (inside S) (fun u => sum (outside S) (f u)))
                      (sum (inside S) (fun u => sum (outside S) (fun v => f v u))).
    Proof.
      intros Hkept [HSs HSt].
      assert (Hin : In s (inside S)) by (apply filter_In; split; assumption).
      (* only the source counts among the vertices of the cut *)
      assert (E1 : sum (inside S) (fun u => W.sub (outflow f u) (inflow f u)) = value f).
      { rewrite (sum_single (inside S) _ s); [reflexivity | apply NoDup_filter; exact Hnd | exact Hin |].
        intros u Hu Hus. apply filter_In in Hu as [Hu HSu].
        rewrite Hkept; [apply GF.sub_self | exact Hu | exact Hus |]. intros ->. congruence. }
      rewrite <- E1, sum_sub. unfold outflow, inflow.
      rewrite (sum_ext (inside S) (fun u => sum vs (fun v => f u v))
                 (fun u => W.add (sum (inside S) (f u)) (sum (outside S) (f u))))
        by (intros u _; apply sum_filter).
      rewrite (sum_ext (inside S) (fun u => sum vs (fun v => f v u))
                 (fun u => W.add (sum (inside S) (fun v => f v u)) (sum (outside S) (fun v => f v u))))
        by (intros u _; apply sum_filter).
      rewrite !sum_add.
      rewrite (sum_swap (inside S) (inside S) (fun u v => f v u)).
      apply sub_add_cancel_l.
    Qed.

    (** Weak duality: no flow is worth more than a cut. *)
    Theorem weak_duality f S : feasible f -> is_cut S -> value f <=w cut_cap S.
    Proof.
      intros Hf HS. rewrite (flow_across f S (feasible_kept f Hf) HS).
      apply W.leb_trans with (sum (inside S) (fun u => sum (outside S) (f u))).
      - apply sub_le. apply sum_nonneg. intros u _. apply sum_nonneg. intros v _. apply Hf.
      - apply sum_le. intros u _. apply sum_le. intros v _. apply Hf.
    Qed.

    (** A cut that the flow fills: from the cut to the rest, no residual
        capacity is left. *)
    Definition saturated f S : Prop :=
      forall u v, In u vs -> In v vs -> S u = true -> S v = false -> residual f u v <=w W.zero.

    (** Then the flow's value is the cut's capacity... *)
    Theorem cut_certificate f S : feasible f -> is_cut S -> saturated f S -> value f = cut_cap S.
    Proof.
      intros Hf HS Hsat. rewrite (flow_across f S (feasible_kept f Hf) HS).
      (* each pair from the cut to the rest: full one way, empty the other *)
      assert (Hpair : forall u v, In u (inside S) -> In v (outside S) -> f u v = c u v /\ f v u = W.zero).
      { intros u v Hu Hv. apply filter_In in Hu as [Hu HSu]. apply filter_In in Hv as [Hv HSv].
        apply negb_true_iff in HSv.
        destruct (nonneg_sum_zero (W.sub (c u v) (f u v)) (f v u)) as [E1 E2].
        - apply sub_nonneg. apply Hf.
        - apply Hf.
        - exact (Hsat u v Hu Hv HSu HSv).
        - split; [symmetry; exact (sub_zero_eq _ _ E1) | exact E2]. }
      rewrite (sum_zero (inside S) (fun u => sum (outside S) (fun v => f v u))), sub_0_r.
      - unfold cut_cap. apply sum_ext. intros u Hu. apply sum_ext. intros v Hv. apply Hpair; assumption.
      - intros u Hu. apply sum_zero. intros v Hv. apply Hpair; assumption.
    Qed.

    (** ...and no flow is worth more: it is a maximum flow, and the cut a
        minimum one. *)
    Theorem certificate_max f S : feasible f -> is_cut S -> saturated f S ->
      forall f', feasible f' -> value f' <=w value f.
    Proof.
      intros Hf HS Hsat f' Hf'. rewrite (cut_certificate f S Hf HS Hsat). exact (weak_duality f' S Hf' HS).
    Qed.

    Theorem certificate_min_cut f S : feasible f -> is_cut S -> saturated f S ->
      forall S', is_cut S' -> cut_cap S <=w cut_cap S'.
    Proof.
      intros Hf HS Hsat S' HS'. rewrite <- (cut_certificate f S Hf HS Hsat). exact (weak_duality f S' Hf HS').
    Qed.
  End Spec.
End Network.
