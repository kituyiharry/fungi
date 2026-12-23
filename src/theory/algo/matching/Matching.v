(** * Matchings, over a view of a graph

    - [Hall]: Hall's theorem, with the augmenting paths of Augment.v, over
      the view of a graph (model/View.v). [saturate g ls] is a matching of
      [g] that saturates [ls], or the vertices of [ls] that break Hall's
      condition; [hall g ls] says which. [HallLaws] proves them, for every
      graph that keeps the laws of its view: [saturate_matching],
      [saturate_deficient], [hall_spec], and Hall's theorem,
      [hall_theorem].
    - [Stable]: a stable matching, by the Gale-Shapley algorithm
      (GaleShapley.v), over the view of a graph with weights. A vertex
      likes a vertex better than another when the edge to it is heavier.
      [stable g ps accs]: the proposers [ps] propose to the acceptors
      [accs], each down the edges out of it, the heaviest first. A proposer
      [p] and an acceptor [a] can be a pair when [p -> a] has a weight, and
      [a -> p] too: on an undirected graph, these are the same edge, which
      both rate the same.
      [StableLaws] proves it, for every graph that keeps the laws of its
      view, and weights in a total order, transitive
      ([Orders.TotalTransitiveLeBool'] of the standard library; [Stable]
      itself takes [Orders.TotalLeBool'], without transitivity):
      - [stable_spec]: the result is a stable matching ([wstable]): no
        proposer and acceptor, each free or paired with one it likes less,
        rate each other ([wblocking]). Equal weights are ties: with them,
        a pair blocks only if each likes the other strictly better;
      - [stable_optimal]: if no vertex gives two others weights that
        compare equal ([no_ties]), each proposer gets the best partner it
        has in any stable matching. So the result does not depend on the
        order of [ps], nor on how the graph lists the edges. *)

From Stdlib Require Import List Bool Arith Lia Permutation Sorting.Sorted Sorting.Mergesort Orders.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.model Require Import Sigs View.
From Fungi.algo.matching Require Export Bipartite GaleShapley.
From Fungi.algo.matching Require Augment.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** Hall's theorem *)

(** Matchings of the graphs of [G], with sets [S] and maps [M] of its
    vertices. From OCaml, use [Matching.Bipartite]. *)
Module Hall (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : ViewSig with Definition elt := S.elt).
  Module A := Augment.Augment S M.

  (** [saturate g ls]: [inl ms], a matching of [g] that saturates [ls], each
      pair [(l, r)] along an edge [l -> r], with [l] in [ls]; or
      [inr (s, t)]: vertices [s] of [ls] whose successors are all in [t],
      which is shorter. *)
  Definition saturate {W : Type} (g : G.graph W) (ls : list S.elt)
      : list (S.elt * S.elt) + (list S.elt * list S.elt) :=
    A.saturate (G.vertices_of g) (G.succs_of g) ls.

  (** [hall g ls]: whether Hall's condition holds on [ls]. *)
  Definition hall {W : Type} (g : G.graph W) (ls : list S.elt) : bool :=
    A.hall (G.vertices_of g) (G.succs_of g) ls.
End Hall.

Module HallLaws (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : LawfulViewSig with Definition elt := S.elt).
  Include Hall S M G.
  Module AL := Augment.AugmentLaws S M.

  (* The spec's view of [G]. *)
  Module I := ViewInstances G.
  Import I.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (ls : list S.elt).

    (** [inl ms] is a matching that saturates [ls], with only vertices of
        [ls] on the left. *)
    Theorem saturate_matching g ls ms : G.inv g -> saturate g ls = inl ms ->
      matching g ms /\ saturates ms ls /\ incl (map fst ms) ls.
    Proof.
      intro Hwf. replace (saturate g ls) with (AL.saturate (vertices g) (succs g) ls) by reflexivity.
      exact (AL.saturate_matching g Hwf ls ms).
    Qed.

    (** [inr (s, t)]: [s] and [t] break Hall's condition. *)
    Theorem saturate_deficient g ls s t : G.inv g -> saturate g ls = inr (s, t) -> deficient g ls s t.
    Proof.
      intro Hwf. replace (saturate g ls) with (AL.saturate (vertices g) (succs g) ls) by reflexivity.
      exact (AL.saturate_deficient g Hwf ls s t).
    Qed.

    (** Hall's theorem: a matching saturates [ls] exactly when Hall's
        condition holds on [ls]. *)
    Theorem hall_theorem g ls : G.inv g ->
      hall_condition g ls <-> exists ms, matching g ms /\ saturates ms ls.
    Proof. intro Hwf. exact (AL.hall_theorem g Hwf ls). Qed.

    (** [hall] decides Hall's condition. *)
    Theorem hall_spec g ls : G.inv g -> hall g ls = true <-> hall_condition g ls.
    Proof.
      intro Hwf. replace (hall g ls) with (AL.hall (vertices g) (succs g) ls) by reflexivity.
      exact (AL.hall_spec g Hwf ls).
    Qed.
  End Laws.
End HallLaws.

(** ** Stable matchings *)

(** Stable matchings of the graphs of [G], with weights [W], and sets [S]
    and maps [M] of its vertices. From OCaml, use [Matching.Stable]. The
    code needs only a total order on the weights, to sort them; the proofs,
    in [StableLaws], need it transitive too. *)
Module Stable (W : Orders.TotalLeBool') (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : WeightedViewSig with Definition elt := S.elt).
  Module GS := GaleShapley.GaleShapley S M.

  (** Acceptors with their weights, the heaviest first. *)
  Module Heavier <: Orders.TotalLeBool'.
    Definition t := (S.elt * W.t)%type.
    Definition leb (x y : t) : bool := W.leb (snd y) (snd x).
    Infix "<=?" := leb (at level 70, no associativity).
    Lemma leb_total : forall x y, (x <=? y) = true \/ (y <=? x) = true.
    Proof. intros x y. unfold leb. destruct (W.leb_total (snd y) (snd x)); auto. Qed.
  End Heavier.
  Module Sort := Mergesort.Sort Heavier.

  (** [above x y]: [x] is heavier than [y], and does not weigh the same. *)
  Definition above (x y : W.t) : bool := W.leb y x && negb (W.leb x y).

  (** The set of [xs]. *)
  Definition set_of (xs : list S.elt) : S.t := fold_left (fun s x => S.add x s) xs S.empty.

  (** The acceptors of [aset] that [p] has a weighted edge to, with the
      weights. *)
  Definition rated (g : G.graph W.t) (aset : S.t) (p : S.elt) : list (S.elt * W.t) :=
    flat_map (fun a => if S.mem a aset then
                         match G.weight_of g p a with Some w => [(a, w)] | None => [] end
                       else []) (G.succs_of g p).

  (** [prefs g aset p]: the list of [p], the heaviest edge first. *)
  Definition prefs (g : G.graph W.t) (aset : S.t) (p : S.elt) : list S.elt :=
    map fst (Sort.sort (rated g aset p)).

  (** [a] takes [p]: [p] is a proposer, and [a -> p] has a weight. *)
  Definition takes (g : G.graph W.t) (pset : S.t) (a p : S.elt) : bool :=
    S.mem p pset && match G.weight_of g a p with Some _ => true | None => false end.

  (** [a] likes [p] better than [q]: [a -> p] is heavier than [a -> q]. *)
  Definition likes (g : G.graph W.t) (a p q : S.elt) : bool :=
    match G.weight_of g a p, G.weight_of g a q with
    | Some x, Some y => above x y
    | _, _ => false
    end.

  (** [stable g ps accs]: a stable matching of the proposers [ps] with the
      acceptors [accs], as pairs [(p, a)], by the Gale-Shapley algorithm.
      Each proposer proposes down its edges to acceptors, the heaviest
      first. *)
  Definition stable (g : G.graph W.t) (ps accs : list S.elt) : list (S.elt * S.elt) :=
    GS.gale_shapley (takes g (set_of ps)) (likes g) (prefs g (set_of accs)) ps.
End Stable.

Module StableLaws (W : Orders.TotalTransitiveLeBool') (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : LawfulWeightedViewSig with Definition elt := S.elt).
  Include Stable W S M G.
  Module GL := GaleShapley.GaleShapleyLaws S M.

  Lemma leb_trans x y z : W.leb x y = true -> W.leb y z = true -> W.leb x z = true.
  Proof. intros H1 H2. exact (W.leb_trans H1 H2). Qed.

  Lemma above_trans x y z : above x y = true -> above y z = true -> above x z = true.
  Proof.
    unfold above. intros H1 H2. apply andb_true_iff in H1 as [H1 H1'], H2 as [H2 H2'].
    apply negb_true_iff in H1', H2'. rewrite (leb_trans z y x H2 H1). cbn.
    apply negb_true_iff. destruct (W.leb x z) eqn:E; [| reflexivity].
    rewrite (leb_trans x z y E H2) in H1'. discriminate.
  Qed.

  Lemma above_asym x y : above x y = true -> above y x = false.
  Proof.
    unfold above. intro H. apply andb_true_iff in H as [H _]. rewrite H. apply andb_false_r.
  Qed.

  Lemma above_irrefl x : above x x = false.
  Proof. unfold above. destruct (W.leb x x); reflexivity. Qed.

  Lemma set_of_spec xs x : S.mem x (set_of xs) = true <-> In x xs.
  Proof.
    unfold set_of. enough (H : forall s, S.mem x (fold_left (fun s x => S.add x s) xs s) = true <->
                                         S.mem x s = true \/ In x xs).
    { rewrite H, S.mem_empty. intuition discriminate. }
    induction xs as [| y xs IH]; intro s; cbn [fold_left In].
    - intuition.
    - rewrite IH, S.mem_add. intuition.
  Qed.

  Lemma sorted_app (R : Heavier.t -> Heavier.t -> Prop) s1 s2 :
    StronglySorted R (s1 ++ s2) -> forall x y, In x s1 -> In y s2 -> R x y.
  Proof.
    induction s1 as [| a s1 IH]; intros Hs x y Hx Hy; [destruct Hx |].
    cbn in Hs. apply StronglySorted_inv in Hs as [Hs Hf].
    destruct Hx as [<- | Hx]; [| exact (IH Hs x y Hx Hy)].
    rewrite Forall_forall in Hf. apply Hf, in_app_iff. now right.
  Qed.

  Section Laws.
    Implicit Types (g : G.graph W.t).

    (** [v] likes [x] better than [y]: [v -> x] is heavier than [v -> y]. *)
    Definition prefers g (v x y : S.elt) : Prop :=
      exists wx wy, G.weight_of g v x = Some wx /\ G.weight_of g v y = Some wy /\ above wx wy = true.

    (** [p] and [a] block [ms]: [p] is a proposer and [a] an acceptor, they
        rate each other, and each is free or likes the other better than
        its partner. *)
    Definition wblocking g (ps accs : list S.elt) (ms : list (S.elt * S.elt)) (p a : S.elt) : Prop :=
      In p ps /\ In a accs /\ G.weight_of g p a <> None /\ G.weight_of g a p <> None /\
      (forall m, In (p, m) ms -> prefers g p a m) /\
      (forall q, In (q, a) ms -> prefers g a p q).

    (** [ms] is a stable matching of [ps] with [accs]. *)
    Record wstable g (ps accs : list S.elt) (ms : list (S.elt * S.elt)) : Prop := {
      wstable_proposer : forall p a, In (p, a) ms -> In p ps;
      wstable_acceptor : forall p a, In (p, a) ms -> In a accs;
      wstable_rated    : forall p a, In (p, a) ms -> G.weight_of g p a <> None /\ G.weight_of g a p <> None;
      wstable_left     : NoDup (map fst ms);
      wstable_right    : NoDup (map snd ms);
      wstable_none     : forall p a, ~ wblocking g ps accs ms p a
    }.

    (** No vertex gives two others weights that compare equal. *)
    Definition no_ties g : Prop :=
      forall v x y wx wy, x <> y -> G.weight_of g v x = Some wx -> G.weight_of g v y = Some wy ->
        above wx wy = true \/ above wy wx = true.

    Lemma in_rated g aset p a w :
      In (a, w) (rated g aset p) <-> In a (G.succs_of g p) /\ S.mem a aset = true /\ G.weight_of g p a = Some w.
    Proof.
      unfold rated. rewrite in_flat_map. split.
      - intros (a' & Ha' & Hin). destruct (S.mem a' aset) eqn:Hm; [| destruct Hin].
        destruct (G.weight_of g p a') as [w' |] eqn:Ew; [| destruct Hin].
        destruct Hin as [E | []]. injection E as -> ->. auto.
      - intros (Ha & Hm & Ew). exists a. split; [exact Ha |]. rewrite Hm, Ew. now left.
    Qed.

    Lemma in_prefs g aset p a :
      In a (prefs g aset p) <-> exists w, In a (G.succs_of g p) /\ S.mem a aset = true /\ G.weight_of g p a = Some w.
    Proof.
      unfold prefs. rewrite in_map_iff. split.
      - intros ([a' w] & E & Hin). cbn in E. subst a'. exists w.
        apply in_rated. apply (Permutation_in _ (Permutation_sym (Sort.Permuted_sort _))), Hin.
      - intros (w & H). exists (a, w). split; [reflexivity |].
        apply (Permutation_in _ (Sort.Permuted_sort _)), in_rated, H.
    Qed.

    (** A list is the heaviest first. *)
    Lemma prefs_sorted g aset p l1 l2 x y : prefs g aset p = l1 ++ l2 -> In y l1 -> In x l2 ->
      exists wx wy, G.weight_of g p x = Some wx /\ G.weight_of g p y = Some wy /\ W.leb wx wy = true.
    Proof.
      unfold prefs. intros E Hy Hx. apply map_eq_app in E as (s1 & s2 & Es & <- & <-).
      apply in_map_iff in Hy as ([y' wy] & Ey & Hy). apply in_map_iff in Hx as ([x' wx] & Ex & Hx).
      cbn in Ey, Ex. subst y' x'.
      assert (Hsort : StronglySorted (fun a b => Heavier.leb a b = true) (s1 ++ s2)).
      { rewrite <- Es. apply Sort.StronglySorted_sort. intros a b c H1 H2. unfold Heavier.leb in *.
        exact (leb_trans _ _ _ H2 H1). }
      pose proof (sorted_app _ s1 s2 Hsort (y, wy) (x, wx) Hy Hx) as Hle.
      assert (Hin : forall z w, In (z, w) (s1 ++ s2) -> G.weight_of g p z = Some w).
      { intros z w Hz. rewrite <- Es in Hz.
        apply (Permutation_in _ (Permutation_sym (Sort.Permuted_sort _))), in_rated in Hz. apply Hz. }
      exists wx, wy. split; [apply Hin, in_app_iff; now right |]. split; [apply Hin, in_app_iff; now left |].
      exact Hle.
    Qed.

    Lemma prefs_consistent g aset : consistent (prefs g aset) (prefers g).
    Proof.
      intros p l1 l2 x y E Hy Hx (wx & wy & Ex & Ey & Ha).
      destruct (prefs_sorted g aset p l1 l2 x y E Hy Hx) as (wx' & wy' & Ex' & Ey' & Hle).
      rewrite Ex in Ex'. injection Ex' as <-. rewrite Ey in Ey'. injection Ey' as <-.
      unfold above in Ha. rewrite Hle in Ha. rewrite andb_false_r in Ha. discriminate.
    Qed.

    Lemma prefers_irrefl g p a : ~ prefers g p a a.
    Proof. intros (wx & wy & Ex & Ey & Ha). rewrite Ex in Ey. injection Ey as <-. rewrite above_irrefl in Ha. discriminate. Qed.

    Lemma likes_trans g a p q r : likes g a p q = true -> likes g a q r = true -> likes g a p r = true.
    Proof.
      unfold likes. destruct (G.weight_of g a p), (G.weight_of g a q), (G.weight_of g a r); try discriminate.
      apply above_trans.
    Qed.

    Lemma likes_asym g a p q : likes g a p q = true -> likes g a q p = false.
    Proof.
      unfold likes. destruct (G.weight_of g a p), (G.weight_of g a q); try discriminate. apply above_asym.
    Qed.

    Lemma likes_prefers g a p q : likes g a p q = true <-> prefers g a p q.
    Proof.
      unfold likes, prefers. split.
      - destruct (G.weight_of g a p) as [x |], (G.weight_of g a q) as [y |]; try discriminate. eauto.
      - intros (x & y & -> & -> & H). exact H.
    Qed.

    Lemma takes_spec g pset a p : takes g pset a p = true <-> S.mem p pset = true /\ G.weight_of g a p <> None.
    Proof.
      unfold takes. rewrite andb_true_iff. destruct (G.weight_of g a p); [| intuition congruence].
      split; [intros [H _]; split; [exact H | discriminate] | intros [H _]; auto].
    Qed.

    #[local] Notation core g ps accs := (GaleShapley.stable ps (prefs g (set_of accs)) (takes g (set_of ps)) (prefers g) (likes g)).

    (* A stable matching of the graph is one of the algorithm, and back. *)
    Lemma wstable_core g ps accs ms : G.inv g -> wstable g ps accs ms <-> core g ps accs ms.
    Proof.
      intro Hwf. split.
      - intros Hs. split.
        + exact (wstable_proposer _ _ _ _ Hs).
        + intros p a Hpa. destruct (wstable_rated _ _ _ _ Hs p a Hpa) as [Hpw _].
          destruct (G.weight_of g p a) as [w |] eqn:Ew; [| congruence].
          apply in_prefs. exists w. split; [| split; [apply set_of_spec, (wstable_acceptor _ _ _ _ Hs p a Hpa) | exact Ew]].
          exact (proj2 (G.weight_edge g p a w Hwf Ew)).
        + intros p a Hpa. apply takes_spec. split; [apply set_of_spec, (wstable_proposer _ _ _ _ Hs p a Hpa) |].
          exact (proj2 (wstable_rated _ _ _ _ Hs p a Hpa)).
        + exact (wstable_left _ _ _ _ Hs).
        + exact (wstable_right _ _ _ _ Hs).
        + intros p a (Hp & Ha & Ht & Hm & Hq). apply (wstable_none _ _ _ _ Hs p a).
          apply in_prefs in Ha as (w & _ & Ha & Ew). apply takes_spec in Ht as [_ Ht].
          split; [exact Hp |]. split; [apply set_of_spec, Ha |]. split; [congruence |]. split; [exact Ht |].
          split; [exact Hm |]. intros q Hq'. apply likes_prefers, Hq, Hq'.
      - intros Hs. split.
        + exact (stable_proposer _ _ _ _ _ _ Hs).
        + intros p a Hpa. pose proof (stable_pref _ _ _ _ _ _ Hs p a Hpa) as H.
          apply in_prefs in H as (w & _ & H & _). apply set_of_spec, H.
        + intros p a Hpa. split.
          * pose proof (stable_pref _ _ _ _ _ _ Hs p a Hpa) as H. apply in_prefs in H as (w & _ & _ & Ew). congruence.
          * pose proof (stable_acc _ _ _ _ _ _ Hs p a Hpa) as H. apply takes_spec in H. apply H.
        + exact (stable_left _ _ _ _ _ _ Hs).
        + exact (stable_right _ _ _ _ _ _ Hs).
        + intros p a (Hp & Ha & Hpa & Hap & Hm & Hq). apply (stable_none _ _ _ _ _ _ Hs p a).
          split; [exact Hp |]. split.
          * destruct (G.weight_of g p a) as [w |] eqn:Ew; [| congruence]. apply in_prefs. exists w.
            split; [exact (proj2 (G.weight_edge g p a w Hwf Ew)) |]. split; [apply set_of_spec, Ha | exact Ew].
          * split; [apply takes_spec; split; [apply set_of_spec, Hp | exact Hap] |]. split; [exact Hm |].
            intros q Hq'. apply likes_prefers, Hq, Hq'.
    Qed.

    (** The Gale-Shapley algorithm gives a stable matching. *)
    Theorem stable_spec g ps accs : G.inv g -> wstable g ps accs (stable g ps accs).
    Proof.
      intro Hwf. apply wstable_core; [exact Hwf |].
      apply GL.gale_shapley_stable.
      - intros a p q r. apply likes_trans.
      - intros a p q. apply likes_asym.
      - apply prefs_consistent.
      - intros p a. apply prefers_irrefl.
    Qed.

    (** With no ties, each proposer gets the best partner it has in any
        stable matching. *)
    Theorem stable_optimal g ps accs ms : G.inv g -> no_ties g -> wstable g ps accs ms ->
      forall p a, In (p, a) ms -> exists m, In (p, m) (stable g ps accs) /\ (m = a \/ prefers g p m a).
    Proof.
      intros Hwf Hnt Hs. apply wstable_core in Hs; [| exact Hwf].
      apply (GL.gale_shapley_optimal _ _ _ _ (fun a p q r => likes_trans g a p q r)
               (fun a p q => likes_asym g a p q) (prefers g)); [| | exact Hs].
      - intros p l1 l2 x y E Hx Hy Hne.
        destruct (prefs_sorted g (set_of accs) p l1 l2 y x E Hx Hy) as (wy & wx & Ey & Ex & Hle).
        exists wx, wy. split; [exact Ex |]. split; [exact Ey |].
        destruct (Hnt p x y wx wy Hne Ex Ey) as [H | H]; [exact H |].
        unfold above in H. rewrite Hle in H. rewrite andb_false_r in H. discriminate.
      - intros a p q Hp Hq Hne. apply takes_spec in Hp as [_ Hp], Hq as [_ Hq].
        unfold likes. destruct (G.weight_of g a p) as [x |] eqn:Ex; [| congruence].
        destruct (G.weight_of g a q) as [y |] eqn:Ey; [| congruence].
        exact (Hnt a p q x y Hne Ex Ey).
    Qed.
  End Laws.
End StableLaws.
