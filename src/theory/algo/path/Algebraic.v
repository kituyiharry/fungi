(** * Path problems over a semiring, on the view of a graph

    PathAlgebra.v, over the weighted view of a graph (model/View.v): each
    edge [u -> v] of a graph [g] has the weight [lift (G.weight_of g u v)] in
    the semiring [R]. [lift] chooses how the graph's weights count: an edge
    with no weight gives [lift None], and an edge of weight [zero] counts as no
    edge. To count the walks, every edge weighs [one]; for shortest walks,
    [lift] is the weight itself.

    - [Algebraic] is the code, extracted to OCaml: [walks], [upto],
      [closure] and [closures] of PathAlgebra.v, over the vertices and edges of
      [g], and [get], to read a vector.
    - [AlgebraicLaws] proves them over any lawful semiring, for every graph
      [g] of the view, with [ewt u v] the weight of an edge ([ewt_edge]):
      [walks_spec], [upto_spec], [closure_spec] and, where [one] absorbs,
      [closure_absorbs]: what PathAlgebra.v proves, for the walks of [g].
    - [Reach], [Shortest] and [Count] say what three semirings
      (model/Semirings.v) compute, against the spec of the graph:
      - [closure_reachable]: over [BoolSemiring], with every edge [true],
        [closure] is [true] at [t] exactly when [t] is reachable from [s]
        (spec/GraphPath.v);
      - [closure_shortest]: over [MinPlus], with the weights of the graph,
        [closure] at [t] is [Some d] exactly when some walk from [s] to [t]
        weighs [d] and none weighs less;
      - [walks_count]: over [CountSemiring], with every edge [1], [walks] at
        [t] is the number of walks of [k] edges from [s] to [t]. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec Require Import Graph GraphPath.
From Fungi.model Require Import Sigs View Semirings.
From Fungi.algo.path Require Import Walks PathAlgebra.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

Module Algebraic (R : SemiringSig) (V : EqSig) (M : MapSig with Definition key := V.t)
    (G : WeightedViewSig with Definition elt := V.t).
  Module P := PathAlgebra R V M.

  (** A value for each vertex. *)
  Definition vec : Type := P.vec.

  (** The value of [v] in [x]; [zero] if it has none. *)
  Definition get (x : vec) (v : V.t) : R.t := P.get x v.

  (** The edges from [u], each with [lift] of its weight. *)
  Definition adj {W : Type} (lift : option W -> R.t) (g : G.graph W) (u : V.t) : list (V.t * R.t) :=
    map (fun v => (v, lift (G.weight_of g u v))) (G.succs_of g u).

  (** The [add] of the weights of the walks from [s] of exactly [k] edges, at
      each vertex. *)
  Definition walks {W : Type} (lift : option W -> R.t) (g : G.graph W) (k : nat) (s : V.t) : vec :=
    P.walks (G.vertices_of g) (adj lift g) k s.

  (** Of at most [k] edges. *)
  Definition upto {W : Type} (lift : option W -> R.t) (g : G.graph W) (k : nat) (s : V.t) : vec :=
    P.upto (G.vertices_of g) (adj lift g) k s.

  (** Of all the walks from [s], where [one] absorbs. *)
  Definition closure {W : Type} (lift : option W -> R.t) (g : G.graph W) (s : V.t) : vec :=
    P.closure (G.vertices_of g) (adj lift g) s.

  (** The [closure] from each vertex. *)
  Definition closures {W : Type} (lift : option W -> R.t) (g : G.graph W) : M.t vec :=
    P.closures (G.vertices_of g) (adj lift g).
End Algebraic.

(** ** The proofs *)

Module AlgebraicLaws (R : LawfulSemiringSig) (V : EqSig) (M : MapSig with Definition key := V.t)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include Algebraic R V M G.
  Module PL := PathAlgebraLaws R V M.
  Module I := WeightedViewInstances G.
  Import I.

  Section Laws.
    Context {W : Type}.
    Variable lift : option W -> R.t.
    Variable g : G.graph W.
    Hypothesis Hg : G.inv g.

    #[local] Notation vs := (G.vertices_of g).

    (** The weight of the edge [u -> v]: [lift] of its weight in [g]; [None]
        if it is not an edge. *)
    Definition ewt (u v : V.t) : option R.t :=
      if in_dec PL.eq_dec u vs then
        if in_dec PL.eq_dec v (G.succs_of g u) then Some (lift (G.weight_of g u v)) else None
      else None.

    Lemma ewt_edge u v w : ewt u v = Some w <-> edge g u v /\ w = lift (G.weight_of g u v).
    Proof.
      unfold ewt, edge, vertex. cbn.
      destruct (in_dec PL.eq_dec u vs) as [Hu | Hu], (in_dec PL.eq_dec v (G.succs_of g u)) as [Hv | Hv];
        split; try (intros [[? ?] _]; contradiction); try discriminate.
      - intro E. injection E as <-. repeat split; assumption.
      - intros (_ & ->). reflexivity.
    Qed.

    Lemma vs_nodup : NoDup vs.
    Proof. exact (vertices_nodup g Hg). Qed.

    Lemma adj_spec u v w : In u vs -> (In (v, w) (adj lift g u) <-> ewt u v = Some w).
    Proof.
      intro Hu. rewrite ewt_edge. unfold adj, edge, vertex. cbn. rewrite in_map_iff. split.
      - intros (x & E & Hx). injection E as -> ->. repeat split; assumption.
      - intros ((_ & Hv) & ->). exists v. split; [reflexivity | exact Hv].
    Qed.

    Lemma adj_nodup u : In u vs -> NoDup (map fst (adj lift g u)).
    Proof.
      intro Hu. unfold adj. rewrite map_map. cbn. rewrite map_id. exact (succs_nodup g u Hg Hu).
    Qed.

    Lemma ewt_within : weights_within vs ewt.
    Proof.
      intros u v w Hw. apply ewt_edge in Hw as ((Hu & Hv) & _). split; [exact Hu |].
      exact (succs_closed g u v Hg Hu Hv).
    Qed.

    (** [p] is a walk of [g] from [s] to [t] of [k] edges, and its weight in
        [R]: the [mul] of [lift] of the weights of its edges, in order. *)
    Definition walk_of := PL.walk_of ewt.
    Definition wval := PL.wval ewt.

    #[local] Ltac laws := auto using vs_nodup, adj_spec, adj_nodup, ewt_within.

    (** The closure is [upto] one edge fewer than there are vertices. *)
    Lemma closure_upto s t :
      get (closure lift g s) t = PL.get (PL.upto vs (adj lift g) (pred (length vs)) s) t.
    Proof. reflexivity. Qed.

    (** [walks] at [t]: the [add] of the weights of the walks from [s] to [t]
        of exactly [k] edges, each once, in any order. *)
    Theorem walks_spec k s t ws : NoDup ws -> (forall p, In p ws <-> walk_of s t k p) ->
      get (walks lift g k s) t = PL.sum_list (map wval ws).
    Proof. intros Hd Hws. apply PL.walks_spec; laws. Qed.

    (** [upto] at [t]: of the walks of at most [k] edges. *)
    Theorem upto_spec k s t ws : NoDup ws ->
      (forall p, In p ws <-> exists j, j <= k /\ walk_of s t j p) ->
      get (upto lift g k s) t = PL.sum_list (map wval ws).
    Proof. intros Hd Hws. apply PL.upto_spec; laws. Qed.

    (** [closure] at [t]: of the walks with at most one edge fewer than [g]
        has vertices. *)
    Theorem closure_spec s t ws : NoDup ws ->
      (forall p, In p ws <-> exists j, j <= pred (length vs) /\ walk_of s t j p) ->
      get (closure lift g s) t = PL.sum_list (map wval ws).
    Proof. intros Hd Hws. apply PL.closure_spec; laws. Qed.

    (** Where [one] absorbs, no walk from [s] to [t], however long, adds
        anything to [closure] at [t]. *)
    Theorem closure_absorbs s t j p : (forall x, R.add R.one x = R.one) -> walk_of s t j p ->
      R.add (get (closure lift g s) t) (wval p) = get (closure lift g s) t.
    Proof. intros Habs Hp. eapply PL.closure_absorbs; eauto using vs_nodup, adj_spec, adj_nodup, ewt_within. Qed.

    (** *** Walks and the spec *)

    (** The walks of [ewt] are those along the edges of [g]. *)
    Lemma wfrom_reach x l w : PL.wfrom ewt x l = Some w -> reachable g [x] (last l x).
    Proof.
      revert w. induction l as [| y l IH] using rev_ind; intros w Hw; [constructor; left; reflexivity |].
      rewrite PL.wfrom_snoc in Hw.
      destruct (PL.wfrom ewt x l) as [r |] eqn:Hr, (ewt (last (x :: l) x) y) as [w' |] eqn:Hw';
        try discriminate.
      rewrite last_last. apply reach_edge with (last l x); [exact (IH r eq_refl) |].
      rewrite PL.last_cons in Hw'. apply ewt_edge in Hw' as [He _]. exact He.
    Qed.

    Lemma reach_wfrom s t : reachable g [s] t -> exists l w, PL.wfrom ewt s l = Some w /\ last l s = t.
    Proof.
      induction 1 as [v [<- | []] | u v _ (l & w & Hw & Hl) He].
      - exists [], R.one. split; reflexivity.
      - exists (l ++ [v]), (R.mul w (lift (G.weight_of g u v))). split; [| apply last_last].
        rewrite PL.wfrom_snoc, Hw, PL.last_cons, Hl.
        assert (E : ewt u v = Some (lift (G.weight_of g u v))) by (apply ewt_edge; split; [exact He | reflexivity]).
        rewrite E. reflexivity.
    Qed.

    (** Where every edge weighs [one], so does every walk. *)
    Lemma wfrom_one x l w : (forall o, lift o = R.one) -> PL.wfrom ewt x l = Some w -> w = R.one.
    Proof.
      intro Hl. revert x w. induction l as [| y l IH]; intros x w Hw; cbn [PL.wfrom] in Hw.
      - injection Hw as <-. reflexivity.
      - destruct (ewt x y) as [a |] eqn:Ha, (PL.wfrom ewt y l) as [r |] eqn:Hr; try discriminate.
        injection Hw as <-. apply ewt_edge in Ha as [_ ->]. rewrite Hl, (IH y r Hr). apply R.mul_1_l.
    Qed.
  End Laws.
End AlgebraicLaws.

(** ** What three semirings compute *)

(** Whether [t] can be reached from [s]. *)
Module Reach (V : EqSig) (M : MapSig with Definition key := V.t)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include AlgebraicLaws BoolSemiring V M G.
  Import I.

  Lemma sum_true {A : Type} (f : A -> bool) l : PL.sum_list (map f l) = true -> exists a, In a l /\ f a = true.
  Proof.
    induction l as [| a l IH]; [discriminate |]. cbn [map]. rewrite PL.sl_cons.
    change (BoolSemiring.add (f a) (PL.sum_list (map f l))) with (f a || PL.sum_list (map f l)).
    intro E. apply orb_true_iff in E as [E | E]; [exists a; split; [left; reflexivity | exact E] |].
    destruct (IH E) as (b & Hb & Eb). exists b. split; [right; exact Hb | exact Eb].
  Qed.

  (** With every edge [true], [closure] is [true] at [t] exactly when a walk
      from [s] reaches [t]. *)
  Theorem closure_reachable {W : Type} (g : G.graph W) s t : G.inv g ->
    get (closure (fun _ => true) g s) t = true <-> reachable g [s] t.
  Proof.
    intro Hg. split.
    - rewrite closure_upto.
      rewrite (PL.upto_walks_sum (G.vertices_of g) (adj (fun _ => true) g) (ewt (fun _ => true) g))
        by first [exact (vs_nodup g Hg) | exact (adj_spec _ g) | exact (adj_nodup _ g Hg)
                 | exact (ewt_within _ g Hg)].
      intro E. apply sum_true in E as (p & Hp & Ep).
      apply (PL.upto_walks_spec _ _ _ (adj_spec _ g) (ewt_within _ g Hg)) in Hp
        as (j & _ & l & w & -> & _ & Ht & Hw).
      rewrite <- Ht, PL.last_cons. exact (wfrom_reach _ g s l w Hw).
    - intro Hr. destruct (reach_wfrom (fun _ => true) g s t Hr) as (l & w & Hw & Ht).
      assert (Hp : walk_of (fun _ => true) g s t (length l) (s :: l)).
      { exists l, w. repeat split; [rewrite PL.last_cons; exact Ht | exact Hw]. }
      pose proof (closure_absorbs _ g Hg s t _ _ BoolSemiring.add_1_l Hp) as E.
      unfold wval, PL.wval in E. cbn [PL.wl] in E. rewrite Hw in E.
      rewrite (wfrom_one _ g s l w (fun _ => eq_refl) Hw) in E.
      change (BoolSemiring.add (get (closure (fun _ => true) g s) t) true = get (closure (fun _ => true) g s) t) in E.
      unfold BoolSemiring.add in E. rewrite orb_true_r in E. symmetry. exact E.
  Qed.
End Reach.

(** The length of a shortest walk, over weights in [nat]: an edge with no
    weight is not used. *)
Module Shortest (V : EqSig) (M : MapSig with Definition key := V.t)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include AlgebraicLaws MinPlus V M G.
  Import I.

  (** The sum of a list of [MinPlus] is one of them, or [None]. *)
  Lemma sum_some {A : Type} (f : A -> MinPlus.t) l d :
    PL.sum_list (map f l) = Some d -> exists a, In a l /\ f a = Some d.
  Proof.
    revert d. induction l as [| a l IH]; intro d; [discriminate |]. cbn [map]. rewrite PL.sl_cons.
    destruct (f a) as [x |] eqn:Ea, (PL.sum_list (map f l)) as [y |] eqn:Ey; cbn; intro E.
    - injection E as <-. destruct (Nat.min_spec x y) as [[_ ->] | [_ ->]].
      + exists a. split; [left; reflexivity | exact Ea].
      + destruct (IH y eq_refl) as (b & Hb & Eb). exists b. split; [right; exact Hb | exact Eb].
    - injection E as <-. exists a. split; [left; reflexivity | exact Ea].
    - destruct (IH d E) as (b & Hb & Eb). exists b. split; [right; exact Hb | exact Eb].
    - discriminate.
  Qed.

  (** [closure] at [t] is [Some d] exactly when some walk from [s] to [t]
      weighs [d], and none weighs less. *)
  Theorem closure_shortest (g : G.graph nat) s t d : G.inv g ->
    get (closure (fun w => w) g s) t = Some d <->
    (exists j p, walk_of (fun w => w) g s t j p /\ wval (fun w => w) g p = Some d) /\
    (forall j p d', walk_of (fun w => w) g s t j p -> wval (fun w => w) g p = Some d' -> d <= d').
  Proof.
    intro Hg. set (lift := fun w : option nat => w).
    assert (Habs := MinPlus.add_1_l).
    (* each walk: the closure is at most its weight *)
    assert (Hle : forall j p d', walk_of lift g s t j p -> wval lift g p = Some d' ->
                  exists c, get (closure lift g s) t = Some c /\ c <= d').
    { intros j p d' Hp Hd. pose proof (closure_absorbs lift g Hg s t j p Habs Hp) as E.
      rewrite Hd in E. destruct (get (closure lift g s) t) as [c |]; [| discriminate].
      exists c. split; [reflexivity |]. cbn in E. injection E as E. lia. }
    (* the closure is the weight of a walk *)
    assert (Hwk : forall c, get (closure lift g s) t = Some c ->
                  exists j p, walk_of lift g s t j p /\ wval lift g p = Some c).
    { intros c Hc. rewrite closure_upto in Hc.
      rewrite (PL.upto_walks_sum (G.vertices_of g) (adj lift g) (ewt lift g)) in Hc
        by first [exact (vs_nodup g Hg) | exact (adj_spec _ g) | exact (adj_nodup _ g Hg)
                 | exact (ewt_within _ g Hg)].
      apply sum_some in Hc as (p & Hp & Ep).
      apply (PL.upto_walks_spec _ _ _ (adj_spec _ g) (ewt_within _ g Hg)) in Hp as (j & _ & Hp).
      exists j, p. split; assumption. }
    split.
    - intro Hc. split; [exact (Hwk d Hc) |].
      intros j p d' Hp Hd. destruct (Hle j p d' Hp Hd) as (c & Hc' & Hcd). rewrite Hc in Hc'.
      injection Hc' as <-. exact Hcd.
    - intros ((j & p & Hp & Hd) & Hmin). destruct (Hle j p d Hp Hd) as (c & Hc & Hcd).
      destruct (Hwk c Hc) as (j' & p' & Hp' & Hd'). pose proof (Hmin j' p' c Hp' Hd').
      rewrite Hc. f_equal. lia.
  Qed.
End Shortest.

(** The number of walks. *)
Module Count (V : EqSig) (M : MapSig with Definition key := V.t)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include AlgebraicLaws CountSemiring V M G.
  Import I.

  (** With every edge [1], [walks] at [t] is the number of walks from [s] to
      [t] of [k] edges. *)
  Theorem walks_count {W : Type} (g : G.graph W) k s t ws : G.inv g -> NoDup ws ->
    (forall p, In p ws <-> walk_of (fun _ => 1) g s t k p) ->
    get (walks (fun _ => 1) g k s) t = length ws.
  Proof.
    intros Hg Hd Hws. rewrite (walks_spec _ g Hg k s t ws Hd Hws).
    assert (H1 : forall p, In p ws -> wval (fun _ => 1) g p = 1).
    { intros p Hp. apply Hws in Hp as (l & w & -> & _ & _ & Hw).
      unfold wval, PL.wval. cbn [PL.wl] in Hw |- *. rewrite Hw.
      exact (wfrom_one _ g s l w (fun _ => eq_refl) Hw). }
    clear Hd Hws. induction ws as [| p ws IH]; [reflexivity |].
    cbn [map length]. rewrite PL.sl_cons, (H1 p (or_introl eq_refl)), IH by (intros q Hq; apply H1; right; exact Hq).
    reflexivity.
  Qed.
End Count.
