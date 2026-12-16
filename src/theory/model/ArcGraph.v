(** * The arc-list graph: a reference model

    A graph as three lists, newest first:

    <<
      verts : vertices                   (duplicates allowed)
      arcs  : (u, v) for each edge u -> v (duplicates allowed)
      wts   : (u, v, w) for each weight given to u -> v; the first one counts
    >>

    Every query scans the lists, so the model is slow but evidently right:
    it is the reference that implementations are tested against (see
    test/rocq). Like [AdjGraph], it is an instance of every class of the
    spec, with every law proved; nothing is assumed beyond decidable
    equality on vertices ([DecEq]).

    The invariant [inv] keeps arcs between vertices and weights on arcs, so
    that a removed vertex leaves nothing behind, and a vertex added again
    comes back without its old edges. *)

From   Stdlib Require Import List Bool Setoid.
Import ListNotations.
From   Fungi.spec Require Import Graph GraphCons GraphWeight.

Record arcgraph (V W : Type) := mkg {
  verts : list V;
  arcs  : list (V * V);
  wts   : list (V * V * W)
}.
Arguments mkg {V W}.
Arguments verts {V W}. Arguments arcs {V W}. Arguments wts {V W}.

Section Ops.
  Context {V W : Type} {dec : DecEq V}.
  Implicit Types (g : arcgraph V W) (u v x y : V) (w : W).

  Definition eqb x y : bool := if dec_eq x y then true else false.

  (** [x] is not [v] *)
  Definition keep v x : bool := negb (eqb x v).

  Definition has_vertex g v : bool := if in_dec dec_eq v (verts g) then true else false.

  Definition succs_of g u : list V :=
    nodup dec_eq (map snd (filter (fun a => eqb (fst a) u) (arcs g))).

  Definition preds_of g v : list V :=
    nodup dec_eq (map fst (filter (fun a => eqb (snd a) v) (arcs g))).

  Definition wgt g u v : option W :=
    option_map snd (find (fun t => eqb (fst (fst t)) u && eqb (snd (fst t)) v) (wts g)).

  (** *** Construction *)

  Definition empty : arcgraph V W := mkg [] [] [].

  Definition add_vertex v g : arcgraph V W := mkg (v :: verts g) (arcs g) (wts g).

  Definition add_edge u v g : arcgraph V W :=
    if has_vertex g u && has_vertex g v
    then mkg (verts g) ((u, v) :: arcs g) (wts g) else g.

  Definition add_weight w u v g : arcgraph V W :=
    if has_vertex g u && has_vertex g v
    then mkg (verts g) ((u, v) :: arcs g) ((u, v, w) :: wts g) else g.

  (** *** Removal *)

  Definition remove_vertex v g : arcgraph V W :=
    mkg (filter (keep v) (verts g))
        (filter (fun a => keep v (fst a) && keep v (snd a)) (arcs g))
        (filter (fun t => keep v (fst (fst t)) && keep v (snd (fst t))) (wts g)).

  (** *** The invariant *)

  (** Arcs join vertices, and only arcs have weights. *)
  Definition inv g : Prop :=
    (forall u v, In (u, v) (arcs g) -> In u (verts g) /\ In v (verts g)) /\
    (forall u v w, In (u, v, w) (wts g) -> In (u, v) (arcs g)).
End Ops.

(** ** Instances of the spec *)

#[export] Instance ops {V W : Type} `{DecEq V} : GraphOps V (arcgraph V W) := {
  vertices g := nodup dec_eq (verts g);
  succs      := succs_of
}.
#[export] Instance gwf  {V W : Type} `{DecEq V} : GraphWf (arcgraph V W)        := inv.
#[export] Instance pops {V W : Type} `{DecEq V} : PredOps V (arcgraph V W)      := preds_of.
#[export] Instance wops {V W : Type} `{DecEq V} : Weighted V W (arcgraph V W)   := wgt.
#[export] Instance gcons {V W : Type} `{DecEq V} : GraphCons V (arcgraph V W)   := {
  gc_empty  := empty;
  gc_vertex := add_vertex;
  gc_edge   := add_edge
}.
#[export] Instance wcons {V W : Type} `{DecEq V} : WeightedCons V W (arcgraph V W) := add_weight.
#[export] Instance grem  {V W : Type} `{DecEq V} : GraphRemove V (arcgraph V W)    := remove_vertex.

(** ** Proofs *)

Section Proofs.
  Context {V W : Type} {dec : DecEq V}.
  Implicit Types (g : arcgraph V W) (u v x y : V) (w : W).

  (** *** Basics *)

  Lemma eqb_true x y : eqb x y = true <-> x = y.
  Proof. unfold eqb. destruct (dec_eq x y); split; congruence. Qed.

  Lemma eqb_refl x : eqb x x = true.
  Proof. apply eqb_true. reflexivity. Qed.

  Lemma keep_true v x : keep v x = true <-> x <> v.
  Proof.
    unfold keep. rewrite negb_true_iff. unfold eqb.
    destruct (dec_eq x v); split; intro H; congruence.
  Qed.

  Lemma has_vertex_true g v : has_vertex g v = true <-> In v (verts g).
  Proof. unfold has_vertex. destruct (in_dec dec_eq v (verts g)); split; congruence. Qed.

  (** Lemmas of the form [find p (filter q l)]: [q] keeps every match of [p]. *)
  Lemma find_filter {A : Type} (p q : A -> bool) (l : list A) :
    (forall a, p a = true -> q a = true) -> find p (filter q l) = find p l.
  Proof.
    intro Hpq. induction l as [| a l IH]; [reflexivity |]. cbn.
    destruct (q a) eqn:Hq; cbn; destruct (p a) eqn:Hp; try reflexivity; try exact IH.
    pose proof (Hpq a Hp). congruence.
  Qed.

  (** *** Reading *)

  Lemma vertex_iff g x : vertex g x <-> In x (verts g).
  Proof. unfold vertex. change (In x (nodup dec_eq (verts g)) <-> In x (verts g)). apply nodup_In. Qed.

  Lemma in_succs g x y : In y (succs g x) <-> In (x, y) (arcs g).
  Proof.
    change (In y (nodup dec_eq (map snd (filter (fun a => eqb (fst a) x) (arcs g))))
            <-> In (x, y) (arcs g)).
    rewrite nodup_In, in_map_iff. split.
    - intros [[a b] [E Hin]]. cbn in E. subst b.
      apply filter_In in Hin as [Hin Hf]. cbn in Hf. apply eqb_true in Hf. subst a. exact Hin.
    - intro Hin. exists (x, y). split; [reflexivity |].
      apply filter_In. split; [exact Hin | apply eqb_refl].
  Qed.

  Lemma in_preds g u v : In u (preds g v) <-> In (u, v) (arcs g).
  Proof.
    change (In u (nodup dec_eq (map fst (filter (fun a => eqb (snd a) v) (arcs g))))
            <-> In (u, v) (arcs g)).
    rewrite nodup_In, in_map_iff. split.
    - intros [[a b] [E Hin]]. cbn in E. subst a.
      apply filter_In in Hin as [Hin Hf]. cbn in Hf. apply eqb_true in Hf. subst b. exact Hin.
    - intro Hin. exists (u, v). split; [reflexivity |].
      apply filter_In. split; [exact Hin | apply eqb_refl].
  Qed.

  Lemma edge_iff g x y : edge g x y <-> In x (verts g) /\ In (x, y) (arcs g).
  Proof. unfold edge. rewrite vertex_iff, in_succs. reflexivity. Qed.

  Lemma edge_inv g x y : inv g -> edge g x y <-> In (x, y) (arcs g).
  Proof.
    intros [Ha _]. rewrite edge_iff.
    split; [intros [_ H]; exact H | intro H; split; [exact (proj1 (Ha _ _ H)) | exact H]].
  Qed.

  Lemma wgt_some g u v w : wgt g u v = Some w -> In (u, v, w) (wts g).
  Proof.
    unfold wgt. destruct (find _ (wts g)) as [[[a b] c]|] eqn:Hf; cbn; [| discriminate].
    intro E. injection E as <-.
    apply find_some in Hf as [Hin Hp]. cbn in Hp.
    apply andb_true_iff in Hp as [Ha Hb]. apply eqb_true in Ha, Hb. subst. exact Hin.
  Qed.

  (** *** Construction *)

  Lemma add_edge_cases u v g :
    (In u (verts g) /\ In v (verts g) /\ add_edge u v g = mkg (verts g) ((u, v) :: arcs g) (wts g))
    \/ ((~ In u (verts g) \/ ~ In v (verts g)) /\ add_edge u v g = g).
  Proof.
    unfold add_edge, has_vertex.
    destruct (in_dec dec_eq u (verts g)), (in_dec dec_eq v (verts g)); cbn; auto.
  Qed.

  Lemma add_weight_cases w u v g :
    (In u (verts g) /\ In v (verts g) /\
       add_weight w u v g = mkg (verts g) ((u, v) :: arcs g) ((u, v, w) :: wts g))
    \/ ((~ In u (verts g) \/ ~ In v (verts g)) /\ add_weight w u v g = g).
  Proof.
    unfold add_weight, has_vertex.
    destruct (in_dec dec_eq u (verts g)), (in_dec dec_eq v (verts g)); cbn; auto.
  Qed.

  Lemma inv_empty : inv (empty : arcgraph V W).
  Proof. split; cbn; intros; contradiction. Qed.

  Lemma inv_add_vertex v g : inv g -> inv (add_vertex v g).
  Proof.
    intros [Ha Hw]. split; cbn.
    - intros a b H. destruct (Ha _ _ H). split; right; assumption.
    - exact Hw.
  Qed.

  Lemma inv_add_edge u v g : inv g -> inv (add_edge u v g).
  Proof.
    intros [Ha Hw].
    destruct (add_edge_cases u v g) as [(Hu & Hv & ->) | (_ & ->)]; [| split; assumption].
    split; cbn.
    - intros a b [E | H]; [injection E as <- <-; split; assumption | exact (Ha _ _ H)].
    - intros a b w H. right. exact (Hw _ _ _ H).
  Qed.

  Lemma inv_add_weight w u v g : inv g -> inv (add_weight w u v g).
  Proof.
    intros [Ha Hw].
    destruct (add_weight_cases w u v g) as [(Hu & Hv & ->) | (_ & ->)]; [| split; assumption].
    split; cbn.
    - intros a b [E | H]; [injection E as <- <-; split; assumption | exact (Ha _ _ H)].
    - intros a b w' [E | H]; [injection E as <- <- <-; left; reflexivity |].
      right. exact (Hw _ _ _ H).
  Qed.

  Lemma vertex_add_vertex g v x : vertex (add_vertex v g) x <-> vertex g x \/ x = v.
  Proof.
    rewrite !vertex_iff. cbn. split; [intros [E | H]; [right; symmetry; exact E | left; exact H] |].
    intros [H | E]; [right; exact H | left; symmetry; exact E].
  Qed.

  Lemma edge_add_vertex g v x y : inv g -> edge (add_vertex v g) x y <-> edge g x y.
  Proof.
    intros Hinv. rewrite (edge_inv g x y Hinv), (edge_inv _ x y (inv_add_vertex v g Hinv)).
    reflexivity.
  Qed.

  Lemma vertex_add_edge u v g x : vertex (add_edge u v g) x <-> vertex g x.
  Proof.
    rewrite !vertex_iff.
    destruct (add_edge_cases u v g) as [(_ & _ & ->) | (_ & ->)]; reflexivity.
  Qed.

  Lemma vertex_add_weight w u v g x : vertex (add_weight w u v g) x <-> vertex g x.
  Proof.
    rewrite !vertex_iff.
    destruct (add_weight_cases w u v g) as [(_ & _ & ->) | (_ & ->)]; reflexivity.
  Qed.

  Lemma edge_add_edge u v g x y :
    edge (add_edge u v g) x y <-> edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v).
  Proof.
    rewrite !vertex_iff.
    destruct (add_edge_cases u v g) as [(Hu & Hv & ->) | (Hn & ->)]; rewrite !edge_iff; cbn.
    - split.
      + intros [Hx [E | H]]; [injection E as -> ->; right; auto | left; auto].
      + intros [[Hx H] | (-> & -> & Hu' & Hv')]; [split; [exact Hx | right; exact H] |].
        split; [exact Hu' | left; reflexivity].
    - split; [intro H; left; exact H |].
      intros [H | (-> & -> & Hu & Hv)]; [exact H | destruct Hn; contradiction].
  Qed.

  Lemma edge_add_weight w u v g x y :
    edge (add_weight w u v g) x y <-> edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v).
  Proof.
    rewrite !vertex_iff.
    destruct (add_weight_cases w u v g) as [(Hu & Hv & ->) | (Hn & ->)]; rewrite !edge_iff; cbn.
    - split.
      + intros [Hx [E | H]]; [injection E as -> ->; right; auto | left; auto].
      + intros [[Hx H] | (-> & -> & Hu' & Hv')]; [split; [exact Hx | right; exact H] |].
        split; [exact Hu' | left; reflexivity].
    - split; [intro H; left; exact H |].
      intros [H | (-> & -> & Hu & Hv)]; [exact H | destruct Hn; contradiction].
  Qed.

  Lemma wgt_add_edge u v g x y : wgt (add_edge u v g) x y = wgt g x y.
  Proof. destruct (add_edge_cases u v g) as [(_ & _ & ->) | (_ & ->)]; reflexivity. Qed.

  Lemma wgt_add_weight_same w u v g :
    vertex g u -> vertex g v -> wgt (add_weight w u v g) u v = Some w.
  Proof.
    rewrite !vertex_iff. intros Hu Hv.
    destruct (add_weight_cases w u v g) as [(_ & _ & ->) | ([Hn | Hn] & _)];
      [| contradiction | contradiction].
    unfold wgt. cbn -[eqb]. rewrite !eqb_refl. reflexivity.
  Qed.

  Lemma wgt_add_weight_other w u v g x y :
    ~ (x = u /\ y = v /\ vertex g u /\ vertex g v) ->
    wgt (add_weight w u v g) x y = wgt g x y.
  Proof.
    rewrite !vertex_iff. intro Hn.
    destruct (add_weight_cases w u v g) as [(Hu & Hv & ->) | (_ & ->)]; [| reflexivity].
    unfold wgt. cbn -[eqb].
    destruct (eqb u x) eqn:Ex, (eqb v y) eqn:Ey; cbn -[eqb]; try reflexivity.
    apply eqb_true in Ex, Ey. subst. exfalso. apply Hn. auto.
  Qed.

  (** *** Removal *)

  Lemma inv_remove_vertex v g : inv g -> inv (remove_vertex v g).
  Proof.
    intros [Ha Hw]. split; cbn.
    - intros a b H. apply filter_In in H as [H Hk]. cbn in Hk.
      apply andb_true_iff in Hk as [Ka Kb]. destruct (Ha _ _ H).
      rewrite !filter_In. auto.
    - intros a b w H. apply filter_In in H as [H Hk]. cbn in Hk.
      apply andb_true_iff in Hk as [Ka Kb].
      apply filter_In. cbn. rewrite Ka, Kb. split; [exact (Hw _ _ _ H) | reflexivity].
  Qed.

  Lemma vertex_remove_vertex v g x : vertex (remove_vertex v g) x <-> vertex g x /\ x <> v.
  Proof. rewrite !vertex_iff. cbn. rewrite filter_In, keep_true. reflexivity. Qed.

  Lemma edge_remove_vertex v g x y :
    edge (remove_vertex v g) x y <-> edge g x y /\ x <> v /\ y <> v.
  Proof.
    rewrite !edge_iff. cbn. rewrite !filter_In. cbn.
    rewrite andb_true_iff, !keep_true. tauto.
  Qed.

  Lemma wgt_remove_vertex_other v g x y :
    x <> v -> y <> v -> wgt (remove_vertex v g) x y = wgt g x y.
  Proof.
    intros Hx Hy. unfold wgt. cbn -[eqb keep]. rewrite find_filter; [reflexivity |].
    intros [[a b] c] Hp. cbn in Hp |- *.
    apply andb_true_iff in Hp as [Ha Hb]. apply eqb_true in Ha, Hb. subst.
    apply andb_true_iff. rewrite !keep_true. auto.
  Qed.
End Proofs.

(** ** The laws *)

#[export] Instance laws {V W : Type} `{DecEq V} : GraphLaws V (arcgraph V W).
Proof.
  constructor.
  - intros g _. apply NoDup_nodup.
  - intros g u _ _. apply NoDup_nodup.
  - intros g u v [Ha _] _ Hin. apply in_succs in Hin. apply vertex_iff. exact (proj2 (Ha _ _ Hin)).
Qed.

#[export] Instance pred_laws {V W : Type} `{DecEq V} : PredLaws V (arcgraph V W).
Proof.
  constructor.
  - intros g v _ _. apply NoDup_nodup.
  - intros g u v Hinv _. rewrite in_preds, edge_inv by exact Hinv. reflexivity.
Qed.

#[export] Instance weighted_laws {V W : Type} `{DecEq V} : WeightedLaws V W (arcgraph V W).
Proof.
  constructor. intros g u v w Hinv Hw. apply edge_inv; [exact Hinv |].
  exact (proj2 Hinv _ _ _ (wgt_some g u v w Hw)).
Qed.

#[export] Instance cons_laws {V W : Type} `{DecEq V} : GraphConsLaws V (arcgraph V W).
Proof.
  constructor.
  - exact inv_empty.
  - intros g v. exact (inv_add_vertex v g).
  - intros g u v. exact (inv_add_edge u v g).
  - intros v. change (~ vertex (empty : arcgraph V W) v). rewrite vertex_iff. cbn. tauto.
  - intros g v x _. exact (vertex_add_vertex g v x).
  - intros g v x y Hinv. exact (edge_add_vertex g v x y Hinv).
  - intros g u v x _. exact (vertex_add_edge u v g x).
  - intros g u v x y _. exact (edge_add_edge u v g x y).
Qed.

#[export] Instance weighted_cons_laws {V W : Type} `{DecEq V} : WeightedConsLaws V W (arcgraph V W).
Proof.
  constructor.
  - intros g w u v. exact (inv_add_weight w u v g).
  - intros g w u v x _. exact (vertex_add_weight w u v g x).
  - intros g w u v x y _. exact (edge_add_weight w u v g x y).
  - intros g w u v _. exact (wgt_add_weight_same w u v g).
  - intros g w u v x y _. exact (wgt_add_weight_other w u v g x y).
  - intros g v x y _. reflexivity.
  - intros g u v x y _. exact (wgt_add_edge u v g x y).
Qed.

#[export] Instance remove_laws {V W : Type} `{DecEq V} : GraphRemoveLaws V (arcgraph V W).
Proof.
  constructor.
  - intros g v. exact (inv_remove_vertex v g).
  - intros g v x _. exact (vertex_remove_vertex v g x).
  - intros g v x y _. exact (edge_remove_vertex v g x y).
Qed.

#[export] Instance weighted_remove_laws {V W : Type} `{DecEq V} :
  WeightedRemoveLaws V W (arcgraph V W).
Proof.
  constructor. intros g v x y _ Hx Hy. exact (wgt_remove_vertex_other v g x y Hx Hy).
Qed.

(** ** For extraction: a functor over the vertex type

    The operations above take vertex equality as an argument ([DecEq]).
    [Make] fixes it once, from a boolean [equal], so the OCaml side reads
    like [Adjgraph]: OCaml's [String], [Int], ... match [EqSig] as they
    are, and [Arcgraph.Make (String)] is a arcgraph of strings. *)

Module Type EqSig.
  Parameter t     : Type.
  Parameter equal : t -> t -> bool.

  Axiom equal_spec : forall x y, equal x y = true <-> x = y.
End EqSig.

Module Make (K : EqSig).
  Definition eq_dec (x y : K.t) : {x = y} + {x <> y} :=
    match K.equal x y as b return K.equal x y = b -> _ with
    | true  => fun H => left (proj1 (K.equal_spec x y) H)
    | false => fun H => right (fun E => diff_false_true
                                 (eq_trans (eq_sym H) (proj2 (K.equal_spec x y) E)))
    end eq_refl.

  #[export] Instance deceq : DecEq K.t := eq_dec.

  (** Each operation refers to the definition above it of the same name. *)
  Definition graph (W : Type) : Type := arcgraph K.t W.

  Definition empty         {W} : graph W                       := empty.
  Definition add_vertex    {W} : K.t -> graph W -> graph W      := add_vertex.
  Definition add_edge      {W} : K.t -> K.t -> graph W -> graph W := add_edge.
  Definition add_weight    {W} : W -> K.t -> K.t -> graph W -> graph W := add_weight.
  Definition remove_vertex {W} : K.t -> graph W -> graph W       := remove_vertex.

  Definition has_vertex {W} (g : graph W) (v : K.t) : bool       := has_vertex g v.
  Definition vertices_of{W} (g : graph W) : list K.t             := vertices g.
  Definition succs_of   {W} (g : graph W) (u : K.t) : list K.t   := succs g u.
  Definition preds_of   {W} (g : graph W) (v : K.t) : list K.t   := preds g v.
  Definition weight_of  {W} (g : graph W) (u v : K.t) : option W := weight g u v.
  Definition edges_of   {W} (g : graph W) : list (K.t * K.t)     := edges g.
  Definition wedges_of  {W} (g : graph W) : list (K.t * K.t * W) := wedges g.
End Make.
