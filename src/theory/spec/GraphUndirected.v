(** * Undirected graphs

    An undirected graph is a directed one whose edge relation is symmetric:
    the undirected edge [u - v] is the pair of arcs [u -> v] and [v -> u].
    So undirected graphs need no new representation, only:

    - [undirected g] / [wundirected g]: [g] is symmetric (and so are its
      weights);
    - [Undirected] / [WeightedUndirected]: representations in which every
      well-formed graph is symmetric;
    - [gc_uedge] / [gc_uweight]: undirected constructions, defined from
      [gc_edge] / [gc_weight] for every representation, with laws (proved
      from the directed ones) that they keep a graph undirected;
    - [gr_uedge]: undirected edge removal, from [gr_edge] in the same way;
    - [ugc_run]: undirected construction scripts;
    - [uedges]: the edges, each listed once rather than as two arcs;
    - [ugraph G]: the undirected graphs of a lawful representation [G], a
      representation of its own, and an instance of [Undirected]. UGraph.v
      (src/theory/model) makes a module of it, for extraction.

    Undirected construction has laws of its own: [gc_uedge] adds two arcs,
    so it does not satisfy [edge_gc_edge], and [ugraph G] is deliberately
    not an instance of [GraphCons]: theorems about directed construction
    must not apply to it. Nor, for the same reason, of [GraphRemoveEdge]. *)

From Stdlib Require Import List Setoid.
From Stdlib Require FinFun.
Import ListNotations.
From Fungi.spec Require Export Graph GraphCons GraphWeight GraphEquiv.

(** ** Symmetry *)

Section Sym.
  Context {V G : Type} `{GraphOps V G}.

  (** Every edge goes both ways. *)
  Definition undirected (g : G) : Prop := forall u v, edge g u v -> edge g v u.

  Lemma undirected_iff (g : G) : undirected g -> forall u v, edge g u v <-> edge g v u.
  Proof. intros Hs u v. split; apply Hs. Qed.
End Sym.

Section WSym.
  Context {V W G : Type} `{GraphOps V G} `{Weighted V W G}.

  (** Every edge goes both ways, with the same weight. *)
  Definition wundirected (g : G) : Prop :=
    undirected g /\ forall u v, weight g u v = weight g v u.
End WSym.

(** ** Undirected representations *)

(** Every well-formed graph is symmetric: a representation that stores
    undirected edges (e.g. unordered pairs). The directed models are not
    instances; [ugraph G] makes one of each. *)
Class Undirected (V G : Type) `{GraphOps V G} `{GraphWf G} : Prop :=
  edge_sym : forall (g : G) u v, wf g -> edge g u v -> edge g v u.

Class WeightedUndirected (V W G : Type) `{GraphOps V G} `{GraphWf G} `{Weighted V W G} : Prop :=
  weight_sym : forall (g : G) u v, wf g -> weight g u v = weight g v u.

Lemma undirected_wf {V G : Type} `{Undirected V G} (g : G) : wf g -> undirected g.
Proof. intros Hwf u v. apply edge_sym, Hwf. Qed.

(** ** Undirected construction, in any representation *)

Definition gc_uedge {V G : Type} `{GraphCons V G} (u v : V) (g : G) : G :=
  gc_edge v u (gc_edge u v g).

Definition gc_uweight {V W G : Type} `{WeightedCons V W G} (w : W) (u v : V) (g : G) : G :=
  gc_weight w v u (gc_weight w u v g).

Section UConsLaws.
  Context {V G : Type} `{GraphConsLaws V G}.

  Lemma wf_gc_uedge (g : G) u v : wf g -> wf (gc_uedge u v g).
  Proof. intro Hwf. apply wf_gc_edge, wf_gc_edge, Hwf. Qed.

  Lemma vertex_gc_uedge (g : G) u v x : wf g -> vertex (gc_uedge u v g) x <-> vertex g x.
  Proof.
    intro Hwf. unfold gc_uedge.
    rewrite (vertex_gc_edge _ v u x (wf_gc_edge _ u v Hwf)), (vertex_gc_edge _ u v x Hwf).
    reflexivity.
  Qed.

  (** [u - v] adds both arcs, if both ends are vertices. *)
  Lemma edge_gc_uedge (g : G) u v x y : wf g ->
    edge (gc_uedge u v g) x y <->
    edge g x y \/ ((x = u /\ y = v \/ x = v /\ y = u) /\ vertex g u /\ vertex g v).
  Proof.
    intro Hwf. unfold gc_uedge.
    rewrite (edge_gc_edge _ v u x y (wf_gc_edge _ u v Hwf)), (edge_gc_edge _ u v x y Hwf),
            (vertex_gc_edge _ u v v Hwf), (vertex_gc_edge _ u v u Hwf).
    tauto.
  Qed.

  Lemma undirected_gc_empty : undirected (gc_empty : G).
  Proof. intros u v [Hu _]. exfalso. exact (vertex_gc_empty _ Hu). Qed.

  Lemma undirected_gc_vertex (g : G) v : wf g -> undirected g -> undirected (gc_vertex v g).
  Proof.
    intros Hwf Hs x y He. apply (edge_gc_vertex _ v _ _ Hwf) in He.
    apply (edge_gc_vertex _ v _ _ Hwf). apply Hs, He.
  Qed.

  Lemma undirected_gc_uedge (g : G) u v : wf g -> undirected g -> undirected (gc_uedge u v g).
  Proof.
    intros Hwf Hs x y He. apply (edge_gc_uedge _ u v _ _ Hwf) in He.
    apply (edge_gc_uedge _ u v _ _ Hwf).
    destruct He as [He | [Hxy Huv]]; [left; apply Hs, He | right; split; [tauto | exact Huv]].
  Qed.

  (** A directed edge breaks symmetry: see Counterexamples.v. *)
End UConsLaws.

Section URemoveLaws.
  Context {V G : Type} `{GraphRemoveLaws V G}.

  Lemma undirected_gr_vertex (g : G) v : wf g -> undirected g -> undirected (gr_vertex v g).
  Proof.
    intros Hwf Hs x y He. apply (edge_gr_vertex _ v _ _ Hwf) in He.
    apply (edge_gr_vertex _ v _ _ Hwf). destruct He as (He & Hx & Hy).
    split; [apply Hs, He | split; assumption].
  Qed.
End URemoveLaws.

(** Removes the undirected edge [u - v]: both arcs. *)
Definition gr_uedge {V G : Type} `{GraphRemoveEdge V G} (u v : V) (g : G) : G :=
  gr_edge v u (gr_edge u v g).

Section URemoveEdgeLaws.
  Context {V G : Type} `{GraphRemoveEdgeLaws V G}.

  Lemma wf_gr_uedge (g : G) u v : wf g -> wf (gr_uedge u v g).
  Proof. intro Hwf. apply wf_gr_edge, wf_gr_edge, Hwf. Qed.

  Lemma vertex_gr_uedge (g : G) u v x : wf g -> vertex (gr_uedge u v g) x <-> vertex g x.
  Proof.
    intro Hwf. unfold gr_uedge.
    rewrite (vertex_gr_edge _ v u x (wf_gr_edge _ u v Hwf)). apply vertex_gr_edge, Hwf.
  Qed.

  Lemma edge_gr_uedge (g : G) u v x y : wf g ->
    edge (gr_uedge u v g) x y <-> edge g x y /\ ~ (x = u /\ y = v \/ x = v /\ y = u).
  Proof.
    intro Hwf. unfold gr_uedge.
    rewrite (edge_gr_edge _ v u x y (wf_gr_edge _ u v Hwf)), (edge_gr_edge _ u v x y Hwf).
    tauto.
  Qed.

  (** [gr_edge] alone breaks symmetry: see Counterexamples.v. *)
  Lemma undirected_gr_uedge (g : G) u v : wf g -> undirected g -> undirected (gr_uedge u v g).
  Proof.
    intros Hwf Hs x y He. apply (edge_gr_uedge _ u v _ _ Hwf) in He.
    apply (edge_gr_uedge _ u v _ _ Hwf). destruct He as [He Hn].
    split; [apply Hs, He | tauto].
  Qed.
End URemoveEdgeLaws.

Section UPreds.
  Context {V G : Type} `{PredLaws V G}.

  (** In an undirected graph, predecessors and successors coincide. *)
  Lemma preds_succs (g : G) u v :
    wf g -> undirected g -> vertex g v -> In u (preds g v) <-> In u (succs g v).
  Proof.
    intros Hwf Hs Hv. rewrite (preds_spec g u v Hwf Hv). split.
    - intro He. exact (proj2 (Hs _ _ He)).
    - intro Hin. apply Hs. exact (conj Hv Hin).
  Qed.
End UPreds.

(** ** Undirected scripts *)

Definition ugc_step {V G : Type} `{GraphCons V G} (g : G) (o : gc_op V) : G :=
  match o with
  | GcVertex v => gc_vertex v g
  | GcEdge u v => gc_uedge u v g
  end.

(** Like [gc_run], with every [GcEdge] undirected. *)
Definition ugc_run {V G : Type} `{GraphCons V G} (ops : list (gc_op V)) : G :=
  fold_left ugc_step ops gc_empty.

(** The directed script that [ugc_run] runs: each edge, then its reverse. *)
Fixpoint uexpand {V : Type} (ops : list (gc_op V)) : list (gc_op V) :=
  match ops with
  | []               => []
  | GcVertex v :: ops => GcVertex v :: uexpand ops
  | GcEdge u v :: ops => GcEdge u v :: GcEdge v u :: uexpand ops
  end.

Lemma ugc_steps_expand {V G : Type} `{GraphCons V G} (ops : list (gc_op V)) (g : G) :
  fold_left ugc_step ops g = fold_left gc_step (uexpand ops) g.
Proof. revert g. induction ops as [| [v | u v] ops IH]; intro g; [reflexivity | apply IH | apply IH]. Qed.

Lemma ugc_run_expand {V G : Type} `{GraphCons V G} (ops : list (gc_op V)) :
  (ugc_run ops : G) = gc_run (uexpand ops).
Proof. apply ugc_steps_expand. Qed.

Section UScriptLaws.
  Context {V G : Type} `{GraphConsLaws V G}.

  Lemma wf_ugc_run ops : wf (ugc_run ops : G).
  Proof. rewrite ugc_run_expand. apply wf_gc_run. Qed.

  Lemma undirected_ugc_steps ops (g : G) :
    wf g -> undirected g -> undirected (fold_left ugc_step ops g).
  Proof.
    revert g. induction ops as [| [v | u v] ops IH]; intros g Hwf Hs; cbn [fold_left ugc_step];
      [exact Hs | apply IH | apply IH].
    - apply wf_gc_vertex, Hwf.
    - apply undirected_gc_vertex; assumption.
    - apply wf_gc_uedge, Hwf.
    - apply undirected_gc_uedge; assumption.
  Qed.

  (** Every graph an undirected script builds is undirected. *)
  Theorem undirected_ugc_run ops : undirected (ugc_run ops : G).
  Proof. apply undirected_ugc_steps; [apply wf_gc_empty | apply undirected_gc_empty]. Qed.
End UScriptLaws.

(** The same undirected script builds equivalent graphs in any two
    representations. *)
Theorem gequiv_ugc_run {V G1 G2 : Type}
        `{L1 : GraphConsLaws V G1} `{L2 : GraphConsLaws V G2} (ops : list (gc_op V)) :
  gequiv (ugc_run ops : G1) (ugc_run ops : G2).
Proof.
  rewrite (ugc_run_expand (G := G1)), (ugc_run_expand (G := G2)). apply gequiv_gc_run.
Qed.

(** ** Weights *)

Section UWeightLaws.
  Context {V W G : Type} {dec : DecEq V}
          `{GraphOps V G} `{GraphWf G} `{Weighted V W G}
          `{GraphCons V G} `{WeightedCons V W G} `{GraphRemove V G} `{GraphRemoveEdge V G}
          `{!WeightedLaws V W G} `{!GraphConsLaws V G} `{!WeightedConsLaws V W G}
          `{!GraphRemoveLaws V G} `{!WeightedRemoveLaws V W G}
          `{!GraphRemoveEdgeLaws V G} `{!WeightedRemoveEdgeLaws V W G}.

  Lemma vertex_gc_uweight (g : G) w u v x : wf g -> vertex (gc_uweight w u v g) x <-> vertex g x.
  Proof.
    intro Hwf. unfold gc_uweight.
    rewrite (vertex_gc_weight _ w v u x (wf_gc_weight _ w u v Hwf)), (vertex_gc_weight _ w u v x Hwf).
    reflexivity.
  Qed.

  Lemma edge_gc_uweight (g : G) w u v x y : wf g ->
    edge (gc_uweight w u v g) x y <->
    edge g x y \/ ((x = u /\ y = v \/ x = v /\ y = u) /\ vertex g u /\ vertex g v).
  Proof.
    intro Hwf. unfold gc_uweight.
    rewrite (edge_gc_weight _ w v u x y (wf_gc_weight _ w u v Hwf)), (edge_gc_weight _ w u v x y Hwf),
            (vertex_gc_weight _ w u v v Hwf), (vertex_gc_weight _ w u v u Hwf).
    tauto.
  Qed.

  (** [x -> y] is one of the arcs [gc_uweight w u v] weighs. *)
  Definition uw_hit (g : G) u v x y : Prop :=
    (x = u /\ y = v \/ x = v /\ y = u) /\ vertex g u /\ vertex g v.

  Lemma uw_hit_sym (g : G) u v x y : uw_hit g u v x y -> uw_hit g u v y x.
  Proof. unfold uw_hit. tauto. Qed.

  Lemma uw_hit_dec (g : G) u v x y : {uw_hit g u v x y} + {~ uw_hit g u v x y}.
  Proof.
    unfold uw_hit, vertex.
    destruct (dec_eq x u), (dec_eq y v), (dec_eq x v), (dec_eq y u),
             (in_dec dec_eq u (vertices g)), (in_dec dec_eq v (vertices g));
      first [left; tauto | right; tauto].
  Qed.

  (** Both arcs get the weight... *)
  Lemma weight_gc_uweight_hit (g : G) w u v x y :
    wf g -> uw_hit g u v x y -> weight (gc_uweight w u v g) x y = Some w.
  Proof.
    intros Hwf (Hxy & Hu & Hv). unfold gc_uweight.
    pose proof (wf_gc_weight _ w u v Hwf) as W1.
    assert (Hu1 : vertex (gc_weight w u v g) u) by (apply vertex_gc_weight; assumption).
    assert (Hv1 : vertex (gc_weight w u v g) v) by (apply vertex_gc_weight; assumption).
    destruct Hxy as [[-> ->] | [-> ->]].
    - destruct (dec_eq u v) as [<- | Hne].
      + exact (weight_gc_weight _ w u u W1 Hu1 Hu1).
      + rewrite (weight_gc_weight_other _ w v u u v W1) by (intros (E & _); exact (Hne E)).
        exact (weight_gc_weight _ w u v Hwf Hu Hv).
    - exact (weight_gc_weight _ w v u W1 Hv1 Hu1).
  Qed.

  (** ...and every other weight is kept. *)
  Lemma weight_gc_uweight_miss (g : G) w u v x y :
    wf g -> ~ uw_hit g u v x y -> weight (gc_uweight w u v g) x y = weight g x y.
  Proof.
    intros Hwf Hn. unfold gc_uweight. pose proof (wf_gc_weight _ w u v Hwf) as W1.
    rewrite (weight_gc_weight_other _ w v u x y W1).
    - apply weight_gc_weight_other; [exact Hwf |].
      intros (Ex & Ey & Hu & Hv). apply Hn. unfold uw_hit. tauto.
    - intros (Ex & Ey & Hv & Hu).
      apply (vertex_gc_weight _ w u v _ Hwf) in Hu. apply (vertex_gc_weight _ w u v _ Hwf) in Hv.
      apply Hn. unfold uw_hit. tauto.
  Qed.

  Lemma weight_gc_uedge (g : G) u v x y : wf g -> weight (gc_uedge u v g) x y = weight g x y.
  Proof.
    intro Hwf. unfold gc_uedge.
    rewrite (weight_gc_edge _ v u x y (wf_gc_edge _ u v Hwf)). apply weight_gc_edge, Hwf.
  Qed.

  Lemma undirected_gc_uweight (g : G) w u v : wf g -> undirected g -> undirected (gc_uweight w u v g).
  Proof.
    intros Hwf Hs x y He. apply (edge_gc_uweight _ w u v _ _ Hwf) in He.
    apply (edge_gc_uweight _ w u v _ _ Hwf).
    destruct He as [He | [Hxy Huv]]; [left; apply Hs, He | right; split; [tauto | exact Huv]].
  Qed.

  (** *** Constructions keep weights symmetric *)

  Lemma wundirected_gc_empty : wundirected (gc_empty : G).
  Proof.
    split; [apply undirected_gc_empty |].
    intros u v. rewrite (weight_gc_empty u v), (weight_gc_empty v u). reflexivity.
  Qed.

  Lemma wundirected_gc_vertex (g : G) v : wf g -> wundirected g -> wundirected (gc_vertex v g).
  Proof.
    intros Hwf [Hs Hws]. split; [apply undirected_gc_vertex; assumption |].
    intros x y. rewrite (weight_gc_vertex _ v x y Hwf), (weight_gc_vertex _ v y x Hwf). apply Hws.
  Qed.

  Lemma wundirected_gc_uedge (g : G) u v : wf g -> wundirected g -> wundirected (gc_uedge u v g).
  Proof.
    intros Hwf [Hs Hws]. split; [apply undirected_gc_uedge; assumption |].
    intros x y. rewrite (weight_gc_uedge _ u v x y Hwf), (weight_gc_uedge _ u v y x Hwf). apply Hws.
  Qed.

  Lemma wundirected_gc_uweight (g : G) w u v :
    wf g -> wundirected g -> wundirected (gc_uweight w u v g).
  Proof.
    intros Hwf [Hs Hws]. split; [apply undirected_gc_uweight; assumption |].
    intros x y. destruct (uw_hit_dec g u v x y) as [Hh | Hn].
    - rewrite (weight_gc_uweight_hit _ w u v x y Hwf Hh),
              (weight_gc_uweight_hit _ w u v y x Hwf (uw_hit_sym _ _ _ _ _ Hh)).
      reflexivity.
    - rewrite (weight_gc_uweight_miss _ w u v x y Hwf Hn),
              (weight_gc_uweight_miss _ w u v y x Hwf (fun Hh => Hn (uw_hit_sym _ _ _ _ _ Hh))).
      apply Hws.
  Qed.

  Lemma wundirected_gr_vertex (g : G) v : wf g -> wundirected g -> wundirected (gr_vertex v g).
  Proof.
    intros Hwf [Hs Hws]. split; [apply undirected_gr_vertex; assumption |].
    intros x y. destruct (dec_eq x v) as [Ex | Nx]; [| destruct (dec_eq y v) as [Ey | Ny]].
    - rewrite (weight_gr_vertex_removed g v x y Hwf (or_introl Ex)),
              (weight_gr_vertex_removed g v y x Hwf (or_intror Ex)).
      reflexivity.
    - rewrite (weight_gr_vertex_removed g v x y Hwf (or_intror Ey)),
              (weight_gr_vertex_removed g v y x Hwf (or_introl Ey)).
      reflexivity.
    - rewrite (weight_gr_vertex g v x y Hwf Nx Ny), (weight_gr_vertex g v y x Hwf Ny Nx). apply Hws.
  Qed.

  (** Both arcs lose their weight, and every other weight is kept. *)
  Lemma weight_gr_uedge_removed (g : G) u v x y :
    wf g -> x = u /\ y = v \/ x = v /\ y = u -> weight (gr_uedge u v g) x y = None.
  Proof.
    intros Hwf Hxy. destruct (weight (gr_uedge u v g) x y) as [w|] eqn:Hw; [| reflexivity].
    exfalso. apply weight_edge in Hw; [| apply wf_gr_uedge, Hwf].
    apply (edge_gr_uedge _ u v _ _ Hwf) in Hw. exact (proj2 Hw Hxy).
  Qed.

  Lemma weight_gr_uedge (g : G) u v x y :
    wf g -> ~ (x = u /\ y = v \/ x = v /\ y = u) ->
    weight (gr_uedge u v g) x y = weight g x y.
  Proof.
    intros Hwf Hn. unfold gr_uedge.
    rewrite (weight_gr_edge _ v u x y (wf_gr_edge _ u v Hwf)) by tauto.
    apply weight_gr_edge; [exact Hwf | tauto].
  Qed.

  Lemma wundirected_gr_uedge (g : G) u v :
    wf g -> wundirected g -> wundirected (gr_uedge u v g).
  Proof.
    intros Hwf [Hs Hws]. split; [apply undirected_gr_uedge; assumption |].
    intros x y.
    assert (D : {x = u /\ y = v \/ x = v /\ y = u} + {~ (x = u /\ y = v \/ x = v /\ y = u)}).
    { destruct (dec_eq x u), (dec_eq y v), (dec_eq x v), (dec_eq y u);
        first [left; tauto | right; tauto]. }
    destruct D as [Hh | Hn].
    - rewrite (weight_gr_uedge_removed g u v x y Hwf Hh),
              (weight_gr_uedge_removed g u v y x Hwf) by tauto.
      reflexivity.
    - rewrite (weight_gr_uedge g u v x y Hwf Hn), (weight_gr_uedge g u v y x Hwf) by tauto.
      apply Hws.
  Qed.
End UWeightLaws.

(** ** Listing each undirected edge once

    [edges] lists both arcs of every edge. [uedges] lists one: it takes the
    vertices in turn, lists the edges at each, and removes it, so that none
    of them is listed again from its other end. *)

Fixpoint uedges_from {V G : Type} `{GraphOps V G} `{GraphRemove V G} (vs : list V) (g : G)
  : list (V * V) :=
  match vs with
  | []      => []
  | u :: vs => map (fun v => (u, v)) (succs g u) ++ uedges_from vs (gr_vertex u g)
  end.

Definition uedges {V G : Type} `{GraphOps V G} `{GraphRemove V G} (g : G) : list (V * V) :=
  uedges_from (vertices g) g.

Section UEdges.
  Context {V G : Type} {dec : DecEq V} `{GraphOps V G} `{GraphWf G} `{GraphRemove V G}
          `{!GraphLaws V G} `{!GraphRemoveLaws V G}.

  (** [vs] lists the vertices of [g], each once. *)
  Definition covers (g : G) (vs : list V) : Prop := NoDup vs /\ forall x, vertex g x <-> In x vs.

  Lemma covers_vertices (g : G) : wf g -> covers g (vertices g).
  Proof. intro Hwf. split; [exact (vertices_nodup g Hwf) | intro x; reflexivity]. Qed.

  Lemma covers_step (g : G) u vs : wf g -> covers g (u :: vs) -> covers (gr_vertex u g) vs.
  Proof.
    intros Hwf [Hn Hv]. apply NoDup_cons_iff in Hn as [Hu Hn]. split; [exact Hn |].
    intro x. rewrite (vertex_gr_vertex g u x Hwf), Hv. cbn. split.
    - intros [[E | Hin] Hx]; [congruence | exact Hin].
    - intro Hin. split; [right; exact Hin | intros ->; contradiction].
  Qed.

  (** The edges listed at [u], while [u] is still there. *)
  Lemma in_uedges_at (g : G) u vs x y : covers g (u :: vs) ->
    In (x, y) (map (fun v => (u, v)) (succs g u)) <-> x = u /\ edge g u y.
  Proof.
    intros [_ Hv]. rewrite in_map_iff. split.
    - intros [b [E Hb]]. injection E as <- <-. split; [reflexivity |].
      split; [apply Hv; left; reflexivity | exact Hb].
    - intros [-> [_ Hy]]. exists y. split; [reflexivity | exact Hy].
  Qed.

  Lemma in_uedges_from vs : forall (g : G) x y, wf g -> undirected g -> covers g vs ->
    edge g x y <-> In (x, y) (uedges_from vs g) \/ In (y, x) (uedges_from vs g).
  Proof.
    induction vs as [| u vs IH]; intros g x y Hwf Hs Hc.
    - cbn. split; [intros [Hx _]; apply Hc in Hx; destruct Hx | tauto].
    - pose proof (IH (gr_vertex u g) x y (wf_gr_vertex g u Hwf)
                     (undirected_gr_vertex g u Hwf Hs) (covers_step g u vs Hwf Hc)) as E.
      rewrite (edge_gr_vertex g u x y Hwf) in E.
      cbn [uedges_from]. rewrite !in_app_iff, !(in_uedges_at g u vs) by exact Hc.
      pose proof (Hs x y) as Sxy. pose proof (Hs y x) as Syx.
      destruct (dec_eq x u) as [-> | Nx]; [| destruct (dec_eq y u) as [-> | Ny]].
      + split; [tauto |]. intros [[[_ He] | He] | [[-> He] | He]]; tauto.
      + split; [tauto |]. intros [[[-> He] | He] | [[_ He] | He]]; tauto.
      + tauto.
  Qed.

  (** What is listed after [u] does not touch it. *)
  Lemma uedges_from_avoid (g : G) u vs x y : wf g -> undirected g -> covers g (u :: vs) ->
    In (x, y) (uedges_from vs (gr_vertex u g)) -> x <> u /\ y <> u.
  Proof.
    intros Hwf Hs Hc Hin.
    apply (edge_gr_vertex g u x y Hwf).
    apply (in_uedges_from vs (gr_vertex u g) x y (wf_gr_vertex g u Hwf)
             (undirected_gr_vertex g u Hwf Hs) (covers_step g u vs Hwf Hc)).
    left. exact Hin.
  Qed.

  Lemma uedges_from_once vs : forall (g : G) x y, wf g -> undirected g -> covers g vs ->
    In (x, y) (uedges_from vs g) -> In (y, x) (uedges_from vs g) -> x = y.
  Proof.
    induction vs as [| u vs IH]; intros g x y Hwf Hs Hc; cbn [uedges_from]; [contradiction |].
    rewrite !in_app_iff, !(in_uedges_at g u vs) by exact Hc.
    intros [[-> _] | Hxy] [[-> _] | Hyx].
    - reflexivity.
    - destruct (uedges_from_avoid g u vs _ _ Hwf Hs Hc Hyx) as [_ E]. contradiction.
    - destruct (uedges_from_avoid g u vs _ _ Hwf Hs Hc Hxy) as [_ E]. contradiction.
    - exact (IH _ x y (wf_gr_vertex g u Hwf) (undirected_gr_vertex g u Hwf Hs)
                (covers_step g u vs Hwf Hc) Hxy Hyx).
  Qed.

  Lemma uedges_from_nodup vs : forall g : G, wf g -> undirected g -> covers g vs ->
    NoDup (uedges_from vs g).
  Proof.
    induction vs as [| u vs IH]; intros g Hwf Hs Hc; cbn [uedges_from]; [constructor |].
    apply NoDup_app.
    - apply FinFun.Injective_map_NoDup; [intros a b E; injection E as ->; reflexivity |].
      apply (succs_nodup g u Hwf). apply Hc. left. reflexivity.
    - exact (IH _ (wf_gr_vertex g u Hwf) (undirected_gr_vertex g u Hwf Hs)
                (covers_step g u vs Hwf Hc)).
    - intros [x y] Hat Hrest. apply (in_uedges_at g u vs x y Hc) in Hat as [-> _].
      destruct (uedges_from_avoid g u vs _ _ Hwf Hs Hc Hrest) as [E _]. contradiction.
  Qed.

  (** Every edge is listed, in one direction or the other... *)
  Theorem in_uedges (g : G) x y : wf g -> undirected g ->
    edge g x y <-> In (x, y) (uedges g) \/ In (y, x) (uedges g).
  Proof. intros Hwf Hs. apply in_uedges_from; [exact Hwf | exact Hs | apply covers_vertices, Hwf]. Qed.

  (** ...but not in both, unless it joins a vertex to itself... *)
  Theorem uedges_once (g : G) x y : wf g -> undirected g ->
    In (x, y) (uedges g) -> In (y, x) (uedges g) -> x = y.
  Proof. intros Hwf Hs. apply uedges_from_once; [exact Hwf | exact Hs | apply covers_vertices, Hwf]. Qed.

  (** ...and only once. *)
  Theorem uedges_nodup (g : G) : wf g -> undirected g -> NoDup (uedges g).
  Proof. intros Hwf Hs. apply uedges_from_nodup; [exact Hwf | exact Hs | apply covers_vertices, Hwf]. Qed.
End UEdges.

(** ** [ugraph G]: the undirected graphs of [G]

    A graph of [G] with a proof that it is well formed and symmetric, with
    symmetric weights. The proof is erased by extraction: at run time a
    [ugraph G] is a [G]. Reading and vertex removal are [G]'s; construction
    and edge removal are undirected, through [uempty], [uvertex], [uedge],
    [uweight] and [uremove_edge]. *)

Section UGraph.
  Context {V W G : Type} {dec : DecEq V}
          `{GraphOps V G} `{GraphWf G} `{PredOps V G} `{Weighted V W G}
          `{GraphCons V G} `{WeightedCons V W G} `{GraphRemove V G} `{GraphRemoveEdge V G}
          `{!GraphLaws V G} `{!PredLaws V G} `{!WeightedLaws V W G}
          `{!GraphConsLaws V G} `{!WeightedConsLaws V W G}
          `{!GraphRemoveLaws V G} `{!WeightedRemoveLaws V W G}
          `{!GraphRemoveEdgeLaws V G} `{!WeightedRemoveEdgeLaws V W G}.

  Definition uok (g : G) : Prop := wf g /\ wundirected g.

  Definition ugraph : Type := { g : G | uok g }.

  (** *** Reading: [G]'s, on the underlying graph *)

  #[export] Instance uops   : GraphOps V ugraph   := {
    vertices ug := vertices (proj1_sig ug);
    succs ug    := succs (proj1_sig ug)
  }.
  (** Every [ugraph] is well formed: the proof says so. *)
  #[export] Instance uwf    : GraphWf ugraph      := fun _ => True.
  #[export] Instance upops  : PredOps V ugraph    := fun ug => preds (proj1_sig ug).
  #[export] Instance uwops  : Weighted V W ugraph := fun ug => weight (proj1_sig ug).

  #[export] Instance ulaws : GraphLaws V ugraph.
  Proof.
    constructor; intros [g [Hwf Hp]]; cbn.
    - intros _. exact (vertices_nodup g Hwf).
    - intros u _ Hu. exact (succs_nodup g u Hwf Hu).
    - intros u v _ Hu Hin. exact (succs_closed g u v Hwf Hu Hin).
  Qed.

  #[export] Instance upred_laws : PredLaws V ugraph.
  Proof.
    constructor; intros [g [Hwf Hp]]; cbn.
    - intros v _ Hv. exact (preds_nodup g v Hwf Hv).
    - intros u v _ Hv. exact (preds_spec g u v Hwf Hv).
  Qed.

  #[export] Instance uweighted_laws : WeightedLaws V W ugraph.
  Proof. constructor. intros [g [Hwf Hp]] u v w _ Hw. exact (weight_edge g u v w Hwf Hw). Qed.

  #[export] Instance uundirected : Undirected V ugraph.
  Proof. intros [g [Hwf [Hs Hws]]] u v _. exact (Hs u v). Qed.

  #[export] Instance uweighted_undirected : WeightedUndirected V W ugraph.
  Proof. intros [g [Hwf [Hs Hws]]] u v _. exact (Hws u v). Qed.

  (** *** Undirected construction *)

  Lemma uok_empty : uok gc_empty.
  Proof. split; [apply wf_gc_empty | apply wundirected_gc_empty]. Qed.

  Lemma uok_vertex v (g : G) : uok g -> uok (gc_vertex v g).
  Proof. intros [Hwf Hu]. split; [apply wf_gc_vertex | apply wundirected_gc_vertex]; assumption. Qed.

  Lemma uok_edge u v (g : G) : uok g -> uok (gc_uedge u v g).
  Proof. intros [Hwf Hu]. split; [apply wf_gc_uedge | apply wundirected_gc_uedge]; assumption. Qed.

  Lemma uok_weight w u v (g : G) : uok g -> uok (gc_uweight w u v g).
  Proof.
    intros [Hwf Hu]. split; [| apply wundirected_gc_uweight; assumption].
    apply wf_gc_weight, wf_gc_weight, Hwf.
  Qed.

  Lemma uok_remove v (g : G) : uok g -> uok (gr_vertex v g).
  Proof. intros [Hwf Hu]. split; [apply wf_gr_vertex | apply wundirected_gr_vertex]; assumption. Qed.

  Lemma uok_remove_edge u v (g : G) : uok g -> uok (gr_uedge u v g).
  Proof. intros [Hwf Hu]. split; [apply wf_gr_uedge | apply wundirected_gr_uedge]; assumption. Qed.

  Definition uempty : ugraph                         := exist _ _ uok_empty.
  Definition uvertex v (ug : ugraph) : ugraph        := exist _ _ (uok_vertex v _ (proj2_sig ug)).
  Definition uedge u v (ug : ugraph) : ugraph        := exist _ _ (uok_edge u v _ (proj2_sig ug)).
  Definition uweight w u v (ug : ugraph) : ugraph    := exist _ _ (uok_weight w u v _ (proj2_sig ug)).
  Definition uremove v (ug : ugraph) : ugraph        := exist _ _ (uok_remove v _ (proj2_sig ug)).

  Lemma vertex_uempty v : ~ vertex uempty v.
  Proof. exact (vertex_gc_empty v). Qed.

  Lemma vertex_uvertex (ug : ugraph) v x : vertex (uvertex v ug) x <-> vertex ug x \/ x = v.
  Proof. destruct ug as [g [Hwf Hp]]. exact (vertex_gc_vertex g v x Hwf). Qed.

  Lemma edge_uvertex (ug : ugraph) v x y : edge (uvertex v ug) x y <-> edge ug x y.
  Proof. destruct ug as [g [Hwf Hp]]. exact (edge_gc_vertex g v x y Hwf). Qed.

  Lemma vertex_uedge (ug : ugraph) u v x : vertex (uedge u v ug) x <-> vertex ug x.
  Proof. destruct ug as [g [Hwf Hp]]. exact (vertex_gc_uedge g u v x Hwf). Qed.

  Lemma edge_uedge (ug : ugraph) u v x y :
    edge (uedge u v ug) x y <->
    edge ug x y \/ ((x = u /\ y = v \/ x = v /\ y = u) /\ vertex ug u /\ vertex ug v).
  Proof. destruct ug as [g [Hwf Hp]]. exact (edge_gc_uedge g u v x y Hwf). Qed.

  Lemma weight_uweight (ug : ugraph) w u v :
    vertex ug u -> vertex ug v ->
    weight (uweight w u v ug) u v = Some w /\ weight (uweight w u v ug) v u = Some w.
  Proof.
    destruct ug as [g [Hwf Hp]]. intros Hu Hv. split.
    - exact (weight_gc_uweight_hit g w u v u v Hwf (conj (or_introl (conj eq_refl eq_refl)) (conj Hu Hv))).
    - exact (weight_gc_uweight_hit g w u v v u Hwf (conj (or_intror (conj eq_refl eq_refl)) (conj Hu Hv))).
  Qed.

  (** *** Undirected scripts in [ugraph] *)

  Definition ustep (ug : ugraph) (o : gc_op V) : ugraph :=
    match o with
    | GcVertex v => uvertex v ug
    | GcEdge u v => uedge u v ug
    end.

  (** [ugc_run], with the graph's symmetry carried in its type. *)
  Definition urun (ops : list (gc_op V)) : ugraph := fold_left ustep ops uempty.

  Lemma proj1_usteps ops (ug : ugraph) :
    proj1_sig (fold_left ustep ops ug) = fold_left ugc_step ops (proj1_sig ug).
  Proof. revert ug. induction ops as [| [v | u v] ops IH]; intro ug; [reflexivity | exact (IH _) | exact (IH _)]. Qed.

  (** Underneath, [urun] builds exactly what [ugc_run] builds. *)
  Lemma proj1_urun ops : proj1_sig (urun ops) = ugc_run ops.
  Proof. apply proj1_usteps. Qed.

  (** So [urun] agrees with [ugc_run] in every lawful representation. *)
  Theorem gequiv_urun {G2 : Type} `{GraphConsLaws V G2} (ops : list (gc_op V)) :
    gequiv (urun ops) (ugc_run ops : G2).
  Proof.
    pose proof (gequiv_ugc_run (G1 := G) (G2 := G2) ops) as E.
    rewrite <- proj1_urun in E. exact E.
  Qed.

  (** *** Removing a vertex: [G]'s, which keeps a graph undirected *)

  #[export] Instance ugrem : GraphRemove V ugraph := uremove.

  #[export] Instance uremove_laws : GraphRemoveLaws V ugraph.
  Proof.
    constructor; intros [g [Hwf Hu]] v; cbn.
    - intros _. exact I.
    - intros x _. exact (vertex_gr_vertex g v x Hwf).
    - intros x y _. exact (edge_gr_vertex g v x y Hwf).
  Qed.

  #[export] Instance uweighted_remove_laws : WeightedRemoveLaws V W ugraph.
  Proof. constructor. intros [g [Hwf Hu]] v x y _ Hx Hy. exact (weight_gr_vertex g v x y Hwf Hx Hy). Qed.

  (** *** Removing an undirected edge

      Both arcs go, so [uremove_edge] does not satisfy [edge_gr_edge] and is
      not an instance of [GraphRemoveEdge]; its laws are these. *)

  Definition uremove_edge u v (ug : ugraph) : ugraph := exist _ _ (uok_remove_edge u v _ (proj2_sig ug)).

  Lemma vertex_uremove_edge (ug : ugraph) u v x : vertex (uremove_edge u v ug) x <-> vertex ug x.
  Proof. destruct ug as [g [Hwf Hp]]. exact (vertex_gr_uedge g u v x Hwf). Qed.

  Lemma edge_uremove_edge (ug : ugraph) u v x y :
    edge (uremove_edge u v ug) x y <-> edge ug x y /\ ~ (x = u /\ y = v \/ x = v /\ y = u).
  Proof. destruct ug as [g [Hwf Hp]]. exact (edge_gr_uedge g u v x y Hwf). Qed.

  Lemma weight_uremove_edge_removed (ug : ugraph) u v :
    weight (uremove_edge u v ug) u v = None /\ weight (uremove_edge u v ug) v u = None.
  Proof.
    destruct ug as [g [Hwf Hp]]. split.
    - exact (weight_gr_uedge_removed g u v u v Hwf (or_introl (conj eq_refl eq_refl))).
    - exact (weight_gr_uedge_removed g u v v u Hwf (or_intror (conj eq_refl eq_refl))).
  Qed.

  Lemma weight_uremove_edge (ug : ugraph) u v x y :
    ~ (x = u /\ y = v \/ x = v /\ y = u) ->
    weight (uremove_edge u v ug) x y = weight ug x y.
  Proof. destruct ug as [g [Hwf Hp]]. exact (weight_gr_uedge g u v x y Hwf). Qed.
End UGraph.

(** Name the representation: [ugraph nat nat (NatGraph.graph nat)]. *)
Arguments ugraph V W G {_ _ _}.
