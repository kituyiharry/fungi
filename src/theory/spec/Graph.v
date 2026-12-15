(** * Graph views

    The central user-facing interface.  Anything that can list its vertices
    and the successors of a vertex is a graph.  

 *)

From Stdlib Require Import List.
Import ListNotations.

(*- [GraphOps] / [GraphLaws]: read-only directed graph.*)
Class GraphOps (V G : Type) := {
  vertices : G -> list V;         (* nodes in the graph *)
  succs    : G -> V -> list V     (* for graph G and node V, these are connected vertices *)
}.

(** Well-formedness: the representation's invariant, i.e. which of its
    values are graphs.  It enforces nothing by itself: the laws below hold
    only for well-formed values, [GraphBuildLaws] makes every built graph
    well-formed, and theorems take [wf g] as a hypothesis.  So a
    representation with junk values (a non-square matrix, duplicates,
    dangling targets) can still be an instance.

    - If [vertices]/[succs] clean up the raw data (deduplicate, drop
      dangling targets), every value satisfies the laws: use
      [fun _ => True].  E.g. a vertex count plus an arc list, where [succs]
      drops out-of-range arcs and duplicates.
    - If they return stored data as is, exclude the values that break the
      laws.  E.g. for [list (V * list V)] (each vertex with its successor
      list):
      [wf g := 
          NoDup (map fst g) 
          /\
          forall u l, In (u, l) g -> NoDup l /\ incl l (map fst g)]. 
 *)
Class GraphWf (G : Type) := wf : G -> Prop.

(** Decidable equality on vertices. 
    - [DecEq]: decidable vertex equality, for algorithms (visited sets,
      search) rather than for the view itself.
 *)
Class DecEq (V : Type) := dec_eq : forall x y : V, {x = y} + {x <> y}.

(** The representation determines the vertex (and weight) type: resolve
    instances from [G] only. 

   This tells Rocq's typeclass search which arguments of a class must be known 
   before it looks for an instance. 
   Here that means: always find the instance from the graph representation G, 
   and never guess G from anything else
 *)
#[global] Hint Mode GraphOps - + : typeclass_instances.
#[global] Hint Mode GraphWf +    : typeclass_instances.

Section View.
  Context {V G : Type} `{GraphOps V G}.

  (** [v] is a vertex of [g]. *)
  Definition vertex (g : G) (v : V) : Prop := In v (vertices g).

  (** [u -> v] is an edge of [g]: [u] is a vertex and [v] a successor. *)
  Definition edge (g : G) (u v : V) : Prop := vertex g u /\ In v (succs g u).

  (** All edges, in the order given by [vertices] and [succs]. *)
  Definition edges (g : G) : list (V * V) :=
    flat_map (fun u => map (fun v => (u, v)) (succs g u)) (vertices g).
End View.

Class GraphLaws (V G : Type) `{GraphOps V G} `{GraphWf G} : Prop := {
  vertices_nodup : forall (g : G),     wf g -> NoDup (vertices g);
  succs_nodup    : forall (g : G) u  , wf g -> vertex g u -> NoDup (succs g u);
  succs_closed   : forall (g : G) u v, wf g -> vertex g u -> In v  (succs g u) -> vertex g v
}.

(*- [PredOps] / [PredLaws]: predecessor lists mirroring [succs] 
   gives a graph's incoming edges: preds g v lists every vertex with an edge into v.*)
Class PredOps (V G : Type) := preds : G -> V -> list V.
#[global] Hint Mode PredOps - + : typeclass_instances.

Class PredLaws (V G : Type) `{GraphOps V G} `{GraphWf G} `{PredOps V G} : Prop := {
  preds_nodup : forall (g : G) v,   wf g -> vertex g v -> NoDup (preds g v);
  preds_spec  : forall (g : G) u v, wf g -> vertex g v -> (In u (preds g v) <-> edge g u v)
}.

(*  - [Weighted] / [WeightedLaws]: a partial weight function on edges.  An
    edge without a weight is not traversable by a weighted path; this
    replaces the [Not_found] raised by fungi's [Weights.find].
 *)
Class Weighted (V W G : Type) := weight : G -> V -> V -> option W.
#[global] Hint Mode Weighted - - + : typeclass_instances.

Class WeightedLaws (V W G : Type) `{GraphOps V G} `{GraphWf G} `{Weighted V W G} : Prop := {
  weight_edge : forall (g : G) u v w, wf g -> weight g u v = Some w -> edge g u v
}.


(* - [GraphBuild] / [GraphBuildLaws]: building graphs (for algorithms that
      return graphs).  Fields are prefixed [gb_] so that concrete structures
      may keep the plain names [add_vertex], [add_edge].
 *)
Class GraphBuild (V G : Type) := {
  gb_empty  : G;
  gb_vertex : V -> G -> G;
  gb_edge   : V -> V -> G -> G
}.

(** Building preserves well-formedness.  Adding an existing vertex keeps its
    edges; adding an edge with a missing endpoint changes nothing. *)
Class GraphBuildLaws (V G : Type) `{GraphOps V G} `{GraphWf G} `{GraphBuild V G} : Prop := {

  wf_gb_empty      : wf (gb_empty : G);
  wf_gb_vertex     : forall (g : G) v,   wf g -> wf (gb_vertex v g);
  wf_gb_edge       : forall (g : G) u v, wf g -> wf (gb_edge u v g);

  vertex_gb_empty  : forall v, ~ vertex (gb_empty : G) v;
  vertex_gb_vertex : forall (g : G) v x, wf g -> vertex (gb_vertex v g) x <-> vertex g x \/ x = v;

  edge_gb_vertex   : forall (g : G) v x y,   wf g -> edge (gb_vertex v g) x y <-> edge g x y;
  vertex_gb_edge   : forall (g : G) u v x,   wf g -> vertex (gb_edge u v g) x <-> vertex g x;
  edge_gb_edge     : forall (g : G) u v x y, wf g -> edge (gb_edge u v g) x y <->
                        edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v)
}.

(* - [WeightedBuild] / [WeightedBuildLaws]: building weighted graphs.
      [gb_weight w u v g] adds the edge [u -> v] with weight [w], replacing
      any weight it had, if both are vertices; otherwise nothing changes.
      [gb_vertex] and [gb_edge] leave weights alone: an edge added by
      [gb_edge] has no weight, and an existing edge keeps its own.
 *)
Class WeightedBuild (V W G : Type) := gb_weight : W -> V -> V -> G -> G.
#[global] Hint Mode WeightedBuild - - + : typeclass_instances.

Class WeightedBuildLaws (V W G : Type) `{GraphOps V G} `{GraphWf G} `{Weighted V W G}
      `{GraphBuild V G} `{WeightedBuild V W G} : Prop := {

  wf_gb_weight     : forall (g : G) w u v, wf g -> wf (gb_weight w u v g);

  vertex_gb_weight : forall (g : G) w u v x,   wf g -> vertex (gb_weight w u v g) x <-> vertex g x;
  edge_gb_weight   : forall (g : G) w u v x y, wf g -> edge (gb_weight w u v g) x y <->
                        edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v);

  (** the new weight, on the new (or existing) edge *)
  weight_gb_weight : forall (g : G) w u v, wf g -> vertex g u -> vertex g v ->
                        weight (gb_weight w u v g) u v = Some w;
  (** every other weight, and every weight when an endpoint is missing, is kept *)
  weight_gb_weight_other : forall (g : G) w u v x y, wf g ->
                        ~ (x = u /\ y = v /\ vertex g u /\ vertex g v) ->
                        weight (gb_weight w u v g) x y = weight g x y;

  weight_gb_vertex : forall (g : G) v x y,   wf g -> weight (gb_vertex v g) x y = weight g x y;
  weight_gb_edge   : forall (g : G) u v x y, wf g -> weight (gb_edge u v g) x y = weight g x y
}.

Section ViewLaws.
  Context {V G : Type} `{GraphLaws V G}.

  (** The tail of an edge is a vertex. *)
  Lemma edge_vertex_l (g : G) u v : edge g u v -> vertex g u.
  Proof. intros [Hu _]. exact Hu. Qed.

  (** The head of an edge is a vertex. *)
  Lemma edge_vertex_r (g : G) u v : wf g -> edge g u v -> vertex g v.
  Proof. intros Hwf [Hu Hv]. exact (succs_closed g u v Hwf Hu Hv). Qed.

  (** [edges] lists exactly the edges. *)
  Lemma in_edges (g : G) u v : In (u, v) (edges g) <-> edge g u v.
  Proof.
    unfold edges, edge, vertex. rewrite in_flat_map. split.
    - intros [x [Hx Hin]]. apply in_map_iff in Hin. destruct Hin as [y [E Hy]].
      inversion E; subst. split; assumption.
    - intros [Hu Hv]. exists u. split; [exact Hu|]. apply in_map_iff.
      exists v. split; [reflexivity | exact Hv].
  Qed.
End ViewLaws.

(** ** Weighted views *)

Section WeightedView.
  Context {V W G : Type} `{GraphOps V G} `{Weighted V W G}.

  (** Every edge has a weight: what weighted algorithms (shortest paths,
      spanning trees, flow) need of their input. *)
  Definition all_weighted (g : G) : Prop :=
    forall u v, edge g u v -> exists w, weight g u v = Some w.

  (** The weighted edges, in the order of [edges]; unweighted edges are
      left out. *)
  Definition wedges (g : G) : list (V * V * W) :=
    flat_map (fun '(u, v) => match weight g u v with
                             | Some w => [(u, v, w)]
                             | None   => []
                             end) (edges g).
End WeightedView.

Section WeightedViewLaws.
  Context {V W G : Type} `{GraphLaws V G} `{Weighted V W G}.

  (** [wedges] lists exactly the edges that have a weight. *)
  Lemma in_wedges (g : G) u v w :
    In (u, v, w) (wedges g) <-> edge g u v /\ (weight g u v = Some w).
  Proof.
    unfold wedges. rewrite in_flat_map. split.
    - intros [[x y] [Hin Hm]].
      destruct (weight g x y) as [w'|] eqn:Hw; simpl in Hm; [| contradiction].
      destruct Hm as [Heq | []]. injection Heq as -> -> ->.
      split; [apply in_edges; exact Hin | exact Hw].
    - intros [He Hw]. exists (u, v). split; [apply in_edges; exact He |].
      rewrite Hw. left. reflexivity.
  Qed.
End WeightedViewLaws.

(** A graph built from [gb_empty] has no weights. *)
Lemma weight_gb_empty {V W G : Type} `{WeightedLaws V W G} `{GraphBuild V G}
      `{!GraphBuildLaws V G} (x y : V) :
  weight (gb_empty : G) x y = None.
Proof.
  destruct (weight (gb_empty : G) x y) as [w|] eqn:Hw; [| reflexivity].
  exfalso. destruct (weight_edge _ _ _ _ wf_gb_empty Hw) as [Hx _].
  exact (vertex_gb_empty x Hx).
Qed.

(** ** Equivalence across representations *)

(*
    - [gequiv]: two graphs, possibly of different representations, with the
      same vertices and edges.  State results up to [gequiv] (or [In] /
      [Permutation]), never as equality of the lists a view returns: their
      order belongs to the representation. 
*)
Section Equiv.
  Context {V : Type}.

  (** [g1] and [g2] have the same vertices and the same edges. *)
  Definition gequiv {G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
             (g1 : G1) (g2 : G2) : Prop :=
    (forall v, vertex g1 v   <-> vertex g2 v) 
    /\
    (forall u v, edge g1 u v <-> edge g2 u v).

  Lemma gequiv_refl {G : Type} `{GraphOps V G} (g : G) : gequiv g g.
  Proof. split; intros; reflexivity. Qed.

  Lemma gequiv_sym {G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
        (g1 : G1) (g2 : G2) : gequiv g1 g2 -> gequiv g2 g1.
  Proof. intros [Hv He]. split; intros; symmetry; auto. Qed.

  Lemma gequiv_trans {G1 G2 G3 : Type}
        `{GraphOps V G1} `{GraphOps V G2} `{GraphOps V G3}
        (g1 : G1) (g2 : G2) (g3 : G3) :
    gequiv g1 g2 -> gequiv g2 g3 -> gequiv g1 g3.
  Proof.
    intros [Hv1 He1] [Hv2 He2]. split; intros.
    - rewrite Hv1. apply Hv2.
    - rewrite He1. apply He2.
  Qed.

  (** Equivalent graphs list the same edges, in possibly different orders. *)
  Lemma gequiv_edges {G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
        (g1 : G1) (g2 : G2) :
    gequiv g1 g2 -> forall u v, In (u, v) (edges g1) <-> In (u, v) (edges g2).
  Proof.
    intros [_ He] u v. rewrite !in_edges. apply He.
  Qed.

  (** [gequiv], and every edge has the same weight (or none) in both.
      Weights off the edges are not compared: [WeightedLaws] rules them out
      of well-formed graphs. *)
  Definition wequiv {W G1 G2 : Type}
             `{GraphOps V G1} `{Weighted V W G1} `{GraphOps V G2} `{Weighted V W G2}
             (g1 : G1) (g2 : G2) : Prop :=
    gequiv g1 g2 /\ (forall u v, edge g1 u v -> weight g1 u v = weight g2 u v).

  Lemma wequiv_refl {W G : Type} `{GraphOps V G} `{Weighted V W G} (g : G) :
    wequiv g g.
  Proof. split; [apply gequiv_refl | reflexivity]. Qed.

  Lemma wequiv_sym {W G1 G2 : Type}
        `{GraphOps V G1} `{Weighted V W G1} `{GraphOps V G2} `{Weighted V W G2}
        (g1 : G1) (g2 : G2) : wequiv g1 g2 -> wequiv g2 g1.
  Proof.
    intros [Hg Hw]. split; [apply gequiv_sym, Hg |].
    intros u v He. symmetry. apply Hw, (proj2 Hg), He.
  Qed.

  Lemma wequiv_trans {W G1 G2 G3 : Type}
        `{GraphOps V G1} `{Weighted V W G1} `{GraphOps V G2} `{Weighted V W G2}
        `{GraphOps V G3} `{Weighted V W G3}
        (g1 : G1) (g2 : G2) (g3 : G3) :
    wequiv g1 g2 -> wequiv g2 g3 -> wequiv g1 g3.
  Proof.
    intros [Hg1 Hw1] [Hg2 Hw2]. split; [apply (gequiv_trans g1 g2 g3 Hg1 Hg2) |].
    intros u v He. rewrite (Hw1 u v He). apply Hw2, (proj2 Hg1), He.
  Qed.
End Equiv.
