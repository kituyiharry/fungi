From Stdlib Require Import List.
Import ListNotations.
From Fungi.spec Require Export Graph GraphCons.

(*  - [Weighted] / [WeightedLaws]: a partial weight function on edges.  An
    edge without a weight is not traversable by a weighted path; this
    replaces the [Not_found] raised by fungi's [Weights.find].
 *)
Class Weighted (V W G : Type) := weight : G -> V -> V -> option W.
#[global] Hint Mode Weighted - - + : typeclass_instances.

Class WeightedLaws (V W G : Type) `{GraphOps V G} `{GraphWf G} `{Weighted V W G} : Prop := {
  weight_edge : forall (g : G) u v w, wf g -> weight g u v = Some w -> edge g u v
}.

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

(** A graph built from [gc_empty] has no weights. *)
Lemma weight_gc_empty {V W G : Type} `{WeightedLaws V W G} `{GraphCons V G}
      `{!GraphConsLaws V G} (x y : V) :
  weight (gc_empty : G) x y = None.
Proof.
  destruct (weight (gc_empty : G) x y) as [w|] eqn:Hw; [| reflexivity].
  exfalso. destruct (weight_edge _ _ _ _ wf_gc_empty Hw) as [Hx _].
  exact (vertex_gc_empty x Hx).
Qed.


(* - [WeightedCons] / [WeightedConsLaws]: constructing weighted graphs.
      [gc_weight w u v g] adds the edge [u -> v] with weight [w], replacing
      any weight it had, if both are vertices; otherwise nothing changes.
      [gc_vertex] and [gc_edge] leave weights alone: an edge added by
      [gc_edge] has no weight, and an existing edge keeps its own.
 *)
Class WeightedCons (V W G : Type) := gc_weight : W -> V -> V -> G -> G.
#[global] Hint Mode WeightedCons - - + : typeclass_instances.

Class WeightedConsLaws (V W G : Type) `{GraphOps V G} `{GraphWf G} `{Weighted V W G}
      `{GraphCons V G} `{WeightedCons V W G} : Prop := {

  wf_gc_weight     : forall (g : G) w u v, wf g -> wf (gc_weight w u v g);

  vertex_gc_weight : forall (g : G) w u v x,   wf g -> vertex (gc_weight w u v g) x <-> vertex g x;
  edge_gc_weight   : forall (g : G) w u v x y, wf g -> edge (gc_weight w u v g) x y <->
                        edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v);

  (** the new weight, on the new (or existing) edge *)
  weight_gc_weight : forall (g : G) w u v, wf g -> vertex g u -> vertex g v ->
                        weight (gc_weight w u v g) u v = Some w;
  (** every other weight, and every weight when an endpoint is missing, is kept *)
  weight_gc_weight_other : forall (g : G) w u v x y, wf g ->
                        ~ (x = u /\ y = v /\ vertex g u /\ vertex g v) ->
                        weight (gc_weight w u v g) x y = weight g x y;

  weight_gc_vertex : forall (g : G) v x y,   wf g -> weight (gc_vertex v g) x y = weight g x y;
  weight_gc_edge   : forall (g : G) u v x y, wf g -> weight (gc_edge u v g) x y = weight g x y

}.


(* - [WeightedRemoveLaws]: removing a vertex keeps the weights of the edges
      that remain.  The removed edges lose theirs: see [weight_gr_vertex_removed].
 *)
Class WeightedRemoveLaws (V W G : Type) `{GraphOps V G} `{GraphWf G} `{Weighted V W G}
      `{GraphRemove V G} : Prop := {
  weight_gr_vertex : forall (g : G) v x y, wf g -> x <> v -> y <> v ->
                        weight (gr_vertex v g) x y = weight g x y
}.

(** An edge into or out of the removed vertex has no weight. *)
Lemma weight_gr_vertex_removed {V W G : Type} `{WeightedLaws V W G} `{GraphRemove V G}
      `{!GraphRemoveLaws V G} (g : G) v x y :
  wf g -> x = v \/ y = v -> weight (gr_vertex v g) x y = None.
Proof.
  intros Hwf Hxy.
  destruct (weight (gr_vertex v g) x y) as [w|] eqn:Hw; [| reflexivity].
  exfalso. apply weight_edge in Hw; [| apply wf_gr_vertex, Hwf].
  apply edge_gr_vertex in Hw; [| exact Hwf]. destruct Hw as (_ & Hx & Hy).
  destruct Hxy; contradiction.
Qed.

(** Removing an edge keeps every other weight. The removed edge loses its own:
    see [weight_gr_edge_removed]. *)
Class WeightedRemoveEdgeLaws (V W G : Type) `{GraphOps V G} `{GraphWf G} `{Weighted V W G}
      `{GraphRemoveEdge V G} : Prop := {
  weight_gr_edge : forall (g : G) u v x y, wf g -> ~ (x = u /\ y = v) ->
                      weight (gr_edge u v g) x y = weight g x y
}.

(** The removed edge has no weight, so adding it again does not bring the old
    one back. *)
Lemma weight_gr_edge_removed {V W G : Type} `{WeightedLaws V W G} `{GraphRemoveEdge V G}
      `{!GraphRemoveEdgeLaws V G} (g : G) u v :
  wf g -> weight (gr_edge u v g) u v = None.
Proof.
  intro Hwf. destruct (weight (gr_edge u v g) u v) as [w|] eqn:Hw; [| reflexivity].
  exfalso. apply weight_edge in Hw; [| apply wf_gr_edge, Hwf].
  apply edge_gr_edge in Hw; [| exact Hwf]. destruct Hw as [_ Hn].
  apply Hn. split; reflexivity.
Qed.
