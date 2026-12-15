From Stdlib Require Import List.
Import ListNotations.
From Fungi.spec Require Export Graph.

(* - [GraphCons] / [GraphConsLaws]: constructing graphs (for algorithms that
      return graphs).  Fields are prefixed [gc_] so that concrete structures
      may keep the plain names [add_vertex], [add_edge].
 *)
Class GraphCons (V G : Type) := {
  gc_empty  : G;
  gc_vertex : V -> G -> G;
  gc_edge   : V -> V -> G -> G
}.

(** Construction preserves well-formedness.  Adding an existing vertex keeps its
    edges; adding an edge with a missing endpoint changes nothing. *)
Class GraphConsLaws (V G : Type) `{GraphOps V G} `{GraphWf G} `{GraphCons V G} : Prop := {

  wf_gc_empty      : wf (gc_empty : G);
  wf_gc_vertex     : forall (g : G) v,   wf g -> wf (gc_vertex v g);
  wf_gc_edge       : forall (g : G) u v, wf g -> wf (gc_edge u v g);

  vertex_gc_empty  : forall v, ~ vertex (gc_empty : G) v;
  vertex_gc_vertex : forall (g : G) v x, wf g -> vertex (gc_vertex v g) x <-> vertex g x \/ x = v;

  edge_gc_vertex   : forall (g : G) v x y,   wf g -> edge (gc_vertex v g) x y <-> edge g x y;
  vertex_gc_edge   : forall (g : G) u v x,   wf g -> vertex (gc_edge u v g) x <-> vertex g x;
  edge_gc_edge     : forall (g : G) u v x y, wf g -> edge (gc_edge u v g) x y <->
                        edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v)
}.


(* - [GraphRemove] / [GraphRemoveLaws]: removing vertices.  Kept apart from
      [GraphCons] so that a representation that only grows can still be an
      instance of it.  [gr_vertex v g] removes [v] with every edge into or
      out of it; removing a missing vertex changes nothing.
 *)
Class GraphRemove (V G : Type) := gr_vertex : V -> G -> G.
#[global] Hint Mode GraphRemove - + : typeclass_instances.

(** Removal preserves well-formedness: no edge is left dangling. *)
Class GraphRemoveLaws (V G : Type) `{GraphOps V G} `{GraphWf G} `{GraphRemove V G} : Prop := {

  wf_gr_vertex     : forall (g : G) v,     wf g -> wf (gr_vertex v g);

  vertex_gr_vertex : forall (g : G) v x,   wf g -> vertex (gr_vertex v g) x <-> vertex g x /\ x <> v;
  edge_gr_vertex   : forall (g : G) v x y, wf g -> edge (gr_vertex v g) x y <->
                        edge g x y /\ x <> v /\ y <> v
}.
