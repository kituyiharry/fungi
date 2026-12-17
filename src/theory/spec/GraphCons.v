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


(** ** Construction scripts

    A script lists the constructions to apply to [gc_empty], in order.
    Every representation runs the same script the same way, so a script
    names "the same graph" across representations (see [gequiv_gc_run]).

    [graph_op] (GraphScript.v) is the larger version, with weights and
    removal. *)
Inductive gc_op (V : Type) :=
| GcVertex (v : V)
| GcEdge   (u v : V).
Arguments GcVertex {V}. Arguments GcEdge {V}.

Definition gc_step {V G : Type} `{GraphCons V G} (g : G) (o : gc_op V) : G :=
  match o with
  | GcVertex v => gc_vertex v g
  | GcEdge u v => gc_edge u v g
  end.

Definition gc_run {V G : Type} `{GraphCons V G} (ops : list (gc_op V)) : G :=
  fold_left gc_step ops gc_empty.

Section ConsRun.
  Context {V G : Type} `{GraphConsLaws V G}.

  Lemma wf_gc_step (g : G) o : wf g -> wf (gc_step g o).
  Proof. intro Hwf. destruct o; [apply wf_gc_vertex | apply wf_gc_edge]; exact Hwf. Qed.

  Lemma wf_gc_steps ops (g : G) : wf g -> wf (fold_left gc_step ops g).
  Proof.
    revert g. induction ops as [| o ops IH]; intros g Hwf; cbn; [exact Hwf |].
    apply IH, wf_gc_step, Hwf.
  Qed.

  (** Every graph a script builds is well formed. *)
  Lemma wf_gc_run ops : wf (gc_run ops : G).
  Proof. apply wf_gc_steps, wf_gc_empty. Qed.
End ConsRun.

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

(** Removing edges: [gr_edge u v g] removes the edge [u -> v], and only that
    direction; the vertices stay. Removing a missing edge changes nothing.
    Kept apart from [GraphRemove] so that a representation can have either. *)
Class GraphRemoveEdge (V G : Type) := gr_edge : V -> V -> G -> G.
#[global] Hint Mode GraphRemoveEdge - + : typeclass_instances.

(** Removal preserves well-formedness, and removes exactly one edge. *)
Class GraphRemoveEdgeLaws (V G : Type) `{GraphOps V G} `{GraphWf G} `{GraphRemoveEdge V G} : Prop := {

  wf_gr_edge     : forall (g : G) u v,     wf g -> wf (gr_edge u v g);

  vertex_gr_edge : forall (g : G) u v x,   wf g -> vertex (gr_edge u v g) x <-> vertex g x;
  edge_gr_edge   : forall (g : G) u v x y, wf g -> edge (gr_edge u v g) x y <->
                      edge g x y /\ ~ (x = u /\ y = v)
}.
