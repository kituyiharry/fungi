(** * Scripts of operations

    A script lists operations to apply to a graph, in order. [graph_op] has
    one for each operation of the spec: adding a vertex, an edge or a weighted
    edge, and removing a vertex or an edge. Running a script
    - keeps a graph well formed ([wf_graph_run]);
    - keeps equivalent graphs equivalent, whatever their representations
      ([wequiv_graph_run]), so from [gc_empty] it builds the same graph in all
      of them ([wequiv_graph_run_empty]).

    [gc_op] (GraphCons.v) is the smaller version, with the first two only. It
    asks less of a representation: no weights, no removal, and no decidable
    equality on vertices. [of_gc_op] makes a [graph_op] of a [gc_op], and
    [graph_run_of_gc_op] shows that the script then builds the same graph. *)

From Stdlib Require Import List.
Import ListNotations.
From Fungi.spec Require Import Graph GraphCons GraphWeight GraphEquiv.

(** An operation on a graph. *)
Inductive graph_op (V W : Type) :=
| AddVertex    (v : V)
| AddEdge      (u v : V)
| AddWeight    (w : W) (u v : V)
| RemoveVertex (v : V)
| RemoveEdge   (u v : V).
Arguments AddVertex {V W}.    Arguments AddEdge {V W}.    Arguments AddWeight {V W}.
Arguments RemoveVertex {V W}. Arguments RemoveEdge {V W}.

Section Run.
  Context {V W G : Type} `{!GraphCons V G} `{!WeightedCons V W G}
          `{!GraphRemove V G} `{!GraphRemoveEdge V G}.

  (** [graph_step g o]: [g] after the operation [o]. *)
  Definition graph_step (g : G) (o : graph_op V W) : G :=
    match o with
    | AddVertex v     => gc_vertex v g
    | AddEdge u v     => gc_edge u v g
    | AddWeight w u v => gc_weight w u v g
    | RemoveVertex v  => gr_vertex v g
    | RemoveEdge u v  => gr_edge u v g
    end.

  (** [graph_run ops g]: [g] after the operations [ops], in order. *)
  Definition graph_run (ops : list (graph_op V W)) (g : G) : G := fold_left graph_step ops g.
End Run.

(** ** Construction scripts are scripts *)

(** The same operation, as a [graph_op]. *)
Definition of_gc_op {V W : Type} (o : gc_op V) : graph_op V W :=
  match o with
  | GcVertex v => AddVertex v
  | GcEdge u v => AddEdge u v
  end.

Section OfGcOp.
  Context {V W G : Type} `{!GraphCons V G} `{!WeightedCons V W G}
          `{!GraphRemove V G} `{!GraphRemoveEdge V G}.

  Lemma graph_steps_of_gc_op (ops : list (gc_op V)) (g : G) :
    graph_run (map (of_gc_op (W := W)) ops) g = fold_left gc_step ops g.
  Proof.
    revert g. induction ops as [| o ops IH]; intro g; [reflexivity |].
    destruct o; apply IH.
  Qed.

  (** A construction script builds the same graph as a [graph_op] script: the
      very same value, not only an equivalent one. *)
  Theorem graph_run_of_gc_op (ops : list (gc_op V)) :
    graph_run (map (of_gc_op (W := W)) ops) (gc_empty : G) = gc_run ops.
  Proof. apply graph_steps_of_gc_op. Qed.
End OfGcOp.

(** ** Scripts preserve well-formedness *)

Section RunWf.
  Context {V W G : Type}
          `{L : GraphConsLaws V G}
          `{!Weighted V W G} `{!WeightedCons V W G} `{!WeightedConsLaws V W G}
          `{!GraphRemove V G} `{!GraphRemoveLaws V G}
          `{!GraphRemoveEdge V G} `{!GraphRemoveEdgeLaws V G}.

  Lemma wf_graph_step (g : G) (o : graph_op V W) : wf g -> wf (graph_step g o).
  Proof.
    intro Hg. destruct o; cbn;
      [apply wf_gc_vertex | apply wf_gc_edge | apply wf_gc_weight
       | apply wf_gr_vertex | apply wf_gr_edge]; exact Hg.
  Qed.

  Lemma wf_graph_run (ops : list (graph_op V W)) (g : G) : wf g -> wf (graph_run ops g).
  Proof.
    revert g. induction ops as [| o ops IH]; intros g Hg; [exact Hg |].
    apply IH, wf_graph_step, Hg.
  Qed.
End RunWf.

(** ** Scripts preserve equivalence *)

Section RunEquiv.
  Context {V W G1 G2 : Type} `{!DecEq V}
          `{L1 : GraphLaws V G1} `{!Weighted V W G1} `{!WeightedLaws V W G1}
          `{!GraphCons V G1} `{!GraphConsLaws V G1}
          `{!WeightedCons V W G1} `{!WeightedConsLaws V W G1}
          `{!GraphRemove V G1} `{!GraphRemoveLaws V G1} `{!WeightedRemoveLaws V W G1}
          `{!GraphRemoveEdge V G1} `{!GraphRemoveEdgeLaws V G1} `{!WeightedRemoveEdgeLaws V W G1}
          `{L2 : GraphLaws V G2} `{!Weighted V W G2} `{!WeightedLaws V W G2}
          `{!GraphCons V G2} `{!GraphConsLaws V G2}
          `{!WeightedCons V W G2} `{!WeightedConsLaws V W G2}
          `{!GraphRemove V G2} `{!GraphRemoveLaws V G2} `{!WeightedRemoveLaws V W G2}
          `{!GraphRemoveEdge V G2} `{!GraphRemoveEdgeLaws V G2} `{!WeightedRemoveEdgeLaws V W G2}.
  Implicit Types (o : graph_op V W) (ops : list (graph_op V W)).

  Lemma wequiv_graph_step (g1 : G1) (g2 : G2) o :
    wf g1 -> wf g2 -> wequiv g1 g2 -> wequiv (graph_step g1 o) (graph_step g2 o).
  Proof.
    intros W1 W2 E. destruct o; cbn;
      [apply wequiv_gc_vertex | apply wequiv_gc_edge | apply wequiv_gc_weight
       | apply wequiv_gr_vertex | apply wequiv_gr_edge]; assumption.
  Qed.

  (** The same script keeps equivalent graphs equivalent: given the left side,
      we get the right one.
<<
      g1  ---- graph_run ops ---->  .
      |                             |
      | wequiv                      | wequiv
      |                             |
      g2  ---- graph_run ops ---->  .
>>
*)
  Theorem wequiv_graph_run ops (g1 : G1) (g2 : G2) :
    wf g1 -> wf g2 -> wequiv g1 g2 -> wequiv (graph_run ops g1) (graph_run ops g2).
  Proof.
    revert g1 g2. induction ops as [| o ops IH]; intros g1 g2 W1 W2 E; [exact E |].
    apply IH; [apply wf_graph_step, W1 | apply wf_graph_step, W2 |].
    apply wequiv_graph_step; assumption.
  Qed.

  (** The same script builds equivalent graphs in any two representations:
      [gequiv_gc_run], with weights and removal. *)
  Theorem wequiv_graph_run_empty ops :
    wequiv (graph_run ops (gc_empty : G1)) (graph_run ops (gc_empty : G2)).
  Proof. apply wequiv_graph_run; [apply wf_gc_empty | apply wf_gc_empty | apply wequiv_gc_empty]. Qed.
End RunEquiv.
