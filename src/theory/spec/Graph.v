(** * Graph 

    The central user-facing interface.  Anything that can list its vertices
    and the successors of a vertex is a graph.  

 *)

From Stdlib Require Import List.
Import ListNotations.

(*- [GraphOps] / [GraphLaws]: read-only directed unweighted graph by default .*)
Class GraphOps (V G : Type) := {
  vertices : G -> list V;         (* nodes in the graph *)
  succs    : G -> V -> list V     (* for graph G and node V, these are connected vertices *)
}.

(** Well-formedness: the representation's invariant, i.e. which of its
    values are graphs.  It enforces nothing by itself: the laws below hold
    only for well-formed values, [GraphConsLaws] makes every built graph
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


(*- [PredOps] / [PredLaws]: predecessor lists mirroring [succs] 
   gives a graph's incoming edges: preds g v lists every vertex with an edge into v.*)
Class PredOps (V G : Type) := preds : G -> V -> list V.
#[global] Hint Mode PredOps - + : typeclass_instances.

Class PredLaws (V G : Type) `{GraphOps V G} `{GraphWf G} `{PredOps V G} : Prop := {
  preds_nodup : forall (g : G) v,   wf g -> vertex g v -> NoDup (preds g v);
  preds_spec  : forall (g : G) u v, wf g -> vertex g v -> (In u (preds g v) <-> edge g u v)
}.

