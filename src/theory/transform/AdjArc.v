(** * Between adjacency sets and arc lists

    [AdjGraph] and [ArcGraph] store a graph in different ways. [Make] gives
    the conversions between them, [adj_to_arc] and [arc_to_adj], and shows
    that it does not matter which of the two a computation runs on:
    - a converted graph has the same vertices, edges and weights;
    - each conversion commutes with every operation, and so with any
      sequence of them;
    - converting there and back gives the graph that we started with.

    Graphs are compared with [==], "the same vertices, edges and weights"
    ([wequiv]), because the conversions do not keep the order of the lists, or
    the duplicates that an arc list may hold. [Examples.v] has a graph that
    comes back from the round trip as a different value.

    The proofs are those of Convert.v, which hold between any two lawful
    representations. *)

(* Each theorem has its diagram above it. An arrow is a function, a dot is the
   graph that it gives, and [==] marks where two ways round meet: both give the
   same graph there, up to [==]. Every diagram starts from a well-formed
   graph. *)

From Stdlib Require Import List Bool Permutation.
Import ListNotations.
From Fungi.spec      Require Import Graph GraphCons GraphWeight GraphEquiv GraphScript.
From Fungi.model     Require Import Directed.
From Fungi.transform Require Import Convert.

(* [AdjGraph.Make S M] and [ArcGraph.Make K] can be [Adj] and [Arc] below, for
   any set [S], map [M] and equality [K] over one vertex type:
   [ListImpl.NatAdjArc] is the instance for [nat]. *)

(** The conversions between [Adj] and [Arc], two graphs over the same
    vertices. The graph to convert must be well formed, as every graph built
    with the operations is.

    Usage, from OCaml, through [Convert], which has the full documentation:
[[
      module Net  = Ordgraph.Make_ord (String)
      module Arcs = Arcgraph.Make (String)
      module Conv = Convert.Make (Net) (Arcs)

      let g    = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let arcs = Conv.adj_to_arc g
      let w    = Net.weight_of (Conv.arc_to_adj arcs) "a" "b"  (* Some 3 *)
]]
*)
Module Make (Adj : DirectedSig) (Arc : DirectedSig with Definition elt := Adj.elt).

  (* The spec's instances for the two graphs, as in UGraph.v. *)
  #[local] Hint Extern 0 (GraphOps _ (Adj.graph ?W)) =>
    exact (@Build_GraphOps Adj.elt (Adj.graph W) (@Adj.vertices_of W) (@Adj.succs_of W)) : typeclass_instances.
  #[local] Hint Extern 0 (GraphCons _ (Adj.graph ?W)) =>
    exact (@Build_GraphCons Adj.elt (Adj.graph W) (@Adj.empty W) (@Adj.add_vertex W) (@Adj.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (GraphWf (Adj.graph ?W)) => exact (@Adj.inv W) : typeclass_instances.
  #[local] Hint Extern 0 (Weighted _ _ (Adj.graph ?W)) => exact (@Adj.weight_of W) : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (Adj.graph ?W)) => exact (@Adj.add_weight W) : typeclass_instances.
  #[local] Hint Extern 0 (GraphRemove _ (Adj.graph ?W)) => exact (@Adj.remove_vertex W) : typeclass_instances.
  #[local] Hint Extern 0 (GraphRemoveEdge _ (Adj.graph ?W)) => exact (@Adj.remove_edge W) : typeclass_instances.
  #[local] Existing Instances Adj.laws Adj.weighted_laws Adj.cons_laws Adj.weighted_cons_laws
    Adj.remove_laws Adj.weighted_remove_laws Adj.remove_edge_laws Adj.weighted_remove_edge_laws.

  #[local] Hint Extern 0 (GraphOps _ (Arc.graph ?W)) =>
    exact (@Build_GraphOps Arc.elt (Arc.graph W) (@Arc.vertices_of W) (@Arc.succs_of W)) : typeclass_instances.
  #[local] Hint Extern 0 (GraphCons _ (Arc.graph ?W)) =>
    exact (@Build_GraphCons Arc.elt (Arc.graph W) (@Arc.empty W) (@Arc.add_vertex W) (@Arc.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (GraphWf (Arc.graph ?W)) => exact (@Arc.inv W) : typeclass_instances.
  #[local] Hint Extern 0 (Weighted _ _ (Arc.graph ?W)) => exact (@Arc.weight_of W) : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (Arc.graph ?W)) => exact (@Arc.add_weight W) : typeclass_instances.
  #[local] Hint Extern 0 (GraphRemove _ (Arc.graph ?W)) => exact (@Arc.remove_vertex W) : typeclass_instances.
  #[local] Hint Extern 0 (GraphRemoveEdge _ (Arc.graph ?W)) => exact (@Arc.remove_edge W) : typeclass_instances.
  #[local] Existing Instances Arc.laws Arc.weighted_laws Arc.cons_laws Arc.weighted_cons_laws
    Arc.remove_laws Arc.weighted_remove_laws Arc.remove_edge_laws Arc.weighted_remove_edge_laws.

  #[local] Hint Extern 0 (DecEq _) => exact Adj.eq_dec : typeclass_instances.

  Section AdjArc.
    Context {W : Type}.
    Implicit Types (a : Adj.graph W) (r : Arc.graph W) (u v : Adj.elt) (w : W)
                   (ops : list (graph_op Adj.elt W)).

    (* the same vertices, edges and weights *)
    #[local] Notation "g == h" := (wequiv (V := Adj.elt) (W := W) g h) (at level 70).

    (* Both are [convert]. [Eval] unfolds it to the operations of [Adj] and
       [Arc], so that OCaml gets a plain function, with no instances to pass
       around. *)

    (** [adj_to_arc a]: the graph [a], as arc lists: the same vertices, edges
        and weights, in possibly another order. Its cost is that of adding each
        vertex and each edge of [a] to an arc list. *)
    Definition adj_to_arc a : Arc.graph W :=
      Eval cbv beta iota delta
        [convert copy_edge copy_vertices edges vertices succs weight
         gc_empty gc_vertex gc_edge gc_weight] in convert a.

    (** [arc_to_adj r]: the graph [r], as adjacency sets: the same vertices,
        edges and weights, each listed once. Reading [r] scans its lists for
        every vertex and every edge, so this is slow on a large graph. *)
    Definition arc_to_adj r : Adj.graph W :=
      Eval cbv beta iota delta
        [convert copy_edge copy_vertices edges vertices succs weight
         gc_empty gc_vertex gc_edge gc_weight] in convert r.

    (** ** From adjacency sets to arc lists *)

    (** *** It is the same graph *)

    Theorem adj_to_arc_inv a : Adj.inv a -> Arc.inv (adj_to_arc a).
    Proof. exact (wf_convert (G2 := Arc.graph W) a). Qed.

    Theorem adj_to_arc_equiv a : Adj.inv a -> a == adj_to_arc a.
    Proof. exact (convert_equiv (G2 := Arc.graph W) a). Qed.

    Theorem adj_to_arc_has_vertex a v :
      Adj.inv a -> Arc.has_vertex (adj_to_arc a) v = Adj.has_vertex a v.
    Proof.
      intro Hi. apply eq_true_iff_eq. rewrite Arc.has_vertex_spec, Adj.has_vertex_spec.
      symmetry. apply (adj_to_arc_equiv a Hi).
    Qed.

    Theorem adj_to_arc_has_edge a u v :
      Adj.inv a -> Arc.has_edge (adj_to_arc a) u v = Adj.has_edge a u v.
    Proof.
      intro Hi. apply eq_true_iff_eq. rewrite Arc.has_edge_spec, Adj.has_edge_spec.
      symmetry. apply (adj_to_arc_equiv a Hi).
    Qed.

    Theorem adj_to_arc_weight_of a u v :
      Adj.inv a -> Arc.weight_of (adj_to_arc a) u v = Adj.weight_of a u v.
    Proof. exact (convert_weight (G2 := Arc.graph W) a u v). Qed.

    (** The lists hold the same things, in possibly different orders. *)
    Theorem adj_to_arc_vertices_of a :
      Adj.inv a -> Permutation (Adj.vertices_of a) (Arc.vertices_of (adj_to_arc a)).
    Proof. exact (convert_vertices (G2 := Arc.graph W) a). Qed.

    Theorem adj_to_arc_succs_of a u :
      Adj.inv a -> Adj.has_vertex a u = true ->
      Permutation (Adj.succs_of a u) (Arc.succs_of (adj_to_arc a) u).
    Proof.
      intros Hi Hu. exact (convert_succs (G2 := Arc.graph W) a u Hi (proj1 (Adj.has_vertex_spec a u) Hu)).
    Qed.

    (** *** It commutes with every operation *)

    (** [empty] takes no graph, so its square has one corner less:
<<
        Adj.empty  ---- adj_to_arc ---->  ==  Arc.empty
>>
*)
    Theorem adj_to_arc_empty : adj_to_arc Adj.empty == (Arc.empty : Arc.graph W).
    Proof. exact (convert_gc_empty (G1 := Adj.graph W) (G2 := Arc.graph W)). Qed.

    (**
<<
        a  --- Adj.add_vertex v ---->  .
        |                              |
        | adj_to_arc                   | adj_to_arc
        v                              v
        .  --- Arc.add_vertex v ---->  ==
>>
*)
    Theorem adj_to_arc_add_vertex v a :
      Adj.inv a -> adj_to_arc (Adj.add_vertex v a) == Arc.add_vertex v (adj_to_arc a).
    Proof. exact (convert_step (G2 := Arc.graph W) a (AddVertex v)). Qed.

    (**
<<
        a  --- Adj.add_edge u v ---->  .
        |                              |
        | adj_to_arc                   | adj_to_arc
        v                              v
        .  --- Arc.add_edge u v ---->  ==
>>
*)
    Theorem adj_to_arc_add_edge u v a :
      Adj.inv a -> adj_to_arc (Adj.add_edge u v a) == Arc.add_edge u v (adj_to_arc a).
    Proof. exact (convert_step (G2 := Arc.graph W) a (AddEdge u v)). Qed.

    (**
<<
        a  --- Adj.add_weight w u v ---->  .
        |                                  |
        | adj_to_arc                       | adj_to_arc
        v                                  v
        .  --- Arc.add_weight w u v ---->  ==
>>
*)
    Theorem adj_to_arc_add_weight w u v a :
      Adj.inv a -> adj_to_arc (Adj.add_weight w u v a) == Arc.add_weight w u v (adj_to_arc a).
    Proof. exact (convert_step (G2 := Arc.graph W) a (AddWeight w u v)). Qed.

    (**
<<
        a  --- Adj.remove_vertex v ---->  .
        |                                 |
        | adj_to_arc                      | adj_to_arc
        v                                 v
        .  --- Arc.remove_vertex v ---->  ==
>>
*)
    Theorem adj_to_arc_remove_vertex v a :
      Adj.inv a -> adj_to_arc (Adj.remove_vertex v a) == Arc.remove_vertex v (adj_to_arc a).
    Proof. exact (convert_step (G2 := Arc.graph W) a (RemoveVertex v)). Qed.

    (**
<<
        a  --- Adj.remove_edge u v ---->  .
        |                                 |
        | adj_to_arc                      | adj_to_arc
        v                                 v
        .  --- Arc.remove_edge u v ---->  ==
>>
*)
    Theorem adj_to_arc_remove_edge u v a :
      Adj.inv a -> adj_to_arc (Adj.remove_edge u v a) == Arc.remove_edge u v (adj_to_arc a).
    Proof. exact (convert_step (G2 := Arc.graph W) a (RemoveEdge u v)). Qed.

    (** ...and so with any sequence of operations:
<<
        a  --- graph_run ops ---->  .
        |                           |
        | adj_to_arc                | adj_to_arc
        v                           v
        .  --- graph_run ops ---->  ==
>>
*)
    Theorem adj_to_arc_run ops a :
      Adj.inv a -> adj_to_arc (graph_run ops a) == graph_run ops (adj_to_arc a).
    Proof. exact (convert_run (G2 := Arc.graph W) ops a). Qed.

    (** ** From arc lists to adjacency sets *)

    (** *** It is the same graph *)

    Theorem arc_to_adj_inv r : Arc.inv r -> Adj.inv (arc_to_adj r).
    Proof. exact (wf_convert (G2 := Adj.graph W) r). Qed.

    Theorem arc_to_adj_equiv r : Arc.inv r -> r == arc_to_adj r.
    Proof. exact (convert_equiv (G2 := Adj.graph W) r). Qed.

    Theorem arc_to_adj_has_vertex r v :
      Arc.inv r -> Adj.has_vertex (arc_to_adj r) v = Arc.has_vertex r v.
    Proof.
      intro Hi. apply eq_true_iff_eq. rewrite Adj.has_vertex_spec, Arc.has_vertex_spec.
      symmetry. apply (arc_to_adj_equiv r Hi).
    Qed.

    Theorem arc_to_adj_has_edge r u v :
      Arc.inv r -> Adj.has_edge (arc_to_adj r) u v = Arc.has_edge r u v.
    Proof.
      intro Hi. apply eq_true_iff_eq. rewrite Adj.has_edge_spec, Arc.has_edge_spec.
      symmetry. apply (arc_to_adj_equiv r Hi).
    Qed.

    Theorem arc_to_adj_weight_of r u v :
      Arc.inv r -> Adj.weight_of (arc_to_adj r) u v = Arc.weight_of r u v.
    Proof. exact (convert_weight (G2 := Adj.graph W) r u v). Qed.

    (** The lists hold the same things, in possibly different orders. *)
    Theorem arc_to_adj_vertices_of r :
      Arc.inv r -> Permutation (Arc.vertices_of r) (Adj.vertices_of (arc_to_adj r)).
    Proof. exact (convert_vertices (G2 := Adj.graph W) r). Qed.

    Theorem arc_to_adj_succs_of r u :
      Arc.inv r -> Arc.has_vertex r u = true ->
      Permutation (Arc.succs_of r u) (Adj.succs_of (arc_to_adj r) u).
    Proof.
      intros Hi Hu. exact (convert_succs (G2 := Adj.graph W) r u Hi (proj1 (Arc.has_vertex_spec r u) Hu)).
    Qed.

    (** *** It commutes with every operation *)

    (** [empty] takes no graph, so its square has one corner less:
<<
        Arc.empty  ---- arc_to_adj ---->  ==  Adj.empty
>>
*)
    Theorem arc_to_adj_empty : arc_to_adj Arc.empty == (Adj.empty : Adj.graph W).
    Proof. exact (convert_gc_empty (G1 := Arc.graph W) (G2 := Adj.graph W)). Qed.

    (**
<<
        r  --- Arc.add_vertex v ---->  .
        |                              |
        | arc_to_adj                   | arc_to_adj
        v                              v
        .  --- Adj.add_vertex v ---->  ==
>>
*)
    Theorem arc_to_adj_add_vertex v r :
      Arc.inv r -> arc_to_adj (Arc.add_vertex v r) == Adj.add_vertex v (arc_to_adj r).
    Proof. exact (convert_step (G2 := Adj.graph W) r (AddVertex v)). Qed.

    (**
<<
        r  --- Arc.add_edge u v ---->  .
        |                              |
        | arc_to_adj                   | arc_to_adj
        v                              v
        .  --- Adj.add_edge u v ---->  ==
>>
*)
    Theorem arc_to_adj_add_edge u v r :
      Arc.inv r -> arc_to_adj (Arc.add_edge u v r) == Adj.add_edge u v (arc_to_adj r).
    Proof. exact (convert_step (G2 := Adj.graph W) r (AddEdge u v)). Qed.

    (**
<<
        r  --- Arc.add_weight w u v ---->  .
        |                                  |
        | arc_to_adj                       | arc_to_adj
        v                                  v
        .  --- Adj.add_weight w u v ---->  ==
>>
*)
    Theorem arc_to_adj_add_weight w u v r :
      Arc.inv r -> arc_to_adj (Arc.add_weight w u v r) == Adj.add_weight w u v (arc_to_adj r).
    Proof. exact (convert_step (G2 := Adj.graph W) r (AddWeight w u v)). Qed.

    (**
<<
        r  --- Arc.remove_vertex v ---->  .
        |                                 |
        | arc_to_adj                      | arc_to_adj
        v                                 v
        .  --- Adj.remove_vertex v ---->  ==
>>
*)
    Theorem arc_to_adj_remove_vertex v r :
      Arc.inv r -> arc_to_adj (Arc.remove_vertex v r) == Adj.remove_vertex v (arc_to_adj r).
    Proof. exact (convert_step (G2 := Adj.graph W) r (RemoveVertex v)). Qed.

    (**
<<
        r  --- Arc.remove_edge u v ---->  .
        |                                 |
        | arc_to_adj                      | arc_to_adj
        v                                 v
        .  --- Adj.remove_edge u v ---->  ==
>>
*)
    Theorem arc_to_adj_remove_edge u v r :
      Arc.inv r -> arc_to_adj (Arc.remove_edge u v r) == Adj.remove_edge u v (arc_to_adj r).
    Proof. exact (convert_step (G2 := Adj.graph W) r (RemoveEdge u v)). Qed.

    (** ...and so with any sequence of operations:
<<
        r  --- graph_run ops ---->  .
        |                           |
        | arc_to_adj                | arc_to_adj
        v                           v
        .  --- graph_run ops ---->  ==
>>
*)
    Theorem arc_to_adj_run ops r :
      Arc.inv r -> arc_to_adj (graph_run ops r) == graph_run ops (arc_to_adj r).
    Proof. exact (convert_run (G2 := Adj.graph W) ops r). Qed.

    (** ** There and back *)

    (**
<<
        r  ---- arc_to_adj ----->  .
         \                         |
           \  identity             | adj_to_arc
             \                     v
               ----------------->  ==
>>
*)
    Theorem arc_to_adj_to_arc r : Arc.inv r -> adj_to_arc (arc_to_adj r) == r.
    Proof. exact (convert_convert (G2 := Adj.graph W) r). Qed.

    (**
<<
        a  ---- adj_to_arc ----->  .
         \                         |
           \  identity             | arc_to_adj
             \                     v
               ----------------->  ==
>>
*)
    Theorem adj_to_arc_to_adj a : Adj.inv a -> arc_to_adj (adj_to_arc a) == a.
    Proof. exact (convert_convert (G2 := Arc.graph W) a). Qed.

    (** ** The models agree *)

    (** The same operations, run from [empty] in each, build the same graph:
<<
        Adj.empty  --- graph_run ops ---->  .
                                            ==
        Arc.empty  --- graph_run ops ---->  .
>>
*)
    Theorem run_agree ops :
      graph_run ops (Adj.empty : Adj.graph W) == graph_run ops (Arc.empty : Arc.graph W).
    Proof.
      exact (wequiv_graph_run_empty (G1 := Adj.graph W) (G2 := Arc.graph W) ops).
    Qed.
  End AdjArc.
End Make.
