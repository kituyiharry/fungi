(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/transform/AdjArc.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Between adjacency sets and arc lists.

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

module type DirectedSig = Sigs.DirectedSig

(** The conversions between [Adj] and [Arc], two graphs over the same
    vertices. The graph to convert must be well formed, as every graph built
    with the operations is.

    Usage, from OCaml, through [Convert], which has the full documentation:
    {[
      module Net  = Ordgraph.Make_ord (String)
      module Arcs = Arcgraph.Make (String)
      module Conv = Convert.Make (Net) (Arcs)

      let g    = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let arcs = Conv.adj_to_arc g
      let w    = Net.weight_of (Conv.arc_to_adj arcs) "a" "b"  (* Some 3 *)
    ]} *)
module Make :
 functor (Adj:DirectedSig) ->
 functor (Arc:DirectedSig with type elt = Adj.elt) ->
 sig
  (** [adj_to_arc a]: the graph [a], as arc lists: the same vertices, edges
      and weights, in possibly another order. Its cost is that of adding each
      vertex and each edge of [a] to an arc list. *)
  val adj_to_arc : 'a1 Adj.graph -> 'a1 Arc.graph

  (** [arc_to_adj r]: the graph [r], as adjacency sets: the same vertices,
      edges and weights, each listed once. Reading [r] scans its lists for
      every vertex and every edge, so this is slow on a large graph. *)
  val arc_to_adj : 'a1 Arc.graph -> 'a1 Adj.graph
 end
