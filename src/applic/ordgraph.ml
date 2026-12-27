(* A summary of how to use each functor is above it. The full documentation is
   in ordgraph.mli. *)

module type S = sig
    type elt
    type 'w graph

    val eq_dec  : elt -> elt -> bool
    val compare : elt -> elt -> int
    val kind    : View.kind

    val empty         : 'w graph
    val add_vertex    : elt -> 'w graph -> 'w graph
    val add_edge      : elt -> elt -> 'w graph -> 'w graph
    val add_weight    : 'w -> elt -> elt -> 'w graph -> 'w graph
    val remove_vertex : elt -> 'w graph -> 'w graph
    val remove_edge   : elt -> elt -> 'w graph -> 'w graph

    val has_vertex    : 'w graph -> elt -> bool
    val has_edge      : 'w graph -> elt -> elt -> bool
    val weight_of     : 'w graph -> elt -> elt -> 'w option

    val vertices_of   : 'w graph -> elt list
    val succs_of      : 'w graph -> elt -> elt list
    val preds_of      : 'w graph -> elt -> elt list
    val edges_of      : 'w graph -> (elt * elt) list
    val wedges_of     : 'w graph -> ((elt * elt) * 'w) list
end

(** A directed graph, from a vertex order. Usage:

    {[
      module Net = Ordgraph.Make_ord (String)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let s = Net.succs_of g "a"       (* ["b"] *)
      let w = Net.weight_of g "a" "b"  (* Some 3 *)
    ]}

    Add the vertices first: an edge to a missing vertex is ignored. For arc
    lists, see {!Convert}. *)
module Make_ord (O : Set.OrderedType) = struct
    include Adjgraph.Make (Set.Make (O)) (Map.Make (O))

    let compare = O.compare
    let kind    = View.Directed
end

(** The order of [O] as {!Ugraph.MakeOrd} takes it: [leb u v] is
    [O.compare u v <= 0]:

    {[
      (* what Make_undirected (String) is *)
      module Roads = Ugraph.MakeOrd (Ordgraph.Make_ord (String)) (Ordgraph.Leb (String))
    ]} *)
module Leb (O : Set.OrderedType) = struct
    type t = O.t
    let leb u v = O.compare u v <= 0
end

(** An undirected graph, from a vertex order. Usage:

    {[
      module Roads = Ordgraph.Make_undirected (String)

      let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let n = Roads.neighbours_of r "b"  (* ["a"] *)
      let w = Roads.weight_of r "b" "a"  (* Some 3 *)
      let d = Roads.to_directed r        (* a graph of Ordgraph.Make_ord (String) *)
    ]} *)
module Make_undirected (O : Set.OrderedType) = struct
    include Ugraph.MakeOrd (Make_ord (O)) (Leb (O))

    let compare  = O.compare
    let kind     = View.Undirected
    let succs_of = neighbours_of
end
