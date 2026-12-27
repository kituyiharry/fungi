(* See toposort.mli. The sort is extracted from
   rocq-fungi/src/theory/algo/toposort/TopoSort.v; this only builds its set of
   vertices from the order in the view, and gives its result as a [result]. *)

module Make (G : View.S) = struct
    module T = Topological.TopoSort (View.Vertices (G)) (G)

    let sort g =
        match T.toposort g with
        | Topological.Sorted l -> Ok l
        | Topological.Cyclic c -> Error c

    let order  = T.order
    let is_dag = T.is_dag
end

module type Online = sig
    type elt
    type 'w graph
    type 'w t
    val empty : 'w t
    val of_graph : 'w graph -> 'w t
    val graph : 'w t -> 'w graph
    val add_vertex : elt -> 'w t -> 'w t
    val add_edge : elt -> elt -> 'w t -> 'w t
    val add_weight : 'w -> elt -> elt -> 'w t -> 'w t
    val try_add_edge : elt -> elt -> 'w t -> 'w t option
    val remove_vertex : elt -> 'w t -> 'w t
    val remove_edge : elt -> elt -> 'w t -> 'w t
    val sort : 'w t -> (elt list, elt list) result
    val order : 'w t -> elt list option
    val is_dag : 'w t -> bool
end

(* The online order of rocq-fungi/src/theory/algo/toposort/OnlineTopoSort.v,
   over the sort of Make, on the view of G with the order Ord. *)
module Online (G : Sigs.DirectedSig) (Ord : Set.OrderedType with type t = G.elt) = struct
    type elt = G.elt
    type 'w graph = 'w G.graph

    module V = View.Of_directed (G) (Ord)
    module T = Topological.TopoSort (View.Vertices (V)) (V)
    module O = Topological.OnlineTopoSort (View.Vertices (V)) (G) (T)

    type 'w t = 'w O.t

    let empty = O.empty
    let of_graph = O.of_graph
    let graph (o : 'w t) = o.O.graph
    let add_vertex = O.add_vertex
    let add_edge = O.add_edge
    let add_weight = O.add_weight
    let try_add_edge = O.try_add_edge
    let remove_vertex = O.remove_vertex
    let remove_edge = O.remove_edge

    let sort (o : 'w t) =
        match o.O.order with
        | Topological.Sorted l -> Ok l
        | Topological.Cyclic c -> Error c

    let order (o : 'w t) =
        match o.O.order with
        | Topological.Sorted l -> Some l
        | Topological.Cyclic _ -> None

    let is_dag = O.is_dag
end
