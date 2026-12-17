(* The interface, with the documentation, is in ordgraph.mli. *)

module type S = sig
    type elt
    type 'w graph

    val eq_dec : elt -> elt -> bool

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

module Make_ord (O : Set.OrderedType) =
    Adjgraph.Make (Set.Make (O)) (Map.Make (O))

module Make_undirected (O : Set.OrderedType) =
    Ugraph.Make (Make_ord (O))
